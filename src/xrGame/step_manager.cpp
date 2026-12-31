#include "StdAfx.h"
#include "step_manager.h"
#include "entity_alive.h"
#include "../Include/xrRender/Kinematics.h"
#include "Level.h"
#include "GamePersistent.h"
#include "material_manager.h"
#include "Footprints.h"
#include "ik/IKLimbsController.h"
#include "../xrEngine/Rain.h"

#include "CustomOutfit.h"
#include "InventoryOwner.h"
#include "ParticlesObject.h"

#ifdef	DEBUG
bool debug_step_info = false;
bool debug_step_info_load = false;
#endif

extern float psHUDStepSoundVolume;
static xr_hash_set<xr_string> s_exoVisuals;
static xr_vector<ref_sound>* s_rain_steps = nullptr;
static xr_vector<ref_sound>* s_exo_steps = nullptr;
static bool s_step_sounds_initialized = false;
static xrCriticalSection s_step_sounds_mtx;

static void InitGlobalStepSounds()
{
	if (s_step_sounds_initialized)
		return;

	xrCriticalSectionGuard guard(s_step_sounds_mtx);
	if (s_step_sounds_initialized)
		return;

	if (!s_rain_steps)
		s_rain_steps = new xr_vector<ref_sound>();
	if (!s_exo_steps)
		s_exo_steps = new xr_vector<ref_sound>();

	FS_FileSet stepRainSounds;
	FS.file_list(stepRainSounds, _game_sounds_, FS_ListFiles, R"(material\human\step\rain_*)");
	s_rain_steps->reserve(stepRainSounds.size());
	for (auto& stepRainSound : stepRainSounds)
	{
		s_rain_steps->emplace_back().create(stepRainSound.name.c_str(), st_Effect, sg_SourceType);
	}

	if (pSettings->section_exist("exo_visuals"))
	{
		FS_FileSet stepExoSounds;
		FS.file_list(stepExoSounds, _game_sounds_, FS_ListFiles, R"(exo\exo_step*)");
		s_exo_steps->reserve(stepExoSounds.size());
		for (auto& stepExoSound : stepExoSounds)
		{
			s_exo_steps->emplace_back().create(stepExoSound.name.c_str(), st_Effect, sg_SourceType);
		}

		const char* exoVisualName = nullptr;
		const char* vall = nullptr;
		for (int k = 0; pSettings->r_line("exo_visuals", k, &exoVisualName, &vall); ++k)
		{
			if (exoVisualName && exoVisualName[0])
				s_exoVisuals.insert(exoVisualName);
		}
	}

	s_step_sounds_initialized = true;
}

CStepManager::CStepManager()
{
	InitGlobalStepSounds();
}

CStepManager::~CStepManager()
{
}

DLL_Pure *CStepManager::_construct	()
{
	m_object			= smart_cast<CEntityAlive*>(this);
	VERIFY				(m_object);

	return				(m_object);
}

void CStepManager::reload(const char* section)
{
	m_legs_count		= pSettings->r_u8		(section, "LegsCount");
	const char* anim_section = pSettings->r_string	(section, "step_params");

	if (!pSettings->section_exist(anim_section))
	{
#ifdef	DEBUG
		Msg( "! no step_params section for :%s section :s", m_object->cName().c_str(), section );
#endif
		return;
	}
	VERIFY((m_legs_count>=MIN_LEGS_COUNT) && (m_legs_count<=MAX_LEGS_COUNT));

	SStepParam			param; 
	param.step[0].time = 0.1f;	// avoid warning

	const char* anim_name, *val;
	string16 cur_elem;

	IKinematicsAnimated	*skeleton_animated = m_object->Visual()->dcast_PKinematicsAnimated();

	VERIFY3(skeleton_animated, "object is not animated", m_object->cNameVisual().c_str());
#ifdef	DEBUG
		if( debug_step_info_load )
			Msg( "loading step_params for object :%s, visual: %s, section: %s, step_params section: %s  ", m_object->cName().c_str(), m_object->cNameVisual().c_str(), section, anim_section );
#endif

	for (u32 i=0; pSettings->r_line(anim_section,i,&anim_name,&val); ++i) {
		_GetItem (val,0,cur_elem);

		param.cycles = u8(atoi(cur_elem));
		R_ASSERT(param.cycles >= 1);

		for (u32 j=0;j<m_legs_count;j++) {
			_GetItem	(val,1+j*2,		cur_elem);		param.step[j].time	= float(atof(cur_elem));
			_GetItem	(val,1+j*2+1,	cur_elem);		param.step[j].power	= float(atof(cur_elem));
			VERIFY		(_valid(param.step[j].power));			
		}
		
		MotionID motion_id = skeleton_animated->ID_Cycle_Safe(anim_name);
		if (!motion_id) 
		{
#ifdef	DEBUG

			IKinematicsAnimated *KA = m_object->Visual()->dcast_PKinematicsAnimated();
			VERIFY( KA );
			
			Msg( "! (CStepManager::reload) no anim :%s object:%s, visual: %s, step_params section: %s ", anim_name, m_object->cName().c_str(), m_object->cNameVisual().c_str(), anim_section );

#endif		
			continue;
		}
#ifdef	DEBUG
		if( debug_step_info_load )
		{
			IKinematicsAnimated *KA = m_object->Visual()->dcast_PKinematicsAnimated();
			VERIFY( KA );
			std::pair<const char*,const char*> anim_name_ = KA->LL_MotionDefName_dbg( motion_id );
			Msg( "step_params loaded for object :%s, visual: %s, motion: %s, anim set: %s  ", m_object->cName().c_str(), m_object->cNameVisual().c_str(), anim_name_.first, anim_name_.second );
		}
#endif
		m_steps_map.insert(std::make_pair(motion_id, param));
	}

#ifdef	DEBUG
	if( m_steps_map.empty() )
		Msg( "! no steps info loaded for :%s, section :s, step_params section: %s ", m_object->cName().c_str(), section, anim_section );
#endif
	// reload foot bones
	for (u32 i = 0; i < MAX_LEGS_COUNT; i++) m_foot_bones[i] = BI_NONE;
	reload_foot_bones	();
	Footprints			= CFootprints::Create(section);

	m_time_anim_started	= 0;
	m_blend				= nullptr;
}

void CStepManager::on_animation_start(MotionID motion_id, CBlend *blend)
{
	m_blend	= blend;
	if (!m_blend) return;

	if (!g_dedicated_server)
	{
		if (TIKLimbsController* LimbController = m_object->GetComponent<TIKLimbsController>())
		{
			LimbController->PlayLegs(blend);
		}
	}

	m_time_anim_started = Device.dwTimeGlobal; 
	
	// искать текущую анимацию в STEPS_MAP
	STEPS_MAP_IT it = m_steps_map.find(motion_id);
	if (it == m_steps_map.end()) {
#ifdef	DEBUG
		if( debug_step_info )
		{
			IKinematicsAnimated *KA = m_object->Visual()->dcast_PKinematicsAnimated();
			VERIFY( KA );
			std::pair<const char*,const char*> anim_name = KA->LL_MotionDefName_dbg( motion_id );
			Msg( "! no step_params found for object :%s, visual: %s, motion: %s, anim set: %s  ", m_object->cName().c_str(), m_object->cNameVisual().c_str(), anim_name.first, anim_name.second );
		}
#endif
		m_step_info.disable = true;
		return;
	}

	m_step_info.disable		= false;
	m_step_info.params		= it->second;
	m_step_info.cur_cycle	= 1;					// all cycles are 1-based

	for (u32 i=0; i<m_legs_count; i++) {
		m_step_info.activity[i].handled	= false;
		m_step_info.activity[i].cycle	= m_step_info.cur_cycle;
	}


	VERIFY					(m_blend);
}


void CStepManager::update(bool b_hud_view)
{
	PROF_EVENT("Step Manager")

	if (Footprints != nullptr && Footprints->GetStride() > 0.0f)
	{
		UpdateStride();
	}

	if (m_step_info.disable)	return;
	if (!m_blend)				return;

	float dist_sqr = m_object->Position().distance_to_sqr(Device.vCameraPosition);
	bool b_play = dist_sqr < 400.0f; //20m

	// получить параметры шага
	SStepParam	&step		= m_step_info.params;
	u32		cur_time		= Device.dwTimeGlobal;

	// время одного цикла анимации
	float cycle_anim_time	= get_blend_time() / step.cycles;
	
	// пройти по всем ногам и проверить время
	SGameMtlPair* mtl_pair = 0;
	bool	material_picked = false;

	for (u32 i=0; i<m_legs_count; i++) 
	{

		// если событие уже обработано для этой ноги, то skip
		if (m_step_info.activity[i].handled && (m_step_info.activity[i].cycle == m_step_info.cur_cycle)) 
			continue;

		// вычислить смещённое время шага в соответствии с параметрами анимации ходьбы
		u32 offset_time = m_time_anim_started + u32(1000 * (cycle_anim_time * (m_step_info.cur_cycle-1) + cycle_anim_time * step.step[i].time));
		if (offset_time <= cur_time)
		{

			if( !material_picked )
			{
				mtl_pair		= m_object->material().get_current_pair();

				material_picked = true;
			}

			if ( !mtl_pair )
							break;

			// Играть звук
			if(b_play && is_on_ground() )
			{
				m_step_sound.play_next(mtl_pair, m_object, m_step_info.params.step[i].power, b_hud_view);
				PlayRainStep(b_hud_view);
				PlayExoStep(b_hud_view);
			}

			CGameObject* object = m_object->cast_game_object();
			if (object)
			{
				object->FootStepCallback(m_step_info.params.step[i].power, b_play, is_on_ground(), b_hud_view);
			}

			if (Footprints != nullptr && Footprints->GetStride() <= 0.0f && is_on_ground())
			{
				PlaceFootprint(ELegType(i));
			}

			// Играть партиклы
			if(b_play && !mtl_pair->CollideParticles.empty())	
			{
				const char* ps_name = *mtl_pair->CollideParticles[::Random.randI(0, (u32)mtl_pair->CollideParticles.size())];

				//отыграть партиклы столкновения материалов
				xr_shared_ptr<CParticlesObject> ps = Particles::Details::Create(ps_name,true);

				// вычислить позицию и направленность партикла
				Fmatrix pos; 

				// установить направление
				pos.k.set(Fvector().set(0.0f,1.0f,0.0f));
				Fvector::generate_orthonormal_basis(pos.k, pos.j, pos.i);

				// установить позицию
				pos.c.set(get_foot_position(ELegType(i)));

				ps->UpdateParent(pos,Fvector().set(0.f,0.f,0.f));
				GamePersistent().ps_needtoplay.push_back(ps);
			}

			// Play Camera FXs
			event_on_step();

			// обновить поле handle
			m_step_info.activity[i].handled	= true;
			m_step_info.activity[i].cycle	= m_step_info.cur_cycle;
		}
	}

	// определить текущий цикл
	if (m_step_info.cur_cycle < step.cycles)
		m_step_info.cur_cycle = 1 + u8(float(cur_time - m_time_anim_started) / (1000.f * cycle_anim_time));

	// если анимация циклическая...
	u32 time_anim_end = m_time_anim_started + u32(get_blend_time() * 1000);		// время завершения работы анимации
	if (!m_blend->stop_at_end && (time_anim_end < cur_time)) {
		
		m_time_anim_started		= time_anim_end;
		m_step_info.cur_cycle	= 1;

		for (u32 i=0; i<m_legs_count; i++) {
			m_step_info.activity[i].handled	= false;
			m_step_info.activity[i].cycle	= m_step_info.cur_cycle;
		}
	}
}

//////////////////////////////////////////////////////////////////////////
// Function for foot processing
//////////////////////////////////////////////////////////////////////////
Fvector	CStepManager::get_foot_position(ELegType leg_type)
{
	R_ASSERT2(m_foot_bones[leg_type] != BI_NONE, "foot bone had not been set");

	IKinematics* pK = PKinematics(m_object->Visual());
	const Fmatrix& bone_transform = pK->LL_GetBoneInstance(m_foot_bones[leg_type]).mTransform;

	Fmatrix global_transform;
	global_transform.mul_43(m_object->XFORM(), bone_transform);

	return global_transform.c;
}

void CStepManager::UpdateStride()
{
	constexpr float MaxJump = 3.0f; // farther in one update is a teleport

	const Fvector& Position = m_object->Position();
	const float Passed = Fvector2().set(Position.x - LastStridePoint.x, Position.z - LastStridePoint.z).magnitude();

	// No legs animation: the creature sits in a vehicle
	if (m_blend == nullptr || Passed > std::max(MaxJump, Footprints->GetStride() * 2.0f))
	{
		LastStridePoint = Position;
		return;
	}

	if (Passed < Footprints->GetStride() || !is_on_ground())
	{
		return;
	}

	LastStridePoint = Position;
	StrideLeft = !StrideLeft;

	if (Footprints->IsNear(Position))
	{
		Fvector Body = m_object->XFORM().k;
		Body.y = 0.0f;
		Body.normalize_safe();
		Footprints->Place(Position, Body, StrideLeft, m_object);
	}
}

void CStepManager::PlaceFootprint(ELegType Leg)
{
	const u16 FootBone = m_foot_bones[Leg];
	if (FootBone == BI_NONE || !Footprints->IsNear(m_object->Position()))
	{
		return;
	}

	IKinematics* Kinematics = PKinematics(m_object->Visual());
	Kinematics->CalculateBones();

	Fvector Body = m_object->XFORM().k;
	Body.y = 0.0f;
	Body.normalize_safe();

	const Fvector Foot = get_foot_position(Leg);
	Fvector Direction = Body;

	// Feet are turned out a little: from the ankle to the toes when the skeleton has them. The turn is limited,
	// because a step may come while the legs still blend from a standing pose with a foot set aside.
	constexpr float MaxTurn = 0.2f; // about 12 degrees

	const CBoneData& Bone = Kinematics->LL_GetData(FootBone);
	if (!Bone.children.empty())
	{
		Fvector Toe;
		m_object->XFORM().transform_tiny(Toe, Kinematics->LL_GetBoneInstance(Bone.children.front()->GetSelfID()).mTransform.c);
		Toe.sub(Foot);
		Toe.y = 0.0f;
		if (Toe.square_magnitude() > _sqr(0.03f))
		{
			Toe.normalize();
			if (Toe.dotproduct(Body) > 0.0f)
			{
				const Fvector Right = Fvector().set(Body.z, 0.0f, -Body.x);
				Direction.mad(Right, std::clamp(Toe.dotproduct(Right), -MaxTurn, MaxTurn));
				Direction.normalize();
			}
		}
	}

	Footprints->Place(Foot, Direction, Leg == eFrontLeft || Leg == eBackLeft, m_object);
}

void CStepManager::load_foot_bones(CInifile::Sect& data)
{
	for (CInifile::SectCIt I = data.Data.begin(); I != data.Data.end(); ++I)
	{
		const CInifile::Item& item = *I;

		u16 index = PKinematics(m_object->Visual())->LL_BoneID(*item.second);
		R_ASSERT3(index != BI_NONE, "foot bone not found", *item.second);

		if (xr_strcmp(*item.first, "front_left") == 0) 
		{
			m_foot_bones[eFrontLeft] = index;
		}
		else if (xr_strcmp(*item.first, "front_right") == 0)
		{
			m_foot_bones[eFrontRight] = index;
		}
		else if (xr_strcmp(*item.first, "back_right") == 0)
		{
			m_foot_bones[eBackRight] = index;
		}
		else if (xr_strcmp(*item.first, "back_left") == 0)
		{
			m_foot_bones[eBackLeft] = index;
		}
	}
}

void CStepManager::reload_foot_bones()
{
	CInifile* ini = PKinematics(m_object->Visual())->LL_UserData();

	if (ini && ini->section_exist("foot_bones"))
	{
		load_foot_bones(ini->r_section("foot_bones"));
	}
	else if (pSettings->line_exist(*m_object->cNameSect(), "foot_bones"))
		load_foot_bones(pSettings->r_section(pSettings->r_string(*m_object->cNameSect(), "foot_bones")));
	else if (!Device.IsEditorMode())
		R_ASSERT2(false, "section [foot_bones] not found in monster user_data");
	else
		return;

	// проверка на соответсвие
	int count = 0;
	for (u32 i = 0; i < MAX_LEGS_COUNT; i++) 
		if (m_foot_bones[i] != BI_NONE) count++;

	VERIFY(count == m_legs_count);
}

float CStepManager::get_blend_time()
{
	return 	(m_blend->timeTotal / m_blend->speed);
}

void CStepManager::material_sound::play_next(SGameMtlPair* mtl_pair, CEntityAlive* object, float volume, bool b_hud_mode)
{
	if (mtl_pair->StepSounds.empty() ) 
		return;

	Fvector sound_pos	= object->Position();
	sound_pos.y			+= 0.5;

	if( last_mtl_pair!= mtl_pair || m_last_step_sound_played == u8(-1) )
	{
		m_last_step_sound_played	= u8( Random.randI(mtl_pair->StepSounds.size()) );
		last_mtl_pair				= mtl_pair; 
	} else 
	{
		
		u8 new_played = u8 ( ( m_last_step_sound_played + 1 +  Random.randI(mtl_pair->StepSounds.size()-1) ) % mtl_pair->StepSounds.size() );
	
		m_last_step_sound_played = new_played;
	}

	float vol = (b_hud_mode)? volume*psHUDStepSoundVolume : volume;
	if(b_hud_mode)
		sound_pos.set(0,0,0);

	mtl_pair->StepSounds[m_last_step_sound_played].play_no_feedback(object, 
																	b_hud_mode? sm_2D:0, 
																	0, 
																	&sound_pos, 
																	&vol );
}

void CStepManager::PlayRainStep(const bool bHudView)
{
	if (!s_rain_steps || s_rain_steps->empty())
	{
		return;
	}

	float rainVolume = g_pGamePersistent->Environment().eff_Rain->GetRainVolume();
	if (rainVolume <= 0.1f)
	{
		return;
	}

	Fvector pos = m_object->Position();
	if (bHudView)
	{
		pos = zero_vel;
	}
	const int count = (int)s_rain_steps->size();
	rainVolume -= 0.33f;
	(*s_rain_steps)[Random.randI(count)].play_no_feedback(m_object, bHudView ? sm_2D : 0, 0, &pos, &rainVolume);
}

void CStepManager::PlayExoStep(const bool bHudView)
{
	if (!is_exo || !s_exo_steps || s_exo_steps->empty())
	{
		return;
	}

	Fvector pos = m_object->Position();
	if (bHudView)
	{
		pos = zero_vel;
	}

	float vol = Random.randF(2.2f, 2.8f);

	const int count = (int)s_exo_steps->size();
	(*s_exo_steps)[Random.randI(count)].play_no_feedback(m_object, bHudView ? sm_2D : 0, 0, &pos, &vol);
}

void CStepManager::CheckExo()
{
	if (s_exoVisuals.empty())
	{
		return;
	}

	if (m_object == nullptr)
	{
		return;
	}

	const char* vis = m_object->cNameVisual().c_str();
	if (vis == nullptr || vis[0] == '\0')
	{
		return;
	}

	xr_string visual(vis);

	constexpr xr_string_view ext = ".ogf";
	if (visual.ends_with(ext))
	{
		visual.erase(visual.size() - ext.size());
	}

	is_exo = s_exoVisuals.contains(visual);
}