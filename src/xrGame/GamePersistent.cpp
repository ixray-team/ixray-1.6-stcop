#include "StdAfx.h"
#include "pch_script.h"
#include <cmath>
#include <iterator>
#include "GamePersistent.h"
#include "ImUtils/ImUtils.h"
#include "../xrEngine/Fmesh.h"
#include "../xrEngine/XR_IOConsole.h"
#include "../xrEngine/GameMtlLib.h"
#include "../Include/xrRender/Kinematics.h"
#include "MainMenu.h"
#include "../xrUI/UICursor.h"
#include "game_base_space.h"
#include "Level.h"
#include "game_base_space.h"
#include "stalker_animation_data_storage.h"
#include "stalker_velocity_holder.h"

#include "ActorEffector.h"
#include "Actor.h"
#include "Spectator.h"

#include "../xrUI/UITextureMaster.h"

#include "ai_space.h"
#include "../xrScripts/script_engine.h"

#include "holder_custom.h"
#include "game_cl_base.h"
#include "xrServer_Objects_ALife_Monsters.h"
#include "../xrServerEntities/xrServer_Object_Base.h"
#include "ui/UIGameTutorial.h"

#include "../xrEngine/EngineApp.h"
#include "ui/UILoadingScreen.h"

#ifndef MASTER_GOLD
#	include "Creature.h"
#endif // MASTER_GOLD

#include "ai_debug.h"
#include "../../xrUI/ui_base.h"
#include "../xrCore/discord/discord.h"
#include "../xrEngine/string_table.h"
#include "Level_Bullet_Manager.h"
#include "ParticlesObject.h"
#include "../xrEngine/xr_level_controller.h"
#include "../xrEngine/x_ray.h"
#include "game_sv_single.h"
#include "xrServer.h"
#include "UIGameCustom.h"
#include "ui/UIMainIngameWnd.h"
#include "ui/UIPdaWnd.h"
#include "HUDManager.h"
#include "../xrUI/UICursor.h"

extern int g_keypress_on_start;

CGamePersistent::CGamePersistent(void)
{
	m_bPickableDOF				= false;
	m_game_params.m_e_game_type	= eGameIDNoGame;
	ambient_effect_next_time	= 0;
	ambient_effect_stop_time	= 0;
	ambient_particles			= 0;

	ambient_effect_wind_start	= 0.f;
	ambient_effect_wind_in_time	= 0.f;
	ambient_effect_wind_end		= 0.f;
	ambient_effect_wind_out_time= 0.f;
	ambient_effect_wind_on		= false;

	ambient_sound_next_time.resize(32);


	m_pUI_core					= nullptr;
	m_pMainMenu					= nullptr;
	m_intro						= nullptr;
	
	if(!Device.IsEditorMode())
	m_intro_event.bind			(this, &CGamePersistent::start_logo_intro);
#ifdef DEBUG
	m_frame_counter				= 0;
	m_last_stats_frame			= u32(-2);
#endif
	// 
	//dSetAllocHandler			(ode_alloc		);
	//dSetReallocHandler			(ode_realloc	);
	//dSetFreeHandler				(ode_free		);

	// 
	pDemoFile = nullptr;
	eDemoStart = nullptr;
	if (Core.ParamsData.test(ECoreParams::demomode))
	{
		string256 FileName = {};
		const char* Argument = strstr(Core.Params, "-demomode ");
		if (Argument && sscanf(Argument + sizeof("-demomode ") - 1, "%255s", FileName) == 1 && FileName[0] != '-')
		{
			pDemoFile = FS.r_open(FileName);
			if (pDemoFile)
			{
				Msg("- playing in demo mode '%s'", FileName);
				Device.seqFrame.Add(this);
				eDemoStart = g_pEventManager->Event.Handler_Attach("GAME:demo", this);
				uTime2Change = 0;
			}
			else
			{
				Msg("! Cannot open demo list '%s'", FileName);
			}
		}
		else
		{
			Msg("! Missing filename for -demomode");
		}
	}

	eQuickLoad				= g_pEventManager->Event.Handler_Attach("Game:QuickLoad",this);
	Fvector3* DofValue		= Console->GetFVectorPtr("r2_dof");
	if(DofValue)
	SetBaseDof				(*DofValue);

	g_Discord.SetStatus(g_pStringTable->translate(EngineExternal().GetTitle().c_str()).c_str());

	// Hozar 2002: For some reason 
	// we need it on scripts runing
	g_pGamePersistent = this;

	luabind::functor<void> ixr_framework;
	if (ai().script_engine().functor("ixr_framework.init", ixr_framework))
	{
		ixr_framework();
	}
}

CGamePersistent::~CGamePersistent(void)
{	
	FS.r_close					(pDemoFile);
	Device.seqFrame.Remove		(this);
	g_pEventManager->Event.Handler_Detach	(eDemoStart,this);
	g_pEventManager->Event.Handler_Detach	(eQuickLoad,this);
}

void CGamePersistent::PreStart(const char* op) {
	pApp->SetLoadingScreen(new UILoadingScreen());
	inherited::PreStart(op);
}

void CGamePersistent::RegisterModel(IRenderVisual* V)
{
	const auto Type = V->getType();
	if (Type != MT_SKELETON_ANIM && Type != MT_SKELETON_RIGID)
	{
		return;
	}

	IKinematics* Kinematics = PKinematics(V);
	if (!I_ASSERT(Kinematics))
	{
		return;
	}

	const auto DefaultMaterial = GMLib.GetMaterialIt("default_object");
	const bool HasDefault = DefaultMaterial != GMLib.LastMaterial() && (*DefaultMaterial)->Flags.is(SGameMtl::flDynamic);
	const u16 DefaultIndex = HasDefault ? u16(DefaultMaterial - GMLib.FirstMaterial()) : GAMEMTL_NONE_IDX;
	const u16 BoneCount = Kinematics->LL_BoneCount();
	for (u16 Index = 0; Index < BoneCount; ++Index)
	{
		CBoneData& Bone = Kinematics->LL_GetData(Index);
		const bool HasName = Bone.game_mtl_name.size() != 0;
		const char* MaterialName = HasName ? *Bone.game_mtl_name : "default_object";
		const auto Material = HasName ? GMLib.GetMaterialIt(MaterialName) : DefaultMaterial;
		if (Material != GMLib.LastMaterial() && (*Material)->Flags.is(SGameMtl::flDynamic))
		{
			Bone.game_mtl_idx = u16(Material - GMLib.FirstMaterial());
			continue;
		}

		Bone.game_mtl_idx = DefaultIndex;
		const shared_str Model = V->getDebugName();
		string1024 Message;
		xr_sprintf(Message, "Model [%s], bone [%s], material [%s] %s. %s",
			Model.size() ? *Model : "<unnamed>", Bone.name.size() ? *Bone.name : "<unnamed>",
			MaterialName, Material == GMLib.LastMaterial() ? "not found in gamemtl.xr" : "is not dynamic",
			HasDefault ? "Using default_object" : "No valid default_object available");
		Msg("! %s", Message);
		R_ASSERT2(false, Message);
	}
}

extern void clean_game_globals	();
extern void init_game_globals	();

void CGamePersistent::OnAppStart()
{
	// load game materials
	GMLib.Load					();
	init_game_globals			();
	inherited::OnAppStart			();
	m_pUI_core					= new ui_core();
	m_pMainMenu					= new CMainMenu();
	ai().script_engine().functor("___ixr_engine_callbacks.on_frame", ixr_framework_onframe);
}


void CGamePersistent::OnAppEnd	()
{
	DestroySpawnManagerWindow();

	if(m_pMainMenu->IsActive())
		m_pMainMenu->Activate(false);

	xr_delete					(m_pMainMenu);
	xr_delete					(m_pUI_core);

	inherited::OnAppEnd			();

	clean_game_globals			();

	GMLib.Unload				();

}

void CGamePersistent::Start		(const char* op)
{
	inherited::Start			(op);
}

void CGamePersistent::Disconnect()
{
	// destroy ambient particles
	Particles::Details::Destroy(ambient_particles);

	inherited::Disconnect		();
	// stop all played emitters
	::Sound->stop_emitters		();
	m_game_params.m_e_game_type	= eGameIDNoGame;
}



void CGamePersistent::OnGameStart()
{
	inherited::OnGameStart		();
	UpdateGameType				();
}

const char* GameTypeToString(EGameIDs gt, bool bShort)
{
	switch(gt)
	{
	case eGameIDSingle:
		return "single";
		break;
	case eGameIDDeathmatch:
		return (bShort)?"dm":"deathmatch";
		break;
	case eGameIDTeamDeathmatch:
		return (bShort)?"tdm":"teamdeathmatch";
		break;
	case eGameIDArtefactHunt:
		return (bShort)?"ah":"artefacthunt";
		break;
	case eGameIDCaptureTheArtefact:
		return (bShort)?"cta":"capturetheartefact";
		break;
	case eGameIDDominationZone:
		return (bShort)?"dz":"dominationzone";
		break;
	case eGameIDCapturePoints:
		return (bShort)?"cp":"capturepoints";
		break;
	case eGameIDFreeMP:
		return (bShort) ? "fmp" : "freemp";
	default :
		return		"---";
	}
}

EGameIDs ParseStringToGameType(const char* str)
{
	if (!xr_strcmp(str, "single")) 
		return eGameIDSingle;
	else if (!xr_strcmp(str, "deathmatch") || !xr_strcmp(str, "dm")) 
		return eGameIDDeathmatch;
	else if (!xr_strcmp(str, "teamdeathmatch") || !xr_strcmp(str, "tdm")) 
		return eGameIDTeamDeathmatch;
	else if (!xr_strcmp(str, "artefacthunt") || !xr_strcmp(str, "ah")) 
		return eGameIDArtefactHunt;
	else if (!xr_strcmp(str, "capturetheartefact") || !xr_strcmp(str, "cta")) 
		return eGameIDCaptureTheArtefact;
	else if (!xr_strcmp(str, "dominationzone")) 
		return eGameIDDominationZone;
	else if (!xr_strcmp(str, "capturepoints")) 
		return eGameIDCapturePoints;
	else if (!xr_strcmp(str, "freemp") || !xr_strcmp(str, "fmp"))
		return eGameIDFreeMP;
	else
		return eGameIDNoGame; //EGameIDs
}

void CGamePersistent::UpdateGameType()
{
	inherited::UpdateGameType();

	m_game_params.m_e_game_type = ParseStringToGameType(m_game_params.m_game_type);


	if (m_game_params.m_e_game_type == eGameIDSingle)
		g_current_keygroup = _sp;
	else
		g_current_keygroup = _mp;
}

void CGamePersistent::OnGameEnd	()
{
	inherited::OnGameEnd				();

	xr_delete							(g_stalker_animation_data_storage);
	xr_delete							(g_stalker_velocity_holder);
}
bool no_amb_effects = false;
void CGamePersistent::WeathersUpdate()
{
	PROF_EVENT("CGamePersistent WeathersUpdate");
	if (g_pGameLevel && !g_dedicated_server && !no_amb_effects)
	{
		bool bIndoor = Render->InIndoor();

		if(bIndoor==false)
		{
			CObject* current_view_entity = Level().CurrentViewEntity();
			CActor* actor				= current_view_entity != nullptr ? current_view_entity->cast_actor() : nullptr;
			if (actor) bIndoor			= actor->renderable_ROS()->get_luminocity_hemi()<0.05f;
		}

		const size_t data_set = (Random.randF() < (1.f - Environment().CurrentEnv->weight)) ? 0 : 1;

		CEnvDescriptor* const _env	= Environment().Current[data_set]; 
		VERIFY						(_env);

		CEnvAmbient* env_amb		= _env->env_ambient;
		if (env_amb)
		{
			CEnvAmbient::SSndChannelVec& vec = env_amb->get_snd_channels();

			auto I = vec.cbegin();
			const auto E = vec.cend();
			
			for (size_t idx = 0; I != E; ++I, ++idx)
			{
				CEnvAmbient::SSndChannel& ch = **I;
				if (ambient_sound_next_time[idx] == 0)
				{
					ambient_sound_next_time[idx] = Device.dwTimeGlobal + ch.get_rnd_sound_first_time();
				}
				else if (Device.dwTimeGlobal > ambient_sound_next_time[idx])
				{
					ref_sound& snd = ch.get_rnd_sound();
					if (!snd._p)
						continue;

					Fvector	pos;
					float	angle = ::Random.randF(PI_MUL_2);
					pos.x = std::cos(angle);
					pos.y = 0;
					pos.z = std::sin(angle);
					pos.normalize().mul(ch.get_rnd_sound_dist()).add(Device.vCameraPosition);
					pos.y += 10.f;
					snd._p->g_type = ESoundTypes::SOUND_TYPE_WORLD_AMBIENT;

					if (snd.handle() && snd.handle()->channels_num() == 2)
					{
						snd.play_at_pos(0, Fvector().set(0.f, 0.f, 0.f), sm_2D);
					}
					else
					{
						snd.play_at_pos(0, pos);
					}

					if (!snd.handle() || Core.ParamsData.test(ECoreParams::nosound))
						continue;

					VERIFY(snd.handle());
					u32 _length_ms = iFloor(snd.get_length_sec() * 1000.0f);
					ambient_sound_next_time[idx] = Device.dwTimeGlobal + _length_ms + ch.get_rnd_sound_time();
				}
			}
			// start effect
			if ((false==bIndoor) && (0==ambient_particles) && Device.dwTimeGlobal>ambient_effect_next_time){
				CEnvAmbient::SEffect* eff			= env_amb->get_rnd_effect(); 
				if (eff){
					Environment().wind_gust_factor	= eff->wind_gust_factor;
					ambient_effect_next_time		= Device.dwTimeGlobal + env_amb->get_rnd_effect_time();
					ambient_effect_stop_time		= Device.dwTimeGlobal + eff->life_time;
					ambient_effect_wind_start		= Device.fTimeGlobal;
					ambient_effect_wind_in_time		= Device.fTimeGlobal + eff->wind_blast_in_time;
					ambient_effect_wind_end			= Device.fTimeGlobal + eff->life_time/1000.f;
					ambient_effect_wind_out_time	= Device.fTimeGlobal + eff->life_time/1000.f + eff->wind_blast_out_time;
					ambient_effect_wind_on			= true;
										
					ambient_particles				= Particles::Details::Create(eff->particles.c_str(),false,false);
					Fvector pos; pos.add			(Device.vCameraPosition,eff->offset); 
					ambient_particles->play_at_pos	(pos);
					if (eff->sound.handle())		eff->sound.play_at_pos(0,pos);


					Environment().wind_blast_strength_start_value=Environment().wind_strength_factor;
					Environment().wind_blast_strength_stop_value=eff->wind_blast_strength;

					if (Environment().wind_blast_strength_start_value==0.f)
					{
						Environment().wind_blast_start_time.set(0.f,eff->wind_blast_direction.x,eff->wind_blast_direction.y,eff->wind_blast_direction.z);
					}
					else
					{
						Environment().wind_blast_start_time.set(0.f,Environment().wind_blast_direction.x,Environment().wind_blast_direction.y,Environment().wind_blast_direction.z);
					}
					Environment().wind_blast_stop_time.set(0.f,eff->wind_blast_direction.x,eff->wind_blast_direction.y,eff->wind_blast_direction.z);
				}
			}
		}
		if (Device.fTimeGlobal>=ambient_effect_wind_start && Device.fTimeGlobal<=ambient_effect_wind_in_time && ambient_effect_wind_on)
		{
			float delta=ambient_effect_wind_in_time-ambient_effect_wind_start;
			float t;
			if (delta!=0.f)
			{
				float cur_in=Device.fTimeGlobal-ambient_effect_wind_start;
				t=cur_in/delta;
			}
			else
			{
				t=0.f;
			}
			Environment().wind_blast_current.slerp(Environment().wind_blast_start_time,Environment().wind_blast_stop_time,t);

			Environment().wind_blast_direction.set(Environment().wind_blast_current.x,Environment().wind_blast_current.y,Environment().wind_blast_current.z);
			Environment().wind_strength_factor=Environment().wind_blast_strength_start_value+t*(Environment().wind_blast_strength_stop_value-Environment().wind_blast_strength_start_value);
		}

		// stop if time exceed or indoor
		if (bIndoor || Device.dwTimeGlobal>=ambient_effect_stop_time){
			if (ambient_particles)					ambient_particles->Stop();
			
			Environment().wind_gust_factor		= 0.f;
			
		}

		if (Device.fTimeGlobal>=ambient_effect_wind_end && ambient_effect_wind_on)
		{
			Environment().wind_blast_strength_start_value=Environment().wind_strength_factor;
			Environment().wind_blast_strength_stop_value	=0.f;

			ambient_effect_wind_on=false;
		}

		if (Device.fTimeGlobal>=ambient_effect_wind_end &&  Device.fTimeGlobal<=ambient_effect_wind_out_time)
		{
			float delta=ambient_effect_wind_out_time-ambient_effect_wind_end;
			float t;
			if (delta!=0.f)
			{
				float cur_in=Device.fTimeGlobal-ambient_effect_wind_end;
				t=cur_in/delta;
			}
			else
			{
				t=0.f;
			}
			Environment().wind_strength_factor=Environment().wind_blast_strength_start_value+t*(Environment().wind_blast_strength_stop_value-Environment().wind_blast_strength_start_value);
		}
		if (Device.fTimeGlobal>ambient_effect_wind_out_time && ambient_effect_wind_out_time!=0.f )
		{			
			Environment().wind_strength_factor=0.0;
		}

		// if particles not playing - destroy
		if (ambient_particles&&!ambient_particles->IsPlaying())
			Particles::Details::Destroy(ambient_particles);
	}
}

void CGamePersistent::QueueParticle(const xr_shared_ptr<CParticlesObject>& Particle)
{
	// Rain collisions on Pre-Render can create particles alongside script updates.
	xrCriticalSectionGuard Guard(PendingParticlesLock);
	PendingParticles.push_back(Particle);
}

void CGamePersistent::FlushPendingParticles()
{
	xrCriticalSectionGuard Guard(PendingParticlesLock);
	if (!PendingParticles.empty())
	{
		ps_active.insert(ps_active.end(), std::make_move_iterator(PendingParticles.begin()), std::make_move_iterator(PendingParticles.end()));
		PendingParticles.clear();
	}
}

void CGamePersistent::UpdatePlayDestroyParticles()
{
	// Play req particle systems
	for (xr_shared_ptr<CParticlesObject>& Part : ps_needtoplay)
		Part->Play(false);
	ps_needtoplay.clear();

	FlushPendingParticles();

	ps_active.erase(std::remove_if
	(
		ps_active.begin(), ps_active.end(),
		[](const xr_shared_ptr<CParticlesObject>& Obj)->bool
		{
			return Obj->m_NeedDestroy;
		}
	), ps_active.end());
}

void CGamePersistent::UpdateParticles()
{
	if (DevicePtr && !g_dedicated_server)
	{
		PROF_EVENT(__FUNCTION__);
		u32 dwTime = Device.dwTimeGlobal;

		static CFrustum frustum;
		frustum.CreateFromMatrix(Device.mFullTransform_saved, FRUSTUM_P_LRTB | FRUSTUM_P_FAR);

		extern u32 particles_workers_count;
		static u32 last_count = particles_workers_count;
		static xr_vector<std::pair<u32, xr_vector<CParticlesObject*>>> workers(last_count);

		if (particles_workers_count <= 1)
		{
			for (const xr_shared_ptr<CParticlesObject>& particle : ps_active)
			{
				particle->UpdateWorld(dwTime, &frustum);
			}
			return;
		}

		if (last_count != particles_workers_count)
		{
			last_count = particles_workers_count;
			workers.resize(last_count);
		}

		for (u32 i = 0; i < last_count; ++i)
		{
			workers[i].first = 0;
			workers[i].second.clear();
		}

		static xr_vector<std::pair<u32, CParticlesObject*>> ParticlesBySize;
		ParticlesBySize.clear();
		ParticlesBySize.reserve(ps_active.size());
		for (const auto& Particle : ps_active)
		{
			if (!Particle->m_NeedDestroy && !Particle->GetHudMode())
			{
				ParticlesBySize.emplace_back(Particle->GetSpriteCount(), Particle.get());
			}
		}

		std::sort(ParticlesBySize.begin(), ParticlesBySize.end(),
			[](const auto& Left, const auto& Right)
			{
				return Left.first > Right.first;
			});

		for (const auto& [SpriteCount, Particle] : ParticlesBySize)
		{
			u32 min_group = 0;
			for (u32 i = 0; i < last_count; ++i)
			{
				if (workers[i].first < workers[min_group].first)
					min_group = i;
			}
			workers[min_group].second.push_back(Particle);
			workers[min_group].first += SpriteCount;
		}

		// A blocking task_group::wait() inside this Pre-Render task resumes only near the end of the frame,
		// so buckets are claimed through a counter: this thread processes every bucket no helper has
		// started and waits only for buckets already in progress. Helpers that start late find nothing.
		struct UpdateBatch
		{
			// ps_active owns the particles until Pre-Render finishes all claimed buckets.
			xr_vector<xr_vector<CParticlesObject*>> Buckets;
			CFrustum Frustum;
			u32 Time = 0;
			xr_atomic_u32 NextBucket = 0;
			xr_atomic_u32 FinishedBuckets = 0;
		};

		xr_shared_ptr<UpdateBatch> Batch = std::make_shared<UpdateBatch>();
		Batch->Frustum = frustum;
		Batch->Time = dwTime;
		for (u32 i = 0; i < last_count; ++i)
		{
			if (!workers[i].second.empty())
			{
				Batch->Buckets.push_back(std::move(workers[i].second));
			}
		}

		const u32 BucketCount = (u32)Batch->Buckets.size();
		auto ProcessBuckets = [](UpdateBatch& Target)
		{
			const u32 Count = (u32)Target.Buckets.size();
			for (u32 Index = Target.NextBucket.fetch_add(1); Index < Count; Index = Target.NextBucket.fetch_add(1))
			{
				const auto& Bucket = Target.Buckets[Index];
				xr_vector<std::pair<float, CParticlesObject*>> Sorted;
				Sorted.reserve(Bucket.size());
				for (const auto& Particle : Bucket)
				{
					const float Distance = Device.vCameraPosition_saved.distance_to_sqr(Particle->SpatialComponent->sphere.P);
					Sorted.emplace_back(Distance, Particle);
				}
				std::sort(Sorted.begin(), Sorted.end(), [](const auto& A, const auto& B)
				{
					if (std::isnan(A.first))
					{
						return false;
					}
					return std::isnan(B.first) || A.first < B.first;
				});

				for (auto& [Distance, particle] : Sorted)
				{
					particle->UpdateWorld(Target.Time, &Target.Frustum);
				}

				Target.FinishedBuckets.fetch_add(1, std::memory_order_release);
			}
		};

		static xr_task_group particle_tasks;
		for (u32 i = 1; i < BucketCount; ++i)
		{
			particle_tasks.run([Batch, ProcessBuckets]()
			{
				ProcessBuckets(*Batch);
			});
		}

		ProcessBuckets(*Batch);
		while (Batch->FinishedBuckets.load(std::memory_order_acquire) < BucketCount)
		{
			std::this_thread::yield();
		}
	}
}

void CGamePersistent::destroy_particles(bool all_particles)
{
	PROF_EVENT(__FUNCTION__);
	ps_needtoplay.clear();

	// Apply the same load policy to effects queued since the last frame.
	FlushPendingParticles();
	if (all_particles)
	{
		ps_active.clear();
	}
	else
	{
		ps_active.erase(std::remove_if
		(
			ps_active.begin(), ps_active.end(),
			[](const xr_shared_ptr<CParticlesObject>& Obj)->bool
			{
				return Obj->m_destroy_on_game_load;
			}
		), ps_active.end());
	}

	VERIFY(ps_needtoplay.empty() && (!all_particles || ps_active.empty()));
}

void CGamePersistent::start_logo_intro()
{
	if (g_pGameLevel || g_pEventManager->Event.Peek("KERNEL:start"))
	{
		m_intro_event.clear();
		return;
	}

	if (!g_keypress_on_start)
	{
		m_intro_event.clear();
		Console->Show();
		Console->Execute("main_menu on");
		return;
	}

	if(Device.dwPrecacheFrame==0)
	{
		m_intro_event.bind		(this, &CGamePersistent::update_logo_intro);
		if (!g_dedicated_server && 0==xr_strlen(m_game_params.m_game_or_spawn) && nullptr==g_pGameLevel)
		{
			VERIFY				(nullptr==m_intro);
			m_intro				= new CUISequencer();
			m_intro->Start		("intro_logo");
			Msg					("intro_start intro_logo");
			Console->Hide		();
		}
	}
}

void CGamePersistent::update_logo_intro()
{
	if(m_intro && (false==m_intro->IsActive()))
	{
		m_intro_event			= 0;
		xr_delete				(m_intro);
		Msg("intro_delete ::update_logo_intro");
		Console->Execute		("main_menu on");
	}else
	if(!m_intro)
	{
		m_intro_event			= 0;
	}
}

void CGamePersistent::game_loaded()
{
	if(Device.dwPrecacheFrame<=2)
	{
		SetDiscordStatus();
		if(	g_pGameLevel &&
			g_pGameLevel->bReady &&
			g_keypress_on_start &&
			load_screen_renderer.b_need_user_input	&& 
			m_game_params.m_e_game_type == eGameIDSingle)
		{
			pApp->SetLoadStageTitle("");
			VERIFY				(nullptr==m_intro);
			m_intro				= new CUISequencer();
			m_intro->Start		("game_loaded");
			Msg					("intro_start game_loaded");
			m_intro->m_on_destroy_event.bind(this, &CGamePersistent::update_game_loaded);
		}
		m_intro_event			= 0;
	}
}

void CGamePersistent::update_game_loaded()
{
	xr_delete					(m_intro);
	load_screen_renderer.stop	();

	luabind::functor<void> lua_update_game_loaded;
	if (ai().script_engine().functor("___ixr_engine_callbacks.load_screen_press_any_key", lua_update_game_loaded))
	{
		lua_update_game_loaded();
	}

	start_game_intro			();
}

void CGamePersistent::start_game_intro		()
{
	if(!g_keypress_on_start)
	{
		m_intro_event			= 0;
		return;
	}

	if (g_pGameLevel && g_pGameLevel->bReady && Device.dwPrecacheFrame<=2)
	{
		m_intro_event.bind		(this, &CGamePersistent::update_game_intro);
		if (0==_stricmp(m_game_params.m_new_or_load, "new"))
		{
			VERIFY				(nullptr==m_intro);
			m_intro				= new CUISequencer();
			m_intro->Start		("intro_game");
			Msg("intro_start intro_game");
		}
	}
}

void CGamePersistent::update_game_intro()
{
	if(m_intro && (false==m_intro->IsActive()))
	{
		xr_delete				(m_intro);
		Msg("intro_delete ::update_game_intro");
		m_intro_event			= 0;
	}
	else
	if(!m_intro)
	{
		m_intro_event			= 0;
	}
}

extern CUISequencer * g_tutorial;
extern CUISequencer * g_tutorial2;

void CGamePersistent::OnFrame()
{
	PROF_EVENT("CGamePersistent OnFrame");
	if(Device.dwPrecacheFrame==5 && m_intro_event.empty())
	{
		m_intro_event.bind			(this,&CGamePersistent::game_loaded);
	}

	if(g_tutorial2)
	{ 
		g_tutorial2->Destroy	();
		xr_delete				(g_tutorial2);
	}

	if(g_tutorial && !g_tutorial->IsActive())
	{
		xr_delete(g_tutorial);
	}
	if(0==Device.dwFrame%200)
		CUITextureMaster::FreeCachedShaders();

#ifdef DEBUG
	++m_frame_counter;
#endif
	if (!g_dedicated_server && !m_intro_event.empty())	m_intro_event();
	
	if(!g_dedicated_server && Device.dwPrecacheFrame==0 && !m_intro && m_intro_event.empty())
		load_screen_renderer.stop();

	if (!m_pMainMenu->IsActive()) {
		m_pMainMenu->DestroyInternal(false);
	}

if (!g_pGameLevel)
	{
		if (Device.IsEditorMode())
		{
			__super::OnFrame();
		}
		return;
	}
	if(!g_pGameLevel->bReady)	return;

	// Activate queued demo effectors before selecting the camera for this frame.
	Level().Cameras().UpdateDeffered();

	if(Device.Paused())
	{
		if (Level().IsDemoPlay())
		{
			CObject* current_view_entity = Level().CurrentViewEntity();
			CSpectator* tmp_spectr = current_view_entity != nullptr ? current_view_entity->cast_spectator() : nullptr;
			if (tmp_spectr)
			{
				tmp_spectr->UpdateCL();	//updating spectator in pause (pause ability of demo play)
			}
		}
#ifndef MASTER_GOLD
		if (Level().CurrentViewEntity() && IsGameTypeSingle()) {
			if (!g_actor || (g_actor->ID() != Level().CurrentViewEntity()->ID()))
			{
				CObject* current_view_entity = Level().CurrentViewEntity();
				CCreature	*custom_monster = current_view_entity != nullptr ? current_view_entity->cast_creature() : nullptr;
				if (custom_monster) // can be spectator in multiplayer
					custom_monster->UpdateCamera();
			}
			else 
			{
				CCameraBase* C = nullptr;
				if (g_actor)
				{
					if(!Actor()->Holder())
						C = Actor()->cam_Active();
					else
						C = Actor()->Holder()->Camera();
					if (Level().Cameras().GetCamEffector(cefDemo))
						Level().Cameras().UpdateFromCamera(C);
					else
					{
						Actor()->Cameras().UpdateFromCamera(C);
						Actor()->Cameras().ApplyDevice(Device.fViewportNear);
					}
#ifdef DEBUG
					if(psActorFlags.test(AF_NO_CLIP))
					{
						Actor()->dbg_update_cl			= 0;
						Actor()->dbg_update_shedule		= 0;
						Device.dwTimeDelta				= 0;
						Device.fTimeDelta				= 0.01f;			
						Actor()->UpdateCL				();
						Actor()->shedule_Update			(0);
						Actor()->dbg_update_cl			= 0;
						Actor()->dbg_update_shedule		= 0;

						CSE_Abstract* e					= Level().Server->ID_to_entity(Actor()->ID());
						VERIFY							(e);
						CSE_ALifeCreatureActor*	s_actor = smart_cast<CSE_ALifeCreatureActor*>(e);
						VERIFY							(s_actor);
						xr_vector<u16>::iterator it = s_actor->children.begin();
						for(;it!=s_actor->children.end();it++)
						{
							CObject* obj = Level().Objects.net_Find(*it);
							if(obj && Engine.Sheduler.Registered(obj))
							{
								obj->dbg_update_shedule = 0;
								obj->dbg_update_cl = 0;
								obj->shedule_Update	(0);
								obj->UpdateCL();
								obj->dbg_update_shedule = 0;
								obj->dbg_update_cl = 0;
							}
						}
					}
#endif // DEBUG
				}
			}
		}
#else // MASTER_GOLD
		if (g_actor && IsGameTypeSingle())
		{
			CCameraBase* C = nullptr;
			if(!Actor()->Holder())
				C = Actor()->cam_Active();
			else
				C = Actor()->Holder()->Camera();

			if (Level().Cameras().GetCamEffector(cefDemo))
				Level().Cameras().UpdateFromCamera(C);
			else
			{
				Actor()->Cameras().UpdateFromCamera(C);
				Actor()->Cameras().ApplyDevice(Device.fViewportNear);
			}

		}
#endif // MASTER_GOLD
	}

	inherited::OnFrame			();

	if (!Device.Paused())
	{
		// update weathers ambient
		WeathersUpdate();
	}

	if (0 != pDemoFile)
	{
		if (Device.dwTimeGlobal > uTime2Change)
		{
			// Change level + play demo
			if (pDemoFile->elapsed() < 3)	pDemoFile->seek(0);		// cycle

			// Read params
			string512			params;
			pDemoFile->r_string(params, sizeof(params));
			string256			o_server, o_client, o_demo;	u32 o_time;
			if (sscanf(params, "%255[^,],%255[^,],%255[^,],%u", o_server, o_client, o_demo, &o_time) == 4)
			{
			g_pEventManager->Event.Defer("KERNEL:disconnect");
			g_pEventManager->Event.Defer("KERNEL:start", size_t(xr_strdup(_Trim(o_server))), size_t(xr_strdup(_Trim(o_client))));
			g_pEventManager->Event.Defer("GAME:demo", size_t(xr_strdup(_Trim(o_demo))), u64(o_time));
			}
			else
				Msg("! Invalid demo playlist parameters");
			uTime2Change = 0xffffffff;	// Block changer until Event received
		}
	}

#if 0
	if ((m_last_stats_frame + 1) < m_frame_counter)
		profiler().clear		();
#endif
	
	UpdateDof();
}

void CGamePersistent::OnEvent(EVENT E, u64 P1, u64 P2)
{
	if (E == eQuickLoad)
	{
		PROF_EVENT("eQuickLoad");
		loading_save_timer.Start();
		loading_save_timer_started = true;
		Msg("* Game Loading Timer: Started from Save Reloading");

		if (Device.Paused())
			Device.Pause(false, true, true, "eQuickLoad");

		if (CurrentGameUI())
		{
			CurrentGameUI()->HideShownDialogs();
			CurrentGameUI()->UIMainIngameWnd->reset_ui();
			CurrentGameUI()->PdaMenu()->Reset();
		}

		if (g_tutorial)
			g_tutorial->Stop();

		if (g_tutorial2)
			g_tutorial2->Stop();

		if (CUIGameCustom* GameUI = CurrentGameUI())
		{
			GameUI->ResetDialogsForLoad();
		}

		LPSTR saved_name = (LPSTR)(P1);

		Level().remove_objects();
		game_sv_Single* game = Level().Server->game != nullptr ? Level().Server->game->cast_game_sv_single() : nullptr;
		R_ASSERT(game);
		game->restart_simulator(saved_name);
		xr_free(saved_name);
		return;
	}
	else if (E == eDemoStart)
	{
		string256 cmd;
		const char* demo = (const char*)(P1);
		xr_sprintf(cmd, "demo_play %s", demo);
		Console->Execute(cmd);
		xr_free(demo);
		uTime2Change = Device.TimerAsync() + u32(P2) * 1000;
	}
}

void CGamePersistent::Statistics	(CGameFont* F)
{
}

float CGamePersistent::MtlTransparent(u32 mtl_idx)
{
	return GMLib.GetMaterialByIdx((u16)mtl_idx)->fVisTransparencyFactor;
}
static bool bRestorePause	= false;
static bool bEntryFlag		= true;

void CGamePersistent::OnAppActivate		()
{
	bool bIsMP = (g_pGameLevel && Level().game && !IsGameTypeSingle());
	bIsMP		&= !Device.Paused();

	if( !bIsMP )
	{
		Device.Pause			(false, !bRestorePause, true, "CGP::OnAppActivate");
	}else
	{
		Device.Pause			(false, true, true, "CGP::OnAppActivate MP");
	}

	bEntryFlag = true;
}

void CGamePersistent::OnAppDeactivate	()
{
	if(!bEntryFlag) return;

	bool bIsMP = (g_pGameLevel && Level().game && !IsGameTypeSingle());

	bRestorePause = false;

	if ( !bIsMP )
	{
		bRestorePause			= Device.Paused();
		Device.Pause			(true, true, true, "CGP::OnAppDeactivate");
	}else
	{
		Device.Pause			(true, false, true, "CGP::OnAppDeactivate MP");
	}
	bEntryFlag = false;
}


bool CGamePersistent::OnRenderPPUI_query()
{
	return MainMenu()->OnRenderPPUI_query();
	// enable PP or not
}

extern UI_API void draw_wnds_rects();
void CGamePersistent::OnRenderPPUI_main()
{
	if (g_pGameLevel != nullptr)
	{
		Level().BulletManager().Render();

		HUD().draw_prims();
	}

	// always
	MainMenu()->OnRenderPPUI_main();
	draw_wnds_rects();
}

void CGamePersistent::OnRenderPPUI_PP()
{
	MainMenu()->OnRenderPPUI_PP();
}


void CGamePersistent::LoadTitle(bool change_tip, shared_str map_name)
{
	pApp->LoadStage();
	const static bool disableLoadScreenTips = EngineExternal()[EEngineExternalRender::DisableLoadScreenTips];
	if(change_tip && !disableLoadScreenTips)
	{
		string512				buff;
		u8						tip_num;
		luabind::functor<u8>	m_functor;
		bool is_single = !xr_strcmp(m_game_params.m_game_type,"single");
		if(is_single)
		{
			R_ASSERT( ai().script_engine().functor( "loadscreen.get_tip_number", m_functor ) );
			tip_num				= m_functor(map_name.c_str());
		}
		else
		{
			R_ASSERT( ai().script_engine().functor( "loadscreen.get_mp_tip_number", m_functor ) );
			tip_num				= m_functor(map_name.c_str());
		}
//		tip_num = 83;
		xr_sprintf				(buff, "%s%d:", g_pStringTable->translate("ls_tip_number").c_str(), tip_num);
		shared_str				tmp = buff;
		
		if(is_single)
			xr_sprintf			(buff, "ls_tip_%d", tip_num);
		else
			xr_sprintf			(buff, "ls_mp_tip_%d", tip_num);

		pApp->LoadTitleInt		(g_pStringTable->translate("ls_header").c_str(), tmp.c_str(), g_pStringTable->translate(buff).c_str());
	}
}

void CGamePersistent::SetLoadStageTitle(const char* ls_title)
{
	if (Device.IsEditorMode()) // idk why, but SDK keeps crashing here for some reason, so I decided to just turn off load stages for SDK
		return;

	string256 buff;
	if (ls_title)
	{
		xr_sprintf(buff, "%s%s", g_pStringTable->translate(ls_title).c_str(), "...");
		pApp->SetLoadStageTitle(buff);
	}
	else
		pApp->SetLoadStageTitle("");
}

bool CGamePersistent::CanBePaused()
{
	return IsGameTypeSingle	() || (g_pGameLevel && Level().IsDemoPlay());
}
void CGamePersistent::SetPickableEffectorDOF(bool bSet)
{
	m_bPickableDOF = bSet;
	if(!bSet)
		RestoreEffectorDOF();
}

void CGamePersistent::GetCurrentDof(Fvector3& dof)
{
	dof = m_dof[1];
}

void CGamePersistent::SetBaseDof(const Fvector3& dof)
{
	m_dof[0]=m_dof[1]=m_dof[2]=m_dof[3]	= dof;
}

void CGamePersistent::SetEffectorDOF(const Fvector& needed_dof)
{
	if(m_bPickableDOF)	return;
	m_dof[0]	= needed_dof;
	m_dof[2]	= m_dof[1]; //current
}

void CGamePersistent::RestoreEffectorDOF()
{
	SetEffectorDOF			(m_dof[3]);
}


void CGamePersistent::UpdateDof()
{
	PROF_EVENT("CGamePersistent UpdateDof");

	static float diff_far = READ_IF_EXISTS(pSettings, r_float, "zone_pick_dof", "far", 70.f);//70.0f;
	static float diff_near = READ_IF_EXISTS(pSettings, r_float, "zone_pick_dof", "near", -70.f);//-70.0f;

	if (m_bPickableDOF)
	{
		Fvector pick_dof;
		pick_dof.y = HUD().GetCurrentRayQuery().range;
		pick_dof.x = pick_dof.y + diff_near;
		pick_dof.z = pick_dof.y + diff_far;
		m_dof[0] = pick_dof;
		m_dof[2] = m_dof[1]; //current
	}

	if(m_dof[1].similar(m_dof[0]))
		return;

	if (m_dof[1].similar(m_dof[0]))
		return;

	float td = Device.fTimeDelta;
	Fvector				diff;
	diff.sub(m_dof[0], m_dof[2]);
	diff.mul(td / 0.2f); //0.2 sec
	m_dof[1].add(diff);
	(m_dof[0].x < m_dof[2].x) ? clamp(m_dof[1].x, m_dof[0].x, m_dof[2].x) : clamp(m_dof[1].x, m_dof[2].x, m_dof[0].x);
	(m_dof[0].y < m_dof[2].y) ? clamp(m_dof[1].y, m_dof[0].y, m_dof[2].y) : clamp(m_dof[1].y, m_dof[2].y, m_dof[0].y);
	(m_dof[0].z < m_dof[2].z) ? clamp(m_dof[1].z, m_dof[0].z, m_dof[2].z) : clamp(m_dof[1].z, m_dof[2].z, m_dof[0].z);
}

void CGamePersistent::OnSectorChanged(int sector)
{
	if(CurrentGameUI())
		CurrentGameUI()->UIMainIngameWnd->OnSectorChanged(sector);
}

void CGamePersistent::OnAssetsChanged()
{
	IGame_Persistent::OnAssetsChanged	();
	g_pStringTable->rescan				();
}

void CGamePersistent::SetDiscordStatus() const
{
	if (!g_pGameLevel || !g_pStringTable)
	{
		return;
	}

	const shared_str LevelId = Level().name();
	if (!LevelId.size())
	{
		return;
	}

	const shared_str Label = g_pStringTable->translate("st_discord_level");
	const shared_str Caption = g_pStringTable->translate(LevelId.c_str());
	xr_string Phase;
	if (Label.size())
	{
		Phase = Label.c_str();
		Phase += '\t';
	}
	Phase += Caption.size() ? Caption.c_str() : LevelId.c_str();
	g_Discord.SetPhase(Phase);
}

void CGamePersistent::GetTextureParams(shared_str tex, Frect& out_rect, shared_str& file_name) 
{
	ui_shader sh;
	CUITextureMaster::InitTexture(tex, "hud\\default", sh, out_rect);
	file_name = CUITextureMaster::GetTextureFileName(tex.c_str());
}

void CGamePersistent::ChangeCursorPosition(Fvector2 value) 
{
	if (!psDeviceFlags.test(rsFullscreen))
	{
		Fvector2 posCurrent;
		SDL_GetMouseState(&posCurrent.x, &posCurrent.y);
		posCurrent.add(value);
		SDL_WarpMouseGlobal(posCurrent.x, posCurrent.y);
	}
	UI().GetUICursor().UpdateCursorPosition(value.x, value.y);
}

