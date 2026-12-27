#include "StdAfx.h"

#include "CharacterPhysicsSupport.h"
#include "alife_space.h"
#include "Hit.h"
#include "PHDestroyable.h"
#include "PHMovementControl.h"
#include "Creature.h"

#include "../Include/xrRender/KinematicsAnimated.h"

#include "../xrPhysics/PhysicsShell.h"
#include "../xrPhysics/IActivationShape.h"
#include "../xrPhysics/IPHCapture.h"
#include "../xrPhysics/IPHWorld.h"

#include "ik/IKLimbsController.h"
#include "Actor.h"
#include "Vehicles/Car/CarCorpsePlacement.h"

extern bool rs_car_damage_debug;
#include "ai/stalker/ai_stalker.h"
#include "imotion_position.h"
#include "animation_movement_controller.h"
#include "xrServer_Object_Base.h"
#include "stalker_animation_manager.h"
#include "InventoryOwner.h"
#include "Inventory.h"
#include "stalker_movement_manager_smart_cover.h"

#ifdef DEBUG
#	include "PHDebug.h"

extern bool death_anim_debug;
bool dbg_draw_ragdoll_spawn = false;
#endif // DEBUG

#ifndef MASTER_GOLD
// Debug-only switch, same family as the other rs_car_* commands. When cleared,
// the death placement (activation box + fly-back) is skipped for NPCs and
// mutants killed by a car. Those steps run while the physics world is frozen,
// wake any body they touch and integrate it outside normal game time, which
// can visibly move a car that is standing or driving over the corpse.
bool rs_car_death_correction = false;
#endif // MASTER_GOLD

#include "../xrEngine/device.h"

#define USE_SMART_HITS
#define USE_IK

#ifdef DEBUG
string64 sdbg_stalker_death_anim = "none";
LPSTR dbg_stalker_death_anim = sdbg_stalker_death_anim;
#endif
constexpr u32 hit_valide_time = 1000;
static constexpr u32 physics_shell_animated_destroy_delay = 3000;
const float cmp_angle = M_PI / 10.f;
const float cmp_ldisp = 0.1f;

IC bool is_imotion(interactive_motion *im)
{
	return im && im->is_enabled();
}

CCharacterPhysicsSupport::~CCharacterPhysicsSupport()
{
	set_collision_hit_callback(0);
	if (m_flags.test(fl_skeleton_in_shell))
	{
		if (m_physics_skeleton)
			m_physics_skeleton->Deactivate();
		xr_delete(m_physics_skeleton);//!b_skeleton_in_shell
	}
	xr_delete(m_PhysicMovementControl);
	VERIFY(!m_interactive_motion);
	bone_fix_clear();
}

CCharacterPhysicsSupport::CCharacterPhysicsSupport(EType atype, CEntityAlive* aentity) :
	m_pPhysicsShell(aentity->PPhysicsShell()), m_EntityAlife(*aentity),
	mXFORM(aentity->XFORM()), m_interactive_motion(0),
	m_PhysicMovementControl(new CPHMovementControl(aentity)), m_eType(atype), m_eState(esAlive),
	m_physics_skeleton(nullptr), m_BonceDamageFactor(1.f),
	m_collision_hit_callback(nullptr), m_physics_shell_animated(nullptr),
	m_physics_shell_animated_time_destroy(u32(-1)), m_weapon_attach_bone(0), m_active_item_obj(0), m_hit_valide_time(u32(-1))
{
	m_flags.assign( 0 );
	m_flags.set(fl_death_anim_on,false);
	m_flags.set(fl_skeleton_in_shell,false);
	m_flags.set(fl_use_hit_anims, true);
	m_pPhysicsShell = nullptr;

	switch(atype)
	{
		case etActor:
			m_PhysicMovementControl->AllocateCharacterObject(CPHMovementControl::actor);
			m_PhysicMovementControl->SetRestrictionType(rtActor);
			break;
		case etStalker:
			m_PhysicMovementControl->AllocateCharacterObject(CPHMovementControl::ai);
			m_PhysicMovementControl->SetRestrictionType(rtStalker);
			m_PhysicMovementControl->SetActorMovable(false);
			break;
		case etBitting:
			m_PhysicMovementControl->AllocateCharacterObject(CPHMovementControl::ai);
			m_PhysicMovementControl->SetRestrictionType(rtMonsterMedium);
			break;
	}
};

void CCharacterPhysicsSupport::SetRemoved()
{
	m_eState = esRemoved;
	if (m_flags.test(fl_skeleton_in_shell))
	{
		if (m_pPhysicsShell)
		{
			if (m_pPhysicsShell->isEnabled())
				m_EntityAlife.processing_deactivate();
			m_pPhysicsShell->Deactivate();
		}
		xr_delete(m_pPhysicsShell);
	}
	else
	{
		if (m_physics_skeleton)
			m_physics_skeleton->Deactivate();
		xr_delete(m_physics_skeleton);
		m_EntityAlife.processing_deactivate();
	}
}

void CCharacterPhysicsSupport::in_Load(const char* section)
{
	m_character_shell_control.Load(section);
	m_flags.set(fl_specific_bonce_demager, true);
	if (pSettings->line_exist(section, "bonce_damage_factor"))
		m_BonceDamageFactor = pSettings->r_float(section, "bonce_damage_factor_for_objects");
	else
		m_BonceDamageFactor = pSettings->r_float("collision_damage", "bonce_damage_factor_for_objects");

	CPHDestroyable::Load(section);
}

void CCharacterPhysicsSupport::in_NetSpawn(CSE_Abstract* e)
{
	m_sv_hit = SHit();

	CPHDestroyable::Init();//this zerows colbacks !!;
	IRenderVisual* pVisual = m_EntityAlife.Visual();
	IKinematicsAnimated* ka = pVisual->dcast_PKinematicsAnimated();
	IKinematics* pK = PKinematics(pVisual);
	VERIFY(&e->spawn_ini());
	m_death_anims.setup(ka, *e->s_name, pSettings);

	if (!m_EntityAlife.g_Alive())
	{
		ka->PlayCycle(pSettings->read_if_exists<str_c>(e->s_name.c_str(),
			"ph_death_animation", m_eType == etStalker ? "waunded_1_idle_0" : "death_init"));
	}
	else if (!m_EntityAlife.animation_movement_controlled())
	{
		///непонятно зачем это вообще надо запускать
		ka->PlayCycle(pSettings->read_if_exists<str_c>(e->s_name.c_str(),
			"ph_spawn_animation", "death_init"));
	}

	///этот хак нужен, потому что некоторым монстрам 
	///анимация после спона, может быть вообще не назначена
	pK->CalculateBones_Invalidate();
	pK->CalculateBones(true);

	CPHSkeleton::Spawn(e);
	movement()->EnableCharacter();
	movement()->SetPosition(m_EntityAlife.Position());
	movement()->SetVelocity(0, 0, 0);
	if (m_eType != etActor)
	{
		m_flags.set(fl_specific_bonce_demager, true);
		m_BonceDamageFactor = 1.f;
	}
	if (Type() == etStalker)
	{
		m_hit_animations.SetupHitMotions(*m_EntityAlife.Visual()->dcast_PKinematicsAnimated());
	}
	anim_mov_state.init();

	anim_mov_state.active = m_EntityAlife.animation_movement_controlled();
	CInifile* ini = m_EntityAlife.spawn_ini();
	if (ini && ini->section_exist("physics") && ini->line_exist("physics", "controller_can_be_moved_by_player"))
	{
		m_PhysicMovementControl->SetActorMovable(!!ini->r_bool("physics", "controller_can_be_moved_by_player"));
	}

}

bool CCharacterPhysicsSupport::CollisionCorrectObjPos( )
{
	return CollisionCorrectObjPos( m_EntityAlife.Position( ), true );
}

void CCharacterPhysicsSupport::CreateCharacterSafe( )
{
	if( m_PhysicMovementControl->CharacterExist( ) )return;
	CollisionCorrectObjPos( m_EntityAlife.Position( ), true );
	CreateCharacter	( );
}

void CCharacterPhysicsSupport::CreateCharacter					( )
{
	m_PhysicMovementControl->CreateCharacter( );
	m_PhysicMovementControl->SetPhysicsRefObject( &m_EntityAlife );
	m_PhysicMovementControl->SetPosition	( m_EntityAlife.Position( ) );
}

bool HACK_TERRIBLE_DONOT_COLLIDE_ON_SPAWN( CEntityAlive &ea )
{
	if( pSettings->line_exist( ea.cNameSect().c_str(), "hack_terrible_donot_collide_on_spawn") &&
		pSettings->r_bool( ea.cNameSect().c_str(), "hack_terrible_donot_collide_on_spawn") 
		) return true;
	return false;
}

void CCharacterPhysicsSupport::SpawnInitPhysics( CSE_Abstract* e )
{
	// Degraded sessions (sandbox/viewer) may run with no physics world: the
	// entity then keeps kinematic movement only instead of dereferencing a null
	// ph_world inside the ODE character glue.
	if (physics_world() == nullptr)
		return;
	if( m_EntityAlife.g_Alive( ) )
	{
#ifdef DEBUG
		if( ph_dbg_draw_mask1.test(ph_m1_DbgTrackObject)&&_stricmp( PH_DBG_ObjectTrackName( ), *m_EntityAlife.cName( ) )==0 )
		{
			Msg("CCharacterPhysicsSupport::SpawnInitPhysics obj %s before collision correction %f,%f,%f", PH_DBG_ObjectTrackName(), m_EntityAlife.Position().x, m_EntityAlife.Position().y, m_EntityAlife.Position( ).z );
		}
#endif
#ifdef	USE_IK
		if( etStalker == m_eType || etActor == m_eType || (m_EntityAlife.Visual()->dcast_PKinematics()->LL_UserData() && m_EntityAlife.Visual()->dcast_PKinematics()->LL_UserData()->section_exist("ik")) )
				CreateIKController( );
#endif
		VERIFY(pSettings);

		
		SpawnCharacterCreate( );

#ifdef DEBUG  
		if( ph_dbg_draw_mask1.test( ph_m1_DbgTrackObject ) && _stricmp( PH_DBG_ObjectTrackName( ), *m_EntityAlife.cName()) == 0 )
		{
			Msg( "CCharacterPhysicsSupport::SpawnInitPhysics obj %s after collision correction %f,%f,%f", PH_DBG_ObjectTrackName(),m_EntityAlife.Position( ).x, m_EntityAlife.Position().y, m_EntityAlife.Position().z );
		}
#endif
	}
	else
	{
		ActivateShell( nullptr );
	}

	CSE_PHSkeleton *po		= smart_cast<CSE_PHSkeleton*>(e);
	VERIFY( po );

	PHNETSTATE_VECTOR& saved_bones=po->saved_bones.bones;
	if( po->_flags.test(CSE_PHSkeleton::flSavedData) &&
		saved_bones.size() != m_EntityAlife.PHGetSyncItemsNumber()
		)
	{
#ifdef DEBUG
		Msg("~ saved bones %d , current bones %d, object :%s", saved_bones.size(), m_EntityAlife.PHGetSyncItemsNumber(), m_EntityAlife.cName().c_str() );
#endif
		po->_flags.set(CSE_PHSkeleton::flSavedData, false );
		saved_bones.clear();
	}

}
void CCharacterPhysicsSupport::SpawnCharacterCreate()
{
	if (HACK_TERRIBLE_DONOT_COLLIDE_ON_SPAWN(m_EntityAlife))
		return;

	CreateCharacterSafe();
}

void CCharacterPhysicsSupport::destroy_imotion()
{
	destroy( m_interactive_motion );
}

void CCharacterPhysicsSupport::in_NetDestroy()
{
	destroy(m_interactive_motion);
	m_PhysicMovementControl->DestroyCharacter();

	if (m_physics_skeleton)
	{
		m_physics_skeleton->Deactivate();
		xr_delete(m_physics_skeleton);
	}
	if (m_pPhysicsShell)
	{
		m_pPhysicsShell->Deactivate();
		xr_delete(m_pPhysicsShell);
	}

	m_flags.set(fl_skeleton_in_shell, false);
	CPHSkeleton::RespawnInit();
	CPHDestroyable::RespawnInit();
	m_eState = esAlive;

	destroy_animation_collision();
	DestroyIKController();
}

void CCharacterPhysicsSupport::in_NetSave(NET_Packet& P)
{
	CPHSkeleton::SaveNetState(P);
}

void CCharacterPhysicsSupport::in_Init()
{
}

void CCharacterPhysicsSupport::in_shedule_Update(u32 DT)
{
	CPHDestroyable::SheduleUpdate(DT);
	
	movement()->in_shedule_Update(DT);
}

IC bool cmp( const Fmatrix &f0, const Fmatrix &f1 )
{
	Fmatrix if0; if0.invert( f0 );
	Fmatrix cm;cm.mul_43( if0, f1 );
	
	Fvector ax; float ang;
	Fquaternion q;
	q.set( cm );
	q.get_axis_angle( ax, ang );

	return ang < cmp_angle && cm.c.square_magnitude() < cmp_ldisp* cmp_ldisp ;
}

bool is_similar( const Fmatrix &m0, const Fmatrix &m1, float param )
{
	Fmatrix tmp1; tmp1.invert( m0 );
	Fmatrix tmp2; tmp2.mul( tmp1, m1 );
	Fvector ax;float ang;
	Fquaternion q;
	q.set( tmp2 );
	q.get_axis_angle( ax, ang );
	return std::abs( ang )<M_PI/2.f;
}

void CCharacterPhysicsSupport::KillHit(SHit& H)
{
#ifdef	DEBUG
	if (death_anim_debug)
		Msg("death anim: kill hit  ");
#endif
	const bool CarHit = m_eType != etActor && H.RagdollImpact.HasSource();
#ifndef MASTER_GOLD
	const bool skip_placement = !rs_car_death_correction && CarHit;
#else
	constexpr bool skip_placement = false;
#endif
	VERIFY(m_EntityAlife.Visual());
	VERIFY(m_EntityAlife.Visual()->dcast_PKinematics());

	m_character_shell_control.TestForWounded(m_EntityAlife.XFORM(), m_EntityAlife.Visual()->dcast_PKinematics());
	Fvector velocity;
	Fvector death_position;

	const Fvector BeforePlacement = m_EntityAlife.Position();
	const auto CorpseVelocity = CreateShell(death_position, velocity, CarHit ? &H.RagdollImpact : nullptr);
	if (!m_pPhysicsShell)
	{
		return;
	}
	// The correction may fly back to the spawn point. Keep the shifted anchor
	// before playing the motion: it can switch to a free shell inside play().
	const Fvector PlacementPosition = m_EntityAlife.Position();

	float hit_angle = 0;
	MotionID m = CarHit && !H.who ? MotionID{} : m_death_anims.motion(m_EntityAlife, H, hit_angle);

	CAI_Stalker* const	holder = m_EntityAlife.cast_stalker();
	if (holder && (holder->wounded() || holder->movement().current_params().cover()))
	{
		m = MotionID();
	}

	if (m.valid())
	{
		destroy(m_interactive_motion);
		auto* Motion = new imotion_position();
		m_interactive_motion = Motion;
		Motion->setup(m, m_pPhysicsShell, hit_angle);
		Motion->play();
		if (Motion->is_enabled() && CorpseVelocity)
		{
			Motion->SetReleaseVelocity(*CorpseVelocity);
		}
	}
	else
	{
		DestroyIKController();
	}

	m_character_shell_control.set_fatal_impulse(H);

	if (!is_imotion(m_interactive_motion))
	{

#ifdef	DEBUG
		if (death_anim_debug)
		{
			Msg("death anim: kill hit use free ragdoll ");
			Msg("death anim: fatal impulse: %f, ", H.impulse);
		}
#endif

		EndActivateFreeShell(H.who, PlacementPosition, death_position, velocity, skip_placement, CorpseVelocity ? &*CorpseVelocity : nullptr);
		m_flags.set(fl_block_hit, true);
	}
	if (CarHit && rs_car_damage_debug)
	{
		Msg("[car-ragdoll-teleport] obj=%s car_id=%u requested=%.3f placed=%.3f final_xz=%.3f motion=%d",
			m_EntityAlife.cName().c_str(), u32(H.RagdollImpact.SourceID), H.RagdollImpact.TravelDistance,
			BeforePlacement.distance_to_xz(PlacementPosition), BeforePlacement.distance_to_xz(m_EntityAlife.Position()), int(is_imotion(m_interactive_motion)));
	}
}

void CCharacterPhysicsSupport::RememberFatalCollisionHit(const SHit& Hit)
{
	if (m_eType != etActor && Hit.RagdollImpact.HasSource())
	{
		m_sv_hit = Hit;
	}
}

void CCharacterPhysicsSupport::in_Hit(SHit& H, bool is_killing)
{
	// Only a confirmed killing contact survives until GE_DIE. A recent nonfatal scrape is not a car kill.
	if (!m_sv_hit.RagdollImpact.HasSource())
	{
		m_sv_hit = H;
		m_sv_hit.RagdollImpact = {};
		m_hit_valide_time = Device.dwTimeGlobal + hit_valide_time;
	}
	if (esRemoved == m_eState)
	{
		return;
	}

	if (m_flags.test(fl_block_hit))
	{
		VERIFY2(!m_EntityAlife.g_Alive(), make_string<const char*>("entity [%s][%d] is dead", m_EntityAlife.Name(), m_EntityAlife.ID()));
		if (Device.dwTimeGlobal - m_EntityAlife.GetLevelDeathTime() >= 2000)
		{
			m_flags.set(fl_block_hit, false);
		}
		else
		{
			return;
		}
	}

	if (m_EntityAlife.g_Alive() && is_killing && H.type() == ALife::eHitTypeExplosion && H.damage() > 70.f)
	{
		CPHDestroyable::Destroy();
	}

	if ((!m_EntityAlife.g_Alive() || is_killing))
	{
		m_character_shell_control.set_kill_hit(H);
	}

	if (!m_pPhysicsShell && is_killing)
	{
		KillHit(H);
	}

	if (!m_pPhysicsShell && is_killing)
	{
		bool is_actor_holder = false;
		if (m_eType == etActor)
		{
			CActor* A = m_EntityAlife.cast_actor();
			if (A->Holder()) is_actor_holder = true;
		}

		if (!is_actor_holder)
		{
			KillHit(H);
		}
	}

	if (m_flags.test(fl_use_hit_anims) && Type() != etBitting && !m_flags.test(fl_death_anim_on)) //&& Type() == etStalker
	{
		m_hit_animations.PlayHitMotion(H.direction(), H.bone_space_position(), H.bone(), m_EntityAlife);
	}

	if (!(m_pPhysicsShell && m_pPhysicsShell->isActive()))
	{
		if (!is_killing && m_EntityAlife.g_Alive())
		{
			m_PhysicMovementControl->ApplyHit(H.direction(), H.phys_impulse(), H.type());
		}
	}
	else
	{
#ifdef	DEBUG
		if (is_killing && death_anim_debug && !is_imotion(m_interactive_motion))
		{
			Msg("death anim: applied fatal impulse dir: (%f,%f,%f), value: (%f) ", H.dir.x, H.dir.y, H.dir.z, H.impulse);
		}
#endif
		m_pPhysicsShell->applyHit(H.bone_space_position(), H.direction(), H.phys_impulse(), H.bone(), H.type());
	}
}

IC void CCharacterPhysicsSupport::UpdateDeathAnims()
{
	VERIFY(m_pPhysicsShell->isFullActive());

	if (!m_flags.test(fl_death_anim_on) && !is_imotion(m_interactive_motion))
	{
		DestroyIKController();
		m_EntityAlife.Visual()->dcast_PKinematicsAnimated()->PlayCycle(
			pSettings->read_if_exists<str_c>(m_EntityAlife.cNameSect().c_str(),
				"ph_death_animation", "death_init"));
		m_flags.set(fl_death_anim_on, true);
	}
}

#ifdef DEBUG
void	DBG_PhysBones( CObject &O );
void	DBG_DrawBones( CObject &O );
void	DBG_DrawBind ( CObject &O );
bool dbg_draw_character_bones			=false;
bool dbg_draw_character_physics			=false;
bool dbg_draw_character_binds			=false;
bool dbg_draw_character_physics_pones	=false;

void dbg_draw_geoms(xr_vector<CODEGeom*>& m_weapon_geoms)
{
	xr_vector<CODEGeom*>::iterator ii =m_weapon_geoms.begin(), ee = m_weapon_geoms.end();
	for( ;ii!=ee; ++ii )
	{
		CODEGeom *g  =(*ii);

		PHGeomDbgDraw(g, 0.01f, color_xrgb(0, 255, 100));
	}
}
#endif


void CCharacterPhysicsSupport::in_UpdateCL()
{
	if (m_eState == esRemoved)
	{
		return;
	}

	PROF_EVENT("CPH UpdateCL");
#ifdef DEBUG
	if (dbg_draw_character_bones)
		dbg_draw_geoms(m_weapon_geoms);

	if (dbg_draw_character_bones)
		DBG_DrawBones(m_EntityAlife);

	if (dbg_draw_character_binds)
		DBG_DrawBind(m_EntityAlife);

	if (dbg_draw_character_physics_pones)
		DBG_PhysBones(m_EntityAlife);

	if (dbg_draw_character_physics && m_pPhysicsShell)
		m_pPhysicsShell->dbg_draw_geometry(0.2f, color_argb(100, 255, 0, 0));
#endif
	update_animation_collision();
	m_character_shell_control.CalculateTimeDelta();
	if (m_pPhysicsShell)
	{
		VERIFY(m_pPhysicsShell->isFullActive());
		m_pPhysicsShell->SetRagDoll();//Теперь шела относиться к классу объектов cbClassRagDoll

		if (!is_imotion(m_interactive_motion))//!m_flags.test(fl_use_death_motion)
			m_pPhysicsShell->InterpolateGlobalTransform(&mXFORM);
		else
			m_interactive_motion->update();

		UpdateDeathAnims();

		m_character_shell_control.UpdateFrictionAndJointResistanse(m_pPhysicsShell);

	}
	else if (TIKLimbsController* LimbContorller = m_EntityAlife.GetComponent<TIKLimbsController>())
	{
		LimbContorller->Update();
	}

#ifdef DEBUG
	if (Type() == etStalker && ph_dbg_draw_mask1.test(phDbgHitAnims))
	{
		Fmatrix m;
		m_hit_animations.GetBaseMatrix(m, m_EntityAlife);
		DBG_DrawMatrix(m, 1.5f);
	}
#endif
}

void CCharacterPhysicsSupport::CreateSkeleton(CPhysicsShell*& pShell)
{
	R_ASSERT2(!pShell, "pShell already initialized!!");
	if (!m_EntityAlife.Visual())
		return;

#ifdef DEBUG
	CTimer t;
	t.Start();
#endif	
	pShell = P_create_Shell();

	IKinematics* k = PKinematics(m_EntityAlife.Visual());

	phys_shell_verify_object_model(m_EntityAlife);
	pShell->preBuild_FromKinematics(k);
	pShell->mXFORM.set(mXFORM);
	pShell->SmoothElementsInertia(0.3f);
	pShell->set_PhysicsRefObject(&m_EntityAlife);

	SAllDDOParams disable_params;
	disable_params.Load(PKinematics(m_EntityAlife.Visual())->LL_UserData());

	pShell->set_DisableParams(disable_params);
	pShell->Build();


#ifdef DEBUG	
	Msg("shell for %s[%d] created in %f ms", *m_EntityAlife.cName(), m_EntityAlife.ID(), t.GetElapsed_sec() * 1000.f);
#endif
}

bool CCharacterPhysicsSupport::DoCharacterShellCollide()
{
	if (m_eType == etStalker)
	{
		CAI_Stalker* OBJ = m_EntityAlife.cast_stalker();
		VERIFY(OBJ);
		return !OBJ->wounded();
	}

	return true;
}

bool CCharacterPhysicsSupport::CollisionCorrectObjPos(const Fvector& start_from, bool	character_create/*=false*/)
{
	Fvector shift; shift.set(0, 0, 0);
	Fbox box;
	if (character_create)
	{
		box.set(movement()->Box());
	}
	else
	{
		if (m_pPhysicsShell)
		{
			VERIFY(m_pPhysicsShell->isFullActive());
			Fvector sz, c;
			get_box(m_pPhysicsShell, mXFORM, sz, c);
			box.setb(Fvector().sub(c, m_EntityAlife.Position()), Fvector(sz).mul(0.5f));
			m_pPhysicsShell->DisableCollision();
		}
		else
			box.set(m_EntityAlife.BoundingBox());
	}

	Fvector vbox; Fvector activation_pos;
	box.get_CD(activation_pos, vbox);
	shift.add(activation_pos);
	vbox.mul(2.f);
	activation_pos.add(shift, m_EntityAlife.Position());
	bool not_collide_characters = !DoCharacterShellCollide() && !character_create;
	bool set_rotation = !character_create;

	Fvector activation_res = Fvector().set(0, 0, 0);
	bool ret = ActivateShapeCharacterPhysicsSupport(activation_res, vbox, activation_pos, mXFORM, not_collide_characters, set_rotation, &m_EntityAlife);
	m_EntityAlife.Position().sub(activation_res, shift);


	if (m_pPhysicsShell)
		m_pPhysicsShell->EnableCollision();
	return ret;
}

void CCharacterPhysicsSupport::set_movement_position( const Fvector &pos)
{
	VERIFY( movement() );

	CollisionCorrectObjPos( pos, true );
	
	movement()->SetPosition( m_EntityAlife.Position() );
}
void CCharacterPhysicsSupport::ForceTransform( const Fmatrix &m )
{
	if( !m_EntityAlife.g_Alive() )
				return;
	VERIFY(_valid(m));
	m_EntityAlife.XFORM().set( m );
	if( movement()->CharacterExist() )
			movement()->EnableCharacter();
	set_movement_position( m.c );
	movement()->SetVelocity( 0, 0, 0 );

}

void	CCharacterPhysicsSupport::	destroy_animation_collision		( )
{
 	xr_delete( m_physics_shell_animated );
	m_physics_shell_animated_time_destroy = u32(-1);
}
void CCharacterPhysicsSupport::create_animation_collision		( )
{
	m_physics_shell_animated_time_destroy = Device.dwTimeGlobal + physics_shell_animated_destroy_delay;
	if( m_physics_shell_animated )
		return;
	m_physics_shell_animated = new physics_shell_animated(&m_EntityAlife, true);
}

void CCharacterPhysicsSupport::update_animation_collision()
{
	if (animation_collision())
	{
		animation_collision()->update(mXFORM);

		if (Device.dwTimeGlobal > m_physics_shell_animated_time_destroy)
		{
			destroy_animation_collision();
		}
	}
}

void CCharacterPhysicsSupport::ActivateShell(CObject* who)
{
	R_ASSERT( _valid(m_EntityAlife.Position( )) );
	Fvector start;start.set( m_EntityAlife.Position( ) );
	Fvector velocity;
	Fvector death_position;
	CreateShell(death_position, velocity);
	EndActivateFreeShell( who, start ,death_position, velocity );
	VERIFY( m_pPhysicsShell );
	m_pPhysicsShell->Enable();
	m_pPhysicsShell->set_LinearVel( Fvector().set(0,-1,0) );
}

bool CCharacterPhysicsSupport::has_shell_collision_place(const CPhysicsShellHolder* obj) const
{
	return m_active_item_obj && obj == m_active_item_obj;
}

void CCharacterPhysicsSupport::on_child_shell_activate(CPhysicsShellHolder* obj)
{
	if (has_shell_collision_place(obj))
	{
		VERIFY(obj->PPhysicsShell());
		RemoveActiveWeaponCollision();
	}
}

void CCharacterPhysicsSupport::RemoveActiveWeaponCollision()
{
	VERIFY(m_pPhysicsShell);
	VERIFY(m_weapon_attach_bone);
	VERIFY(!m_weapon_geoms.empty());
	xr_vector<CODEGeom*>::iterator ii = m_weapon_geoms.begin(), ee = m_weapon_geoms.end();
	Fmatrix m0;
	PHGeomGetXform(*ii, m0);
	CPhysicsElement* root = m_active_item_obj->PPhysicsShell()->get_ElementByStoreOrder(0);
	CODEGeom* rg = root->geometry(0);
	VERIFY(rg);
	Fmatrix m1;
	PHGeomGetXform(rg, m1);

	Fmatrix me;
	root->GetGlobalTransformDynamic(&me);

	Fmatrix m1_to_e = Fmatrix().mul_43(Fmatrix().invert(m1), me);

	Fmatrix m0e = Fmatrix().mul_43(m0, m1_to_e);
	root->SetTransform(m0e, mh_unspecified);

	for (; ii != ee; ++ii)
	{
		CODEGeom* g = (*ii);
		m_weapon_attach_bone->remove_geom(g);
		PHGeomDestroy(g);
	}

	Fvector a_vel, l_vel;
	const Fvector& mc = root->mass_Center();
	m_weapon_attach_bone->GetPointVel(l_vel, mc);
	m_weapon_attach_bone->get_AngularVel(a_vel);

	root->set_AngularVel(a_vel);
	root->set_LinearVel(l_vel);

	m_weapon_geoms.clear();
	m_weapon_attach_bone = 0;
	m_active_item_obj = 0;

	bone_fix_clear();
}

void CCharacterPhysicsSupport::bone_fix_clear()
{
	xr_vector<anim_bone_fix*>::iterator i = m_weapon_bone_fixes.begin(), e = m_weapon_bone_fixes.end();
	for(; i != e; ++i )
	{
		(*i)->deinit();
		xr_delete(*i);
	}
	m_weapon_bone_fixes.clear();
}


void CCharacterPhysicsSupport::bone_chain_disable(u16 bone, u16 r_bone, IKinematics& K)
{
	VERIFY(&K);
	u16 bid = bone;

	while (bid != r_bone && bid != K.LL_GetBoneRoot())
	{
		CBoneData& bd = K.LL_GetData(bid);
		if (K.LL_GetBoneInstance(bid).callback() != anim_bone_fix::callback)
		{
			m_weapon_bone_fixes.push_back(new anim_bone_fix());
			m_weapon_bone_fixes.back()->fix(bid, K);
		}
		bid = bd.GetParentID();
	}
}

void CCharacterPhysicsSupport::AddActiveWeaponCollision()
{
	if (m_eType != etStalker)
		return;

	VERIFY(!m_weapon_attach_bone);
	VERIFY(!m_active_item_obj);
	VERIFY(m_weapon_geoms.empty());
	VERIFY(m_weapon_bone_fixes.empty());

	CInventoryOwner* inv_owner = m_EntityAlife.cast_inventory_owner();
	VERIFY(inv_owner);
	PIItem active_weapon_item = inv_owner->inventory().ActiveItem();
	if (!active_weapon_item)
		return;

	u16 bl = BI_NONE, br = BI_NONE, br2 = BI_NONE;
	m_EntityAlife.g_WeaponBones(bl, br, br2);
	if (br == BI_NONE)
		return;

	active_weapon_item->UpdateXForm();

	CPhysicsShell* weapon_shell = P_build_Shell(&active_weapon_item->object(), true, (BONE_P_MAP*)(0), true);

	VERIFY(m_pPhysicsShell);
	CPhysicsElement* weapon_attach_bone = m_pPhysicsShell->get_PhysicsParrentElement(br);

	bone_chain_disable(br, weapon_attach_bone->m_SelfID, *m_pPhysicsShell->PKinematics());
	if (bl != br && bl != BI_NONE)
	{
		CPhysicsElement* p = m_pPhysicsShell->get_PhysicsParrentElement(bl);
		VERIFY(p);
		bone_chain_disable(bl, p->m_SelfID, *m_pPhysicsShell->PKinematics());
	}
	if (br2 != bl && br2 != br && br2 != BI_NONE)
	{
		CPhysicsElement* p = m_pPhysicsShell->get_PhysicsParrentElement(br2);
		VERIFY(p);
		bone_chain_disable(br2, weapon_attach_bone->m_SelfID, *m_pPhysicsShell->PKinematics());
	}

	CPhysicsElement* weapon_element = weapon_shell->get_ElementByStoreOrder(0);

	u16 geom_num = weapon_element->numberOfGeoms();
	for (u16 i = 0; i < geom_num; ++i)
		m_weapon_geoms.push_back(weapon_element->geometry(i));
	xr_vector<CODEGeom*>::iterator ii = m_weapon_geoms.begin(), ee = m_weapon_geoms.end();

	for (; ii != ee; ++ii)
	{
		CODEGeom* g = (*ii);
		weapon_element->remove_geom(g);
		PHGeomSetBoneId(g, weapon_attach_bone->m_SelfID);
		weapon_attach_bone->add_geom(g);
	}
	m_weapon_attach_bone = weapon_attach_bone;
	m_active_item_obj = &(active_weapon_item->object());


	destroy_physics_shell(weapon_shell);
}

xr_optional<Fvector> CCharacterPhysicsSupport::CreateShell(Fvector& dp, Fvector& velocity, const SRagdollImpact* Impact)
{
	destroy_animation_collision();

	IKinematics* K = PKinematics(m_EntityAlife.Visual());

	//animation movement controller issues
	bool	anim_mov_ctrl = m_EntityAlife.animation_movement_controlled();
	CBoneInstance& BR = K->LL_GetBoneInstance(K->LL_GetBoneRoot());
	Fmatrix start_xform; start_xform.identity();
	CBlend* anim_mov_blend = 0;
	if (anim_mov_ctrl)
	{
		m_EntityAlife.animation_movement()->ObjStartXform(start_xform);
		anim_mov_blend = m_EntityAlife.animation_movement()->ControlBlend();

		m_EntityAlife.destroy_anim_mov_ctrl();
		BR.set_callback_overwrite(true);
	}

	u16 anim_root = K->LL_GetBoneRoot();
	u16 physics_root = anim_root;

	if (m_eType != etBitting)
	{
		physics_root = K->LL_BoneID("bip01_pelvis");
		K->LL_SetBoneRoot(physics_root);
	}

	if (!m_physics_skeleton)
	{
		CreateSkeleton(m_physics_skeleton);
	}

	if (m_eType == etActor)
	{
		CActor* A = m_EntityAlife.cast_actor();
		R_ASSERT2(A, "not an actor has actor type");
		if (A->Holder() || m_eState == esRemoved)
		{
			return {};
		}
	}

	//////////////////////this needs to evaluate object box//////////////////////////////////////////////////////
	if (m_eType != etBitting)
		K->LL_SetBoneRoot(anim_root);

	for (u16 I = K->LL_BoneCount() - 1; I != u16(-1); --I)
	{
		K->LL_GetBoneInstance(I).reset_callback();
	}

	if (anim_mov_ctrl)
	{
		//we do not whant to move by long animation in root 
		BR.set_callback_overwrite(true);
	}
	K->CalculateBones_Invalidate();
	K->CalculateBones(true);

	if (m_eType != etBitting)
	{
		K->LL_SetBoneRoot(physics_root);
	}

	if (m_pPhysicsShell)
	{
		return {};
	}

	m_PhysicMovementControl->GetCharacterVelocity(velocity);

	if (!m_PhysicMovementControl->CharacterExist())
		dp.set(m_EntityAlife.Position());
	else m_PhysicMovementControl->GetDeathPosition(dp);
	const auto Placement = Impact ? CarCorpsePlacement::Calculate(*Impact, m_EntityAlife, *K) : CarCorpsePlacement::SPlacement{};
	m_PhysicMovementControl->DestroyCharacter();

	//shell create
	R_ASSERT2(m_physics_skeleton, "No skeleton created!!");
	if (Placement.Offset != zero_vel)
	{
		mXFORM.c.add(Placement.Offset);
		dp.add(Placement.Offset);
		// Both backends read the prebuilt shell transform when starting its bones.
		m_physics_skeleton->mXFORM.set(mXFORM);
	}
	m_pPhysicsShell = m_physics_skeleton;
	m_physics_skeleton = nullptr;
	m_pPhysicsShell->set_Kinematics(K);
#ifndef IXRAY_PHYSICS_BOX3D
	// The first ODE step can precede the next client update.
	m_pPhysicsShell->SetRagDoll();
#endif
	m_pPhysicsShell->RunSimulation();
	m_pPhysicsShell->mXFORM.set(mXFORM);
	m_pPhysicsShell->SetCallbacks();

	if (anim_mov_ctrl) //we do not whant to move by long animation in root 
	{
		BR.set_callback_overwrite(true);
	}

	if (!DoCharacterShellCollide())
	{
		m_pPhysicsShell->DisableCharacterCollision();
	}

	if (m_eType != etBitting)
	{
		K->LL_SetBoneRoot(anim_root);
	}

	K->CalculateBones_Invalidate();
	K->CalculateBones(true);

	if (m_eType != etBitting)
	{
		K->LL_SetBoneRoot(physics_root);
	}

	m_flags.set(fl_death_anim_on, false);
	m_eState = esDead;
	m_flags.set(fl_skeleton_in_shell, true);

	if (IsGameTypeSingle())
	{
#ifndef IXRAY_PHYSICS_BOX3D
		m_pPhysicsShell->SetPrefereExactIntegration();
#endif

		const static bool isDeadBodyRagdoll = EngineExternal()[EEngineExternalPhysical::DeadBodyRagdoll];
		if (!isDeadBodyRagdoll)
		{
			m_pPhysicsShell->SetRemoveCharacterCollLADisable();
		}
	}
	else
	{
		m_pPhysicsShell->SetIgnoreDynamic();
	}

	m_pPhysicsShell->SetIgnoreSmall();
	AddActiveWeaponCollision();
	return Placement.LaunchVelocity;
}

void CCharacterPhysicsSupport::EndActivateFreeShell(CObject* who, const Fvector& inital_entity_position, const Fvector& dp, const Fvector& velocity, bool skip_placement, const Fvector* ImpactVelocity)
{
	VERIFY(m_pPhysicsShell);
	VERIFY(m_eState == esDead);
#ifdef	DEBUG
	if (dbg_draw_ragdoll_spawn)
	{
		DBG_OpenCashedDraw();
		m_pPhysicsShell->dbg_draw_geometry(0.2f, color_xrgb(255, 100, 0));
		DBG_ClosedCashedDraw(50000);
	}
#endif

	if (!skip_placement)
	{
		CollisionCorrectObjPos(dp);
	}
	m_pPhysicsShell->SetGlTransformDynamic(mXFORM);

#ifdef	DEBUG
	if (dbg_draw_ragdoll_spawn)
	{
		DBG_OpenCashedDraw();
		m_pPhysicsShell->dbg_draw_geometry(0.2f, color_xrgb(255, 0, 100));
		DBG_ClosedCashedDraw(50000);
	}
#endif
	//fly back after correction
	if (!skip_placement)
	{
		FlyTo(Fvector().sub(inital_entity_position, m_EntityAlife.Position()));
	}

#ifdef	DEBUG
	if (dbg_draw_ragdoll_spawn)
	{
		DBG_OpenCashedDraw();
		m_pPhysicsShell->dbg_draw_geometry(0.2f, color_xrgb(100, 255, 100));
		DBG_ClosedCashedDraw(50000);
	}
#endif
	Fvector v = velocity;
	if (ImpactVelocity)
	{
		// The car already supplied the final speed; do not scale it again.
		v = *ImpactVelocity;
		CarCorpsePlacement::ApplyLaunchVelocity(*m_pPhysicsShell, v);
	}
	else
	{
		m_character_shell_control.apply_start_velocity_factor(who, v);
		m_pPhysicsShell->set_LinearVel(v);
	}

#ifdef	DEBUG
	if (death_anim_debug)
	{
		Msg("death anim: ragdoll velocity picked from char controller =(%f,%f,%f), velocity applied to ragdoll =(%f,%f,%f)  ", velocity.x, velocity.y, velocity.z, v.x, v.y, v.z);
	}
#endif

	//actualize
	m_pPhysicsShell->GetGlobalTransformDynamic(&mXFORM);
	m_pPhysicsShell->mXFORM.set(mXFORM);

	IKinematics* K = PKinematics(m_EntityAlife.Visual());
	K->CalculateBones_Invalidate();
	K->CalculateBones(true);
}

void CCharacterPhysicsSupport::in_ChangeVisual()
{
	IKinematicsAnimated* KA = m_EntityAlife.Visual()->dcast_PKinematicsAnimated();

	if (m_EntityAlife.GetComponent<TIKLimbsController>())
	{
		DestroyIKController();
		if (KA)
		{
			CreateIKController();
		}
	}

	destroy_animation_collision();
	destroy(m_interactive_motion);

	if (KA)
	{
		m_death_anims.setup(KA, m_EntityAlife.cNameSect().c_str(), pSettings);
		if (Type() != etBitting)
		{
			m_hit_animations.SetupHitMotions(*KA);
		}
	}

	if (!m_physics_skeleton && !m_pPhysicsShell)
	{
		return;
	}

	if (m_pPhysicsShell)
	{
		VERIFY(m_eType != etStalker);
		if (m_physics_skeleton)
		{
			m_EntityAlife.processing_deactivate();
			m_physics_skeleton->Deactivate();
			xr_delete(m_physics_skeleton);
		}

		if (m_EntityAlife.Visual())
		{
			CreateSkeleton(m_physics_skeleton);
		}

		if (m_pPhysicsShell)
		{
			m_pPhysicsShell->Deactivate();
		}

		xr_delete(m_pPhysicsShell);

		if (m_EntityAlife.Visual())
		{
			ActivateShell(nullptr);
		}
	}
}

bool CCharacterPhysicsSupport::CanRemoveObject()
{
	bool CanRemove = true;

	if (TParticlesPlayer* PPlayer = m_EntityAlife.GetComponent<TParticlesPlayer>())
	{
		CanRemove = !PPlayer->IsPlaying();
	}

	return m_eType == etActor ? false : CanRemove;
}

void CCharacterPhysicsSupport::PHGetLinearVell(Fvector& velocity)
{
	if (m_pPhysicsShell && m_pPhysicsShell->isActive())
	{
		m_pPhysicsShell->get_LinearVel(velocity);
		return;
	}

	movement()->GetCharacterVelocity(velocity);
}

void CCharacterPhysicsSupport::CreateIKController()
{
	m_EntityAlife.CreateComponent<TIKLimbsController>();
}

void CCharacterPhysicsSupport::DestroyIKController()
{
	m_EntityAlife.DestroyComponent<TIKLimbsController>();
}

void CCharacterPhysicsSupport::in_NetRelcase(CObject* O)
{
	m_PhysicMovementControl->NetRelcase(O);

	if (m_sv_hit.is_valide() && m_sv_hit.initiator() == O)
	{
		if (m_sv_hit.RagdollImpact.HasSource())
		{
			m_sv_hit.who = nullptr;
		}
		else
		{
			m_sv_hit.invalidate();
		}
	}
}
 
void CCharacterPhysicsSupport::set_collision_hit_callback(ICollisionHitCallback* cc)
{
	xr_delete(m_collision_hit_callback);
	m_collision_hit_callback = cc;

}

ICollisionHitCallback* CCharacterPhysicsSupport::get_collision_hit_callback()
{
	return m_collision_hit_callback;
}

void CCharacterPhysicsSupport::FlyTo(const Fvector& disp)
{
	R_ASSERT(m_pPhysicsShell);
	float ammount = disp.magnitude();
	if (fis_zero(ammount, EPS_L))
	{
		return;
	}

	physics_world()->Freeze();

	bool g = m_pPhysicsShell->get_ApplyByGravity();
	m_pPhysicsShell->set_ApplyByGravity(false);
	m_pPhysicsShell->add_ObjectContactCallback(StaticEnvironmentCB);

	void* cd = m_pPhysicsShell->get_CallbackData();
	m_pPhysicsShell->set_CallbackData(m_pPhysicsShell->PIsland());
	m_pPhysicsShell->UnFreeze();
	Fvector vel; vel.set(disp);
	const u16 steps_num = 10;
	const float	fsteps_num = steps_num;
	vel.mul(1.f / fsteps_num / fixed_step);

	for (u16 i = 0; steps_num > i; ++i)
	{
		m_pPhysicsShell->set_LinearVel(vel);
		physics_world()->Step();
	}

	m_pPhysicsShell->set_ApplyByGravity(g);
	m_pPhysicsShell->set_CallbackData(cd);
	m_pPhysicsShell->remove_ObjectContactCallback(StaticEnvironmentCB);
	physics_world()->UnFreeze();
}

void CCharacterPhysicsSupport::ActivateRagdoll()
{
	bool is_actor_holder = false;
	if (m_eType == etActor)
	{
		CActor* A = m_EntityAlife.cast_actor();
		if (A->Holder())
		{
			is_actor_holder = true;
		}
	}
	if (!is_actor_holder)
	{
		ActivateShell(nullptr);
		m_pPhysicsShell->vis_update_activate();
	}
}

void CCharacterPhysicsSupport::DeactivateRagdoll()
{
	if (m_pPhysicsShell) {  
		m_pPhysicsShell->Deactivate();  
		xr_delete(m_pPhysicsShell);  
	}

	m_flags.set(fl_skeleton_in_shell, FALSE);  
    m_eState = esAlive;

	CreateCharacterSafe();

	if (m_physics_skeleton) {  
		m_physics_skeleton->Deactivate();  
		xr_delete(m_physics_skeleton);  
	} 
	
	CPHSkeleton::RespawnInit();  
	CPHDestroyable::RespawnInit(); 
}

void CCharacterPhysicsSupport::on_create_anim_mov_ctrl()
{
	VERIFY(!anim_mov_state.active);
	m_PhysicMovementControl->SetNonInteractive(true);
	anim_mov_state.active = true;
}

void CCharacterPhysicsSupport::on_destroy_anim_mov_ctrl()
{
	VERIFY(anim_mov_state.active);
	m_PhysicMovementControl->SetNonInteractive(false);
	anim_mov_state.active = false;
}

bool CCharacterPhysicsSupport::interactive_motion( ) 
{
	return is_imotion( m_interactive_motion ) ;
}

bool CCharacterPhysicsSupport::can_drop_active_weapon()
{
	return !interactive_motion() && m_flags.test(fl_death_anim_on);
}

void CCharacterPhysicsSupport::in_Die()
{
	if (m_sv_hit.RagdollImpact.HasSource())
	{
		SHit FatalHit = m_sv_hit;
		m_sv_hit.RagdollImpact = {};
		in_Hit(FatalHit, true);
		return;
	}
	if (m_hit_valide_time < Device.dwTimeGlobal || !m_sv_hit.is_valide())
	{
		bool is_actor_holder = false;
		if (m_eType == etActor)
		{
			CActor* A = m_EntityAlife.cast_actor();
			if (A->Holder()) is_actor_holder = true;
		};
		if (!is_actor_holder)
			ActivateShell(nullptr);
		m_PhysicMovementControl->DestroyCharacter();
		return;
	}
	in_Hit(m_sv_hit, true);
}

u16	CCharacterPhysicsSupport::PHGetSyncItemsNumber( )
{
	return movement()->CharacterExist() ? 1 : m_EntityAlife.CPhysicsShellHolder::PHGetSyncItemsNumber();
}

CPHSynchronize*	CCharacterPhysicsSupport::PHGetSyncItem	(u16 item)
{
	if(movement()->CharacterExist()) 
		return movement()->GetSyncItem();
	else	
		return m_EntityAlife.CPhysicsShellHolder::PHGetSyncItem(item);
}