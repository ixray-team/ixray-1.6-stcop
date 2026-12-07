#include "StdAfx.h"
#include "pch_script.h"
#include "PhysicsShellHolder.h"
#include "../xrPhysics/PhysicsShell.h"
#include "xrMessages.h"
#include "ph_shell_interface.h"
#include "../Include/xrRender/Kinematics.h"
#include "../xrScripts/script_callback_ex.h"
#include "Level.h"
#include "PHCommander.h"
#include "PHScriptCall.h"
#include "CustomRocket.h"
#include "Grenade.h"

#include "../xrPhysics/IPHWorld.h"
#include "../xrPhysics/IActivationShape.h"
#include "CharacterPhysicsSupport.h"
#include "PHMovementControl.h"
#include "physics_shell_animated.h"
#include "PHCollisionDamageReceiver.h"
#include "../xrEngine/IPhysicsShell.h"

#ifdef	DEBUG
#	include "../xrEngine/ObjectDump.h"
#endif

static xrCriticalSection AliveHoldersLock;
static xr_set<const IPhysicsShellHolder*> AliveHolders;

CPhysicsShellHolder::CPhysicsShellHolder()
{
	init();

	xrCriticalSectionGuard Guard(&AliveHoldersLock);
	AliveHolders.insert(static_cast<const IPhysicsShellHolder*>(this));
}

CPhysicsShellHolder::	~CPhysicsShellHolder()
{
	{
		xrCriticalSectionGuard Guard(&AliveHoldersLock);
		AliveHolders.erase(static_cast<const IPhysicsShellHolder*>(this));
	}

	VERIFY(!m_pPhysicsShell);
	destroy_physics_shell(m_pPhysicsShell);
}

bool CPhysicsShellHolder::IsAlive(const IPhysicsShellHolder* Holder)
{
	if (!Holder)
	{
		return false;
	}

	xrCriticalSectionGuard Guard(&AliveHoldersLock);
	return AliveHolders.find(Holder) != AliveHolders.end();
}

const IObjectPhysicsCollision* CPhysicsShellHolder::physics_collision()
{
	CCharacterPhysicsSupport* char_support = character_physics_support();
	if (char_support)
		char_support->create_animation_collision();
	return this;
}

const IPhysicsShell	*CPhysicsShellHolder::physics_shell() const	
{
	if( m_pPhysicsShell )
		return m_pPhysicsShell;
	const CCharacterPhysicsSupport	*char_support = character_physics_support();
	if( !char_support || !char_support->animation_collision() )
				return 0;
	return  char_support->animation_collision()->shell(); 
}

IPhysicsShell* CPhysicsShellHolder::physics_shell()
{
	return  m_pPhysicsShell; 
}
const IPhysicsElement* CPhysicsShellHolder::physics_character()  const
{
	const CCharacterPhysicsSupport	*char_support = character_physics_support();
	if( !char_support )
				return 0;
	const CPHMovementControl		*mov		  = character_physics_support()->movement();
	VERIFY( mov );
	return mov->IElement();
}

void CPhysicsShellHolder::net_Destroy()
{
	//remove calls
	CPHSriptReqGObjComparer cmpr(this);
	Level().ph_commander_scripts().remove_calls(&cmpr);

	//удалить партиклы из ParticlePlayer
	DestroyComponent<TParticlesPlayer>();

	CCharacterPhysicsSupport	*char_support = character_physics_support();
	if( char_support )
		char_support->destroy_imotion();
	inherited::net_Destroy						();
	b_sheduled									=	false;

	deactivate_physics_shell						();
	xr_delete									(m_pPhysicsShell);
}

enum EEnableState
{
	stEnable			=0	,
	stDisable				,
	stNotDefitnite		
};

static u8 st_enable_state=(u8)stNotDefitnite;
bool CPhysicsShellHolder::net_Spawn				(CSE_Abstract*	DC)
{
	PROF_EVENT("CPhysicsShellHolder::net_Spawn");
	st_enable_state=(u8)stNotDefitnite;
	b_sheduled									=	true;
	bool ret=inherited::net_Spawn				(DC);//load
		//create_physic_shell			();
	if(PPhysicsShell()&&PPhysicsShell()->isFullActive())
	{
		PPhysicsShell()->GetGlobalTransformDynamic(&XFORM());
		PPhysicsShell()->mXFORM = XFORM();
		switch (EEnableState(st_enable_state))
		{
		case stEnable		:	PPhysicsShell()->Enable()	;break;
		case stDisable		:	PPhysicsShell()->Disable()	;break;
		case stNotDefitnite	:								;break;
		}
		ApplySpawnIniToPhysicShell(pSettings,PPhysicsShell(),false);

		ApplySpawnIniToPhysicShell(PKinematics(Visual())->LL_UserData(), m_pPhysicsShell, false);

		st_enable_state=(u8)stNotDefitnite;
	}
	SpatialComponent->type |= ESPATIAL_TYPE::PHYSIC_SHELL_HOLDER;
	return ret;
}

void CPhysicsShellHolder::PHHit(SHit& H)
{
	if (H.phys_impulse() > 0)
		if (m_pPhysicsShell) m_pPhysicsShell->applyHit(H.bone_space_position(), H.direction(), H.phys_impulse(), H.bone(), H.type());
}

void CPhysicsShellHolder::Hit(SHit* pHDS)
{
	bool const is_special_burn_hit_2_self = (pHDS->who == this) && (pHDS->boneID == BI_NONE) &&
		((pHDS->hit_type == ALife::eHitTypeBurn) || (pHDS->hit_type == ALife::eHitTypeLightBurn));

	if (!is_special_burn_hit_2_self)
	{
		PHHit(*pHDS);
	}
}

void CPhysicsShellHolder::create_physic_shell	()
{
	VERIFY(!m_pPhysicsShell);
	// Degraded sessions (sandbox/viewer) may run with no physics world at all:
	// the object then simply stays shell-less instead of dereferencing a null
	// ph_world deep inside ODE glue code.
	if (physics_world() == nullptr)
		return;
	IPhysicShellCreator *shell_creator = smart_cast<IPhysicShellCreator*>(this);
	if (shell_creator)
		shell_creator->CreatePhysicsShell();
}

void CPhysicsShellHolder::init			()
{
	m_pPhysicsShell				=	nullptr		;
	b_sheduled					=	false		;
	m_activation_speed_is_overriden = false;
	m_telekinetic_object		=	nullptr		;
}

bool  CPhysicsShellHolder::has_shell_collision_place(const CPhysicsShellHolder* obj) const
{
	if (character_physics_support())
		return character_physics_support()->has_shell_collision_place(obj);
	return false;
}

void CPhysicsShellHolder::on_child_shell_activate(CPhysicsShellHolder* obj)
{
	if (character_physics_support())
		character_physics_support()->on_child_shell_activate(obj);
}

void CPhysicsShellHolder::correct_spawn_pos()
{
	VERIFY								(PPhysicsShell());
	
	if( H_Parent() )
	{
		CPhysicsShellHolder	* P = H_Parent() != nullptr ? H_Parent()->cast_physics_shell_holder() : nullptr;
		if( P && P->has_shell_collision_place(this) )
			return;
	}

	// A model made without collision geometry (all bones sfNoPhysics or without a shape) has
	// fixed elements that do not collide: there is nothing to correct
	bool has_geoms = false;
	for (u16 i = 0, n = PPhysicsShell()->get_ElementsNumber(); i < n && !has_geoms; ++i)
	{
		has_geoms = PPhysicsShell()->get_ElementByStoreOrder(i)->has_geoms();
	}
	if (!has_geoms)
	{
		return;
	}

	Fvector								size;
	Fvector								c;
	get_box								(PPhysicsShell(), XFORM(), size, c);

	// Any other model without a valid box has nothing to correct by either
	if (!_valid(c) || !_valid(size))
	{
		Msg("! correct_spawn_pos: object [%s] model [%s] has no valid shape box, spawn position is not corrected", cName().c_str(), cNameVisual().c_str());
		return;
	}
	R_ASSERT2( _valid( XFORM() ), make_string<const char*>( "object: %s model: %s ", cName().c_str(), cNameVisual().c_str() ) );
	PPhysicsShell()->DisableCollision	();

	Fvector								ap = Fvector().set(0,0,0);
	ActivateShapePhysShellHolder		( this, XFORM(), size, c, ap );

	PPhysicsShell()->EnableCollision	();
	
	Fmatrix								trans;
	trans.identity						();
	trans.c.sub							(ap,c);
	PPhysicsShell()->TransformPosition	(trans, mh_clear );
	PPhysicsShell()->GetGlobalTransformDynamic(&XFORM());

}

void CPhysicsShellHolder::activate_physic_shell()
{
	VERIFY						(!m_pPhysicsShell);
	create_physic_shell			();
	Fvector						l_fw, l_up;
	l_fw.set					(XFORM().k);
	l_up.set					(XFORM().j);
	l_fw.mul					(2.f);
	l_up.mul					(2.f);

	Fmatrix						l_p1, l_p2;
	l_p1.set					(XFORM());
	l_p2.set					(XFORM());
	l_fw.mul					(2.f);
	l_p2.c.add					(l_fw);

	m_pPhysicsShell->Activate	(l_p1, 0, l_p2);
	if(H_Parent()&&H_Parent()->Visual())
	{
		PKinematics(H_Parent()->Visual())->CalculateBones_Invalidate	();
		PKinematics(H_Parent()->Visual())->CalculateBones	(true);
		Fvector dir = H_Parent()->Direction();
		if (dir.y < 0.f)
			dir.y = -dir.y;
		l_fw.set(dir.normalize().mul(2.f));
	}
	PKinematics(Visual())->CalculateBones_Invalidate	();
	PKinematics(Visual())->CalculateBones(true);
	if(!IsGameTypeSingle())
	{
		if (!cast_custom_rocket() && !cast_grenade())
		{
			PPhysicsShell()->SetIgnoreDynamic();
		}
	}
//	XFORM().set					(l_p1);
	correct_spawn_pos();

	Fvector overriden_vel;
	if ( ActivationSpeedOverriden (overriden_vel, true) )
	{
		m_pPhysicsShell->set_LinearVel(overriden_vel);
	}
	else
	{
		m_pPhysicsShell->set_LinearVel(l_fw);
	}
	m_pPhysicsShell->GetGlobalTransformDynamic(&XFORM());

	if(H_Parent()&&H_Parent()->Visual())
	{
		PKinematics(H_Parent()->Visual())->CalculateBones_Invalidate	();
		PKinematics(H_Parent()->Visual())->CalculateBones	(true);
	}
	CPhysicsShellHolder* P = H_Parent() != nullptr ? H_Parent()->cast_physics_shell_holder() : nullptr;
	if( P )
		P->on_child_shell_activate( this );
}

void CPhysicsShellHolder::setup_physic_shell	()
{
	VERIFY						(!m_pPhysicsShell);
	create_physic_shell			();
	if (!m_pPhysicsShell)
		return;	// no shell without a loaded model (degraded content)

	m_pPhysicsShell->Activate	(XFORM(),0,XFORM());
	IKinematics* pK = PKinematics(Visual());
	if (pK)
	{
		pK->CalculateBones_Invalidate	();
		pK->CalculateBones(true);
	}
		
	ApplySpawnIniToPhysicShell(spawn_ini(),PPhysicsShell(),false);
	ApplySpawnIniToPhysicShell(PKinematics(Visual())->LL_UserData(), m_pPhysicsShell, false);
	correct_spawn_pos();
	m_pPhysicsShell->GetGlobalTransformDynamic(&XFORM());

}

void CPhysicsShellHolder::deactivate_physics_shell()
{
	destroy_physics_shell( m_pPhysicsShell );
}
void CPhysicsShellHolder::PHSetMaterial(u16 m)
{
	if(m_pPhysicsShell)
		m_pPhysicsShell->SetMaterial(m);
}

void CPhysicsShellHolder::PHSetMaterial(const char* m)
{
	if(m_pPhysicsShell)
		m_pPhysicsShell->SetMaterial(m);
}

void CPhysicsShellHolder::PHGetLinearVell		(Fvector& velocity)
{
	if(!m_pPhysicsShell)
	{
		velocity.set(0,0,0);
		return;
	}
	m_pPhysicsShell->get_LinearVel(velocity);
}

void CPhysicsShellHolder::PHSetLinearVell(Fvector& velocity)
{
	if(!m_pPhysicsShell)
	{
		return;
	}
	m_pPhysicsShell->set_LinearVel(velocity);
}



f32 CPhysicsShellHolder::GetMass()
{
	return m_pPhysicsShell ? m_pPhysicsShell->getMass() : 0;
}

u16	CPhysicsShellHolder::PHGetSyncItemsNumber()
{
	if(m_pPhysicsShell)	return m_pPhysicsShell->get_ElementsNumber();
	else				return 0;
}

CPHSynchronize*	CPhysicsShellHolder::PHGetSyncItem	(u16 item)
{
	if(m_pPhysicsShell) return m_pPhysicsShell->get_ElementSync(item);
	else				return 0;
}
void	CPhysicsShellHolder::PHUnFreeze	()
{
	if(m_pPhysicsShell) m_pPhysicsShell->UnFreeze();
}


void	CPhysicsShellHolder::PHFreeze()
{
	if(m_pPhysicsShell) m_pPhysicsShell->Freeze();
}

void CPhysicsShellHolder::OnChangeVisual()
{
	inherited::OnChangeVisual();

	if (0==renderable.visual) 
	{
		CCharacterPhysicsSupport	*char_support = character_physics_support();
		if( char_support )
			char_support->destroy_imotion();
		
		VERIFY( !character_physics_support() || !character_physics_support()->interactive_motion());
		if(m_pPhysicsShell)m_pPhysicsShell->Deactivate();
		xr_delete(m_pPhysicsShell);
		VERIFY(0==m_pPhysicsShell);
	}
}

void CPhysicsShellHolder::UpdateCL	()
{
	PROF_EVENT("CPhysicsShellHolder::UpdateCL")
	inherited::UpdateCL	();

	//обновить присоединенные партиклы
	if (TParticlesPlayer* PPlayer = GetComponent<TParticlesPlayer>())
	{
		PPlayer->UpdateParticles();
	}
}
float CPhysicsShellHolder::EffectiveGravity()
{
	return physics_world()->Gravity();
}

void		CPhysicsShellHolder::	save				(NET_Packet &output_packet)
{
	inherited::save(output_packet);
	u8 enable_state=(u8)stNotDefitnite;
	if(PPhysicsShell()&&PPhysicsShell()->isActive())
	{
		enable_state=u8(PPhysicsShell()->isEnabled() ? stEnable:stDisable);
	}
	output_packet.w_u8(enable_state);
}

void		CPhysicsShellHolder::	load				(IReader &input_packet)
{
	inherited::load(input_packet);
	st_enable_state=input_packet.r_u8();

}

void CPhysicsShellHolder::Serialize(ISaveObject& Object)
{
	BEGIN_CHUNK(Object,"CPhysicsShellHolder")
	{
		inherited::Serialize(Object);
		if (Object.IsSave()) {
			u8 enable_state = (u8)stNotDefitnite;
			if (PPhysicsShell() && PPhysicsShell()->isActive())
			{
				enable_state = u8(PPhysicsShell()->isEnabled() ? stEnable : stDisable);
			}
			Object << enable_state;
		}
		else {
			Object << st_enable_state;
		}
	}
}

void CPhysicsShellHolder::PHSaveState(NET_Packet &P)
{
	IKinematics* K	=PKinematics(Visual());
	VisMask _vm;

	if(K)
	{
		_vm = K->LL_GetBonesVisible();
		P.w_u64(_vm._visimask.flags);
		P.w_u16(K->LL_GetBoneRoot());
	}
	else
	{
		P.w_u64(u64(-1));
		P.w_u16(0);
	}
	/////////////////////////////
	Fvector min,max;

	min.set(flt_max,flt_max,flt_max);
	max.set(-flt_max,-flt_max,-flt_max);
	/////////////////////////////////////

	u16 bones_number=PHGetSyncItemsNumber();
	for(u16 i=0;i<bones_number;i++)
	{
		SPHNetState state;
		PHGetSyncItem(i)->get_State(state);
		Fvector& p=state.position;
		if(p.x<min.x)min.x=p.x;
		if(p.y<min.y)min.y=p.y;
		if(p.z<min.z)min.z=p.z;

		if(p.x>max.x)max.x=p.x;
		if(p.y>max.y)max.y=p.y;
		if(p.z>max.z)max.z=p.z;
	}

	min.sub(2.f*EPS_L);
	max.add(2.f*EPS_L);

	VERIFY(!min.similar(max));
	P.w_vec3(min);
	P.w_vec3(max);

	P.w_u16(bones_number);

	if(bones_number > 64) {
		Msg("!![CPhysicsShellHolder::PHSaveState] bones_number is [%u]!", bones_number);
		P.w_u64(K ? _vm._visimask_ex.flags : u64(-1));
	}

	for(u16 i=0;i<bones_number;i++)
	{
		SPHNetState state;
		PHGetSyncItem(i)->get_State(state);
		state.net_Save(P,min,max);
	}
}

void CPhysicsShellHolder::PHLoadState(IReader& P) {
	u64 _low = 0;
	u64 _high = 0;
	
	IKinematics* K=PKinematics(Visual());
	if(K)
	{
		_low = P.r_u64();
		K->LL_SetBoneRoot(P.r_u16());
	}

	Fvector min=P.r_vec3();
	Fvector max=P.r_vec3();
	
	VERIFY(!min.similar(max));

	u16 bones_number = P.r_u16();
	if(bones_number > 64) {
		Msg("!![CPhysicsShellHolder::PHLoadState] bones_number is [%u]!", bones_number);
		_high = P.r_u64();
	}

	VisMask _vm(_low, _high);
	K->LL_SetBonesVisible(_vm);

	for(u16 i=0;i<bones_number;i++)
	{
		SPHNetState state;
		state.net_Load(P,min,max);
		PHGetSyncItem(i)->set_State(state);
	}
}

void CPhysicsShellHolder::PHSerializeState(ISaveObject& Object)
{
	BEGIN_CHUNK(Object,"CEatableItem")
	{
		VisMask _vm;

		IKinematics* K = smart_cast<IKinematics*>(Visual());
		if (K)
			BEGIN_CHUNK(Object, "IKinematics"){
			_vm = K->LL_GetBonesVisible();
			Object << _vm;
			u16 Value = K->LL_GetBoneRoot();
			Object << Value;
			K->LL_SetBoneRoot(Value);
		}

		Fvector min;
		Fvector max;
		u16 bones_number;
		if (Object.IsSave()) {
			min.set(flt_max, flt_max, flt_max);
			max.set(-flt_max, -flt_max, -flt_max);
			/////////////////////////////////////

			bones_number = PHGetSyncItemsNumber();
			for (u16 i = 0; i < bones_number; i++)
			{
				SPHNetState state;
				PHGetSyncItem(i)->get_State(state);
				Fvector& p = state.position;
				if (p.x < min.x)min.x = p.x;
				if (p.y < min.y)min.y = p.y;
				if (p.z < min.z)min.z = p.z;

				if (p.x > max.x)max.x = p.x;
				if (p.y > max.y)max.y = p.y;
				if (p.z > max.z)max.z = p.z;
			}

			min.sub(2.f * EPS_L);
			max.add(2.f * EPS_L);

			VERIFY(!min.similar(max));
		}
		Object << min << max << bones_number;
		VERIFY(!min.similar(max));

		K->LL_SetBonesVisible(_vm);

		BEGIN_ARRAY(Object)
		{
			for (u16 i = 0; i < bones_number; i++)
			{
				BEGIN_CHUNK(Object, "SPHNetState")
				{
					SPHNetState state;
					PHGetSyncItem(i)->get_State(state);
					state.net_Serialize(Object, min, max);
					PHGetSyncItem(i)->set_State(state);
				}
			}
		}
	}
}

bool CPhysicsShellHolder::register_schedule	() const
{
	return					(b_sheduled);
}

Fmatrix& CPhysicsShellHolder::ObjectXFORM()
{
	return XFORM();
}
Fvector& CPhysicsShellHolder::ObjectPosition()
{
	return Position();
}
const char* CPhysicsShellHolder::ObjectName()const
{
	return cName().c_str();
}
const char* CPhysicsShellHolder::ObjectNameVisual()const
{
	return cNameVisual().c_str();
}
const char* CPhysicsShellHolder::ObjectNameSect()const
{
	return cNameSect().c_str();
}
bool CPhysicsShellHolder::ObjectGetDestroy()const
{
	return !!getDestroy();
}
ICollisionHitCallback* CPhysicsShellHolder::ObjectGetCollisionHitCallback()
{
	return get_collision_hit_callback ();
}
ALife::_OBJECT_ID	CPhysicsShellHolder::ObjectID()const
{
	return ID();
}
ICollisionForm* CPhysicsShellHolder::ObjectCollisionModel()
{
	return collidable.model;
}

IKinematics	*CPhysicsShellHolder::ObjectKinematics()
{
	if (!Visual())
		return nullptr;	// visual may be absent (async load / degraded content)
	return Visual()->dcast_PKinematics();
}
IDamageSource* CPhysicsShellHolder::ObjectCastIDamageSource()
{
	return cast_IDamageSource();
}

void CPhysicsShellHolder::ObjectProcessingDeactivate()
{
	processing_deactivate();
}

void CPhysicsShellHolder::ObjectProcessingActivate()
{
	processing_activate();
}

void CPhysicsShellHolder::ObjectSpatialMove()
{
	spatial_move();
}

CPhysicsShell*& CPhysicsShellHolder::ObjectPPhysicsShell()
{
	return PPhysicsShell();
}

bool CPhysicsShellHolder::has_parent_object()
{
	return !!H_Parent();
}

IPHCapture*	CPhysicsShellHolder::PHCapture()
{
	CCharacterPhysicsSupport* ph_sup = character_physics_support();
	if( !ph_sup )
		return 0;
	CPHMovementControl	*mov = ph_sup->movement();
	if( !mov )
		return 0;
	return mov->PHCapture();
}

bool CPhysicsShellHolder::IsInventoryItem()
{
	return !!cast_inventory_item();
}

bool CPhysicsShellHolder::IsActor()
{
	return !!cast_actor();
}

bool CPhysicsShellHolder::IsStalker()	
{
	return !!cast_stalker();
}

void CPhysicsShellHolder::HideAllWeapons( bool v )	
{
}

void	CPhysicsShellHolder::MovementCollisionEnable				( bool enable )
{
 	VERIFY( character_physics_support() );
	VERIFY( character_physics_support()->movement() );
	character_physics_support()->movement()->CollisionEnable( enable );
}

ICollisionDamageReceiver* CPhysicsShellHolder::ObjectPhCollisionDamageReceiver()						
{
	return PHCollisionDamageReceiver();
}

void CPhysicsShellHolder::BonceDamagerCallback(float& damage_factor)
{
	CCharacterPhysicsSupport* phs = character_physics_support();
	if (phs->IsSpecificDamager())
		damage_factor = phs->BonceDamageFactor();
}

bool CPhysicsShellHolder::ActivationSpeedOverriden(Fvector& dest, bool clear_override)
{
	if (m_activation_speed_is_overriden)
	{
		if (clear_override)
		{
			m_activation_speed_is_overriden = false;
		}

		dest = m_overriden_activation_speed;
		return							true;
	}

	return								false;
}

void CPhysicsShellHolder::SetActivationSpeedOverride(Fvector const& speed)
{
	m_overriden_activation_speed = speed;
	m_activation_speed_is_overriden = true;
}

#ifdef	DEBUG
xr_string	CPhysicsShellHolder::dump(EDumpType type) const
{
	switch(type)
	{
	case	base:				return dbg_object_base_dump_string( this );						break;   
	case	poses:				return dbg_object_poses_dump_string( this );					break;
	case	vis_geom:			return dbg_object_visual_geom_dump_string( this );				break;
	case	props:				return dbg_object_props_dump_string( this );					break;
	case	full:				return dbg_object_full_dump_string( this);						break;
	case	full_capped:		return dbg_object_full_capped_dump_string( this );				break;
	default: NODEFAULT;			return xr_string("fail!");
	}

}
#endif
