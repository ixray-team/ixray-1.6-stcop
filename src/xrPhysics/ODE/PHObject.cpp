#include "StdAfx.h"
#include "Physics.h"
#include "PHObject.h"
#include "PHWorld.h"
#include "PHMoveStorage.h"
#include "dRayMotions.h"
#include "PHCollideValidator.h"
#include "console_vars.h"
#ifdef DEBUG
#include "debug_output.h"
#endif
extern CPHWorld* ph_world;

CPHObject::CPHObject()
{
	ISpatialOwner::spatial_create(g_SpatialSpacePhysic, this, ESPATIAL_TYPE::PHYSIC);

	m_flags.flags	=	0;
	m_island.Init	();
	m_check_count	=0;
	m_flags.set(fl_collision_disable,false);
	CPHCollideValidator::InitObject	(*this);
}

void CPHObject::activate()
{
	R_ASSERT2(dSpacedGeom(),"trying to activate destroyed or not created object!");
	if(m_flags.test(st_activated))return;
	if(m_flags.test(st_freezed))	{UnFreeze();return;}
	if(m_flags.test(st_recently_deactivated))remove_from_recently_deactivated();
	ph_world->AddObject(this);
	vis_update_activate();
	m_flags.set(st_activated,true);
}

void CPHObject::EnableObject(CPHObject* obj)
{
	activate();
}

void CPHObject::deactivate()
{
	if(!m_flags.test(st_activated))return;
	if(!ph_world->Processing())
		IslandReinit();
	VERIFY2(m_island.IsActive(),"can not do it during processing");
	ph_world->RemoveObject(this);
	IslandReinit();
	vis_update_deactivate();
	m_flags.set(st_activated,false);
}

void CPHObject::put_in_recently_deactivated()
{
	VERIFY(!m_flags.test(st_activated)&&!m_flags.test(st_freezed));
	if(m_flags.test(st_recently_deactivated))return;
	m_check_count=u8(ph_console::ph_tri_clear_disable_count);
	m_flags.set(st_recently_deactivated,true);
	ph_world->AddRecentlyDisabled(this);
}
void CPHObject::remove_from_recently_deactivated()
{
	if(!m_flags.test(st_recently_deactivated))return;
	m_check_count=0;
	m_flags.set(st_recently_deactivated,false);
	ph_world->RemoveFromRecentlyDisabled(this);
}
void CPHObject::check_recently_deactivated()
{
	if(m_check_count==0){
		ClearRecentlyDeactivated();
		remove_from_recently_deactivated();
	}
	 else m_check_count--;
}
void CPHObject::spatial_move()
{
	get_spatial_params();
	ISpatialOwner::spatial_move();
	m_flags.set(st_dirty,true);
}

void CPHObject::Collide()
{
	if (m_flags.test(fl_ray_motions))
	{
		CPHMoveStorage* tracers = MoveStorage();
		CPHMoveStorage::iterator I = tracers->begin(), E = tracers->end();
		for (; E != I; I++)
		{
			const Fvector* from = 0, * to = 0;
			Fvector dir;
			I.Positions(from, to);
			if (from->x == -dInfinity) continue;
			dir.sub(*to, *from);
			float	magnitude = dir.magnitude();
			if (magnitude < EPS) continue;
			dir.mul(1.f / magnitude);
			g_SpatialSpacePhysic->q_ray(ph_world->r_spatial, 0, ESPATIAL_TYPE::PHYSIC, *from, dir, magnitude);//|ISpatial_DB::O_ONLYFIRST
#ifdef DEBUG
			if (debug_output().ph_dbg_draw_mask().test(phDbgDrawRayMotions))
			{
				debug_output().DBG_OpenCashedDraw();
				debug_output().DBG_DrawLine(*from, Fvector().add(*from, Fvector().mul(dir, magnitude)), color_xrgb(0, 255, 0));
				debug_output().DBG_ClosedCashedDraw(30000);
			}

#endif
			qResultVec& result = ph_world->r_spatial;
			qResultIt i = result.begin(), e = result.end();
			for (; i != e; ++i)
			{
				CPHObject* obj2 = (*i)->dcast_CPHObject();
				if (obj2 == this || !obj2->m_flags.test(st_dirty))		continue;
				dGeomID	motion_ray = ph_world->GetMotionRayGeom();
				dGeomRayMotionSetGeom(motion_ray, I.dGeom());
				dGeomRayMotionsSet(motion_ray, (const dReal*)from, (const dReal*)&dir, magnitude);
				NearCallback(this, obj2, motion_ray, obj2->dSpacedGeom());
			}
		}
	}

	CollideDynamics					();
	if (!m_flags.test(fl_collision_disable) && !m_flags.test(fl_collision_disable_dynamic))
	{
		CollideSelf();
	}
///////////////////////////////
	if(CPHCollideValidator::DoCollideStatic(*this) && !m_flags.test(fl_collision_disable)) CollideStatic(dSpacedGeom(),this);
	m_flags.set(st_dirty,false);
}

void CPHObject::CollideDynamics()
{
	g_SpatialSpacePhysic->q_box(ph_world->r_spatial, 0, ESPATIAL_TYPE::PHYSIC, SpatialComponent->sphere.P, AABB);
	qResultVec& result = ph_world->r_spatial;
	qResultIt i = result.begin(), e = result.end();
	for (; i != e; ++i) {
		CPHObject* obj2 = (*i)->dcast_CPHObject();
		if (obj2 == this || !obj2->m_flags.test(st_dirty) || m_flags.test(fl_collision_disable) || m_flags.test(fl_collision_disable_dynamic) || obj2->m_flags.test(fl_collision_disable))		continue;
		if (CPHCollideValidator::DoCollide(*this, *obj2)) NearCallback(this, obj2, dSpacedGeom(), obj2->dSpacedGeom());
	}
}

void CPHObject::reinit_single()
{
	IslandReinit					();
	qResultVec& result=ph_world->r_spatial	;
	qResultIt i=result.begin(),e=result.end();
	for(;i!=e;++i)	
	{
		CPHObject* obj= (*i)->dcast_CPHObject();
		obj->IslandReinit();
	}
	result.resize(0);
	dJointGroupEmpty(ph_world->GetContactGroup());
	ph_world->ContactFeedbacks.empty();
	ph_world->ContactEffectors.empty();
}

void	CPHObject::		step_prediction	(float time)
{
	//general idea:
	//perform normal step by time as local as possible for this object then return world to 
	//the pervious state

}
bool	CPHObject::step_single(dReal	step)
{
	
	CollideDynamics					();
	bool ret=!m_island.IsObjGroun	();
	if(ret)
	{
		//PhTune							(step);
		IslandStep						(step);
		reinit_single					();
		//PhDataUpdate					(step);
		spatial_move					();
		CollideDynamics					();
		ret		=!m_island.IsObjGroun	();
	}	
	reinit_single						();
	return	ret							;
}

void		CPHObject::	step( float time ) //it is still not a true step for object because it collide the object only not subsequent collision is doing
{
	ph_world->r_spatial.resize(0);
	reinit_single						();
	Collide								();
	IslandStep						( time );
	reinit_single						();
}

bool		CPHObject::	DoCollideObj	()
{
	CollideDynamics					();
	bool ret=m_island.IsObjGroun	();
	reinit_single();
	return	ret;
}

void CPHObject::FreezeContent()
{
	R_ASSERT(!m_flags.test(st_freezed));
	m_flags.set(st_freezed,true);
	m_flags.set(st_activated,false);
	vis_update_deactivate();
}
void CPHObject::UnFreezeContent()
{
	R_ASSERT(m_flags.test(st_freezed));
	m_flags.set(st_freezed,false);
	m_flags.set(st_activated,true);
	vis_update_activate();
}

void CPHObject::spatial_register()
{
	get_spatial_params();
	ISpatialOwner::spatial_register();
	m_flags.set(st_dirty,true);
}

void CPHObject::collision_disable()
{
	spatial_unregister();
	m_flags.set(fl_collision_disable,true);
}
void CPHObject::collision_enable()
{
	spatial_register();
	m_flags.set(fl_collision_disable,false);
}

void CPHObject::collision_dynamic_enable()
{
	spatial_register();
	m_flags.set(fl_collision_disable_dynamic, false);
}
void CPHObject::collision_dynamic_disable()
{
	spatial_unregister();
	m_flags.set(fl_collision_disable_dynamic, true);
}

void CPHObject::Freeze()
{
	if(!m_flags.test(st_activated))return;
	ph_world->RemoveObject(this);
	ph_world->AddFreezedObject(this);
	FreezeContent();
}

void CPHObject::UnFreeze()
{
	if(!m_flags.test(st_freezed)) return;
	UnFreezeContent();
	ph_world->RemoveFreezedObject(this);
	ph_world->AddObject(this);
}



CPHUpdateObject::CPHUpdateObject()
{
	b_activated=false;
}

void CPHUpdateObject::Activate()
{
	if(b_activated)return;
	ph_world->AddUpdateObject(this);
	b_activated=true;
}

void CPHUpdateObject::Deactivate()
{
	if(!b_activated)return;
	ph_world->RemoveUpdateObject(this);
	b_activated=false;
}



#if defined(IXRAY_UNIT_TEST)
namespace
{
class CIslandObjectFixture final : public CPHObject
{
public:
	bool DisableInUpdate = false;
	dGeomID Geometry = dCreateSphere(nullptr, 1.f);
	dBodyID Body = dBodyCreate(nullptr);

	CIslandObjectFixture()
	{
		Island().AddBody(Body);
	}

	~CIslandObjectFixture() override
	{
		if (Body != nullptr)
		{
			IslandReinit();
			Island().RemoveBody(Body);
			dBodyDestroy(Body);
		}
		dGeomDestroy(Geometry);
		spatial_unregister();
	}

	dGeomID dSpacedGeom() override { return Geometry; }
	void get_spatial_params() override {}
	void Collide() override {}
	void spatial_move() override {}
	void PhDataUpdate(dReal step) override
	{
		if (DisableInUpdate)
			CPHObject::deactivate();
	}
	void PhTune(dReal step) override {}
	void InitContact(dContact* c, bool& do_collide, u16 material_idx_1, u16 material_idx_2) override {}
	u16 get_elements_number() override { return 0; }
	CPHSynchronize* get_element_sync(u16 element) override { return nullptr; }
#if defined(DEBUG) || defined(DEBUG_DRAW)
	IPhysicsShellHolder* ref_object() override { return nullptr; }
#endif
};

struct SPhysicsWorldRestore
{
	CPHWorld* Previous;
	~SPhysicsWorldRestore()
	{
		ph_world = Previous;
	}
};

class CUpdateCallbackFixture final : public IPHWorldUpdateCallbck
{
public:
	void update_step() override {}
	void phys_shell_relcase(CPhysicsShell* sh) override {}
};

struct SContactGroupFixture
{
	dJointGroupID Group = dJointGroupCreate(0);
	~SContactGroupFixture()
	{
		dJointGroupDestroy(Group);
	}
};
}

XRPHYSICS_API bool ValidateIslandTeardownForTest()
{
	CPHWorld World;
	SPhysicsWorldRestore Restore{ ph_world };
	ph_world = &World;
	CUpdateCallbackFixture Callback;
	IPHWorld* Interface = &World;
	Interface->set_update_callback(&Callback);
	SContactGroupFixture ContactGroup;
	World.ContactGroup = ContactGroup.Group;
	CIslandObjectFixture Sleeping;
	Sleeping.DisableInUpdate = true;
	Sleeping.activate();
	World.FrameStep(fixed_step);
	if (Sleeping.is_active() || World.Processing())
	{
		return false;
	}

	CIslandObjectFixture First;
	CIslandObjectFixture Second;
	First.activate();
	Second.activate();
	First.Island().Merge(&Second.Island());
	if (First.Island().nb != 2 || Second.Island().DActiveIsland() != &First.Island())
	{
		return false;
	}

	First.deactivate();
	First.Island().RemoveBody(First.Body);
	First.Body = nullptr;
	Second.deactivate();
	return First.Body == nullptr && First.Island().nb == 0 &&
		First.Island().DActiveIsland() == &First.Island() && Second.Island().DActiveIsland() == &Second.Island();
}
#endif
