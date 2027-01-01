#include "StdAfx.h"

#include "PHWorld.h"
#include "tri-colliderknoopc/dTriList.h"
#include "PhysicsCommon.h"
#include "../SoftBody.h"
#include "ExtendedGeom.h"
#include "dRayMotions.h"
#include "PHCollideValidator.h"
#include "../../xrEngine/GameMtlLib.h"

#include "params.h"
#include "../../xrServerEntities/PHSynchronize.h"
#include "../../xrServerEntities/PHNetState.h"
#include "GeometryBits.h"
#include "console_vars.h"
#include "../../xrEngine/device.h"
#include "../../xrEngine/defines.h"
#include "../../xrCore/Collision/xr_area.h"
#include "../../xrCore/FS_internal.h"
#include "../../xrEngine/LevelResources.h"
#include "../../xrEngine/LevelServices.h"

#ifdef DEBUG_DRAW
#	include "debug_output.h"
#	include "ContactOrigin.h"
#	include <optional>
#	include <cmath>
#	include "../../3rd-party/ode/ode/src/joint.h"

namespace ContactOrigin
{
	class StepTrace;
	static thread_local StepTrace* Active = nullptr;

	class StepTrace final : private xray::noncopyable
	{
		StepTrace* Previous = Active;
		dSolvedRowsObserver PreviousObserver = g_SolvedRowsObserver;
		xr_hash_map<const void*, u32> Ids;
		xr_hash_map<const void*, u32> Slots;

		static void Solved(const dxJoint* Joint, const dReal* Rows, int Count, dReal Dt, bool Quick)
		{
			const auto Found = Active->Slots.find(Joint);
			if (Found == Active->Slots.end() || Count < 1 || Count > 3)
			{
				return;
			}
			// Contact row 0 is normal; the remaining rows are friction axes.
			const float Normal = Rows[0] * Dt;
			const float Tangent = std::hypot(Count > 1 ? Rows[1] : 0.f, Count > 2 ? Rows[2] : 0.f) * Dt;
			if (std::isfinite(Normal) && std::isfinite(Tangent))
			{
				Active->Results[Found->second - 1] = {Normal, Tangent, Quick ? "quick" : "exact"};
			}
		}

	public:
		xr_vector<SContactImpulse> Results;
		xr_vector<std::pair<const IPhysicsShellHolder*, SRecoveryTrace>> Recoveries;

		StepTrace()
		{
			Active = this;
			g_SolvedRowsObserver = nullptr;
		}

		~StepTrace()
		{
			g_SolvedRowsObserver = PreviousObserver;
			Active = Previous;
		}

		u32 Id(const void* Key)
		{
			return Key ? Ids.try_emplace(Key, u32(Ids.size() + 1)).first->second : 0;
		}

		u32 Watch(const void* Joint)
		{
			const auto [It, Added] = Slots.try_emplace(Joint, u32(Results.size() + 1));
			if (Added)
			{
				Results.emplace_back();
			}
			g_SolvedRowsObserver = Solved;
			return It->second;
		}
	};

	void Recovery(const IPhysicsShellHolder* Owner, const SRecoveryTrace& Trace)
	{
		if (Active && Owner)
		{
			Active->Recoveries.emplace_back(Owner, Trace);
		}
	}

	void Identify(SContactOrigin& Origin, const void* Body, const void* Geometry, const void* Other, const void* Joint)
	{
		if (Active)
		{
			Origin.Body = Active->Id(Body);
			Origin.Geometry = Active->Id(Geometry);
			Origin.OtherBody = Active->Id(Other);
			Origin.SolveSlot = Joint ? Active->Watch(Joint) : 0;
		}
	}
}

void CPHContact::DebugRecovery(const IPhysicsShellHolder* Owner, xr_vector<SRecoveryTrace>& Output)
{
	Output.clear();
	if (const auto* Trace = ContactOrigin::Active)
	{
		for (const auto& [Object, Event] : Trace->Recoveries)
		{
			if (Object == Owner)
			{
				Output.push_back(Event);
			}
		}
	}
}

SContactImpulse CPHContact::DebugImpulse(u32 Slot)
{
	const auto* Trace = ContactOrigin::Active;
	return Trace && Slot && Slot <= Trace->Results.size() ? Trace->Results[Slot - 1] : SContactImpulse{};
}
#endif

//////////////CPHMesh///////////////////////////////////////////
CPHWorld *ph_world = nullptr;

IPHWorld* physics_world()
{
	SLevelServices* services = CurrentLevelServices();
	return services != nullptr && services->Physics != nullptr ? services->Physics : ph_world;
}

IPHWorld* GetCurrentPhysicsWorld()
{
	return ph_world;
}

void SetCurrentPhysicsWorld(IPHWorld* World)
{
	ph_world = static_cast<CPHWorld*>(World);
}

void  create_physics_world(bool mt, CObjectSpace* os, CObjectList* lo)
{
	CPHWorld* world = new CPHWorld();
	ph_world = world;
	if (SLevelServices* services = CurrentLevelServices())
		services->Physics = world;
	VERIFY(os);
	world->Create(mt, os, lo);
}

void  destroy_physics_world()
{
	CPHWorld* world = static_cast<CPHWorld*>(physics_world());
	if (world == nullptr)
		return;
	world->Destroy();
	if (SLevelServices* services = CurrentLevelServices(); services != nullptr && services->Physics == world)
		services->Physics = nullptr;
	if (ph_world == world)
		ph_world = nullptr;
	xr_delete(world);
}

void CleanupPhysicsGeometryClasses()
{
	dCloseODE();
	dCylinderClassUser = -1;
	dRayMotionsClassUser = -1;
	dTriListClass = -1;
}

CObjectSpace*  create_object_space()
{
	//CFileReader* fr = new CFileReader("ActorEditorLevel.cform");
	CObjectSpace* os = new CObjectSpace();
	g_SpatialSpace = new ISpatial_DB();
	g_SpatialSpacePhysic = new ISpatial_DB();
	os->Load(nullptr, "ActorEditorLevel", nullptr);
	//os->Load(fr, 0);

	return os;
}

CObjectSpace* mesh_create_object_space(const XRay::CForm::IFormat& CForm, CDB::build_callback build_callback)
{
	CObjectSpace* os = new CObjectSpace();
	g_SpatialSpace				= new ISpatial_DB	();
	g_SpatialSpacePhysic		= new ISpatial_DB	();
	os->Create(CForm, build_callback, nullptr, false);
	return os;
}

void  destroy_object_space(CObjectSpace* &os)
{
	xr_delete(os);
}

void CPHMesh ::Create(dSpaceID space, dWorldID world)
{
	Geom = dCreateTriList(space, 0, 0);
	CPHGeometryBits::init_geom(*this);
}

void CPHMesh::Destroy()
{
	dGeomDestroy(Geom);
}

///////////CPHWorld/////////////////////////////////////////////////////////

#ifdef DEBUG_DRAW
void CPHWorld::OnRender()
{
	debug_output().PH_DBG_Render();
}
#endif

static struct sempty_update_callback:
public IPHWorldUpdateCallbck
{
	virtual	void		update_step			() override {};
	virtual	void		phys_shell_relcase	(CPhysicsShell* sh) override {};
} empty_update_callback;

CPHWorld::CPHWorld() :
	m_update_callback(&empty_update_callback),
	m_default_contact_shotmark(0),
	m_default_character_contact_shotmark(0),
	m_object_space(0),
	m_level_objects(0)
{
	disable_count = 0;
	m_frame_time = 0.f;
	m_previous_frame_time = 0.f;
	b_frame_mark = false;
	m_steps_num = 0;
	m_steps_short_num = 0;
	m_frame_sum = 0.f;
	m_delay = 0;
	m_previous_delay = 0;
	m_reduce_delay = 0;
	m_update_delay_count = 0;
	b_world_freezed = false;
	b_processing = false;
	m_gravity = default_world_gravity;
	b_exist = false;

	r_spatial.reserve(128);
}

void CPHWorld::SetStep(float s)
{
	fixed_step		= s;
	world_cfm		= Cfm(Spring(base_cfm,base_erp,base_fixed_step), Damping(base_cfm,base_erp));
	world_erp		= Erp(Spring(base_cfm,base_erp,base_fixed_step), Damping(base_cfm,base_erp));
	world_spring	= 1.0f* Spring(world_cfm,world_erp);
	world_damping	= 1.0f* Damping(world_cfm,world_erp);

	// ODE stores these in dxWorld statics shared by every island, so the
	// values set in Create() stay at the startup step until they are refreshed
	// here. Without this a ph_frequency change keeps the old ERP/CFM and makes
	// every constraint (including the wheel hinge) too soft for the new step.
	dWorldSetERP(0, Erp(world_spring, world_damping));
	dWorldSetCFM(0, Cfm(world_spring, world_damping));

	if(ph_world&&ph_world->Exist())
	{
		float	frame_time					=	Device.fTimeDelta;
		u32		it_number					=	iFloor	(frame_time /fixed_step);
		frame_time							-=	it_number*fixed_step;
		ph_world->m_previous_frame_time		=	frame_time;
		ph_world->m_frame_time				=	frame_time;
	}
}
void CPHWorld::Create(bool mt, CObjectSpace* os, CObjectList* lo)
{
	LoadParams();
	dWorldID phWorld = 0;
	m_object_space = os;
	m_level_objects = lo;

	// A parallel (viewer sandbox) session's physics world is stepped by its
	// owner's tick on the primary thread; the global engine sequences belong to
	// the primary session and would step this world concurrently without the
	// session's context lent.
	if (!CurrentLevelIsParallel())
		Device.AddSeqFrame(this, mt);

#ifndef ODE_SLOW_SOLVER
	dWorldSetAutoEnableDepthSF1(phWorld, 100000000);
#endif
	ContactGroup = dJointGroupCreate(0);
	dWorldSetGravity(phWorld, 0, -Gravity(), 0);
	Mesh.Create(0, phWorld);

	dWorldSetERP(phWorld, Erp(world_spring, world_damping));
	dWorldSetCFM(phWorld, Cfm(world_spring, world_damping));

	disable_count = 0;
	m_motion_ray = dCreateRayMotions(0);
	phBoundaries.set(inl_ph_world().ObjectSpace().GetBoundingVolume());
	phBoundaries.y1 -= 30.f;
	CPHCollideValidator::Init();
	b_exist = true;

	StepNumIterations(phIterations);
	SetStep(ph_console::ph_step_time);
	Msg("* [physics] create world %p contact-group %p", this, ContactGroup);
}

/////////////////////////////////////////////////////////////////////////////

void CPHWorld::Destroy()
{
	SoftBodies::Shutdown();
	Msg("* [physics] destroy world %p global %p contact-group %p mesh %p ray %p", this, ph_world, ContactGroup, Mesh.GetGeom(), m_motion_ray);
	r_spatial.clear();

	Mesh.Destroy();
	Msg("* [physics] mesh destroyed %p", this);

#ifdef DEBUG
	debug_output().PH_DBG_Clear();
#endif
	dGeomDestroy(m_motion_ray);
	dJointGroupEmpty(ContactGroup);
	dJointGroupDestroy(ContactGroup);
	ContactGroup = nullptr;
	Msg("* [physics] contacts destroyed %p", this);

	ContactFeedbacks.clear();
	Msg("* [physics] feedback cleared %p", this);
	ContactEffectors.clear();
	Msg("* [physics] effectors cleared %p", this);

	// Geometry classes are shared by every level's world and are released by
	// clean_game_globals after all worlds have been destroyed.
	Device.RemoveSeqFrame( this );
	b_exist=false;
}

void CPHWorld::SetGravity(float g)
{
	m_gravity = g;
	dWorldID phWorld = 0;
	dWorldSetGravity(phWorld, 0, -m_gravity, 0);
}

void CPHWorld::OnFrame()
{
	PROF_EVENT("CPHWorld::OnFrame");
	FrameStep(Device.fTimeDelta);
}

//////////////////////////////////////////////////////////////////////////////
void CPHWorld::Step()
{
	PROF_EVENT("CPHWorld::Step");
#ifdef DEBUG
	debug_output().dbg_reused_queries_per_step()	=0			;
	debug_output().dbg_new_queries_per_step()		=0			;
#endif
	
	VERIFY(b_processing||IsFreezed());

	PH_OBJECT_I			i_object;
	PH_UPDATE_OBJECT_I	i_update_object;

	if(disable_count==0)
	{
		disable_count=worldDisablingParams.objects_params.L2frames;
		for(i_object=m_recently_disabled_objects.begin();m_recently_disabled_objects.end() != i_object;)
		{
			CPHObject* obj=(*i_object);
			obj->check_recently_deactivated();
			++i_object;
		}
	}
	if(!IsFreezed())
		--disable_count;

	++m_steps_num;
	++m_steps_short_num;
#ifdef DEBUG_DRAW
	std::optional<ContactOrigin::StepTrace> Trace;
	if (ph_console::CarCollisionDebug() || ContactOrigin::Active)
	{
		Trace.emplace();
	}
#endif
	Device.StatPhysics()->ph_collision.Begin	();


	// Contacts can wake sleeping supports. Build their contacts before solving the island.
	m_objects.ForEachGrowing([](CPHObject* Obj)
	{
#ifdef	DEBUG
		debug_output().DBG_ObjBeforeCollision(Obj);
#endif
		Obj->Collide();
#ifdef	DEBUG
		debug_output().DBG_ObjAfterCollision(Obj);
#endif
	});



	Device.StatPhysics()->ph_collision.End	();

#ifdef DEBUG
	for(i_object=m_objects.begin();m_objects.end() != i_object;)
	{
		CPHObject* obj=(*i_object);
		if( debug_output().ph_dbg_draw_mask().test(phDbgDrawEnabledAABBS) )
		debug_output().DBG_DrawPHObject(obj);
		++i_object;
	}
#endif

	for(i_object=m_objects.begin();m_objects.end() != i_object;)
	{	
		CPHObject* obj=(*i_object);
		++i_object;

#ifdef	DEBUG
		debug_output().DBG_ObjBeforePhTune( obj );
#endif

		obj->PhTune(fixed_step);

#ifdef	DEBUG
		debug_output().DBG_ObjeAfterPhTune( obj );
#endif

	}

	for(i_update_object=m_update_objects.begin();m_update_objects.end() != i_update_object;)
	{	CPHUpdateObject* obj=(*i_update_object);
		++i_update_object;
		obj->PhTune(fixed_step);
	}

	Device.StatPhysics()->ph_core.Begin		();

#ifdef DEBUG
	debug_output().dbg_bodies_num()=0;
	debug_output().dbg_joints_num()=0;
	debug_output().dbg_islands_num()=0;
#endif
//////////////////////////////////////////////////////////////////////
	VERIFY( m_update_callback );
	m_update_callback->update_step();

//////////////////////////////////////////////////////////////////////
	for(i_object=m_objects.begin();m_objects.end() != i_object;)
	{	
		CPHObject* obj=(*i_object);
		++i_object;
#ifdef DEBUG
		if(debug_output().ph_dbg_draw_mask().test(phDbgDrawObjectStatistics))
		{
			if(obj->Island().IsActive())
			{
				debug_output().dbg_islands_num()++;
				debug_output().dbg_joints_num()+=obj->Island().nj;
				debug_output().dbg_bodies_num()+=obj->Island().nb;
			}
		}
#endif

#ifdef	DEBUG
		debug_output().DBG_ObjBeforeStep( obj );
#endif
		obj->IslandStep(fixed_step);

#ifdef	DEBUG
		debug_output().DBG_ObjAfterStep( obj );
#endif
	}

	Device.StatPhysics()->ph_core.End		();



	for(i_object=m_objects.begin();m_objects.end() != i_object;)
	{
		CPHObject* obj=(*i_object);
		++i_object;
		obj->IslandReinit();

#ifdef	DEBUG
		debug_output().DBG_ObjBeforePhDataUpdate( obj );
#endif

		obj->PhDataUpdate(fixed_step);

#ifdef	DEBUG
		debug_output().DBG_ObjAfterPhDataUpdate( obj );
#endif

		obj->spatial_move();
	}

	for(i_update_object=m_update_objects.begin();m_update_objects.end() != i_update_object;)
	{	
		CPHUpdateObject* obj=*i_update_object;
		++i_update_object;
		obj->PhDataUpdate(fixed_step);
	}

#ifdef DEBUG
	debug_output().dbg_contacts_num()=ContactGroup->num;
#endif
	dJointGroupEmpty(ContactGroup);//this is to be called after PhDataUpdate!!!-the order is critical!!!
	ContactFeedbacks.empty();
	ContactEffectors.empty();
}

void CPHWorld::StepTouch()
{
	PROF_EVENT("CPHWorld::StepTouch");
	PH_OBJECT_I i_object;
	m_objects.ForEachGrowing([](CPHObject* Obj)
	{
		Obj->Collide();
	});

	for (i_object = m_objects.begin(); m_objects.end() != i_object;)
	{
		CPHObject* obj = (*i_object);
		++i_object;
		obj->Island().Enable();
	}

	for (i_object = m_objects.begin(); m_objects.end() != i_object;)
	{
		CPHObject* obj = (*i_object);
		++i_object;
		obj->IslandReinit();
		obj->spatial_move();
	}

	dJointGroupEmpty(ContactGroup);
	ContactFeedbacks.empty();
	ContactEffectors.empty();
}

u32 CPHWorld::CalcNumSteps(u32 dTime)
{
	if (dTime < m_frame_time * 1000)
		return 0;

	u32 res = iCeil((float(dTime) - m_frame_time * 1000) / (fixed_step * 1000));

	return res;
}

void CPHWorld::FrameStep(dReal step)
{
	if (IsFreezed())
		return;

	VERIFY(_valid(step));
	step *= phTimefactor;

	// compute contact joints and forces
	u32 it_number;
	float frame_time = m_frame_time;
	frame_time += step;

#ifdef DEBUG
	if (debug_output().ph_dbg_draw_mask().test(phDbgDrawObjectStatistics))
	{
		static float dbg_iterations = 0.f;
		dbg_iterations = dbg_iterations * 0.9f + step / fixed_step * 0.1f;
		b_processing = true;
		debug_output().DBG_OutText("phys steps per frame %2.1f", dbg_iterations);
		b_processing = false;
	}
#endif

	if (!(frame_time < fixed_step))
	{
		it_number = iFloor(frame_time / fixed_step);
		frame_time -= it_number * fixed_step;
		m_previous_frame_time = m_frame_time;
		m_frame_time = frame_time;
		b_frame_mark = !b_frame_mark;
	}
	else
	{
		m_frame_time = frame_time;
		return;
	}

#ifdef DEBUG 
	debug_output().DBG_DrawFrameStart();
	debug_output().DBG_DrawStatBeforeFrameStep();
#endif

	b_processing = true;

	if (ph_console::g_bDebugDumpPhysicsStep && it_number > 20)
		Msg("!!!TOO MANY PHYSICS STEPS PER FRAME = %d !!!", it_number);

	for (UINT i = 0; i < it_number; ++i)
		Step();

	b_processing = false;
#ifdef DEBUG
	debug_output().DBG_DrawStatAfterFrameStep();
#endif
}

void CPHWorld::AddObject(CPHObject* object)
{
	m_objects.PushBack(object);
}

void CPHWorld::AddRecentlyDisabled(CPHObject* object)
{
	m_recently_disabled_objects.PushBack(object);
}

void CPHWorld::RemoveFromRecentlyDisabled(CPHObject* i)
{
	m_recently_disabled_objects.Erase(i);
}

void CPHWorld::AddUpdateObject(CPHUpdateObject* object)
{
	m_update_objects.PushBack(object);
}

void CPHWorld::RemoveUpdateObject(CPHUpdateObject* i)
{
	m_update_objects.Erase(i);
	m_freezed_update_objects.Erase(i);
}

void CPHWorld::RemoveObject(CPHObject* i)
{
	m_objects.Erase(i);
	m_freezed_objects.Erase(i);
}

void CPHWorld::AddFreezedObject(CPHObject* obj)
{
	m_freezed_objects.PushBack(obj);
}

void CPHWorld::RemoveFreezedObject(CPHObject* i)
{
	m_freezed_objects.Erase(i);
}

void CPHWorld::Freeze()
{
	R_ASSERT2(!b_world_freezed, "already freezed!!!");
	m_freezed_objects.MoveItems(m_objects);

	for (CPHObject* Obj : m_freezed_objects)
		Obj->FreezeContent();

	m_freezed_update_objects.MoveItems(m_update_objects);

	b_world_freezed = true;
}

void CPHWorld::UnFreeze()
{
	R_ASSERT2(b_world_freezed, "is not freezed!!!");

	for (CPHObject* Obj : m_freezed_objects)
		Obj->UnFreezeContent();

	m_objects.MoveItems(m_freezed_objects);

	m_update_objects.MoveItems(m_freezed_update_objects);
	b_world_freezed = false;
}

bool CPHWorld::IsFreezed()
{
	return b_world_freezed;
}

void CPHWorld::CutVelocity(float l_limit, float a_limit)
{
	for (CPHObject* Obj : m_objects)
	{
		Obj->CutVelocity(l_limit, a_limit);
	}
}

void CPHWorld::NetRelcase(CPhysicsShell* s)
{
	VERIFY(m_update_callback);
	m_update_callback->phys_shell_relcase(s);
	PH_UPDATE_OBJECT_I	i_update_object;

	for (CPHUpdateObject* Obj : m_update_objects)
	{
		Obj->NetRelcase(s);
	}
}
#ifdef DEBUG
u16 CPHWorld::ObjectsNumber(bool UpdateOnly)
{
	return UpdateOnly ? m_update_objects.Count() : m_objects.Count();
}
#endif

void CPHWorld::GetState(V_PH_WORLD_STATE& state)
{
	state.clear();

	for (CPHObject* Obj : m_objects)
	{
		const u16 els = Obj->get_elements_number();
		for (u16 i = 0; els > i; ++i)
		{
			std::pair<CPHSynchronize*, SPHNetState> s;
			s.first = Obj->get_element_sync(i);
			s.first->get_State(s.second);
			state.push_back(s);
		}
	}
}

void CPHWorld::StepNumIterations(int num_it)
{
	dWorldSetQuickStepNumIterations(nullptr, num_it);
}
