#pragma once

#include "../../xrCore/Collision/ISpatial.h"
#include "PHItemList.h"
#include "PHIsland.h"
typedef u32	CLClassBits;
typedef u32	CLBits;
class ISpatial;

using qResultVec = xr_vector<ISpatialShared>;
using qResultIt = qResultVec::iterator;

class CPHObject;
class CPHUpdateObject;
class CPHMoveStorage;
class CPHSynchronize;

typedef void CollideCallback(CPHObject* obj1,CPHObject* obj2, dGeomID o1, dGeomID o2);
#if defined(DEBUG) || defined(DEBUG_DRAW)
class IPhysicsShellHolder;
#endif

class CPHObject:
	public ISpatialOwner
{
	friend class CSoftBody;
#if defined(DEBUG) || defined(DEBUG_DRAW)
	friend XRPHYSICS_API void PHObjectGetBounds(const CPHObject* Object, Fvector& AABB, Fvector& Center);
#endif
			Flags8	m_flags;

			enum{
					st_activated					=(1<<0),
					st_freezed						=(1<<1),
					st_dirty						=(1<<2),
					st_net_interpolation			=(1<<3),
					fl_ray_motions					=(1<<4),
					st_recently_deactivated			=(1<<5),
					// fully disables static + dynamic
					fl_collision_disable			=(1<<6),
					fl_collision_disable_dynamic    = (1 << 7)
				};

			CPHIsland			m_island;
			CLBits				m_collide_bits;
			u8					m_check_count;
			_flags<CLClassBits>	m_collide_class_bits;

public:
			DECLARE_PHLIST_ITEM(CPHObject)

			enum ECastType
			{
					tpNotDefinite,
					tpShell,
					tpCharacter,
					tpStaticShell
			};

				Fvector		AABB;
protected:

	virtual		dGeomID			dSpacedGeom						()								=0;
	virtual		void			get_spatial_params				()								=0;
	virtual	void			spatial_register				() override;
				void			SetRayMotions					()								{m_flags.set(fl_ray_motions,true);}
				void			UnsetRayMotions					()								{m_flags.set(fl_ray_motions,false);}

				void			SetPrefereExactIntegration		()								{m_island.SetPrefereExactIntegration();}
				void			UnSetPrefereExactIntegration	()								{m_island.UnSetPrefereExactIntegration();}
	IC			bool			IsPrefereExactIntegration		() const						{return m_island.IsPrefereExactIntegration();}
			

				CPHObject*		SelfPointer						()								{return this;}
public:
	IC			bool			IsRayMotion						()								{return m_flags.test(fl_ray_motions);}
				void			IslandReinit					()								{m_island.Unmerge();}
				void			IslandStep						(dReal step)					{m_island.Step(step);}
				void			MergeIsland						(CPHObject* obj)				{m_island.Merge(&obj->m_island);}
				CPHIsland&		Island							()								{return m_island;}
				dWorldID		DActiveWorld					()								{return m_island.DActiveWorld();}
				CPHIsland*		DActiveIsland					()								{return m_island.DActiveIsland();}
				dWorldID		DWorld							()								{return m_island.DWorld();}
	
	virtual		void			FreezeContent					()								;
	virtual		void			UnFreezeContent					()								;
	virtual		void 			EnableObject					(CPHObject* obj)				;
	virtual		bool			DoCollideObj					()								;
	virtual		bool			step_single						(dReal	step)					;
				void			reinit_single					()								;
				void			step_prediction					(float time)					;
				void			step							(float time)					;
	virtual 	void 			PhDataUpdate					(dReal	step)					=0;
	virtual 	void 			PhTune							(dReal	step)					=0;
	virtual	void 			spatial_move					() override;
	virtual 	void 			InitContact						(dContact* c,bool& do_collide,u16 /*material_idx_1*/,u16 /*material_idx_2*/)	=0;
	virtual		void			CutVelocity						(float l_limit,float a_limit)	{};						

				void 			Freeze							()								;
				void 			UnFreeze						()								;
	IC			bool			IsFreezed			()											{return !!(m_flags.test(st_freezed));}
	IC			bool			IsCollisionDisabled()	const									{return !!(m_flags.test(fl_collision_disable));}
				void			NetInterpolationON				()								{m_flags.set(st_net_interpolation,true);}
				void			NetInterpolationOFF				()								{m_flags.set(st_net_interpolation,false);}
				bool			NetInterpolation				()								{return !!(m_flags.test(st_net_interpolation));}
	virtual		u16				get_elements_number				()								= 0;
	virtual		CPHSynchronize	*get_element_sync				(u16 element)					= 0;		
	//virtual void StepFrameUpdate(dReal step)=0;


							CPHObject						()										;
			void			activate						()										;
		IC	bool			is_active						()	const								{return !!m_flags.test(st_activated)/*b_activated*/;}
			void			deactivate						()										;
			void			put_in_recently_deactivated		()										;
			void			remove_from_recently_deactivated()										;
			void			check_recently_deactivated		()										;
			void			collision_disable				()										;
			void			collision_enable				()										;
			void			collision_dynamic_enable();
			void			collision_dynamic_disable();
virtual		void			ClearRecentlyDeactivated		()										{;}		
virtual		void			Collide							()										;
virtual		void			CollideSelf						()										{;}
virtual		void			near_callback					(CPHObject* obj)						{;}
virtual		void			RMotionsQuery					(qResultVec	&res)						{;}
virtual		CPHMoveStorage*	MoveStorage						()										{return NULL;}
virtual		ECastType		CastType						(){return tpNotDefinite;}
virtual		void			vis_update_activate				()										{}
virtual		void			vis_update_deactivate			()										{}

#if defined(DEBUG) || defined(DEBUG_DRAW)
virtual		IPhysicsShellHolder	*ref_object					()										=0;
#endif

IC			CLBits&						collide_bits		()										{return m_collide_bits;}
IC			_flags<CLClassBits>&		collide_class_bits	()										{return m_collide_class_bits;}
IC			const CLBits&				collide_bits		()const 								{return m_collide_bits;}
IC			const _flags<CLClassBits>&	collide_class_bits 	()const 								{return m_collide_class_bits;}
			void			CollideDynamics					()										;
	virtual	CPHObject* dcast_CPHObject() override { return this; }
};

DEFINE_PHITEM_LIST(CPHObject,PH_OBJECT_STORAGE,PH_OBJECT_I)

#if defined(IXRAY_UNIT_TEST)
XRPHYSICS_API bool ValidateIslandTeardownForTest();
#endif
