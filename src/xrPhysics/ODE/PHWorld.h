#pragma once
#include "Physics.h"
#include "PHUpdateObject.h"
#include "BlockAllocator.h"
#include "PHContactBodyEffector.h"
#include "IPHWorld.h"
#include "physics_scripted.h"
#include "../../xrEngine/pure.h"
// refs
struct	SGameMtlPair;
struct	SPHNetState;
class	CPHSynchronize;
typedef  xr_vector<std::pair<CPHSynchronize*,SPHNetState> > V_PH_WORLD_STATE;
class CPHMesh {
	dGeomID Geom;
public:
	dGeomID GetGeom(){return Geom;}
	void Create(dSpaceID space, dWorldID world);
	void Destroy();
};

#define PHWORLD_SOUND_CACHE_SIZE 8

////////////////////////////////////////////////////////////////////////////
class	CObjectSpace;
class CPHOpcode;
class	CObjectList;

class CPHWorld	:	public	pureFrame,
					public	IPHWorld,
					public	cphysics_scripted,
					private xray::noncopyable
#ifdef DEBUG_DRAW
					, public pureRender
#endif
{
	double						m_start_time;
	u32							m_delay;
	u32							m_previous_delay;
	u32							m_reduce_delay;
	u32							m_update_delay_count;
	bool						b_world_freezed;
	bool						b_processing;
	bool						b_exist;
	static const u32			update_delay = 1;

	CPHMesh						Mesh;
	PH_OBJECT_STORAGE			m_objects;
	PH_OBJECT_STORAGE			m_freezed_objects;
	PH_OBJECT_STORAGE			m_recently_disabled_objects;
	PH_UPDATE_OBJECT_STORAGE	m_update_objects;
	PH_UPDATE_OBJECT_STORAGE	m_freezed_update_objects;
	dGeomID						m_motion_ray;

public:
	dJointGroupID				ContactGroup = nullptr;
	CBlockAllocator<dJointFeedback, 128> ContactFeedbacks;
	CBlockAllocator<CPHContactBodyEffector, 128> ContactEffectors;

private:
	IPHWorldUpdateCallbck*	m_update_callback;
	CObjectSpace*			m_object_space;
	xrCriticalSection m_opcodeLock;
	xr_vector<xr_shared_ptr<CPHOpcode>> m_opcode;
	u64 m_opcodeRevision = 0;
	CObjectList*			m_level_objects;

public:
	xr_vector<ISpatialShared>	r_spatial;
	u64							m_steps_num;

private:
	u16							m_steps_short_num;

public:
	double						m_frame_sum;
	dReal						m_previous_frame_time;
	bool						b_frame_mark;
	dReal						m_frame_time;
	float						m_update_time;
	u16							disable_count;
	float						m_gravity;

private:
	ContactCallbackFun*			m_default_contact_shotmark;
	ContactCallbackFun*			m_default_character_contact_shotmark;

public:
								CPHWorld						( )							;
	virtual	~CPHWorld						() override {}						;

IC	bool						Exist							()			{return b_exist ;}
	void						Create							(bool mt, CObjectSpace * os, CObjectList *lo);
	virtual	void						SetGravity						(float	g) override;
IC  virtual	float						Gravity							() override {return m_gravity;}
	void						AddObject						(CPHObject* object)			;
	void						AddUpdateObject					(CPHUpdateObject* object)	;
	void						AddRecentlyDisabled				(CPHObject* object)			;
	void						RemoveFromRecentlyDisabled		(CPHObject* i)				;
	void						RemoveObject					(CPHObject* i)				;
	void						RemoveUpdateObject				(CPHUpdateObject* i)		;
	dGeomID						GetMeshGeom						()							{return Mesh.GetGeom();}
IC	dGeomID						GetMotionRayGeom				()							{return m_motion_ray;}
	dJointGroupID				GetContactGroup					() const						{ return ContactGroup; }
	virtual	void						SetStep							( float s ) override;
	void						Destroy							()							;
IC	float						FrameTime						(bool frame_mark){return b_frame_mark==frame_mark ? m_frame_time :m_previous_frame_time;}
	
	void						FrameStep						(dReal step=0.025f)			;
	virtual	void						Step							() override;
	void						StepTouch						()							;
	void						CutVelocity						(float l_limit, float a_limit);
	void						GetState						(V_PH_WORLD_STATE& state)		;
	virtual	void 						Freeze							() override;
	virtual	void 						UnFreeze						() override;
	void						AddFreezedObject				(CPHObject* obj)			;
	void						RemoveFreezedObject				(CPHObject* i)				;
	bool 						IsFreezed						()							;
IC	virtual	bool						Processing						() override {return b_processing;}
	virtual	u32							CalcNumSteps					(u32 dTime) override;
#ifdef DEBUG
	virtual	u16							ObjectsNumber					(bool UpdateOnly = false) override;
#endif
IC	u16							StepsShortCnt					()							{return m_steps_short_num;}
	virtual	u64							&StepsNum						() override {return m_steps_num;}
	virtual	float						FrameTime						() override {return	m_frame_time;}
ContactCallbackFun				*default_contact_shotmark		()							{ return m_default_contact_shotmark; }
ContactCallbackFun				*default_character_contact_shotmark()						{ return m_default_character_contact_shotmark; }
	
	virtual	void						set_default_contact_shotmark	(ContactCallbackFun	*f) override {  m_default_contact_shotmark = f; }
	virtual	void						set_default_character_contact_shotmark(ContactCallbackFun	*f) override {  m_default_character_contact_shotmark = f; }
	void						NetRelcase						(CPhysicsShell* s)			;
	void QueryStaticBox(const Fvector& Center, const Fvector& Extents, xr_vector<CDB::RESULT>& Results);
	u64 QueryPhysicsStaticBox(const Fvector& Center, const Fvector& Extents, xr_vector<CDB::RESULT>& Results);
	CObjectSpace				&ObjectSpace					()							{ VERIFY( m_object_space ); return *m_object_space; }
	CObjectList					&LevelObjects					()							{ VERIFY( m_level_objects ); return *m_level_objects; }
	
#ifdef DEBUG_DRAW
	virtual	void 				OnRender						() override;
#endif
	virtual	void	_BCL		OnFrame							() override;
private:
	virtual	void						StepNumIterations				( int num_it ) override;
	virtual	iphysics_scripted			&get_scripted					() override { return *this; }
	virtual	void						set_update_callback				( IPHWorldUpdateCallbck* cb ) override
	{ VERIFY( cb ); m_update_callback	= cb; }
};

namespace PHWorldDetail
{
	class CFrozenWorldScope
	{
		CPHWorld* World = nullptr;
		bool WasFrozen = false;

	public:
		explicit CFrozenWorldScope(CPHWorld* world) : World(world)
		{
			if (World != nullptr && World->IsFreezed())
			{
				WasFrozen = true;
				World->UnFreeze();
			}
		}

		~CFrozenWorldScope()
		{
			if (WasFrozen && World->Exist())
				World->Freeze();
		}
	};
}

extern XRPHYSICS_API CPHWorld	*ph_world					;
IC CPHWorld&	inl_ph_world		()
{
	return *ph_world;
}
