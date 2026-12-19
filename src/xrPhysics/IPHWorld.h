#pragma once
#include "PhysicsExternalCommon.h"
#include "iphysics_scripted.h"
#include "../xrCore/Collision/xrCDB.h"

namespace XRay::CForm
{
	class IFormat;
}

class CPhysicsShell;
class IPHWorldUpdateCallbck
{
public:
	virtual	void		update_step			()					= 0;
	virtual	void		phys_shell_relcase	(CPhysicsShell* sh)	= 0;
protected:
	virtual ~IPHWorldUpdateCallbck() {}
};

class IPHWorld:
	public iphysics_scripted_class
{
	public:
	virtual	~IPHWorld						() override {}
	virtual  float						Gravity							()									= 0;
	virtual  void						SetGravity						( float	g )							= 0;
	virtual  bool						Processing						()									= 0;
	virtual  u32						CalcNumSteps					(u32 dTime)							= 0;
	virtual  u64						&StepsNum						()									= 0;

	virtual  float						FrameTime						()									= 0;
	virtual  void 						Freeze							()									= 0;
	virtual  void 						UnFreeze						()									= 0;
	virtual  bool						IsFreezed						()									= 0;
	virtual  void						Step							()									= 0;
	virtual  void						SetStep							( float s )							= 0;
	virtual  void						StepNumIterations				( int num_it )						= 0;
	virtual  void						set_default_contact_shotmark	(ContactCallbackFun	*f)				= 0;
	virtual  void						set_default_character_contact_shotmark(ContactCallbackFun	*f)		= 0;
	virtual  void						set_update_callback				( IPHWorldUpdateCallbck* cb)		= 0;
	// One frame of stepping; the engine calls it through seqFrame, a parallel viewer session directly.
	virtual  void						OnFrame							()									= 0;
#ifdef DEBUG
	virtual  u16						ObjectsNumber					(bool UpdateOnly = false)			= 0;
	virtual  void 						OnRender						()									= 0;
#endif

};

extern "C" XRPHYSICS_API	IPHWorld *			physics_world();
// The backend's own current world, without the level services lookup of physics_world().
// Viewer sessions lend their world through it for a scope.
XRPHYSICS_API	IPHWorld*			GetCurrentPhysicsWorld();
XRPHYSICS_API	void				SetCurrentPhysicsWorld(IPHWorld* World);
// Releases the backend's global collision classes when xrGame unloads.
XRPHYSICS_API	void				CleanupPhysicsGeometryClasses();
class CObjectSpace;
class CObjectList;
class CRenderDeviceBase;
extern "C" XRPHYSICS_API	void				create_physics_world( bool mt, CObjectSpace* os, CObjectList *lo);
extern "C" XRPHYSICS_API	void				destroy_physics_world();
extern "C" XRPHYSICS_API	CObjectSpace*		create_object_space();
XRPHYSICS_API	CObjectSpace*		mesh_create_object_space(const XRay::CForm::IFormat& CForm, CDB::build_callback build_callback);
extern "C" XRPHYSICS_API	void				destroy_object_space(CObjectSpace* &os);
