#include "stdafx.h"
#include "IGame_Level.h"

#include "xr_object.h"
#include "../xrCore/Collision/xr_area.h"
#include "Render.h"
#include "xrLevel.h"
//#include "fbasicvisual.h"
#include "../Include/xrRender/RenderVisual.h"
#include "../Include/xrRender/Kinematics.h"

#include "x_ray.h"
#include "GameFont.h"

#include "xr_collide_form.h"

CObjectList::Objects& CObjectList::get_crows()
{
	const bool RenderOwner = std::this_thread::get_id() == m_owner_thread_id;
	return m_crows[RenderOwner ? 0 : 1];
}

inline void CObjectList::o_crow		(CObject*	O)
{
	Objects& crows				= get_crows();
	VERIFY						( std::find(crows.begin(),crows.end(),O) == crows.end() );
	crows.push_back				( O );

	O->dwFrame_AsCrow			= Device.dwFrame;
}

void CObject::OnRainCollide(Fvector rainCollisionPosition)
{
	return;
}

void CObject::MakeMeCrow			()
{
	if ( Props.crow )
		return;

	if ( !processing_enabled() )
		return;

	u32 const device_frame_id		= Device.dwFrame;
	u32 const object_frame_id		= dwFrame_AsCrow;
	if (
			(u32)Platform::AtomicCompareExchange(
				(long*)&dwFrame_AsCrow,
				object_frame_id,
				device_frame_id
			) == device_frame_id
		)
		return;

	VERIFY							( dwFrame_AsCrow == device_frame_id );

	Props.crow						= 1;
	g_pGameLevel->Objects.o_crow	(this);
}

bool CObject::IsFocused() const
{
	return g_pGameLevel->CurrentEntity() == this;
}

bool CObject::IsMyCamera() const
{
	return g_pGameLevel->CurrentViewEntity() == this;
}

bool CObject::isLocalPlayer() const
{
	return g_pGameLevel->CurrentControlEntity() == this;
}

void CObject::cName_set			(shared_str N)
{ 
	NameObject	=	N; 
}
void CObject::cNameSect_set		(shared_str N)
{ 
	NameSection	=	N; 
}
//#include "SkeletonCustom.h"
void CObject::cNameVisual_set	(shared_str N)
{ 
	// check if equal
	if (*N && *NameVisual)
		if (N==NameVisual)		return;

	auto* Previous = renderable.visual;
	auto* OldBones = PKinematics(Previous);
	IRenderVisual* Next = nullptr;
	if (*N && N[0])
	{
		NameVisual = N;
		Next = Render->model_Create(*N);
	}
	else
	{
		NameVisual = 0;
	}

	{
		// Finish any running callback before changing the owner's visual.
		// The new skeleton is still private until the binding is complete.
		IKinematics::CallbackGuard Guard(OldBones);
		if (auto* NewBones = PKinematics(Next))
		{
			NewBones->SetParentObjectId(ID());
			if (OldBones)
			{
				NewBones->Callback(OldBones->GetUpdateCallback(), OldBones->GetUpdateCallbackParam());
				NewBones->SetWorldPoseCallbacks(OldBones->GetWorldPoseCallbacks());
			}
		}
		if (OldBones)
		{
			if (Guard.OwnsLock())
			{
				OldBones->Callback(nullptr, nullptr);
			}
			OldBones->SetParentObjectId(ALife::_OBJECT_ID(-1));
		}
		renderable.visual = Next;
	}

	if (Previous)
	{
		::Render->model_Delete(Previous);
	}
	OnChangeVisual();
}

// flagging
void CObject::processing_activate()
{
	Props.bActiveCounter++;
	if (0 == (Props.bActiveCounter - 1))
	{
		g_pGameLevel->Objects.o_activate(this);
	}
}

void CObject::processing_deactivate()
{
	if (Props.bActiveCounter == 0)
	{
		return;
	}

	Props.bActiveCounter--;

	if (0 == Props.bActiveCounter)
	{
		g_pGameLevel->Objects.o_sleep(this);
	}
}

void CObject::setEnabled(bool _enabled)
{
	if (Props.bDestroy) return;
	if (_enabled)
	{
		Props.bEnabled = 1;	
		if (collidable.model)
			SpatialComponent->type |= ESPATIAL_TYPE::COLLIDEABLE;
	}
	else
	{
		Props.bEnabled = 0;
		SpatialComponent->type &= ~ESPATIAL_TYPE::COLLIDEABLE;
	}
}

void CObject::setVisible(bool _visible, bool _visibleshadow)
{
	if (Props.bDestroy) return;
	if (_visible)
	{ // Parent should control object visibility itself (??????)
		Props.bVisible = 1;
		if (renderable.visual)
			SpatialComponent->type |= ESPATIAL_TYPE::RENDERABLE;
	}
	else
	{
		Props.bVisible = 0;
		SpatialComponent->type &= ~ESPATIAL_TYPE::RENDERABLE;
	}
	if (_visibleshadow)
		SpatialComponent->type |= ESPATIAL_TYPE::RENDERABLESHADOW;
	else
		SpatialComponent->type &= ~ESPATIAL_TYPE::RENDERABLESHADOW;
}

//void	CObject::Center					(Fvector& C)	const	{ VERIFY2(renderable.visual,*cName()); renderable.xform.transform_tiny(C,renderable.visual->vis.sphere.P);	}
void	CObject::Center					(Fvector& C)	const	{ VERIFY2(renderable.visual,*cName()); renderable.xform.transform_tiny(C,renderable.visual->getVisData().sphere.P);	}
//float	CObject::Radius					()				const	{ VERIFY2(renderable.visual,*cName()); return renderable.visual->vis.sphere.R;								}
float	CObject::Radius					()				const	{ VERIFY2(renderable.visual,*cName()); return renderable.visual->getVisData().sphere.R;								}
//const	Fbox&	CObject::BoundingBox	()				const	{ VERIFY2(renderable.visual,*cName()); return renderable.visual->vis.box;									}
const	Fbox&	CObject::BoundingBox	()				const	{ VERIFY2(renderable.visual,*cName()); return renderable.visual->getVisData().box;									}

//----------------------------------------------------------------------
// Class	: CXR_Object
// Purpose	:
//----------------------------------------------------------------------
CObject::CObject() :
	dwFrame_AsCrow (u32(-1))
{
	// Transform
	Props.storage				= 0;

	Parent						= nullptr;

	NameObject					= nullptr;
	NameSection					= nullptr;
	NameVisual					= nullptr;

#ifdef DEBUG
	dbg_update_shedule			= u32(-1)/2;
	dbg_update_cl				= u32(-1)/2;
#endif
}

CObject::~CObject				( )
{
	cNameVisual_set				( 0 );
	cName_set					( 0 );
	cNameSect_set				( 0 );
}

void CObject::Load				(const char* section )
{
	// Name
	R_ASSERT					(section);
	cName_set					(section);
	cNameSect_set				(section);
	
	// Visual and light-track
	if (pSettings->line_exist(section,"visual")){
		string_path					tmp;
		xr_strcpy					(tmp, pSettings->r_string(section,"visual"));
		if(strext(tmp)) 
			*strext(tmp)			=0;
		xr_strlwr					(tmp);

		cNameVisual_set				(tmp);
	}
	setVisible					(false);

	SpatialComponent->ssa_dyn_factor = READ_IF_EXISTS(pSettings, r_float, section, "ssa_dyn_factor", ISpatial::DefaultSsaDynFactor);// минимальный размер на экране при котором объект еще будет виден
	SpatialComponent->ssa_d_cam = READ_IF_EXISTS(pSettings, r_float, section, "ssa_d_cam", ISpatial::DefaultSsaDCam);//дистанция в совокупности с fov на которой еще видно объект
}

bool CObject::net_Spawn			(CSE_Abstract* data)
{
	PositionStack.clear			();

	VERIFY(_valid(renderable.xform));

	if (0==Visual() && pSettings->line_exist( cNameSect(), "visual" ) )
		cNameVisual_set			(pSettings->r_string( cNameSect(), "visual" ) );

	if (0==collidable.model) 	{
		if (pSettings->line_exist(cNameSect(),"cform")) {
			VERIFY3				(*NameVisual, "Model isn't assigned for object, but cform requisted",*cName());
			collidable.model	= new CCF_Skeleton	(this);
		}
	}

	VERIFY(SpatialComponent->space);

	spatial_register			();

	if (register_schedule())
		shedule_register		();

	// reinitialize flags
	processing_activate			();
	setDestroy					(false);

	MakeMeCrow					();

	return true					;
}

void CObject::net_Destroy()
{
	VERIFY(getDestroy());

	std::erase_if(g_pGameLevel->scheduled_tasks, [&](const IGame_Level::ScheduledCallbackItem& item)
	{
		return item.item_ptr == this;
	});

	PositionStack.clear();
	xr_delete(collidable.model);

	if (register_schedule())
	{
		shedule_unregister();
	}

	spatial_unregister();
	processing_deactivate();
	cNameVisual_set(0);
}

//////////////////////////////////////////////////////////////////////////
const	float	base_spu_epsP		= 0.05f;
const	float	base_spu_epsR		= 0.05f;
void	CObject::spatial_update		(float eps_P, float eps_R)
{
	if (Props.bDestroy) return;
	//
	bool	bUpdate=false;
	if (PositionStack.empty())
	{
		// Empty
		bUpdate							= true;
		PositionStack.push_back			(SavedPosition());
		PositionStack.back().dwTime		= Device.dwTimeGlobal;
		PositionStack.back().vPosition	= Position();
	} else {
		if (PositionStack.back().vPosition.similar(Position(),eps_P))
		{
			// Just update time
			PositionStack.back().dwTime		= Device.dwTimeGlobal;
		} else {
			// Register _new_ record
			bUpdate							= true;
			if (PositionStack.size()<4)		{
				PositionStack.push_back			(SavedPosition());
			} else {
				PositionStack[0]				= PositionStack[1];
				PositionStack[1]				= PositionStack[2];
				PositionStack[2]				= PositionStack[3];
			}
			PositionStack.back().dwTime		= Device.dwTimeGlobal;
			PositionStack.back().vPosition	= Position();
		}
	}

	if (bUpdate)
	{
		spatial_move();
	} 
	else
	{
		if (SpatialComponent->node_ptr)
		{	// Object registered!
			if (!fsimilar(Radius(), SpatialComponent->sphere.R,eps_R))
				spatial_move();
			else
			{
				Fvector C;
				Center(C);
				if (!C.similar(SpatialComponent->sphere.P,eps_P))
					spatial_move();
			}
			// else nothing to do :_)
		}
	}
}

// Updates
void CObject::UpdateCL			()
{
	// consistency check
#ifdef DEBUG
	VERIFY2(_valid(renderable.xform),*cName());

	if (Device.dwFrame==dbg_update_cl)
		Debug.fatal	(DEBUG_INFO,"'UpdateCL' called twice per frame for %s",*cName());

	dbg_update_cl	= Device.dwFrame;

	if (Parent && SpatialComponent->node_ptr)
		Debug.fatal	(DEBUG_INFO,"Object %s has parent but is still registered inside spatial DB",*cName());

	if ((0==collidable.model)&&(SpatialComponent->type&ESPATIAL_TYPE::COLLIDEABLE)!=ESPATIAL_TYPE::NONE)
		Debug.fatal	(DEBUG_INFO,"Object %s registered as 'collidable' but has no collidable model",*cName());
#endif

	spatial_update				(base_spu_epsP*5,base_spu_epsR*5);

	// crow
	if (Parent == g_pGameLevel->CurrentViewEntity())										
		MakeMeCrow	();
	else if (AlwaysTheCrow())																
		MakeMeCrow	();
	else
	{
		float dist = Device.vCameraPosition.distance_to_sqr(Position());
		if (dist < CROW_RADIUS*CROW_RADIUS)	
			MakeMeCrow	();
		else 
		if( (Visual() && Visual()->getVisData().hom_frame+2 > Device.dwFrame) && (dist < CROW_RADIUS2*CROW_RADIUS2) )
			MakeMeCrow	();
	}
		
	if (register_schedule())
		f_optimize_dist = H_Parent() ? 200.0f : shedule_Scale_Base();
}

void CObject::shedule_Update	( u32 T )
{
	// consistency check
	// Msg						("-SUB-:[%x][%s] CObject::shedule_Update",dynamic_cast<void*>(this),*cName());
	ISheduled::shedule_Update	(T);
	spatial_update				(base_spu_epsP*1,base_spu_epsR*1);

	// Always make me crow on shedule-update 
	// Makes sure that update-cl called at least with freq of shedule-update
	MakeMeCrow					();	
	/*
	if (AlwaysTheCrow())																	MakeMeCrow	();
	else if (Device.vCameraPosition.distance_to_sqr(Position()) < CROW_RADIUS*CROW_RADIUS)	MakeMeCrow	();
	*/
}

void CObject::spatial_register()
{
	Center(SpatialComponent->sphere.P);
	SpatialComponent->sphere.R = Radius();
	ISpatialOwner::spatial_register();
}

void CObject::spatial_unregister()
{
	ISpatialOwner::spatial_unregister();
}

void CObject::spatial_move()
{
	if (Props.bDestroy) return;
	Center(SpatialComponent->sphere.P);
	SpatialComponent->sphere.R = Radius();
	ISpatialOwner::spatial_move();
}

CObject::SavedPosition CObject::ps_Element(u32 ID) const
{
	VERIFY(ID<ps_Size());
	return PositionStack[ID];
}

void CObject::renderable_Render	()
{
	MakeMeCrow	();
}

#include "IGame_Persistent.h"

CObject* CObject::H_SetParent	(CObject* new_parent, bool just_before_destroy)
{
	if (new_parent==Parent)	return new_parent;

	CObject* old_parent	= Parent; 
	
	VERIFY2((new_parent==0)||(old_parent==0),"Before set parent - execute H_SetParent(0)");

	// if (Parent) Parent->H_ChildRemove	(this);
	if (0==old_parent)	OnH_B_Chield		();	// before attach
	else				OnH_B_Independent	(just_before_destroy); // before detach
	if (new_parent)		spatial_unregister	();
	else				spatial_register	();
	Parent				= new_parent;
	if (0==old_parent)	OnH_A_Chield		();	// after attach
	else				OnH_A_Independent	(); // after detach
	// if (Parent)	Parent->H_ChildAdd		(this);
	MakeMeCrow			();
	return				old_parent;
}

void CObject::OnH_A_Chield		()
{
}
void CObject::OnH_B_Chield		()
{
	setVisible	(false);
}
void CObject::OnH_A_Independent	()
{
	setVisible	(true);
}

void CObject::OnH_B_Independent	(bool just_before_destroy)
{
}

void CObject::setDestroy			(bool _destroy)
{
	if (_destroy == (bool)Props.bDestroy)
		return;

	Props.bDestroy	= _destroy?1:0;
	if (_destroy)
	{
		g_pGameLevel->Objects.register_object_to_destroy	(this);
#ifdef DEBUG
		extern bool debug_destroy;
		if(debug_destroy)
			Msg("cl setDestroy [%d][%d]",ID(),Device.dwFrame);
#endif
#ifdef MP_LOGGING
		Msg("cl setDestroy [%d][%d]",ID(),Device.dwFrame);
#endif //#ifdef MP_LOGGING
	}else
		VERIFY		(!g_pGameLevel->Objects.registered_object_to_destroy(this));
}

Fvector CObject::get_new_local_point_on_mesh	( u16& bone_id ) const
{
	bone_id				= u16(-1);
	return				Fvector().random_dir().mul(.7f);
}

Fvector CObject::get_last_local_point_on_mesh	( Fvector const& local_point, u16 const bone_id ) const
{
	VERIFY				( bone_id == u16(-1) );

	Fvector				result;
	// Fetch data
	Fmatrix				mE;
	const Fmatrix&		M = XFORM();
	const Fbox&			B = CFORM()->getBBox();

	// Build OBB + Ellipse and X-form point
	Fvector				c,r;
	Fmatrix				T,mR,mS;
	B.getcenter			(c);
	B.getradius			(r);
	T.translate			(c);
	mR.mul_43			(M,T);
	mS.scale			(r);
	mE.mul_43			(mR,mS); 
	mE.transform_tiny	(result,local_point);

	return				result;
}

float CObject::shedule_Scale()
{
	return f_optimize_dist / 200.f;
}

float CObject::shedule_Scale_Base()
{
	if (Device.dwTimeGlobal > u_optimize_time)
	{
		u_optimize_time = Device.dwTimeGlobal + Random.randI(66, 120);
		return std::max(0.0f, Position().distance_to(Device.vCameraPosition) - Radius());
	}

	return f_optimize_dist;
}
