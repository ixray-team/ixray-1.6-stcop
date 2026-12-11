#include "stdafx.h"
#include "../xrCore/Collision/ISpatial.h"
#include "IRenderable.h"
#include "ICollidable.h"

IRenderable::IRenderable()
{
	ISpatialOwner::spatial_create(g_SpatialSpace, this, ESPATIAL_TYPE::RENDERABLE);

	renderable.xform.identity			();
	renderable.visual					= nullptr;
	renderable.pROS						= nullptr;
	renderable.pROS_Allowed				= true;
}

extern ENGINE_API xr_atomic_bool g_bRendering; 
IRenderable::~IRenderable()
{
	VERIFY								(!g_bRendering); 
	Render->model_Delete				(renderable.visual);
	if (renderable.pROS)				Render->ros_destroy					(renderable.pROS);
	renderable.visual					= nullptr;
	renderable.pROS						= nullptr;
}

void IRenderable::CollectShadowVisuals(const ShadowVisualSink& Submit)
{
	if (renderable.visual)
	{
		Submit(renderable.visual, renderable.xform);
	}
}

IRender_ObjectSpecific*				IRenderable::renderable_ROS				()	
{
	if (0==renderable.pROS && renderable.pROS_Allowed)		renderable.pROS	= Render->ros_create(this);
	return renderable.pROS	;
}
