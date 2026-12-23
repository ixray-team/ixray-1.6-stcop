#include "stdafx.h"
#include "light.h"

constexpr u32 delay_small_min = 1;
constexpr u32 delay_small_max = 3;
constexpr u32 delay_large_min = 10;
constexpr u32 delay_large_max = 20;
constexpr u32 cullfragments = 4;

bool light::SkipVisibilityQuery(float Distance) const
{
	float safe_area = Device.fViewportNear;
	{
		float a0 = deg2rad(Device.fFOV * Device.fASPECT / 2.f);
		float a1 = deg2rad(Device.fFOV / 2.f);
		float x0 = Device.fViewportNear / std::cos(a0);
		float x1 = Device.fViewportNear / std::cos(a1);
		float c = _sqrt(x0 * x0 + x1 * x1);
		safe_area = std::max(std::max(Device.fViewportNear, std::max(x0, x1)), c);
	}

	bool skiptest = false;
	if (ps_r2_ls_flags.test(R2FLAG_EXP_DONT_TEST_UNSHADOWED) && !flags.bShadow)
	{
		skiptest = true;
	}
	if (ps_r2_ls_flags.test(R2FLAG_EXP_DONT_TEST_SHADOWED) && flags.bShadow)
	{
		skiptest = true;
	}

	return skiptest || Distance <= (SpatialComponent->sphere.R * 1.01f + safe_area + (SpatialComponent->sphere.R * 0.1f));
}

#if RENDER == R_R4
bool light::IsVisibleWithoutQuery() const
{
	if (!flags.bOccq || flags.bHudMode)
	{
		return true;
	}
	if (Device.dwFrame < vis.frame2test)
	{
		return !vis.pending && vis.visible;
	}
	return SkipVisibilityQuery(Device.vCameraPosition.distance_to(SpatialComponent->sphere.P));
}
#endif

void light::vis_prepare()
{
	const u32 Frame = Device.dwFrame;
	if (Frame < vis.frame2test)
	{
		return;
	}

	vis.distance = Device.vCameraPosition.distance_to(SpatialComponent->sphere.P);
	if (SkipVisibilityQuery(vis.distance))
	{
		// small error
		vis.visible = true;
		vis.pending = false;
		vis.frame2test = Frame + ::Random.randI(delay_small_min, delay_small_max);
		return;
	}

	// testing
	vis.pending = true;
	RCache.set_xform_world(m_xform);
	vis.query_order = RImplementation.occq_begin(vis.query_id);

	//	Hack: Igor. Light is visible if it's frutum is visible. (Only for volumetric)
	//	Hope it won't slow down too much since there's not too much volumetric lights
	//	TODO: sort for performance improvement if this technique hurts
	if ((flags.type == IRender_Light::SPOT) && flags.bShadow && flags.bVolumetric)
	{
		RCache.set_Stencil(false);
	}
	else
	{
		RCache.set_Stencil(true, D3DCMP_LESSEQUAL, 0x01, 0xff, 0x00);
	}
	RImplementation.Target->draw_volume(this);
	RImplementation.occq_end(vis.query_id);
}

void	light::vis_update			()
{
	PROF_EVENT("vis_update");
	//	. not pending	->>> return (early out)
	//	. test-result:	visible:
	//		. shedule for 'large' interval
	//	. test-result:	invisible:
	//		. shedule for 'next-frame' interval

	if (!vis.pending)	return;

	u32	frame			= Device.dwFrame;

#if RENDER == R_R4
	const auto fragments = RImplementation.HWOCC.GetLightResult(vis.query_id);
#else
	const auto fragments = RImplementation.occq_get(vis.query_id);
#endif

	//Log					("",fragments);
	vis.visible			= (fragments > cullfragments);
	vis.pending			= false;
	if (vis.visible)	
	{
		vis.frame2test	=	frame	+ ::Random.randI(delay_large_min,delay_large_max);
		//	TODO: DX10: Remove this pessimisation
		//vis.frame2test	=	frame	+ 1;
	} 
	else 
	{
		vis.frame2test	=	frame	+ 1; 
	}
}
