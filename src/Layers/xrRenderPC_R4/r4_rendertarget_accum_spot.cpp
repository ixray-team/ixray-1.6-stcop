#include "stdafx.h"
#include "../xrRender/du_cone.h"
#include "../xrRender/CHudInitializer.h"

Fvector3 ps_ssfx_volumetric = { .0f, 1.0f, 3.0f }; // Force Volumetric, Vol Intensity, Vol Quality

Fmatrix CRenderTarget::GetSpotShadowTexelAdjust(const light& Light)
{
	const RHIViewport Viewport = GetSpotShadowSamplingViewport(Light);
	const float InvAtlasSize = 1.0f / float(RImplementation.o.smapsize);
	const float HalfExtent = Viewport.Width * 0.5f;
	const float Scale = HalfExtent * InvAtlasSize;
	const float OffsetX = (Viewport.TopLeftX + HalfExtent) * InvAtlasSize;
	const float OffsetY = (Viewport.TopLeftY + HalfExtent) * InvAtlasSize;

	// D3D11 maps NDC to viewport edges. Pixel centers already lie at half-integers.
	return {
		Scale,		0.0f,		0.0f,					0.0f,
		0.0f,		-Scale,		0.0f,					0.0f,
		0.0f,		0.0f,		ps_r2_ls_depth_scale,	0.0f,
		OffsetX,	OffsetY,	ps_r2_ls_depth_bias,	1.0f
	};
}

Fvector4 CRenderTarget::GetSpotShadowUvBounds(const Fmatrix& TexelAdjust)
{
	// The inner viewport leaves enough room for PCF taps on the tile border.
	const float HalfExtent = TexelAdjust._11;
	return {TexelAdjust._41 - HalfExtent, TexelAdjust._42 - HalfExtent,
		TexelAdjust._41 + HalfExtent, TexelAdjust._42 + HalfExtent};
}

void CRenderTarget::accum_spot(light* L, bool UseShadow)
{
	if (L == nullptr)
	{
		return;
	}

	PROF_EVENT("CRenderTarget::accum_spot")
	phase_accumulator();
	RImplementation.stats.l_visible++;

	// *** assume accumulator already setup ***
	// *****************************	Mask by stencil		*************************************
	ref_shader		shader;
	if(IRender_Light::OMNIPART == L->flags.type)
	{
		shader = L->s_point;
		if(!shader) {
			shader = s_accum_point;
		}
	}
	else 
	{
		shader = L->s_spot;
		if(!shader) {
			shader = s_accum_spot;
		}
	}

	CHudInitializer initalizer(false, true);

	if(L->flags.bHudMode) 
	{
		initalizer.SetHudMode();
	}

	bool	bIntersect = false; //enable_scissor(L);
	{
		// setup xform
		RCache.set_xform_world(L->m_xform);
		RCache.set_xform_view(Device.mView);
		RCache.set_xform_project(SceneDepth::Projection(Device.mProject));
		bIntersect = enable_scissor(L);
		enable_dbt_bounds(L);

		// *** similar to "Carmack's reverse", but assumes convex, non intersecting objects,
		// *** thus can cope without stencil clear with 127 lights
		// *** in practice, 'cause we "clear" it back to 0x1 it usually allows us to > 200 lights :)
		//	Done in blender!
		//RCache.set_ColorWriteEnable		(false);
		RCache.set_Element(s_accum_mask->E[SE_MASK_SPOT]);		// masker

		// backfaces: if (stencil>=1 && zfail)			stencil = light_id
		GRHI->StateManager->SetCullMode(ERHI_CULLMODE::FRONT);
		RCache.set_Stencil(true, D3DCMP_LESSEQUAL, dwLightMarkerID, 0x01, 0xff, D3DSTENCILOP_KEEP, D3DSTENCILOP_KEEP, D3DSTENCILOP_REPLACE);
		draw_volume(L);

		// frontfaces: if (stencil>=light_id && zfail)	stencil = 0x1
		GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);
		RCache.set_Stencil(true, D3DCMP_LESSEQUAL, 0x01, 0xff, 0xff, D3DSTENCILOP_KEEP, D3DSTENCILOP_KEEP, D3DSTENCILOP_REPLACE);
		draw_volume(L);
	}

	// nv-stencil recompression
	if(RImplementation.o.nvstencil)	u_stencil_optimize();

	// *****************************	Minimize overdraw	*************************************
	// Select shader (front or back-faces), *** back, if intersect near plane
	RCache.set_ColorWriteEnable();
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::FRONT);

	// 2D texgens 
	Fmatrix			m_Texgen;			u_compute_texgen_screen(m_Texgen);
	Fmatrix			m_Texgen_J;			u_compute_texgen_jitter(m_Texgen_J);

	// Shadow xform (+texture adjustment matrix)
	Fmatrix			m_Shadow, m_Lmap;
	const Fmatrix ShadowTexelAdjust = GetSpotShadowTexelAdjust(*L);
	{
		const auto* Shadow = UseShadow && L->flags.bShadow ? RImplementation.GetSpotShadowGraph(*L) : nullptr;

		// compute xforms
		Fmatrix			xf_world;		xf_world.invert(Device.mView);
		Fmatrix			xf_view = L->X.S.view;
		Fmatrix			xf_project;		xf_project.mul(ShadowTexelAdjust, Shadow ? Shadow->Projection : L->X.S.project);
		m_Shadow.mul(Shadow ? Shadow->View : xf_view, xf_world);
		m_Shadow.mulA_44(xf_project);

		// Keep the light cookie in its own texture space.
		const float LightmapOffset = 0.5f + 0.5f / float(RImplementation.o.smapsize);
		const Fmatrix LightmapTexelAdjust = {
			0.5f,			0.0f,			0.0f,					0.0f,
			0.0f,			-0.5f,			0.0f,					0.0f,
			0.0f,			0.0f,			ps_r2_ls_depth_scale,	0.0f,
			LightmapOffset,	LightmapOffset,	ps_r2_ls_depth_bias,	1.0f
		};

		// compute xforms
		xf_project.mul(LightmapTexelAdjust, L->X.S.project);
		m_Lmap.mul(xf_view, xf_world);
		m_Lmap.mulA_44(xf_project);
	}

	// Common constants
	Fvector		L_dir, L_clr, L_pos;	float L_spec;
	L_clr.set(L->color.r, L->color.g, L->color.b);
	L_clr.mul(L->get_LOD());
	L_spec = u_diffuse2s(L_clr);
	Device.mView.transform_tiny(L_pos, L->position);
	Device.mView.transform_dir(L_dir, L->direction);
	L_dir.normalize();

	// Draw volume with projective texgen
	{
		// Select shader
		u32 _id = 0;

		if (UseShadow && L->flags.bShadow)
		{
			bool bFullSize = (L->X.S.size == RImplementation.o.smapsize);
			if (L->X.S.transluent)	_id = SE_L_TRANSLUENT;
			else if (bFullSize)	_id = SE_L_FULLSIZE;
			else _id = SE_L_NORMAL;
		}
		else
		{
			_id = SE_L_UNSHADOWED;
			m_Shadow = m_Lmap;
		}

		RCache.set_Element(shader->E[_id]);
		GRHI->StateManager->SetCullMode(ERHI_CULLMODE::FRONT);

		// Constants
		//float	att_R = L->range * .95f;
		float	att_R = L->range;
		float	att_factor = 1.f / (att_R * att_R);
		RCache.set_c("Ldynamic_pos", L_pos.x, L_pos.y, L_pos.z, att_factor);
		RCache.set_c("Ldynamic_color", L_clr.x, L_clr.y, L_clr.z, L_spec);
		RCache.set_c("m_texgen", m_Texgen);
		RCache.set_c("m_texgen_J", m_Texgen_J);
		RCache.set_c("m_shadow", m_Shadow);
		if (UseShadow && L->flags.bShadow)
		{
			RCache.set_c("m_shadow_tile", GetSpotShadowUvBounds(ShadowTexelAdjust));
		}
		RCache.set_c("Ldynamic_hud", (int)L->flags.bHudMode);
		if (L->IsBeamEnabled())
		{
			const LightBeamParams& Beam = L->Beam;
			const float CoreSize = std::max(Beam.CoreSize, 1e-3f);
			const float BeamSize = std::max(Beam.BeamSize, 1e-3f);
			const float BeamInner = BeamSize * (1.0f - clampr(Beam.EdgeSoftness, 0.0f, 1.0f));
			const float InvRingWidth = 1.0f / std::max(BeamSize * 0.07f, 1e-3f);
			RCache.set_c("Ldynamic_beam_shape", CoreSize, BeamSize, BeamInner, Beam.SpillLevel);
			RCache.set_c("Ldynamic_beam_tone", Beam.CoreGain, Beam.RingLevel, Beam.Intensity * g_FlashlightBeamBrightness, clampr(Beam.EdgeWarmth, 0.0f, 1.0f));
			const float BeamHalfCone = L->cone * 0.5f;
			const float BeamHalfProjection = std::min(L->cone + deg2rad(5.0f), PI * 0.98f) * 0.5f;
			const float BeamEdgeRadius = std::tan(BeamHalfCone) / std::tan(BeamHalfProjection) * std::cos(PI / 16.0f) * 0.97f;
			RCache.set_c("Ldynamic_beam_range", Beam.ReferenceDistance * Beam.ReferenceDistance, Beam.NearBoostMax, InvRingWidth, 1.0f / std::max(BeamEdgeRadius, 1e-3f));
		}
		else
		{
			RCache.set_c("Ldynamic_beam_range", 0.0f, 0.0f, 0.0f, 0.0f);
		}
		RCache.set_ca("m_lmap", 0, m_Lmap._11, m_Lmap._21, m_Lmap._31, m_Lmap._41);
		RCache.set_ca("m_lmap", 1, m_Lmap._12, m_Lmap._22, m_Lmap._32, m_Lmap._42);
		RCache.set_c("m_lmap_w", m_Lmap._14, m_Lmap._24, m_Lmap._34, m_Lmap._44);

		RCache.set_Stencil(true, D3DCMP_LESSEQUAL, dwLightMarkerID, 0xff, 0x00);
		draw_volume(L);
	}

	RCache.set_Scissor(0);
	increment_light_marker();

	u_DBT_disable();

	if(L->flags.bHudMode)
	{
		initalizer.SetDefaultMode();
	}
}

void CRenderTarget::accum_volumetric(light* L)
{
	if (L == nullptr)
	{
		return;
	}

	if(!L->flags.bVolumetric) return;
	PROF_EVENT("CRenderTarget::accum_volumetric")
	phase_vol_accumulator();

	ref_shader			shader;

	shader = L->s_volumetric;
	if(!shader) {
		shader = s_accum_volume;
	}

	// *** assume accumulator setted up ***
	// *****************************	Mask by stencil		*************************************
	bool	bIntersect = false; //enable_scissor(L);
	{
		// setup xform
		RCache.set_xform_world(L->m_xform);
		RCache.set_xform_view(Device.mView);
		RCache.set_xform_project(SceneDepth::Projection(Device.mProject));
		bIntersect = enable_scissor(L);
	}

	RCache.set_ColorWriteEnable();
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);		// back

	// 2D texgens 
	Fmatrix			m_Texgen;			u_compute_texgen_screen(m_Texgen);
	Fmatrix			m_Texgen_J;			u_compute_texgen_jitter(m_Texgen_J);

	// Shadow xform (+texture adjustment matrix)
	Fmatrix			m_Shadow, m_Lmap;
	Fmatrix			mFrustumSrc;
	CFrustum		ClipFrustum;
	{
		const Fmatrix ShadowTexelAdjust = GetSpotShadowTexelAdjust(*L);
		const auto* Shadow = RImplementation.GetSpotShadowGraph(*L);

		// compute xforms
		Fmatrix			xf_world;		xf_world.invert(Device.mView);
		Fmatrix			xf_view = L->X.S.view;
		Fmatrix			xf_project;		xf_project.mul(ShadowTexelAdjust, Shadow ? Shadow->Projection : L->X.S.project);
		m_Shadow.mul(Shadow ? Shadow->View : xf_view, xf_world);
		m_Shadow.mulA_44(xf_project);

		// Keep the light cookie in its own texture space.
		const float LightmapOffset = 0.5f + 0.5f / float(RImplementation.o.smapsize);
		const Fmatrix LightmapTexelAdjust = {
			0.5f,			0.0f,			0.0f,					0.0f,
			0.0f,			-0.5f,			0.0f,					0.0f,
			0.0f,			0.0f,			ps_r2_ls_depth_scale,	0.0f,
			LightmapOffset,	LightmapOffset,	ps_r2_ls_depth_bias,	1.0f
		};

		// compute xforms
		xf_project.mul(LightmapTexelAdjust, L->X.S.project);
		m_Lmap.mul(xf_view, xf_world);
		m_Lmap.mulA_44(xf_project);

		// Compute light frustum in world space
		mFrustumSrc.mul(L->X.S.project, xf_view);
		ClipFrustum.CreateFromMatrix(mFrustumSrc, FRUSTUM_P_ALL);
		//	Adjust frustum far plane
		//	4 - far, 5 - near
		ClipFrustum.planes[4].d -= (ClipFrustum.planes[4].d + ClipFrustum.planes[5].d) * (1 - L->m_volumetric_distance);
	}

	//	Calculate camera space AABB
	//	Adjust AABB according to the adjusted distance for the light volume
	float	ScaledRadius = L->SpatialComponent->sphere.R * L->m_volumetric_distance;
	Fvector	rr = Fvector().set(ScaledRadius, ScaledRadius, ScaledRadius);
	Fvector pt = L->SpatialComponent->sphere.P;
	pt.sub(L->position);
	pt.mul(L->m_volumetric_distance);
	pt.add(L->position);

	//	Don't adjust AABB

	Device.mView.transform(pt);
	Fbox aabb;
	aabb.setb(pt, rr);

	// Common constants
	float		fQuality = L->m_volumetric_quality;
	int			iNumSlises = (int)(VOLUMETRIC_SLICES * fQuality);
	//			min 10 surfaces
	iNumSlises = std::max(10, iNumSlises);
	//	Adjust slice intensity
	fQuality = ((float)iNumSlises) / VOLUMETRIC_SLICES;
	Fvector		L_dir, L_clr, L_pos;	float L_spec;
	L_clr.set(L->color.r, L->color.g, L->color.b);
	L_clr.mul(L->m_volumetric_intensity * ps_r2_volumetric_lights_intensity);
	L_clr.mul(L->m_volumetric_distance);
	L_clr.mul(1 / fQuality);
	L_clr.mul(L->get_LOD());
	L_spec = u_diffuse2s(L_clr);
	Device.mView.transform_tiny(L_pos, L->position);
	Device.mView.transform_dir(L_dir, L->direction);
	L_dir.normalize();

	// Draw volume with projective texgen
	{
		RCache.set_Element(shader->E[0]);

		// Constants
		float	att_R = L->m_volumetric_distance * L->range;// *.95f;
		float	att_factor = 1.f / (att_R * att_R);
		RCache.set_c("Ldynamic_pos", L_pos.x, L_pos.y, L_pos.z, att_factor);
		RCache.set_c("Ldynamic_color", L_clr.x, L_clr.y, L_clr.z, L_spec);
		RCache.set_c("m_texgen", m_Texgen);
		RCache.set_c("m_texgen_J", m_Texgen_J);
		RCache.set_c("m_shadow", m_Shadow);
		RCache.set_ca("m_lmap", 0, m_Lmap._11, m_Lmap._21, m_Lmap._31, m_Lmap._41);
		RCache.set_ca("m_lmap", 1, m_Lmap._12, m_Lmap._22, m_Lmap._32, m_Lmap._42);
		RCache.set_c("vMinBounds", aabb.x1, aabb.y1, aabb.z1, 0);
		//	Increase camera-space aabb z size to compensate decrease of slices number
		RCache.set_c("vMaxBounds", aabb.x2, aabb.y2, aabb.z1 + (aabb.z2 - aabb.z1) / fQuality, 0);

		//	Set up user clip planes
		{
			static shared_str	strFrustumClipPlane("FrustumClipPlane");
			//	TODO: DX10: Check if it's equivalent to the previouse code.

			//	Transform frustum to clip space
			Fmatrix PlaneTransform;
			PlaneTransform.transpose(Device.mInvFullTransform);

			const bool Reversed = SceneDepth::Reversed();
			for (int Index = 0; Index < 6; ++Index)
			{
				const auto& Plane = ClipFrustum.planes[Index];
				Fvector4 ClipPlane;
				ClipPlane.set(Plane.n.x, Plane.n.y, Plane.n.z, Plane.d);
				Fvector4 TransformedPlane;
				PlaneTransform.transform(TransformedPlane, ClipPlane);
				if (Reversed)
				{
					// The CPU inverse is forward-Z. Substitute z = w - z in the clip plane equation.
					TransformedPlane.w += TransformedPlane.z;
					TransformedPlane.z = -TransformedPlane.z;
				}
				TransformedPlane.mul(-1.0f);
				RCache.set_ca(strFrustumClipPlane, Index, TransformedPlane);
			}
		}

		RCache.set_ColorWriteEnable(D3DCOLORWRITEENABLE_RED | D3DCOLORWRITEENABLE_GREEN | D3DCOLORWRITEENABLE_BLUE);

		RCache.set_Geometry(g_accum_volumetric);
		//	Igor: no need to do it per sub-sample. Plain AA will go just fine.
		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, 0, VOLUMETRIC_SLICES * 4, 0, VOLUMETRIC_SLICES * 2);
		RCache.set_ColorWriteEnable();
	}

	RCache.set_Scissor(0);
}

void CRenderTarget::accum_volumetric_lv(light* L)
{
	//LV: Point lights will be fixed later... I hope
	if (L == nullptr)
		return;

	if (!L->flags.bVolumetric || (ps_ssfx_volumetric.x > 0 && ps_ssfx_volumetric.y > 0))
	{
		return;
	}

	GPU_EVENT(accum_volumetric_lv);

	phase_vol_accumulator();

	//Set XFORMs, we gonna transform our geometry in VS
	L->xform_calc();
	RCache.set_xform_world(L->m_xform);
	RCache.set_xform_view(Device.mView);
	RCache.set_xform_project(SceneDepth::Projection(Device.mProject));

	//Shadow xform (+texture adjustment matrix)
	Fmatrix m_Shadow, m_Lmap;
	Fvector4 ShadowTile;
	{
		const Fmatrix ShadowTexelAdjust = GetSpotShadowTexelAdjust(*L);
		const auto* Shadow = RImplementation.GetSpotShadowGraph(*L);
		ShadowTile = GetSpotShadowUvBounds(ShadowTexelAdjust);

		//Compute xforms
		Fmatrix xf_world;
		xf_world.invert(Device.mView);
		Fmatrix xf_view = L->X.S.view;
		Fmatrix xf_project;
		xf_project.mul(ShadowTexelAdjust, Shadow ? Shadow->Projection : L->X.S.project);

		m_Shadow.set(Shadow ? Shadow->View : xf_view);
		m_Shadow.mulA_44(xf_project);
	}

	//Light direction (spot), color, and position. All in world space
	Fvector L_dir, L_clr, L_pos;
	L_clr.set(L->color.r, L->color.g, L->color.b);
	L_clr.mul(std::max(ps_ssfx_volumetric.y, L->m_volumetric_intensity) * ps_r2_volumetric_lights_intensity);
	L_clr.mul(L->m_volumetric_distance);
	L_clr.mul(L->get_LOD());

	L_pos.set(L->position);
	L_dir.set(L->direction);
	L_dir.normalize();

	//Attenuation
	float att_R = L->m_volumetric_distance * L->range * .95f;
	float att_factor = 1.f / (att_R * att_R);

	//Set the shader
	RCache.set_Element(s_combine->E[3]);
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::FRONT);
	RCache.set_Stencil(false);

	RCache.set_ColorWriteEnable();
	//Set constants
	RCache.set_c("Ldynamic_pos", L_pos.x, L_pos.y, L_pos.z, att_factor);
	RCache.set_c("Ldynamic_dir", L_dir.x, L_dir.y, L_dir.z, -cos(L->cone * 0.5));
	RCache.set_c("Ldynamic_color", L_clr.x, L_clr.y, L_clr.z, L->get_LOD());

	RCache.set_c("m_shadow", m_Shadow);
	RCache.set_c("m_shadow_tile", ShadowTile);

	//Render, no IB/VB - geometry in VS
	draw_volume(L);
}
