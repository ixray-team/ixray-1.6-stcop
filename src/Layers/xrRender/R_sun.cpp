#include "stdafx.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/IRenderable.h"

#include "FBasicVisual.h"
#include "R_sun_support.h"

#include <DirectXMath.h>

using namespace DirectX;

constexpr float tweak_COP_initial_offs = 1200.0f;
 
//////////////////////////////////////////////////////////////////////////
// tables to calculate view-frustum bounds in world space
// note: D3D uses [0..1] range for Z
static Fvector3		corners [8]			= {
	{ -1, -1,  0 },		{ -1, -1, +1},
	{ -1, +1, +1 },		{ -1, +1,  0},
	{ +1, +1, +1 },		{ +1, +1,  0},
	{ +1, -1, +1},		{ +1, -1,  0}
};

static int			facetable[6][4]		= {
	{ 6, 7, 5, 4 },		{ 1, 0, 7, 6 },
	{ 1, 2, 3, 0 },		{ 3, 2, 4, 5 },		
	// near and far planes
	{ 0, 3, 5, 7 },		{  1, 6, 4, 2 },
};

Fvector3		wform	(Fmatrix& m, Fvector3 const& v)
{
	Fvector4	r;
	r.x			= v.x*m._11 + v.y*m._21 + v.z*m._31 + m._41;
	r.y			= v.x*m._12 + v.y*m._22 + v.z*m._32 + m._42;
	r.z			= v.x*m._13 + v.y*m._23 + v.z*m._33 + m._43;
	r.w			= v.x*m._14 + v.y*m._24 + v.z*m._34 + m._44;
	// VERIFY		(r.w>0.f);
	float invW = 1.0f/r.w;
	Fvector3	r3 = { r.x*invW, r.y*invW, r.z*invW };
	return		r3;
}

bool CRenderTarget::PrepareSunHOM()
{
	if (SunHOMPrepared)
	{
		return SunHOMTriangleCount != 0;
	}

	SunHOMPrepared = true;
	const auto Vertices = RImplementation.HOM.GetOccluderVertices();
	const auto Triangles = RImplementation.HOM.GetOccluderTriangles();
	if (Triangles.empty() || Triangles.size() > u32(-1) / (3 * sizeof(Fvector)))
	{
		return false;
	}

	xr_vector<Fvector> Positions;
	Positions.reserve(Triangles.size() * 3);
	for (const auto& Triangle : Triangles)
	{
		for (const u32 Index : Triangle.verts)
		{
			Positions.push_back(Vertices[Index]);
		}
	}

	if (!RHIUtils::CreateVertexBuffer(&SunHOMVertices, Positions.data(), static_cast<u32>(Positions.size() * sizeof(Fvector))))
	{
		Msg("! Failed to create the HOM vertex buffer for sun shadows");
		return false;
	}

	SunHOMGeometry.create(D3DFVF_XYZ, SunHOMVertices, nullptr);
	SunHOMTriangleCount = static_cast<u32>(Triangles.size());
	return true;
}

void CRenderTarget::RenderSunHOM()
{
	GPU_EVENT(SUN_HOM);
	RCache.set_Element(s_occq->E[3]);
	RCache.set_Geometry(SunHOMGeometry);
#ifndef USE_DX11
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
#endif
	RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, SunHOMTriangleCount);
#ifndef USE_DX11
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);
#endif
}

void CRenderTarget::ReleaseSunHOM()
{
	SunHOMGeometry.destroy();
	_RELEASE(SunHOMVertices);
	SunHOMTriangleCount = 0;
	SunHOMPrepared = false;
}

void CRender::init_cacades()
{
	u32 cascade_count = 3;
	m_sun_cascades.resize(cascade_count);

	float fBias = -0.0000025f;

	m_sun_cascades[0].reset_chain = true;
	m_sun_cascades[0].size = 15;
	m_sun_cascades[0].bias = m_sun_cascades[0].size*fBias;

	m_sun_cascades[1].size = 40;
	m_sun_cascades[1].bias = m_sun_cascades[1].size*fBias;

 	m_sun_cascades[2].size = 160;
 	m_sun_cascades[2].bias = m_sun_cascades[2].size*fBias;
#ifdef USE_DX11
	ResetSunShadowCache();
#endif
}

#ifdef USE_DX11
void CRender::ResetSunShadowCache()
{
	for (sun::cascade& Cascade : m_sun_cascades)
	{
		Cascade.IsValid = false;
		Cascade.xform.identity();
		Cascade.CaptureDepthRange = 0;
		Cascade.CaptureBias = 0;
		Cascade.CaptureFrame = 0;
	}
	for (sun::CascadePreparation& Prepared : PreparedSunCascades)
	{
		Prepared.PrepareMilliseconds = 0;
		Prepared.RenderMilliseconds = 0;
	}
	NextSunCascade = 0;
	LastSunUpdateFrame = u32(-1);
	SunUpdateCount = 0;
	SunUpdatedMask = 0;
	IsSunCacheInitialized = false;
}

int CRender::GetSunShadowCacheMode() const
{
	return Device.IsEditorMode() || o.sunstatic ? 0 : g_SunShadowCacheMode;
}

u32 CRender::GetSunCascadePlacement(u32 Index) const
{
	u32 Placement = ps_r2_ls_flags.test(R2FLAG_SUN_DETAILS) ? 1 : 0;
	Placement |= ps_r2_ls_flags_ext.test(RFLAG_SUN_HOM) ? 16 : 0;
	Placement |= psDeviceFlags.test(rsDrawStatic) ? 64 : 0;
	Placement |= psDeviceFlags.test(rsDrawDynamic) ? 128 : 0;
	if (Index == 2)
	{
		Placement |= Target->need_to_render_sunshafts() ? 2 : 0;
		Placement |= o.offscreen_reflecitons ? 4 : 0;
		Placement |= psDeviceFlags.test(rsClearBB) ? 8 : 0;
	}
	return Placement;
}

u32 CRender::StaleSunCascadeMask(const Fvector& Direction) const
{
	const bool HasGap = LastSunUpdateFrame != u32(-1) && Device.dwFrame - LastSunUpdateFrame > 1;
	const bool CameraChanged = IsSunCacheInitialized && (
		LastSunCameraPosition.distance_to_sqr(Device.vCameraPosition) > _sqr(5.f) ||
		LastSunCameraDirection.dotproduct(Device.vCameraDirection) < 0.5f ||
		!fsimilar(LastSunCameraFov, Device.fFOV) || !fsimilar(LastSunCameraAspect, Device.fASPECT));
	u32 Mask = 0;
	for (u32 Index = 0; Index < m_sun_cascades.size(); ++Index)
	{
		const auto& Cascade = m_sun_cascades[Index];
		const float Size = Index == 2 && psDeviceFlags.test(rsClearBB) ? 1000.f : Cascade.size;
		if (!Cascade.IsValid || HasGap || CameraChanged || Cascade.CaptureMapSize != o.smapsize || Cascade.CaptureSize != Size ||
			Cascade.CapturePlacement != GetSunCascadePlacement(Index) || !(Cascade.CaptureDirection.dotproduct(Direction) >= 0.994f))
		{
			Mask |= 1u << Index;
		}
	}
	return Mask;
}

void CRender::BeginSunShadowFrame()
{
	const int Mode = GetSunShadowCacheMode();
	if (Mode != LastSunCacheMode)
	{
		ResetSunShadowCache();
		LastSunCacheMode = Mode;
	}

	const auto* Sun = static_cast<const light*>(Lights.sun_adapted._get());
	if (Mode > 0 && Sun)
	{
		Fvector Direction = Sun->direction;
		Direction.normalize_safe();
		const u32 Stale = StaleSunCascadeMask(Direction);
		for (u32 Index = 0; Index < m_sun_cascades.size(); ++Index)
		{
			if (Stale & (1u << Index))
			{
				m_sun_cascades[Index].IsValid = false;
			}
		}

		// Reflections can sample the previous captures before the sun pass.
		RCache.set_Constants(nullptr);
	}
}

void CRender::GetSunShadowConstants(u32 Index, Fmatrix& Transform, Fvector4& Capture, Fvector4& Warp) const
{
	Transform.identity();
	Capture.set(0, 0, 0, 0);
	Warp.set(0, 0, 0, 0);
	if (Index >= m_sun_cascades.size())
	{
		return;
	}
	const sun::cascade& Cascade = m_sun_cascades[Index];
	const float Bias = Cascade.IsValid ? Cascade.CaptureBias : Cascade.bias;
	Fmatrix Adjust{0.5f, 0, 0, 0, 0, -0.5f, 0, 0, 0, 0, 1, 0, 0.5f, 0.5f, Bias, 1};
	Transform.mul(Adjust, Cascade.xform);
	Capture.set(Cascade.CaptureDirection.x, Cascade.CaptureDirection.y, Cascade.CaptureDirection.z, Cascade.IsValid ? Cascade.CaptureDepthRange : 0.f);
	Warp.w = Bias;
	const light* Sun = (light*)Lights.sun_adapted._get();
	if (GetSunShadowCacheMode() == 2 && Cascade.IsValid && Sun)
	{
		Fvector Direction = Sun->direction;
		Direction.normalize_safe();
		const float Cosine = Cascade.CaptureDirection.dotproduct(Direction);
		Fvector Difference;
		Difference.sub(Direction, Cascade.CaptureDirection);
		if (Cosine >= 0.994f && Difference.square_magnitude() > 1e-12f)
		{
			Direction.mul(-1.f / Cosine).add(Cascade.CaptureDirection);
			Warp.set(Direction.x, Direction.y, Direction.z, Cascade.CaptureBias);
		}
	}
}

void CRender::DumpSunShadowCache() const
{
	Msg("* sun shadow cache: mode=%d updates=%u last_frame=%u rendered_mask=%u next=%u", GetSunShadowCacheMode(), SunUpdateCount, LastSunUpdateFrame, SunUpdatedMask, NextSunCascade + 1);
	for (u32 Index = 0; Index < m_sun_cascades.size(); ++Index)
	{
		const sun::cascade& Cascade = m_sun_cascades[Index];
		const sun::CascadePreparation& Prepared = PreparedSunCascades[Index];
		Msg("* sun cascade %u: valid=%d capture_frame=%u age=%u prepare_cpu=%.3fms render_cpu=%.3fms", Index + 1, Cascade.IsValid, Cascade.CaptureFrame, Device.dwFrame - Cascade.CaptureFrame, Prepared.PrepareMilliseconds, Prepared.RenderMilliseconds);
	}
}

#endif

static void PrepareSunCascadeView(u32 Index, sun::CascadePreparation& Prepared, xr_vector<sun::cascade>& Cascades,
	const Fvector& SunPosition, const Fvector& SunDirection);

static void PrepareSunCascade(u32 Index, sun::CascadePreparation& Prepared)
{
	const auto* Sun = static_cast<const light*>(RImplementation.Lights.sun_adapted._get());
	PrepareSunCascadeView(Index, Prepared, RImplementation.m_sun_cascades, Sun->position, Sun->direction);
}

#if RENDER == R_R4
void CRender::QueueCameraSunShadows()
{
	const auto* Sun = static_cast<const light*>(Lights.sun_adapted._get());
	const auto& Env = *g_pGamePersistent->Environment().CurrentEnv;
	const float Intensity = u_diffuse2s(Env.sun_color.x * ps_r2_sun_lumscale, Env.sun_color.y * ps_r2_sun_lumscale, Env.sun_color.z * ps_r2_sun_lumscale);
	if (!Sun || !pOutdoorSector || o.sunstatic || Intensity <= EPS || !_valid(Device.mView) || !_valid(Device.mProject) ||
		!_valid(Env.sun_dir) || Env.sun_dir.square_magnitude() < EPS_S)
	{
		return;
	}
	Fvector OD, OP, AD, AP;
	Lights.GetSunPoses(OD, OP, AD, AP);
	const bool UseOriginal = !EngineExternal().ShadowOfChernobylMode();
	Fvector Direction;
	Direction.normalize(UseOriginal ? OD : AD);
	Fvector Position = Sun->position.similar(AP, EPS) ? Sun->position : AP;
	if (UseOriginal && !Position.similar(OP, EPS))
	{
		Position = OP;
	}
	auto Cascades = m_sun_cascades;
	if (ps_r_sun_shafts && Env.m_fSunShaftsIntensity * Intensity > EPS)
	{
		Cascades.back().reset_chain = true;
	}
	const int Mode = GetSunShadowCacheMode();
	const u32 Needed = !Mode || Mode != LastSunCacheMode || !IsSunCacheInitialized ?
		(1u << Cascades.size()) - 1 : StaleSunCascadeMask(Direction) | (1u << NextSunCascade);
	for (u32 Index = 0; (Needed >> Index) != 0; ++Index)
	{
		sun::CascadePreparation Prepared;
		PrepareSunCascadeView(Index, Prepared, Cascades, Position, Direction);
		if (Needed & (1u << Index))
		{
			ShadowSubspaces.Add(*this, pOutdoorSector, Prepared.Transform, Prepared.CullPosition, false, true);
		}
	}
}
#endif

void CRender::render_sun_cascades()
{
#ifdef USE_DX11
	const auto* Sun = static_cast<const light*>(Lights.sun_adapted._get());
	if (!Sun || !_valid(Sun->direction) || Sun->direction.square_magnitude() < 1e-6f ||
		!_valid(Device.mView) || !_valid(Device.mProject) || !_valid(Device.vCameraPosition) || !_valid(Device.vCameraDirection))
	{
		ResetSunShadowCache();
		return;
	}
#endif

	bool b_need_to_render_sunshafts = RImplementation.Target->need_to_render_sunshafts();
	bool last_cascade_chain_mode = m_sun_cascades.back().reset_chain;

	if (psDeviceFlags.test(rsClearBB))
	{
		m_sun_cascades[2].size = 1000.0f;
		b_need_to_render_sunshafts = true;
	}

#ifdef USE_DX11
//	b_need_to_render_sunshafts |= !!RImplementation.o.offscreen_reflecitons;
#endif

	if (b_need_to_render_sunshafts)
	{
		m_sun_cascades[m_sun_cascades.size() - 1].reset_chain = true;
	}

#ifndef USE_DX11
	for (u32 i = 0; i < m_sun_cascades.size(); ++i)
	{
		render_sun_cascade(i);
	}
#else
	RHIViewport viewport =
	{
		0.f, 0.f, (float)RImplementation.o.smapsize, (float)RImplementation.o.smapsize, 0.f, 1.f
	};

	const bool IsCached = GetSunShadowCacheMode() > 0;
	if (!IsCached || !IsSunCacheInitialized || LastSunUpdateFrame != Device.dwFrame)
	{
		GRHI->SetViewport(viewport);
		for (u32 Index = 0; Index < m_sun_cascades.size(); ++Index)
		{
			PreparedSunCascades[Index].RenderMilliseconds = 0.f;
			// Placement rays are chained even when a depth slice is reused.
			PrepareSunCascade(Index, PreparedSunCascades[Index]);
		}

		const bool ShouldRenderAll = !IsCached || !IsSunCacheInitialized;
		SunUpdatedMask = 0;
		for (u32 Index = 0; Index < m_sun_cascades.size(); ++Index)
		{
			if (ShouldRenderAll || !m_sun_cascades[Index].IsValid || Index == NextSunCascade)
			{
				const auto& Prepared = PreparedSunCascades[Index];
				ShadowSubspaces.Add(*this, pOutdoorSector, Prepared.Transform, Prepared.CullPosition, false);
				SunUpdatedMask |= 1u << Index;
			}
		}
		ShadowSubspaces.Dispatch();
		for (u32 Index = 0; Index < m_sun_cascades.size(); ++Index)
		{
			if (SunUpdatedMask & (1u << Index))
			{
				render_sun_cascade(Index);
			}
		}
		NextSunCascade = ShouldRenderAll ? 0 : (NextSunCascade + 1) % static_cast<u32>(m_sun_cascades.size());
		IsSunCacheInitialized = true;
		LastSunUpdateFrame = Device.dwFrame;
		LastSunCameraPosition = Device.vCameraPosition;
		LastSunCameraDirection = Device.vCameraDirection;
		LastSunCameraFov = Device.fFOV;
		LastSunCameraAspect = Device.fASPECT;
		++SunUpdateCount;
	}

	RCache.set_Constants(nullptr);
	RCache.set_xform_world(Fidentity);
	RCache.set_xform_view(Device.mView);
	RCache.set_xform_project(Device.mProject);

	viewport.Width = (float)RCache.get_width();
	viewport.Height = (float)RCache.get_height();

	GRHI->SetViewport(viewport);
	// The lighting passes can bind the depth array as an SRV.
	Target->phase_accumulator();
	GRHI->ApplyRenderTargetChange();
	Target->accum_direct_cascade();
#endif

	if (b_need_to_render_sunshafts)
	{
		m_sun_cascades[m_sun_cascades.size() - 1].reset_chain = last_cascade_chain_mode;
	}

	if (psDeviceFlags.test(rsClearBB))
	{
		m_sun_cascades[2].size = 160.0f;
		b_need_to_render_sunshafts = true;
	}
}

static void PrepareSunCascadeView(u32 Index, sun::CascadePreparation& Prepared, xr_vector<sun::cascade>& Cascades,
	const Fvector& SunPosition, const Fvector& SunDirection)
{
	CTimer PrepareTimer;
	PrepareTimer.Start();

	Fvector cam_dir = Device.vCameraDirection;

#ifdef USE_DX11
	if (Index == (Cascades.size() - 1) && !!RImplementation.o.offscreen_reflecitons && !psDeviceFlags.test(rsClearBB))
	{
		cam_dir.mad(Fidentity.c, SunDirection, -1.0f);
	}
#endif

	CFrustum cull_frustum;
	xr_vector<Fplane> cull_planes;
	Fvector3 cull_COP;
	Fmatrix cull_xform;
	{
		PROF_EVENT("Render Cascade: Prepass");

		// calculate view-frustum bounds in world space
		Fmatrix	ex_project, ex_full, ex_full_inverse;
		{
			ex_project = Device.mProject;
			ex_full.mul(ex_project, Device.mView);
			ex_full_inverse.invert44(ex_full);
		}

		// Compute volume(s) - something like a frustum for infinite directional light
		// Also compute virtual light position and sector it is inside
		{
			// Lets begin from base frustum
			Fmatrix		fullxform_inv = ex_full_inverse;
#ifdef	_DEBUG
			typedef		DumbConvexVolume<true>	t_volume;
#else
			typedef		DumbConvexVolume<false>	t_volume;
#endif

			//******************************* Need to be placed after cuboid built **************************

			// COP - 100 km away
			cull_COP.mad(Device.vCameraPosition, SunDirection, -tweak_COP_initial_offs);

			// Create approximate ortho-xform
			// view: auto find 'up' and 'right' vectors
			Fmatrix						mdir_View, mdir_Project;
			Fvector						L_dir, L_up, L_right, L_pos;
			L_pos.set(SunPosition);
			L_dir.set(SunDirection).normalize();
			L_right.set(1, 0, 0);					if (std::abs(L_right.dotproduct(L_dir)) > .99f)	L_right.set(0, 0, 1);
			L_up.crossproduct(L_dir, L_right).normalize();
			L_right.crossproduct(L_up, L_dir).normalize();
			mdir_View.build_camera_dir(L_pos, L_dir, L_up);



			//////////////////////////////////////////////////////////////////////////
#ifdef	_DEBUG
			typedef		FixedConvexVolume<true>		t_cuboid;
#else
			typedef		FixedConvexVolume<false>	t_cuboid;
#endif

			t_cuboid light_cuboid;
			{
				// Initialize the first cascade rays, then each cascade will initialize rays for next one.
				if (Index == 0 || Cascades[Index].reset_chain)
				{
					Fvector3				near_p, edge_vec;
					for (int p = 0; p < 4; p++)
					{
						near_p = wform(fullxform_inv, corners[facetable[4][p]]);

						edge_vec = wform(fullxform_inv, corners[facetable[5][p]]);
						edge_vec.sub(near_p);
						edge_vec.normalize();

						light_cuboid.view_frustum_rays.push_back(sun::ray(near_p, edge_vec));
					}
				}
				else
					light_cuboid.view_frustum_rays = Cascades[Index].rays;

				light_cuboid.view_ray.P = Device.vCameraPosition;
				light_cuboid.view_ray.D = cam_dir;
				light_cuboid.light_ray.P = L_pos;
				light_cuboid.light_ray.D = L_dir;
			}

			// THIS NEED TO BE A CONSTATNT
			Fplane light_top_plane;
			light_top_plane.build_unit_normal(L_pos, L_dir);
			float dist = light_top_plane.classify(Device.vCameraPosition);

			float map_size = Cascades[Index].size;

#ifndef USE_DX11
			mdir_Project.OrthographicOffCenterLH(-map_size * 0.5f, map_size * 0.5f, -map_size * 0.5f, map_size * 0.5f, 0.1, dist + map_size);
#else
			constexpr float NearPlane = 0.1f;
			const float FarPlane = dist + 1.41421f * map_size;
			mdir_Project.OrthographicOffCenterLH(-map_size * 0.5f, map_size * 0.5f, -map_size * 0.5f, map_size * 0.5f, NearPlane, FarPlane);
			Prepared.DepthRange = FarPlane - NearPlane;
#endif // USE_DX11

			// build viewport xform
			float	view_dim = float(RImplementation.o.smapsize);
			Fmatrix	m_viewport = {
				view_dim / 2.f,	0.0f,				0.0f,		0.0f,
				0.0f,			-view_dim / 2.f,		0.0f,		0.0f,
				0.0f,			0.0f,				1.0f,		0.0f,
				view_dim / 2.f,	view_dim / 2.f,		0.0f,		1.0f
			};
			Fmatrix m_viewport_inv{};
			m_viewport_inv.invert44(m_viewport);

			// snap view-position to pixel
			cull_xform.mul(mdir_Project, mdir_View);
			Fmatrix	cull_xform_inv; cull_xform_inv.invert(cull_xform);


			//		light_cuboid.light_cuboid_points.reserve		(9);
			for (int p = 0; p < 8; p++) {
				Fvector3				xf = wform(cull_xform_inv, corners[p]);
				light_cuboid.light_cuboid_points[p] = xf;
			}

			// only side planes
			for (int plane = 0; plane < 4; plane++)
				for (int pt = 0; pt < 4; pt++)
				{
					int asd = facetable[plane][pt];
					light_cuboid.light_cuboid_polys[plane].points[pt] = asd;
				}


			Fvector lightXZshift;
			light_cuboid.compute_caster_model_fixed(cull_planes, lightXZshift, Cascades[Index].size, Cascades[Index].reset_chain);
			Fvector proj_view = cam_dir;
			proj_view.y = 0;
			proj_view.normalize();
			//			lightXZshift.mad(proj_view, 20);

						// Initialize rays for the next cascade
			if (Index < Cascades.size() - 1)
				Cascades[Index + 1].rays = light_cuboid.view_frustum_rays;

#ifdef	_DEBUG
			static bool draw_debug = false;
			if (draw_debug && Index == 0)
				for (u32 it = 0; it < cull_planes.size(); it++)
					RImplementation.Target->dbg_addplane(cull_planes[it], it * 0xFFF);
#endif

			Fvector cam_shifted = L_pos;
			cam_shifted.add(lightXZshift);

			// rebuild the view transform with the shift.
			mdir_View.identity();
			mdir_View.build_camera_dir(cam_shifted, L_dir, L_up);
			cull_xform.identity();
			cull_xform.mul(mdir_Project, mdir_View);
			cull_xform_inv.invert(cull_xform);

			// Create frustum for query
			cull_frustum._clear();

			for (u32 p = 0; p < cull_planes.size(); p++)
			{
				cull_frustum._add(cull_planes[p]);
			}

			{
				Fvector cam_proj = Device.vCameraPosition;
				constexpr float		align_aim_step_coef = 4.f;
				cam_proj.set(floorf(cam_proj.x / align_aim_step_coef) + align_aim_step_coef / 2, floorf(cam_proj.y / align_aim_step_coef) + align_aim_step_coef / 2, floorf(cam_proj.z / align_aim_step_coef) + align_aim_step_coef / 2);
				cam_proj.mul(align_aim_step_coef);
				Fvector	cam_pixel = wform(cull_xform, cam_proj);
				cam_pixel = wform(m_viewport, cam_pixel);
				Fvector shift_proj = lightXZshift;
				cull_xform.transform_dir(shift_proj);
				m_viewport.transform_dir(shift_proj);

				constexpr float	align_granularity = 4.f;
				shift_proj.x = shift_proj.x > 0 ? align_granularity : -align_granularity;
				shift_proj.y = shift_proj.y > 0 ? align_granularity : -align_granularity;
				shift_proj.z = 0;

				cam_pixel.x = cam_pixel.x / align_granularity - floorf(cam_pixel.x / align_granularity);
				cam_pixel.y = cam_pixel.y / align_granularity - floorf(cam_pixel.y / align_granularity);
				cam_pixel.x *= align_granularity;
				cam_pixel.y *= align_granularity;
				cam_pixel.z = 0;

				cam_pixel.sub(shift_proj);

				m_viewport_inv.transform_dir(cam_pixel);
				cull_xform_inv.transform_dir(cam_pixel);
				Fvector diff = cam_pixel;
				static float sign_test = -1.f;
				diff.mul(sign_test);
				Fmatrix adjust;		adjust.translate(diff);
				cull_xform.mulB_44(adjust);
			}

		}
	}

	Prepared.Transform = cull_xform;
	Prepared.CullPosition = cull_COP;
	Prepared.PrepareMilliseconds = PrepareTimer.GetElapsed_sec() * 1000.f;
}

void CRender::render_sun_cascade(u32 cascade_ind)
{
	PROF_EVENT("Render Cascade");
#ifdef USE_DX11
	CTimer RenderTimer;
	RenderTimer.Start();
	const sun::CascadePreparation& Prepared = PreparedSunCascades[cascade_ind];
#else
	sun::CascadePreparation Prepared;
	PrepareSunCascade(cascade_ind, Prepared);
	m_sun_cascades[cascade_ind].xform = Prepared.Transform;
#endif
	auto* fuckingsun = static_cast<light*>(Lights.sun_adapted._get());
	Fmatrix cull_xform = Prepared.Transform;
	Fvector cull_COP = Prepared.CullPosition;
	fuckingsun->X.D.minX = fuckingsun->X.D.minY = 0;
	fuckingsun->X.D.maxX = fuckingsun->X.D.maxY = o.smapsize - 1;

	// Begin SMAP-render
	{
		PROF_EVENT("Render Cascade: SMAP");
		GPU_EVENT(SUN_CASCADE_SHADOW_MAP);
		{
			bool bSpecialFull = mapNormalPasses[1][0].size() || mapMatrixPasses[1][0].size() || mapSorted.size();
			VERIFY(!bSpecialFull);
			phase = PHASE_SMAP;
			r_pmask(true, /*!!RImplementation.o.Tshadows &&*/ false);
		}

		// Fill the database
		r_dsgraph_render_subspace(pOutdoorSector, cull_xform, cull_COP, true);

		// Finalize & Cleanup
		fuckingsun->X.D.combine = cull_xform;

		// Render shadow-map
		//. !!! We should clip based on shrinked frustum (again)
		{
			bool bNormal = mapNormalPasses[0][0].size() || mapMatrixPasses[0][0].size();
			bool bSpecial = mapNormalPasses[1][0].size() || mapMatrixPasses[1][0].size() || mapSorted.size();

			const bool RenderHOM = ps_r2_ls_flags_ext.test(RFLAG_SUN_HOM) && Target->PrepareSunHOM();

			// Empty cascades must also discard depth written in previous frames.
#ifdef USE_DX11
			RCache.set_Textures(&SunShadowEmptyTextures);
			GRHI->ShaderResourceCache->Apply();
			Target->u_setrt(Target->rt_smap_surf, nullptr, nullptr, Target->rt_smap_depth_sun_dsv[cascade_ind]);
			GRHI->ApplyRenderTargetChange();
			GRHI->ClearDepthStencil(Target->rt_smap_depth_sun_dsv[cascade_ind], ERHI_CLEAR_TARGET::DEPTH, 1.f, 0);
#else
			Target->phase_smap_direct(fuckingsun, SE_SUN_FAR);
#endif
			fuckingsun->X.D.transluent = false;
			if (bNormal || bSpecial || RenderHOM)
			{
				RCache.set_xform_world(Fidentity);
				RCache.set_xform_view(Fidentity);

				RCache.set_xform_project(fuckingsun->X.D.combine);

				if (RenderHOM)
				{
					Target->RenderSunHOM();
				}
				r_dsgraph_render_graph(0);

				if (Details && Details->dtFS && ps_r2_ls_flags.test(R2FLAG_SUN_DETAILS))
				{
					Details->hw_Render();
				}

				if (bSpecial)
				{
					fuckingsun->X.D.transluent = true;
					Target->phase_smap_direct_tsh(fuckingsun, SE_SUN_FAR);
					r_dsgraph_render_graph(1); // normal level, secondary priority
					r_dsgraph_render_sorted(); // strict-sorted geoms
				}
			}
		}

		// End SMAP-render
		r_pmask(true, false);
	}

#ifdef USE_DX11
	sun::cascade& Cascade = m_sun_cascades[cascade_ind];
	Cascade.xform = Prepared.Transform;
	Cascade.CaptureDirection = fuckingsun->direction;
	Cascade.CaptureDirection.normalize_safe();
	Cascade.CaptureDepthRange = Prepared.DepthRange;
	Cascade.CaptureBias = Cascade.bias;
	Cascade.CaptureSize = Cascade.size;
	Cascade.CaptureMapSize = o.smapsize;
	Cascade.CapturePlacement = GetSunCascadePlacement(cascade_ind);
	Cascade.CaptureFrame = Device.dwFrame;
	Cascade.IsValid = true;
	PreparedSunCascades[cascade_ind].RenderMilliseconds = RenderTimer.GetElapsed_sec() * 1000.f;
#else
	{
		// Accumulate
		PROF_EVENT("Render Cascade: Accumulate");
		Target->phase_accumulator();

		GPU_EVENT(SE_SUN_NEAR);


		if (cascade_ind == 0)
		{
			Target->accum_direct_cascade(SE_SUN_NEAR, m_sun_cascades[cascade_ind].xform, m_sun_cascades[cascade_ind].xform, m_sun_cascades[cascade_ind].bias);
		}
		else if (cascade_ind < m_sun_cascades.size() - 1)
		{
			Target->accum_direct_cascade(SE_SUN_MIDDLE, m_sun_cascades[cascade_ind].xform, m_sun_cascades[cascade_ind - 1].xform, m_sun_cascades[cascade_ind].bias);
		}
		else
		{
			Target->accum_direct_cascade(SE_SUN_FAR, m_sun_cascades[cascade_ind].xform, m_sun_cascades[cascade_ind - 1].xform, m_sun_cascades[cascade_ind].bias);
		}

		// Restore XForms
		RCache.set_xform_world(Fidentity);
		RCache.set_xform_view(Device.mView);
		RCache.set_xform_project(Device.mProject);
	}
#endif
}
