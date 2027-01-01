#include "stdafx.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/IRenderable.h"

#include "FBasicVisual.h"
#include "R_sun_support.h"

#include <DirectXMath.h>

using namespace DirectX;

constexpr float tweak_COP_initial_offs = 1200.0f;
constexpr float SunShadowScreenshotSize = 1000.0f;
 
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
	LastSunUpdateFrame = u32(-1);
	SunUpdateCount = 0;
	SunReuseCount = 0;
	SunUpdatedMask = 0;
	SunDynamicDrawnMask = 0;
	SunStaticDepthMask = 0;
	SunRestoreMask = 0;
	SunStaticDrawCount = 0;
	SunRestoreCount = 0;
	KeepSunDepth = false;
}

int CRender::GetSunShadowCacheMode() const
{
	return Device.IsEditorMode() || o.sunstatic ? 0 : g_SunShadowCacheMode;
}

u32 CRender::GetSunCascadePlacement(u32 Index) const
{
	u32 Placement = ps_r2_ls_flags.test(R2FLAG_SUN_DETAILS) && psDeviceFlags.is(rsDetails) ? 1 : 0;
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

void CRender::BeginSunShadowFrame()
{
	const int Mode = GetSunShadowCacheMode();
	if (Mode != LastSunCacheMode)
	{
		ResetSunShadowCache();
		if (!Mode)
		{
			Target->ReleaseSunDepth();
		}
		LastSunCacheMode = Mode;
	}

	if (Mode > 0)
	{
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
	Msg("* sun shadow cache: mode=%d updates=%u reused=%u last_frame=%u rendered_mask=%u",
		GetSunShadowCacheMode(), SunUpdateCount, SunReuseCount, LastSunUpdateFrame, SunUpdatedMask);
	Msg("* sun shadow slices: static=%u restored=%u restore_mask=%u cached_mask=%u",
		SunStaticDrawCount, SunRestoreCount, SunRestoreMask, SunStaticDepthMask);
	for (u32 Index = 0; Index < m_sun_cascades.size(); ++Index)
	{
		const sun::cascade& Cascade = m_sun_cascades[Index];
		const sun::CascadePreparation& Prepared = PreparedSunCascades[Index];
		Msg("* sun cascade %u: valid=%d capture_frame=%u age=%u prepare_cpu=%.3fms render_cpu=%.3fms", Index + 1, Cascade.IsValid, Cascade.CaptureFrame, Device.dwFrame - Cascade.CaptureFrame, Prepared.PrepareMilliseconds, Prepared.RenderMilliseconds);
	}
}

#endif

static void PrepareSunCascadeView(u32 Index, sun::CascadePreparation& Prepared, xr_vector<sun::cascade>& Cascades,
	const Fvector& SunPosition, const Fvector& SunDirection, float CameraMargin);

static void PrepareSunCascade(u32 Index, sun::CascadePreparation& Prepared, float CameraMargin = 0.f)
{
	const auto* Sun = static_cast<const light*>(RImplementation.Lights.sun_adapted._get());
	PrepareSunCascadeView(Index, Prepared, RImplementation.m_sun_cascades, Sun->position, Sun->direction, CameraMargin);
}

#if RENDER == R_R4
static bool HasWindCasters(SubspaceCapture::Graph& Graph)
{
	for (auto& Pass : Graph.mapNormalPasses[0])
	{
		for (auto& Entry : Pass)
		{
			if (Entry.key->UsesTreeWind)
			{
				return true;
			}
		}
	}
	return false;
}

bool CRender::PrepareSunShadows()
{
	const auto* Sun = static_cast<const light*>(Lights.sun_adapted._get());
	if (!Sun || o.sunstatic || !(u_diffuse2s(Sun->color.r, Sun->color.g, Sun->color.b) > EPS))
	{
		return false;
	}
	if (!_valid(Sun->direction) || Sun->direction.square_magnitude() < 1e-6f ||
		!_valid(Device.mView) || !_valid(Device.mProject) || !_valid(Device.vCameraPosition) || !_valid(Device.vCameraDirection))
	{
		ResetSunShadowCache();
		return false;
	}

	PROF_EVENT("Render.SunShadow.Prepare");
	auto& FarCascade = m_sun_cascades.back();
	const bool ResetChain = FarCascade.reset_chain;
	const float FarSize = FarCascade.size;
	const bool ClearBB = psDeviceFlags.test(rsClearBB);
	xr_scope_exit RestoreFarCascade([&]
	{
		FarCascade.size = FarSize;
		FarCascade.reset_chain = ResetChain;
	});
	const bool SunShafts = Target->need_to_render_sunshafts();
	float FarCameraMargin = 0.f;
	FarCascade.reset_chain |= ClearBB || SunShafts;
	if (ClearBB)
	{
		FarCascade.size = SunShadowScreenshotSize;
	}
	else if (SunShafts && !o.offscreen_reflecitons)
	{
		// Add the camera margin to the map width so the forward reach stays
		// unchanged. Reflections already center the far cascade on the camera.
		FarCameraMargin = 0.5f * m_sun_cascades[1].size;
		FarCascade.size += FarCameraMargin;
	}

	// The cascade volumes are chained. Publishing a subset moves the seam against older maps.
	const auto* First = Subspaces.GetView(SubspaceCapture::ViewType::Sun);
	const auto& Cached = m_sun_cascades.front();
	bool MatchingSet = First != nullptr;
	for (u32 Index = 0; Index < m_sun_cascades.size(); ++Index)
	{
		auto* Graph = Subspaces.GetView(SubspaceCapture::ViewType::Sun, Index);
		SunShadowGraphs[Index] = Graph;
		MatchingSet = MatchingSet && Graph && Graph->Frame == First->Frame &&
			Graph->SunPlacement == GetSunCascadePlacement(Index) && Graph->CoverageSize == m_sun_cascades[Index].size;
	}
	const bool Complete = MatchingSet && (!Cached.IsValid || Cached.CaptureFrame != First->Frame);
	if (Complete || !MatchingSet)
	{
		SunStaticDepthMask = 0;
	}
	SunUpdatedMask = Complete ? (1u << m_sun_cascades.size()) - 1 : 0;
	const bool CanQueue = Subspaces.CanQueueViews();

	// Bound wind and lighting lag by elapsed time, independent of frame rate.
	constexpr u32 MaxCaptureAgeForReuse = 64;
	constexpr float MaxReuseCameraDistance = 0.15f;
	constexpr float MinReuseViewDot = 0.99985f; // Approximately one degree.
	constexpr float MinReuseSunDot = 0.99999f;
	const Fvector Direction = Fvector(Sun->direction).normalize();
	KeepSunDepth = CanQueue && MatchingSet && GetSunShadowCacheMode() > 0 && !ClearBB &&
		Device.dwTimeContinual - First->SunCaptureTime <= MaxCaptureAgeForReuse &&
		First->Options.Camera.distance_to_sqr(Device.vCameraPosition) <= _sqr(MaxReuseCameraDistance) &&
		First->SunViewDirection.dotproduct(Device.vCameraDirection) >= MinReuseViewDot &&
		fsimilar(First->Options.Fov, Device.fFOV) && fsimilar(First->SunViewAspect, Device.fASPECT) &&
		First->Direction.dotproduct(Direction) >= MinReuseSunDot;

	// Keep the split fixed for the lifetime of the saved depth. Allow for
	// rounding when interpolating two weather presets with default amplitude.
	constexpr float DefaultTreeAmplitude = 0.005f;
	if (KeepSunDepth && Complete && std::abs(g_pGamePersistent->Environment().CurrentEnv->trees_amplitude) > DefaultTreeAmplitude + EPS_S)
	{
		for (u32 Index = 0; Index < m_sun_cascades.size(); ++Index)
		{
			auto& Graph = *SunShadowGraphs[Index];
			Graph.SeparateTreeShadows = HasWindCasters(Graph);
		}
	}
	PrepareDynamicSunShadows();
	if (!CanQueue)
	{
		return true;
	}
	if (KeepSunDepth)
	{
		Subspaces.ReuseSunViews();
		++SunReuseCount;
		return true;
	}

	const auto Options = GetShadowSubspaceOptions(false);
	for (u32 Index = 0; Index < m_sun_cascades.size(); ++Index)
	{
		auto& Prepared = PreparedSunCascades[Index];
		Prepared.RenderMilliseconds = 0.f;
		PrepareSunCascade(Index, Prepared, Index == m_sun_cascades.size() - 1 ? FarCameraMargin : 0.f);
		auto* Graph = QueueSubspace(SubspaceCapture::ViewType::Sun, Index, pOutdoorSector,
			Prepared.Transform, Prepared.CullPosition, Options);
		Graph->Direction = Direction;
		Graph->DepthRange = Prepared.DepthRange;
		Graph->CoverageSize = m_sun_cascades[Index].size;
		Graph->SunPlacement = GetSunCascadePlacement(Index);
		Graph->SunCaptureTime = Device.dwTimeContinual;
		Graph->SunViewDirection = Device.vCameraDirection;
		Graph->SunViewAspect = Device.fASPECT;
		SealSubspace(Graph);
	}
	return true;
}

void CRender::PrepareDynamicSunShadows()
{
	if (!SunUpdatedMask)
	{
		for (u32 Index = 0; Index < m_sun_cascades.size(); ++Index)
		{
			const auto* Graph = SunShadowGraphs[Index];
			const auto& Cascade = m_sun_cascades[Index];
			const u32 Mask = 1u << Index;
			// Refresh cached depth for current casters and erase shadows left by departing casters.
			if (Graph && Cascade.IsValid && Graph->Frame == Cascade.CaptureFrame &&
				((SunDynamicDrawnMask & Mask) || Graph->SeparateTreeShadows || !Graph->Visuals.empty() || Subspaces.HasSunActor(*Graph)))
			{
				SunUpdatedMask |= Mask;
			}
		}
	}
	SunRestoreMask = SunUpdatedMask & SunStaticDepthMask;
	const u32 StaticMask = SunUpdatedMask & ~SunRestoreMask;
	u32 MatrixMask = 0;
	if (g_SunShadowRecording && g_SunShadowDynamic)
	{
		for (u32 Index = 0; Index < SunShadowGraphs.size(); ++Index)
		{
			if ((SunUpdatedMask & (1u << Index)) && SunShadowGraphs[Index]->SpotMatrixDraws)
				MatrixMask |= 1u << Index;
		}
	}
	if ((StaticMask || MatrixMask) && g_SunShadowRecording && !Device.IsEditorMode())
	{
		if (!SunShadowRecorder)
		{
			SunShadowRecorder = xr_make_unique<SpotShadowRecording>(SpotShadowRecording::Kind::Sun);
		}
		SunShadowRecorder->PrepareDirectional(*this, SunShadowGraphs, StaticMask, MatrixMask);
	}
}
#endif

void CRender::render_sun_cascades()
{
#ifndef USE_DX11
	bool b_need_to_render_sunshafts = RImplementation.Target->need_to_render_sunshafts();
	bool last_cascade_chain_mode = m_sun_cascades.back().reset_chain;

	if (psDeviceFlags.test(rsClearBB))
	{
		m_sun_cascades[2].size = SunShadowScreenshotSize;
		b_need_to_render_sunshafts = true;
	}

	if (b_need_to_render_sunshafts)
	{
		m_sun_cascades[m_sun_cascades.size() - 1].reset_chain = true;
	}

	for (u32 i = 0; i < m_sun_cascades.size(); ++i)
	{
		render_sun_cascade(i);
	}

	if (b_need_to_render_sunshafts)
	{
		m_sun_cascades.back().reset_chain = last_cascade_chain_mode;
	}

	if (psDeviceFlags.test(rsClearBB))
	{
		m_sun_cascades[2].size = 160.0f;
	}
#else
	RHIViewport viewport =
	{
		0.f, 0.f, (float)RImplementation.o.smapsize, (float)RImplementation.o.smapsize, 0.f, 1.f
	};

	if (SunUpdatedMask)
	{
		xr_array<const R_dsgraph::RecordedDrawGroups*, 3> Recorded{};
		if ((SunUpdatedMask & ~SunRestoreMask) && g_SunShadowRecording && SunShadowRecorder)
		{
			GPU_EVENT(SUN_RECORDED_SHADOW_MAPS);
			SunShadowRecorder->TryExecuteDirectional(Recorded);
		}
		GRHI->SetViewport(viewport);
		for (u32 Index = 0; Index < m_sun_cascades.size(); ++Index)
		{
			if (SunUpdatedMask & (1u << Index))
			{
				render_sun_cascade(Index, Recorded[Index]);
			}
		}
		LastSunUpdateFrame = Device.dwFrame;
		++SunUpdateCount;
	}

	RCache.set_Constants(nullptr);
	RCache.set_xform_world(Fidentity);
	RCache.set_xform_view(Device.mView);
	RCache.set_xform_project(SceneDepth::Projection(Device.mProject));

	viewport.Width = (float)RCache.get_width();
	viewport.Height = (float)RCache.get_height();

	GRHI->SetViewport(viewport);
	// The lighting passes can bind the depth array as an SRV.
	Target->phase_accumulator();
	GRHI->ApplyRenderTargetChange();
	{
		GPU_EVENT(SUN_ACCUMULATE);
		Target->accum_direct_cascade();
	}
#endif
}

static void PrepareSunCascadeView(u32 Index, sun::CascadePreparation& Prepared, xr_vector<sun::cascade>& Cascades,
	const Fvector& SunPosition, const Fvector& SunDirection, float CameraMargin)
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

			const float NearPlane = 0.1f;
#ifdef USE_DX11
			const float FarPlane = dist + 1.41421f * map_size;
			Prepared.DepthRange = FarPlane - NearPlane;
#else
			const float FarPlane = dist + map_size;
#endif
			mdir_Project.OrthographicOffCenterLH(-map_size * 0.5f, map_size * 0.5f, -map_size * 0.5f, map_size * 0.5f, NearPlane, FarPlane);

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

			// Shafts sample only the far cascade, which can still face the previous
			// view during a turn. Keep the camera inside both light-space axes.
			if (CameraMargin > 0.f)
			{
				const float MaxShift = 0.5f * map_size - CameraMargin;
				const float RightShift = std::clamp(lightXZshift.dotproduct(L_right), -MaxShift, MaxShift);
				const float UpShift = std::clamp(lightXZshift.dotproduct(L_up), -MaxShift, MaxShift);
				lightXZshift.mul(L_right, RightShift).mad(L_up, UpShift);
			}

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

#ifdef USE_DX11
void CRender::render_sun_cascade(u32 cascade_ind, const R_dsgraph::RecordedDrawGroups* Recorded)
#else
void CRender::render_sun_cascade(u32 cascade_ind)
#endif
{
	PROF_EVENT("Render Cascade");
#ifdef USE_DX11
	CTimer RenderTimer;
	RenderTimer.Start();
	auto* Graph = SunShadowGraphs[cascade_ind];
	const bool DrawActor = Subspaces.HasSunActor(*Graph);
	const u32 CascadeMask = 1u << cascade_ind;
	SunDynamicDrawnMask &= ~CascadeMask;
	if (DrawActor || Graph->SeparateTreeShadows || !Graph->Visuals.empty())
	{
		SunDynamicDrawnMask |= CascadeMask;
	}
#else
	sun::CascadePreparation Prepared;
	PrepareSunCascade(cascade_ind, Prepared);
	m_sun_cascades[cascade_ind].xform = Prepared.Transform;
	Fvector CullOrigin = Prepared.CullPosition;
	const R_dsgraph::RecordedDrawGroups* Recorded = nullptr;
#endif
	auto* fuckingsun = static_cast<light*>(Lights.sun_adapted._get());
#ifdef USE_DX11
	Fmatrix cull_xform = Graph->Transform;
#else
	Fmatrix cull_xform = Prepared.Transform;
#endif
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

#ifdef USE_DX11
		SubspaceCapture::GraphScope Scope(*this, Graph);
		SubspaceCapture::ApplyPortals(Graph);
#else
		r_dsgraph_render_subspace(pOutdoorSector, cull_xform, CullOrigin, true);
#endif

		// Finalize & Cleanup
		fuckingsun->X.D.combine = cull_xform;

		// Render shadow-map
		//. !!! We should clip based on shrinked frustum (again)
		{
			bool bNormal = mapNormalPasses[0][0].size() || mapMatrixPasses[0][0].size();
#ifdef USE_DX11
			bNormal |= DrawActor;
#endif
			bool bSpecial = mapNormalPasses[1][0].size() || mapMatrixPasses[1][0].size() || mapSorted.size();

			const bool RenderHOM = ps_r2_ls_flags_ext.test(RFLAG_SUN_HOM) && Target->PrepareSunHOM();
			const bool RenderGrass = Details && Details->dtFS && psDeviceFlags.is(rsDetails) &&
				ps_r2_ls_flags.test(R2FLAG_SUN_DETAILS);

			// Empty cascades must also discard depth written in previous frames.
#ifdef USE_DX11
			RCache.set_Textures(&SunShadowEmptyTextures);
			GRHI->ShaderResourceCache->Apply();
			const bool RestoreDepth = (SunRestoreMask & CascadeMask) != 0;
			if (RestoreDepth)
			{
				Target->RestoreSunDepth(cascade_ind);
				++SunRestoreCount;
			}
			else
			{
				++SunStaticDrawCount;
			}
			Target->u_setrt(Target->rt_smap_surf, nullptr, nullptr, Target->rt_smap_depth_sun_dsv[cascade_ind]);
			GRHI->ApplyRenderTargetChange();
			if (!RestoreDepth && !Recorded)
			{
				GRHI->ClearDepthStencil(Target->rt_smap_depth_sun_dsv[cascade_ind], ERHI_CLEAR_TARGET::DEPTH, 1.f, 0);
			}
#else
			Target->phase_smap_direct(fuckingsun, SE_SUN_FAR);
#endif
			fuckingsun->X.D.transluent = false;
			if (bNormal || bSpecial || RenderHOM || RenderGrass)
			{
				RCache.set_xform_world(Fidentity);
				RCache.set_xform_view(Fidentity);

				RCache.set_xform_project(fuckingsun->X.D.combine);

#ifdef USE_DX11
				if (!RestoreDepth)
				{
					if (RenderHOM)
					{
						Target->RenderSunHOM();
					}
					if (!Recorded || !Recorded->StaticComplete)
					{
						DrawStaticPasses(mapNormalPasses[0], false, Recorded ? &Recorded->Static : nullptr, false,
							Graph->SeparateTreeShadows ? StaticPassFilter::ExcludeWind : StaticPassFilter::All);
					}
					if (KeepSunDepth && (SunDynamicDrawnMask & CascadeMask) && Target->SaveSunDepth(cascade_ind))
					{
						SunStaticDepthMask |= CascadeMask;
					}
				}
				if (Graph->SeparateTreeShadows)
				{
					DrawStaticPasses(mapNormalPasses[0], false, nullptr, false, StaticPassFilter::OnlyWind);
				}
				// Cached depth must only contain static casters. Replay this cascade's
				// current pose after saving or restoring depth, before the separate actor.
				const auto* Dynamic = g_SunShadowRecording && g_SunShadowDynamic && SunShadowRecorder
					? SunShadowRecorder->TryExecuteSunMatrix(cascade_ind) : nullptr;
				if (!Dynamic || !Dynamic->MatrixComplete)
				{
					DrawMatrixPasses(0, false, Dynamic ? &Dynamic->Matrix : nullptr, false);
				}
				const bool DrawActorSorted = DrawActor && Subspaces.DrawSunActor(*this, *Graph);
				bSpecial |= DrawActorSorted;
#else
				if (RenderHOM)
				{
					Target->RenderSunHOM();
				}
				r_dsgraph_render_graph(0, true, Recorded);
#endif

				if (RenderGrass)
				{
					GPU_EVENT(SUN_CASCADE_DETAILS);
#ifdef USE_DX11
					// Keep casters along the light ray. Cull only the map's four sides.
					CFrustum ShadowView;
					ShadowView.CreateFromMatrix(cull_xform, FRUSTUM_P_LRTB);
					Details->hw_Render(nullptr, &ShadowView);
#else
					Details->hw_Render();
#endif
				}

				if (bSpecial)
				{
					fuckingsun->X.D.transluent = true;
					Target->phase_smap_direct_tsh(fuckingsun, SE_SUN_FAR);
					r_dsgraph_render_graph(1); // normal level, secondary priority
					r_dsgraph_render_sorted(); // strict-sorted geoms
#ifdef USE_DX11
					if (DrawActorSorted)
					{
						Subspaces.DrawSunActorSorted(*this);
					}
#endif
				}
			}
		}

		// End SMAP-render
		r_pmask(true, false);
	}

#ifdef USE_DX11
	sun::cascade& Cascade = m_sun_cascades[cascade_ind];
	Cascade.xform = cull_xform;
	Cascade.CaptureDirection = Graph->Direction;
	Cascade.CaptureDepthRange = Graph->DepthRange;
	Cascade.CaptureBias = Cascade.bias;
	Cascade.CaptureFrame = Graph->Frame;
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
		RCache.set_xform_project(SceneDepth::Projection(Device.mProject));
	}
#endif
}
