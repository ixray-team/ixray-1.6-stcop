#include "stdafx.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Rain.h"
#include "../../xrEngine/IRenderable.h"
#include "../xrRender/FBasicVisual.h"
#include "SpotShadowRecording.h"


const	float	tweak_rain_COP_initial_offs = 1200.f;
const	float	tweak_rain_ortho_xform_initial_offs = 1000.f;	//. ?

//	Defined in r2_R_sun.cpp
Fvector3		wform(Fmatrix& m, Fvector3 const& v);

//////////////////////////////////////////////////////////////////////////
// tables to calculate view-frustum bounds in world space
// note: D3D uses [0..1] range for Z
static Fvector3		corners[8] = {
	{ -1, -1,  0 },		{ -1, -1, +1},
	{ -1, +1, +1 },		{ -1, +1,  0},
	{ +1, +1, +1 },		{ +1, +1,  0},
	{ +1, -1, +1},		{ +1, -1,  0}
};
SubspaceCapture::Graph* CRender::PrepareRainShadow()
{
	const float fRainFactor = g_pGamePersistent->Environment().eff_Rain->GetDensity();
	static float fRainFov = Device.fFOV;

	float fWetnessFactor = g_pGamePersistent->Environment().wetness_factor;

	if (std::max(fWetnessFactor, fRainFactor) < EPS_L)
	{
		fRainFov = Device.fFOV;
		return nullptr;
	}

	PROF_EVENT("Render.RainShadow.Prepare");

	//	Use light as placeholder for rain data.
	// нет необходимости создавать каждый кадр структуру размером почти в киллобайт на стеке.
	light& RainLight = *RImplementation.Lights.rain_light;

	static const float source_offset = 10000.f;
	RainLight.direction.set(0.0f, -1.0f, 0.0f);
	RainLight.position.set(Device.vCameraPosition.x, Device.vCameraPosition.y + source_offset, Device.vCameraPosition.z);

	float	fBoundingSphereRadius = 0;

	// calculate view-frustum bounds in world space
	Fmatrix	ex_project{}, ex_full{};
	Fmatrix ex_full_inverse{};

	const float fRainFar = ps_r3_dyn_wet_surf_far;
	fRainFov = std::max(fRainFov, Device.fFOV);

	ex_project.build_projection(deg2rad(fRainFov), Device.fASPECT, Device.fViewportNear, fRainFar);
	ex_full.mul(ex_project, Device.mView);
	ex_full_inverse.invert44(ex_full);

	//	Calculate view frustum were we can see dynamic rain radius
	{
		const float H = fRainFar;
		const float a = tanf(deg2rad(fRainFov) / 2);
		const float c = tanf(deg2rad(fRainFov * Device.fASPECT) / 2);
		const float b_2 = H * H * (1.0f + a * a + c * c);

		fBoundingSphereRadius = b_2 / (2.0f * H);
	}

	Fmatrix Transform;
	Fvector Origin;
	{
		// COP - 100 km away
		Origin.mad(Device.vCameraPosition, RainLight.direction, -tweak_rain_COP_initial_offs);
		Origin.x += fBoundingSphereRadius * Device.vCameraDirection.x;
		Origin.z += fBoundingSphereRadius * Device.vCameraDirection.z;

		// Create approximate ortho-xform
		// view: auto find 'up' and 'right' vectors
		Fmatrix mdir_View, mdir_Project;
		Fvector L_dir, L_up, L_right, L_pos;

		L_pos.set(RainLight.position);
		L_dir.set(RainLight.direction).normalize();

		L_right = abs(L_dir.x) > 0.99f ? Fidentity.k : Fidentity.i;

		L_up.crossproduct(L_dir, L_right).normalize();
		L_right.crossproduct(L_up, L_dir).normalize();

		mdir_View.build_camera_dir(L_pos, L_dir, L_up);

		// projection: box
		//	Simple
		Fbox frustum_bb; frustum_bb.invalidate();
		for(int it = 0; it < 8; it++) 
		{
			Fvector xf = wform(mdir_View, wform(ex_full_inverse, corners[it]));
			frustum_bb.modify(xf);
		}

		Fbox& bb = frustum_bb;
		bb.grow(EPS);

		//	Offset RainLight position to center rain shadowmap
		Fvector3 vRectOffset;
		vRectOffset.set(fBoundingSphereRadius * Device.vCameraDirection.x, 0, fBoundingSphereRadius * Device.vCameraDirection.z);
		bb.min.x = -fBoundingSphereRadius + vRectOffset.x;
		bb.max.x = fBoundingSphereRadius + vRectOffset.x;
		bb.min.y = -fBoundingSphereRadius + vRectOffset.z;
		bb.max.y = fBoundingSphereRadius + vRectOffset.z;

		mdir_Project.OrthographicOffCenterLH(bb.min.x, bb.max.x, bb.min.y, bb.max.y,
			bb.min.z - tweak_rain_ortho_xform_initial_offs,
			bb.min.z + 2 * tweak_rain_ortho_xform_initial_offs);
		Transform.mul(mdir_Project, mdir_View);

		s32		limit = std::min((int)RImplementation.o.smapsize, ps_r3_dyn_wet_surf_sm_res);

		// build viewport xform
		float	view_dim = float(limit);
		float	fTexelOffs = (.5f / RImplementation.o.smapsize);
		Fmatrix	m_viewport = {
			view_dim / 2.f,	0.0f,				0.0f,		0.0f,
			0.0f,			-view_dim / 2.f,		0.0f,		0.0f,
			0.0f,			0.0f,				1.0f,		0.0f,
			view_dim / 2.f + fTexelOffs,	view_dim / 2.f + fTexelOffs,		0.0f,		1.0f
		};
		Fmatrix m_viewport_inv{};
		m_viewport_inv.invert44(m_viewport);

		// snap view-position to pixel
		//	snap zero point to pixel
		Fvector cam_proj = wform(Transform, Fvector().set(0, 0, 0));
		Fvector	cam_pixel = wform(m_viewport, cam_proj);
		cam_pixel.x = floorf(cam_pixel.x);
		cam_pixel.y = floorf(cam_pixel.y);
		Fvector cam_snapped = wform(m_viewport_inv, cam_pixel);
		Fvector diff;		diff.sub(cam_snapped, cam_proj);
		Fmatrix adjust;		adjust.translate(diff);
		Transform.mulA_44(adjust);

		RainLight.X.D.minX = 0;
		RainLight.X.D.maxX = limit;
		RainLight.X.D.minY = 0;
		RainLight.X.D.maxY = limit;
	}

	if (Subspaces.CanQueueViews())
	{
		auto* Pending = QueueSubspace(SubspaceCapture::ViewType::Rain, 0, pOutdoorSector,
			Transform, Origin, GetShadowSubspaceOptions(false));
		Pending->TileSize = Lights.rain_light->X.D.maxX;
		SealSubspace(Pending);
	}
	auto* Graph = Subspaces.GetView(SubspaceCapture::ViewType::Rain);
	if (Graph && g_RainShadowRecording)
	{
		if (!RainShadowRecorder)
		{
			RainShadowRecorder = xr_make_unique<SpotShadowRecording>(SpotShadowRecording::Kind::Rain);
		}
		RainShadowRecorder->PrepareDirectional(*this, std::span(&Graph, 1));
	}
	return Graph;
}

void CRender::render_rain(SubspaceCapture::Graph& Graph)
{
	PROF_EVENT("Render.Rain");
	GPU_EVENT(render_rain);
	light& RainLight = *Lights.rain_light;
	RainLight.X.D.maxX = RainLight.X.D.maxY = Graph.TileSize;
	SubspaceCapture::GraphScope Scope(*this, &Graph);
	SubspaceCapture::ApplyPortals(&Graph);

	// Begin SMAP-render
	bool bSpecialFull = mapNormalPasses[1][0].size() || mapMatrixPasses[1][0].size() || mapSorted.size();
	VERIFY(!bSpecialFull);

	phase = PHASE_SMAP;
	r_pmask(true, false);

	RainLight.X.D.combine = Graph.Transform;

	// Render shadow-map
	//. !!! We should clip based on shrinked frustum (again)

	bool bNormal = mapNormalPasses[0][0].size() || mapMatrixPasses[0][0].size();
	bool bSpecial = mapNormalPasses[1][0].size() || mapMatrixPasses[1][0].size() || mapSorted.size();

	if (bNormal || bSpecial) 
	{
		PROF_EVENT("Render.RainShadow.Draw");
		const R_dsgraph::RecordedDrawGroups* Recorded = nullptr;
		if (g_RainShadowRecording && RainShadowRecorder)
		{
			RainShadowRecorder->TryExecuteDirectional(std::span(&Recorded, 1));
		}
		Target->phase_smap_direct(&RainLight, SE_SUN_RAIN_SMAP, !Recorded);
		RCache.set_xform_world(Fidentity);
		RCache.set_xform_view(Fidentity);
		RCache.set_xform_project(RainLight.X.D.combine);
		r_dsgraph_render_graph(0, true, Recorded);
	}

	// End SMAP-render
	r_pmask(true, false);

	// Restore XForms
	RCache.set_xform_world(Fidentity);
	RCache.set_xform_view(Device.mView);
	RCache.set_xform_project(SceneDepth::Projection(Device.mProject));

	// Accumulate
	{
		PROF_EVENT("Render.Rain.Accumulate");
		Target->phase_rain();
		Target->draw_rain(RainLight);
	}
}
