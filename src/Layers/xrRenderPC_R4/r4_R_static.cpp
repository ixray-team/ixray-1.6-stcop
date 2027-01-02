#include "stdafx.h"
#include "r1_GlowManager.h"
#include "r1_LightPPA.h"
#include "WindowLighting.h"
#include "FVisual.h"
#include "../../xrEngine/CustomHUD.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/IGame_Actor.h"

void CRender::ResetLightSelection()
{
	if (L_Dynamic != nullptr)
		L_Dynamic->reset();
}

void CRender::EnsureStaticLightingResources()
{
	if (!LightingModeIsStaticRender())
		return;
	if (L_Dynamic == nullptr)
		L_Dynamic = new CLightR_Manager();
	if (L_Projector == nullptr)
		L_Projector = new CLightProjector();
	if (L_Shadows == nullptr)
		L_Shadows = new CLightShadows();
	if (L_Glows == nullptr)
		L_Glows = new CGlowManager();
}

#if defined(IXRAY_UNIT_TEST)
bool CRender::ValidateStaticLightingForTest()
{
	return !LightingModeIsStaticRender() || (StaticLightingFrameCount != 0 && L_Dynamic != nullptr && L_Projector != nullptr && L_Shadows != nullptr && L_Glows != nullptr);
}

bool CRender::ValidateSceneLightingForTest()
{
	if (!ValidateStaticLightingForTest())
		return false;
	if (!IsSecondaryScene || RuntimeTerrainVisual == nullptr || !psDeviceFlags.test(rsDrawStatic))
		return true;
	if (Target == nullptr || Target->rt_Generic_0._get() == nullptr || Target->rt_BackbufferLUT._get() == nullptr ||
		Target->rt_Generic_0->dwWidth != Target->get_width() || Target->rt_Generic_0->dwHeight != Target->get_height() ||
		Target->rt_BackbufferLUT->dwWidth != Target->get_width() || Target->rt_BackbufferLUT->dwHeight != Target->get_height() ||
		(LightingModeIsDynamicRender() && (Target->rt_Color._get() == nullptr ||
			Target->rt_Color->dwWidth != Target->get_width() || Target->rt_Color->dwHeight != Target->get_height())))
	{
		Msg("! [render-regression] secondary scene target dimensions do not match its %ux%u viewport", Target != nullptr ? Target->get_width() : 0, Target != nullptr ? Target->get_height() : 0);
		return false;
	}
	if (RuntimeTerrainVisual->shader._get() == nullptr || RuntimeTerrainVisual->shader->E[0]._get() == nullptr)
		return false;
	const ShaderElement* element = RuntimeTerrainVisual->shader->E[0]._get();
	const SPass* pass = !element->passes.empty() ? element->passes[0]._get() : nullptr;
	const char* pixelShader = pass != nullptr && pass->ps._get() != nullptr ? pass->ps->cName.c_str() : "<none>";
	const char* vertexShader = pass != nullptr && pass->vs._get() != nullptr ? pass->vs->cName.c_str() : "<none>";
	Msg("* [render-regression] runtime terrain shader='%s' vs='%s' ps='%s' draws=%u target=%ux%u", RuntimeTerrainVisual->shader_name.c_str(), vertexShader, pixelShader, RuntimeTerrainDrawCalls, Target->get_width(), Target->get_height());
	return RuntimeTerrainDrawCalls != 0 && (LightingModeIsStaticRender() || (pixelShader != nullptr && 0 == strncmp(pixelShader, "deffer_base", sizeof("deffer_base") - 1)));
}
#endif

void CRender::render_static()
{
	EnsureStaticLightingResources();
    GPU_EVENT(R1_STATIC_FRAME);
    ps_r_taa_jitter.set(0, 0, -1);
    ps_r_taa_jitter_full.set(ps_r_taa_jitter);
    o.distortion = o.distortion_enabled;
    vis_intersect = false;
    phase = PHASE_NORMAL;
    if (GActorInterface)
    {
        Target->u_setrt(Target->rt_ui_pda, nullptr, nullptr);
        rmNormal();
        GActorInterface->RenderItemUI();
    }
    RCache.set_xform_world(Fidentity);
    ViewBase.CreateFromMatrix(Device.mFullTransform, FRUSTUM_P_LRTB + FRUSTUM_P_FAR);
    View = nullptr;
    HOM.Enable();
    if (!ps_r2_ls_flags.test(R2FLAG_EXP_MT_CALC)) HOM.Render(ViewBase);
    r_pmask(true, true);
    render_main(true);
    L_Shadows->calculate();
    L_Projector->calculate();
    RCache.set_xform_world(Fidentity);
    Target->u_setrt(Target->rt_Generic_0, nullptr, RDepth);
    GRHI->ClearTarget(Target->rt_Generic_0->pRT);
    GRHI->ClearDepthStencil(RDepth, ERHI_CLEAR_TARGET::DEPTH | ERHI_CLEAR_TARGET::STENCIL, 1.f, 0);
    rmNormal();
    RCache.set_Stencil(false);
    RCache.set_ColorWriteEnable();
    r_dsgraph_render_hud();
    r_dsgraph_render_graph(0);
    if (Details) Details->Render();
    r_dsgraph_render_lods(true, false);
    g_pGamePersistent->Environment().RenderSky();
    g_pGamePersistent->Environment().RenderClouds();
    r_pmask(true, false);
    vis_intersect = true;
    L_Dynamic->render(0);
    vis_intersect = false;
    phase = PHASE_NORMAL;
    r_pmask(true, true);
    Target->u_setrt(Target->rt_Generic_0, nullptr, RDepth);
    if (Wallmarks) Wallmarks->Render();
    L_Shadows->render();
    r_dsgraph_render_lods(false, true);
    r_dsgraph_render_graph(1);
    r_pmask(false, true);
    vis_intersect = true;
    L_Dynamic->render(1);
    vis_intersect = false;
    phase = PHASE_NORMAL;
    r_pmask(true, true);
    HOM.Enable();
    PortalTraverser.fade_render();
    r_dsgraph_render_sorted(false);
    // Item UI that lives in the scene keeps the world camera matrices, so it
    // stays attached to its holder instead of following the HUD camera.
    if (!IsScopeViewPass() && !IsSecondaryScene && g_hud && g_hud->RenderWorldItemUIQuery())
    {
        RCache.set_xform_world(Fidentity);
        RCache.set_xform_view(Device.mView);
        RCache.set_xform_project(GetViewProject());
        RCache.set_Stencil(FALSE);
        RCache.set_Z(TRUE);
        g_hud->RenderWorldItemUI();
        RCache.set_xform_world(Fidentity);
    }
    if (!IsScopeViewPass() && g_pGameLevel != nullptr &&
        (!IsSecondaryScene || g_pGameLevel->IsParallel()) &&
        g_pGameLevel->RenderCarUI3DQuery())
    {
        const Fmatrix SavedWorld = RCache.get_xform_world();
        const Fmatrix SavedView = RCache.get_xform_view();
        const Fmatrix SavedProject = RCache.get_xform_project();
        RCache.set_xform_world(Fidentity);
        RCache.set_xform_view(Device.mView);
        RCache.set_xform_project(GetViewProject());
        RCache.set_Stencil(FALSE);
        RCache.set_Z(TRUE);
        g_pGameLevel->RenderCarUI3D();
        RCache.set_xform_world(SavedWorld);
        RCache.set_xform_view(SavedView);
        RCache.set_xform_project(SavedProject);
    }
    r_dsgraph_render_sorted_hud();
    L_Glows->Render();
    g_pGamePersistent->Environment().RenderFlares();
    g_pGamePersistent->Environment().RenderLast();
    Target->u_setrt(Target->rt_Generic_0, nullptr, RDepth);
    g_pGamePersistent->OnRenderPPUI_main(!IsSecondaryScene);
    Target->u_setrt(Target->rt_Generic_1, nullptr, RDepth);
    GRHI->ClearTarget(Target->rt_Generic_1->pRT, ERTColor::Gray);
    r_dsgraph_render_distort();
    g_pGamePersistent->OnRenderPPUI_PP(!IsSecondaryScene);
    Target->u_setrt(Target->rt_Back_Buffer, nullptr, nullptr);
    RCache.set_Element(Target->s_r1_distort->E[0]);
    RCache.set_Geometry(Target->FSTriangleGeom);
    RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, 0, 3, 0, 1);
    Target->phase_pp();
    L_Projector->finalize();
#if defined(IXRAY_UNIT_TEST)
	++StaticLightingFrameCount;
#endif
}

#if defined(IXRAY_UNIT_TEST)
bool CRender::GetDryGlassForTest(Fbox& box) const
{
	return WindowLighting::CurrentDryGlassForTest(box);
}
#endif
