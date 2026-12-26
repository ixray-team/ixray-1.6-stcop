#include "stdafx.h"
#include "RenderThread.h"
#include "ixr.h"
#include "r1_GlowManager.h"
#include "FBasicVisual.h"
#include "../../xrEngine/xr_object.h"
#include "../../xrEngine/CustomHUD.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Environment.h"
#include "SkeletonCustom.h"
#include "LightTrack.h"
#include "dxRenderDeviceRender.h"
#include "dxWallMarkArray.h"
#include "dxUIShader.h"
#include "../../xrCore/git_version.h"

#include "ShaderResourceTraits.h"

#include "RenderInterfaceShared.h"
#include "UpscaleNri.h"
#include "../../xrEngine/EngineAPI.h"
#include "SVGStorage.h"

CRender RImplementation;

//////////////////////////////////////////////////////////////////////////
class CDynamicGlow : public IRender_Glow
{
public:
	bool				bActive;
public:
	CDynamicGlow() : bActive(false)		{ }
	virtual void					set_active			(bool b) override { bActive=b;		}
	virtual bool					get_active			() override { return bActive;	}
	virtual void					set_position		(const Fvector& P) override { }
	virtual void					set_direction		(const Fvector& D) override { }
	virtual void					set_radius			(float R) override { }
	virtual void					set_texture			(const char* name) override { }
	virtual void					set_color			(const Fcolor& C) override { }
	virtual void					set_color			(float r, float g, float b) override { }
};

float r_dtex_range = 50.f;

ICF float ViewDetailTextureRange(const R_dsgraph_structure& Graph)
{
	return Graph.OwnsView ? Graph.ViewParams.DetailTextureRange : r_dtex_range;
}

ShaderElement* CRender::rimp_select_sh_dynamic(const R_dsgraph_structure& Graph, dxRender_Visual* pVisual, float cdist_sq, bool is_hud)
{
	const u32 phase = Graph.ViewPhase();
	if (phase == PHASE_NORMAL)
	{
		// The HUD keeps a blended surface sorted where the world weighs it order-independently
		ShaderElement* World = pVisual->shader->E[ShaderVariant::NormalHQ]._get();
		ShaderElement* Hud = pVisual->shader->E[ShaderVariant::HUD]._get();
		return is_hud && World && World->flags.OrderIndependent && Hud && !Hud->passes.empty() ? Hud : World;
	}
	if (phase == PHASE_SMAP)
		return pVisual->shader->E[ShaderVariant::Shadow]._get();
	return rimp_select_sh_static(Graph, pVisual, cdist_sq);
}

ShaderElement* CRender::rimp_select_sh_static(const R_dsgraph_structure& Graph, dxRender_Visual* pVisual, float cdist_sq)
{
	const u32 phase = Graph.ViewPhase();
	if (phase == PHASE_SMAP)
		return pVisual->shader->E[ShaderVariant::Shadow]._get();
	if (phase == PHASE_REFLECT)
		return pVisual->shader->E[ShaderVariant::Reflection]._get();
	int id = ShaderVariant::NormalLQ;
	if ((_sqrt(cdist_sq) - pVisual->vis.sphere.R) < ViewDetailTextureRange(Graph)) id = ShaderVariant::NormalHQ;
	return pVisual->shader->E[id]._get();
}

// What the renderer does and does not do under its features
void CRender::ApplyPresetOptions()
{
	ApplyVideoSettings();

	// options
	o.sunstatic = false;
	o.noshadows = Core.ParamsData.test(ECoreParams::noshadows);
	o.distortion_enabled = !Core.ParamsData.test(ECoreParams::nodistort);
	o.distortion = o.distortion_enabled;
	o.disasm = Core.ParamsData.test(ECoreParams::disasm);

	ApplyTargetOptions();

	o.dx11_disable_motion_vectors = MotionVectorsDisabled();
	o.DofCompiled = g_RenderFeatures.DepthOfField && (ps_r2_ls_flags.test(R2FLAG_DOF) || (g_pGamePersistent && (g_pGamePersistent->IsDofForced() || g_pGamePersistent->IsDofCameraForced())));
}

//////////////////////////////////////////////////////////////////////////
// Just two static storage
void CRender::create()
{
	Device.seqFrame.Add	(this,REG_PRIORITY_HIGH+0x12345678);
	Device.seqAppStart.Add(&dxRenderDeviceRender::Instance().Resources->Manifest, REG_PRIORITY_HIGH);
	Device.BeginGraphCollect = xr_make_delegate(this, &CRender::BeginGraphCollect);
	Device.CollectGraphs = xr_make_delegate(this, &CRender::CollectGraphs);
	Device.PaceFrame = xr_make_delegate(&Pacer, &FramePacer::Wait);
	Dynamic.Create();

	// hardware
	o.smapsize			= ps_r2_smapsize;

	o.nullrt = false;

	// SMAP / DST
	o.HW_smap_FORMAT = static_cast<u32>(ERHI_FORMAT::R24G8_TYPELESS);

	// nvstencil on NV40 and up
	o.nvstencil = false;
	if (Core.ParamsData.test(ECoreParams::nonvs))
		o.nvstencil	= false;

	// nv-dbt
	o.nvdbt = false;

	RegisterVideoSettingsSupport(true);
	ApplyPresetOptions();
	HasUpscaler = g_RenderFeatures.Upscaling;


	m_bMakeAsyncSS = false;


	if (o.ProceduralRainPuddles)
	{
		RainPuddleWater.Build();
	}
	Target = new CRenderTarget();	// Main target

	// The editor device owns the model pool and the particle library (see ixr_editor.cpp);
	// without a level the editors also need their own sun.
	if (Device.IsEditorMode())
	{
		Lights.LoadEditor();
		EditorCreate();
	}
	else
	{
		Models = new CModelPool();
		PSLibrary.OnCreate();
	}
	rmNormal();


	ForEachViewGraph([](R_dsgraph_structure& Graph)
	{
		Graph.PortalTraverser.initialize();
	});

	xrRender_apply_tf();
	GraphMain.PortalTraverser.initialize();

	Device.ModelDefferClear = xr_make_delegate(this, &CRender::ClearDeferredModels);
}

void CRender::destroy()
{
	// The recorded lists hold the shaders and geometries they name, and the queues what the game let go: held past
	// this point they are let go when the library unloads, after the device
	RenderThread::WaitIdle();
	FrameDraws.Clear();
	RecordedScenes.clear();

	if (Models)
	{
		FreeQueued();
	}

	SettingsWarmup.Stop();
	IdleWarmup.Stop();
	Device.seqAppStart.Remove(&dxRenderDeviceRender::Instance().Resources->Manifest);
	dxRenderDeviceRender::Instance().Resources->Manifest.Save();
	dxRenderDeviceRender::Instance().Resources->ReleaseKeptStages();
	ReleaseMadeShaders();
	NriPasses.Destroy();
	Dynamic.Destroy();
	Device.PaceFrame = nullptr;
	Pacer.Destroy();
	ResetSunShadowCache();
	RainPuddleWater.Destroy();
	HeightfieldShadows.Destroy();
	VFog.Destroy();
	Sky.Destroy();
	Clouds.Destroy();
	Wisps.Destroy();
	// Held past this point it is let go when the library unloads, after the device
	SurfaceProjectorDefault = nullptr;
	PuddleGeom = nullptr;

	m_bMakeAsyncSS = false;

	std::fill(std::begin(DecalLayerTexture), std::end(DecalLayerTexture), shared_str());
	DecalArray = nullptr;
	DecalShader = nullptr;
	GraphMain.PortalTraverser.destroy();

	xr_delete(Target);
	if (Device.IsEditorMode())
	{
		EditorDestroy();
		Lights.Unload();
	}
	else
	{
		xr_delete(Models);
		PSLibrary.OnDestroy();
	}
	Device.seqFrame.Remove(this);

	GraphMain.r_dsgraph_destroy();
	GraphMainStatic.r_dsgraph_destroy();

	ForEachViewGraph([](R_dsgraph_structure& Graph)
	{
		Graph.r_dsgraph_destroy();
		Graph.PortalTraverser.destroy();
	});

	Device.ModelDefferClear = nullptr;
	Device.BeginGraphCollect = nullptr;
	Device.CollectGraphs = nullptr;

	if (HasUpscaler)
		UpscaleNri::Destroy();

	RegisterVideoSettingsSupport(false);
}

void CRender::BeginGraphCollect()
{
	if (RenderThread::IsPipelined() && !IsGraphCollectHere)
	{
		return;
	}

	// The collected graphs hold shader pointers: recompile only before collecting.
	if (!Device.IsEditorMode())
	{
		SyncDof();
		SyncShadingQuality();
		WarmOtherSettings();
	}
	GraphJobs.clear();
	GraphJobsDone.store(0, std::memory_order_relaxed);

	begin_reflection_collect();
	ReflectionJobsEnd = (u32)GraphJobs.size();
}

void CRender::CollectGraphs()
{
	if (RenderThread::IsPipelined() && !(IsGraphCollectHere && g_AppInfo.IsPrimaryThread()))
	{
		return;
	}

	for (u32 Index = 0; Index < (u32)GraphJobs.size(); ++Index)
	{
		GraphCollectJob& Job = GraphJobs[Index];

		if (Job.IsPortalsOnly)
		{
			Job.Graph->Begin(Job.View);
			Job.Graph->Traverse();
		}
		else
		{
			Job.Graph->Build(Job.View);
		}

		GraphJobsDone.store(Index + 1, std::memory_order_release);
		GraphJobsDone.notify_all();
	}
}

void CRender::WaitGraphJobs(u32 Count)
{
	for (u32 Done = GraphJobsDone.load(std::memory_order_acquire); Done < Count; Done = GraphJobsDone.load(std::memory_order_acquire))
	{
		GraphJobsDone.wait(Done, std::memory_order_acquire);
	}
}

// The editors have no sectors: their scene is submitted into the pass's graph
R_dsgraph_structure& CRender::BuildPassGraph(GfxCmdList& Cmd, const GraphView& View)
{
	GraphPass.Begin(View);
	EditorRenderSubspace(Cmd, GraphPass);
	return GraphPass;
}

void CRender::reset_begin() {
	RenderThread::WaitIdle();
	// The pre-render stage runs in parallel with FrameMove, where a reset can start
	Device.PreRenderThread.Wait();
	SettingsWarmup.Stop();
	ReleaseTargets();

	// A restart takes the settings it applies at once: the menu sets them and restarts in the same frame
	IsSettingsForced = true;
	HasUpscaler |= g_RenderFeatures.Upscaling;
	ApplyVideoSettings();
	ApplyTargetOptions();
}

void CRender::ReleaseTargets()
{
	// Its sets refer to targets that are about to be recreated
	NriPasses.Destroy();
	// The froxel fog's targets are written by compute passes, and a target a reset makes again comes back without that
	// use: let go here, the fog makes them anew in its next frame
	VFog.Destroy();
	Sky.Destroy();
	Clouds.Destroy();
	Wisps.Destroy();
	UpscaleNri::ReleaseFrames();
	ResetSunShadowCache();
	// Its compute pass reads the scene depth target, which is recreated
	if (Device.IsEditorMode())
	{
		EditorHiZ.Destroy();
	}

	// The grass outlives a reset: the scene's tables name its models' geometry and shaders, and nothing of it is
	// made of the targets
	xr_delete(Target);
}

void CRender::reset_end()
{
	//	Prevent error on first get data
	if (o.ProceduralRainPuddles)
	{
		RainPuddleWater.Build(GraphMain.b_loaded && g_pGameLevel ? &g_pGameLevel->ObjectSpace : nullptr);
	}
	else
	{
		RainPuddleWater.Destroy();
	}

	MakeTargets();

	if (GraphMain.b_loaded && SceneKeyApplied != SceneKey() && !Device.IsEditorMode())
	{
		RemakeScene();
	}
}

void CRender::MakeTargets()
{
	Target = new CRenderTarget();

	if (L_Glows)
	{
		L_Glows->reset_geometry();
	}

	xrRender_apply_tf();

	// Set this flag true to skip the first render frame,
	// that some data is not ready in the first frame (for example device camera position)
	m_bFirstFrameAfterReset = true;
}

// Models, lights and light trackers the game let go: a frame that is drawn may still hold them
void CRender::FreeQueued()
{
	Models->DeleteQueue();

	for (light* L : v_all_lights_dque)
		xr_delete(L);
	v_all_lights_dque.clear();

	for (IRender_ObjectSpecific*& Track : TrackersToFree)
		xr_delete(Track);
	TrackersToFree.clear();
	TexturesToFree.clear();
}

void CRender::OnFrame()
{
	// With the frames one behind the game the last one is still drawn now: this waits for the frames to meet
	if (!RenderThread::IsPipelined())
	{
		FrameSync();
	}
}

void CRender::FrameSync()
{
	FreeQueued();

	if (RenderThread::IsPipelined())
	{
		Models->DeleteQueuedDeffer();
	}

	// What the last frames learned is written now and then: a list is only written when it has grown
	if ((Device.dwFrame & 511) == 511)
	{
		dxRenderDeviceRender::Instance().Resources->Manifest.Save();
	}
}

void CRender::ClearDeferredModels()
{
	if (!RenderThread::IsPipelined())
	{
		Models->DeleteQueuedDeffer();
	}
}

// The cube's faces are chosen and their graphs built when the frames meet: the frame in flight reads the last ones
void CRender::CollectGraphsNow()
{
	IsGraphCollectHere = true;
	BeginGraphCollect();
	CollectGraphs();
	IsGraphCollectHere = false;
}

// Implementation
IRender_ObjectSpecific* CreateEditorObjectSpecific();

IRender_ObjectSpecific* CRender::ros_create(IRenderable* parent) {
	if (Device.IsEditorMode())
	{
		return CreateEditorObjectSpecific();
	}

	return new CROS_impl();
}

void CRender::ros_destroy(IRender_ObjectSpecific*& p) {
	if (p && RenderThread::IsPipelined())
	{
		TrackersToFree.push_back(p);
		p = nullptr;
		return;
	}

	xr_delete(p);
}

IRenderVisual* CRender::model_Create(const char* name, IReader* data) {
	return Models->Create(name, data);
}

IRenderVisual* CRender::model_CreateChild(const char* name, IReader* data) {
	return Models->CreateChild(name, data);
}

IRenderVisual* CRender::model_Duplicate(IRenderVisual* V) {
	return Models->Instance_Duplicate((dxRender_Visual*)V);
}

void CRender::model_Delete(IRenderVisual*& V, bool bDiscard) {
	dxRender_Visual* pVisual = (dxRender_Visual*)V;
	if (Models != nullptr)
	{
		Models->Delete(pVisual, bDiscard);
	}
	V = 0;
}

void CRender::model_Delete_Deffered(IRenderVisual*& V) {
	dxRender_Visual* pVisual = (dxRender_Visual*)V;
	Models->DeleteDeffered(pVisual);
	V = 0;
}

IRender_DetailModel* CRender::model_CreateDM(IReader* F) {
	CDetail* D = new CDetail();
	D->Load(F);
	return D;
}

void CRender::model_Delete(IRender_DetailModel*& F) {
	if(F) {
		CDetail* D = (CDetail*)F;
		D->Unload();
		xr_delete(D);
		F = nullptr;
	}
}

IRenderVisual* CRender::model_CreatePE(const char* name) {
	PS::CPEDef* SE = PSLibrary.FindPED(name);
	R_ASSERT3(SE, "Particle effect doesn't exist", name);
	return Models->CreatePE(SE);
}

IRenderVisual* CRender::model_CreateParticles(const char* name) {
	PS::CPEDef* SE = PSLibrary.FindPED(name);
	if(SE) {
		return Models->CreatePE(SE);
	}
	else {
		PS::CPGDef* SG = PSLibrary.FindPGD(name);
		R_ASSERT3(SG, "Particle effect or group doesn't exist", name);
		return Models->CreatePG(SG);
	}
}

FSlideWindowItem* CRender::getSWI(int id)
{
	VERIFY(id<int(SWIs.size()));
	return &SWIs[id];
}

IRender_Light* CRender::light_create()
{
	return Lights.Create();
}

IRender_Glow* CRender::glow_create()
{
	return g_RenderFeatures.SpriteGlows ? static_cast<IRender_Glow*>(new CGlow()) : new CDynamicGlow();
}

void CRender::set_Object(IRenderable* O, R_dsgraph_structure* Graph)
{
	(Graph ? *Graph : GraphMain).val_pObject = O;

	// Isolated graphs (sun / reflections) run on PreRenderThread while GraphMain
	// is built on the render thread. Projector and R1 shadows belong to GraphMain.
	if (Graph && Graph != &GraphMain)
		return;

}

CRender::SurfaceParams CRender::getSurface(const char* nameTexture)
{
	CTexture* texture = DEV->_GetPinnedTexture(nameTexture);
	texture->Load();
	SurfaceParams surface = {};
	surface.Surface = RHIUtils::ImGui::Image(texture->pSurface);
	surface.w = (float)texture->get_Width();
	surface.h = (float)texture->get_Height();

	return surface;
}

//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////

CRender::CRender() : m_bFirstFrameAfterReset(false)
{
	GraphMain.Backend = &Backend;
	ForEachViewGraph([this](R_dsgraph_structure& Graph)
	{
		Graph.Backend = &Backend;
	});
	init_cacades();
}

CRender::~CRender()
{
	for(auto& it : SWIs) {
		xr_free(it.sw);
		it.sw = nullptr;
		it.count = 0;
	}
	SWIs.clear();
}

#include "../../xrEngine/GameFont.h"

void CRender::Statistics(CGameFont* _F) {
	CGameFont& F = *_F;
	F.OutSet(250, 35);
	F.OutNext(" **** LT:%2d,LV:%2d **** ", stats.l_total, stats.l_visible);	stats.l_visible = 0;
	F.OutNext("    S(%2d)   | (%2d)NS   ", stats.l_shadowed, stats.l_unshadowed);
	F.OutNext("smap use[%2d], merge[%2d], finalclip[%2d]", stats.s_used, stats.s_merged - stats.s_used, stats.s_finalclip);
	stats.s_used = 0; stats.s_merged = 0; stats.s_finalclip = 0;
	F.OutSkip();
	F.OutNext(" **** Occ-Q(%03.1f) **** ", 100.f * f32(stats.o_culled) / f32(stats.o_queries ? stats.o_queries : 1));
	F.OutNext(" total  : %2d", stats.o_queries);	stats.o_queries = 0;
	F.OutNext(" culled : %2d", stats.o_culled);	stats.o_culled = 0;
	F.OutSkip();
#ifdef DEBUG
	HOM.stats();
#endif
}

static thread_local bool g_EditorInstancing = false;

void CRender::SetEditorInstancing(bool Value)
{
	g_EditorInstancing = Value;
}

bool CRender::IsEditorInstancing() const
{
	return g_EditorInstancing;
}

// The cube of what is around the eye is drawn and read while the frame traces reflections
bool CRender::HasReflectionCube() const
{
	// The cube serves the glass and, without the screen trace, every mirror: not the trace, only the frame of high shading
	// with its occlusion, whose depth pass splits the surfaces it is drawn with
	const ShaderSettings* Settings = ShaderSettingsScope::Current();
	return (Settings ? Settings->OffscreenQuality != 0 : bool(o.offscreen_reflecitons)) && ForwardOcclusionNormals();
}

bool CRender::NeedMotionVectors() const
{
	if (!g_RenderFeatures.MotionVectors)
		return false;

	return (g_RenderFeatures.Upscaling && ps_r_scale_mode >= 2) || 
	       (ps_r2_aa_type == 3) || 
	       ps_r4_mblur_quality > 0;
}

IRender_interface::GenerationLevel CRender::get_generation()
{
	// The game gives the frame the lamps, the actor's shadow and the shadows of a shot of a dynamic renderer
	return IRender_interface::GENERATION_R2;
}

bool CRender::MotionVectorsDisabled() const
{
	// The frame has no G-buffer to write velocity to
	return true;
}

void CRender::SyncDof()
{
	o.DofCompiled = g_RenderFeatures.DepthOfField && (ps_r2_ls_flags.test(R2FLAG_DOF) || (g_pGamePersistent && (g_pGamePersistent->IsDofForced() || g_pGamePersistent->IsDofCameraForced())));
}

void CRender::renderImGuiDebugWindow_SVGStorage()
{
	if (ImGui::Begin("Render Debug - SVG Storage"), &Engine.External.EditorStates[static_cast<u8>(EditorUI::Tools_RenderDebug_SVGStorageViewer)])
	{
		if (DEV)
		{
			CSVGStorage* pStorage = DEV->GetSVGStorage();

			if (pStorage)
			{
				if (ImGui::CollapsingHeader("Runtime"))
				{
					CTextureAtlas* pDefault = pStorage->get_atlas(_kSVGStorage_DefaultAtlasID);

					auto p_atlas_draw = [](const CTextureAtlas* pAtlas) -> void
					{
						static bool _ViewerState_EnableDeleting = false;
						static xr_stack_string<256> _ViewerState_QueryResult;
						static float _ViewerState_QueryWidth = 0.0f;
						static float _ViewerState_QueryHeight = 0.0f;

						char name[32];
						xr_sprintf(name, sizeof(name), "[%d] %s", pAtlas->getID(), _kSVGStorage_DefaultAtlasName);

						if (ImGui::CollapsingHeader(name))
						{
							const auto& elements = pAtlas->getElements();

							ImGui::SeparatorText("Atlas Info");

							ImGui::Text("width: %.2f", float(pAtlas->getWidth()));
							ImGui::Text("height: %.2f", float(pAtlas->getHeight()));

							ImGui::Checkbox("Deleting", &_ViewerState_EnableDeleting);

							ImGui::DragFloat("w", &_ViewerState_QueryWidth);
							ImGui::DragFloat("h", &_ViewerState_QueryHeight);

							if (ImGui::Button("find nearest"))
							{
								const auto* pElement = pAtlas->findNearest(_ViewerState_QueryWidth, _ViewerState_QueryHeight);

								if (pElement)
								{
									xr_sprintf(_ViewerState_QueryResult.data(), _ViewerState_QueryResult.max_size(), "w: %.2f h: %.2f\nx: %.2f y: %.2f\nu0: %.2f v0: %.2f u1: %.2f v1: %.2f", pElement->w(), pElement->h(), pElement->x(), pElement->y(), pElement->u0(pAtlas->getWidth()), pElement->v0(pAtlas->getHeight()), pElement->u1(pAtlas->getWidth()), pElement->v1(pAtlas->getHeight()));
								}
								else
								{
									_ViewerState_QueryResult.clear();
									xr_sprintf(_ViewerState_QueryResult.data(), _ViewerState_QueryResult.max_size(), "failed to obtain element!");
								}
							}

							if (_ViewerState_QueryResult.empty() == false)
							{
								ImGui::SameLine();
								if (ImGui::Button("Reset"))
								{
									_ViewerState_QueryResult.clear();
								}

								ImGui::Text("Nearest Query:");
								ImGui::Text("%s", _ViewerState_QueryResult.c_str());
							}


							ImGui::SeparatorText("Elements");
							ImGui::Text("amount: %zu", elements.size());

							ImGui::SeparatorText("Atlas");

							float atlasPixelW = pAtlas->getWidth();
							float atlasPixelH = pAtlas->getHeight();

							ImVec2 atlasDisplaySize = ImVec2((float)atlasPixelW, (float)atlasPixelH);

							ImGui::Image(pAtlas->getResource(), atlasDisplaySize, ImVec2(0, 0), ImVec2(1, 1), ImVec4(1, 1, 1, 1), ImVec4(1, 1, 1, 1));

							ImVec2 atlasMin = ImGui::GetItemRectMin();
							ImVec2 atlasMax = ImGui::GetItemRectMax();
							ImVec2 atlasOnScreenSize = ImVec2(atlasMax.x - atlasMin.x, atlasMax.y - atlasMin.y);

							float scaleX = atlasOnScreenSize.x / (float)atlasPixelW;
							float scaleY = atlasOnScreenSize.y / (float)atlasPixelH;

							ImVec2 parentCursorBackup = ImGui::GetCursorPos();

							int hoveredIndex = -1;
							ImVec2 hoveredSubMin, hoveredSubSize;

							ImVec2 mousePos = ImGui::GetMousePos();

							bool break_called = false;
							u32 hovered_icon_w;
							u32 hovered_icon_h;
							float hovered_icon_x;
							float hovered_icon_y;

							float hovered_icon_u0;
							float hovered_icon_v0;
							float hovered_icon_u1;
							float hovered_icon_v1;

							int i = 0;
							for (const auto& element : elements)
							{
								ImVec2 subMin = ImVec2(
									atlasMin.x + 1 + element.x() * scaleX,
									atlasMin.y + 1 + element.y() * scaleY
								);

								ImVec2 subSize = ImVec2(
									element.w() * scaleX,
									element.h() * scaleY
								);
								ImVec2 subMax = ImVec2(subMin.x + subSize.x, subMin.y + subSize.y);


								if (mousePos.x >= subMin.x && mousePos.x <= subMax.x &&
									mousePos.y >= subMin.y && mousePos.y <= subMax.y)
								{
									hoveredIndex = i;

									hovered_icon_w = element.w();
									hovered_icon_h = element.h();
									hovered_icon_x = element.x();
									hovered_icon_y = element.y();

									hovered_icon_u0 = element.u0(pAtlas->getWidth());
									hovered_icon_v0 = element.v0(pAtlas->getHeight());

									hovered_icon_u1 = element.u1(pAtlas->getWidth());
									hovered_icon_v1 = element.v1(pAtlas->getHeight());

									hoveredSubMin = subMin;
									hoveredSubSize = subSize;
									break_called = true;
									break; // stop after first hit (assuming subregions donâ€™t overlap)
								}

								++i;
							}

							i = 0;

							bool hovered_icon_clicked = false;
							for (const auto& element : elements)
							{
								ImVec2 subMin = ImVec2(
									atlasMin.x + 1 + element.x() * scaleX,
									atlasMin.y + 1 + element.y() * scaleY
								);
								ImVec2 subSize = ImVec2(
									element.w() * scaleX,
									element.h() * scaleY
								);


								ImU32 borderColor = (i == hoveredIndex)
														? IM_COL32(255, 255, 0, 255) // yellow
														: IM_COL32(255, 0, 0, 255);	 // red


								ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(0, 0));
								ImGui::PushStyleColor(ImGuiCol_ChildBg, ImVec4(0, 0, 0, 0));

								ImGuiWindowFlags childFlags =
									ImGuiWindowFlags_NoTitleBar |
									ImGuiWindowFlags_NoResize |
									ImGuiWindowFlags_NoMove |
									ImGuiWindowFlags_NoScrollbar |
									ImGuiWindowFlags_NoScrollWithMouse |
									ImGuiWindowFlags_NoSavedSettings;

								ImGui::SetCursorScreenPos(subMin);
								char subRegionChildId[48];
								xr_sprintf(subRegionChildId, sizeof(subRegionChildId), "SubRegion##%d", i);
								ImGui::BeginChild(
									subRegionChildId,
									subSize,
									/*border=*/false,
									childFlags
								);


								ImDrawList* dl = ImGui::GetWindowDrawList();
								ImVec2 rectMin = ImVec2(subMin.x - 0.5f, subMin.y);
								ImVec2 rectMax = ImVec2(subMin.x + subSize.x + 0.5f, subMin.y + subSize.y);

								dl->AddRect(rectMin, rectMax, borderColor, 0.0f, 0, 2.0f);


								ImGui::Dummy(subSize);

								if (i == hoveredIndex)
								{
									hovered_icon_clicked = ImGui::IsItemClicked();
								}

								ImGui::EndChild();
								ImGui::PopStyleColor();
								ImGui::PopStyleVar();


								ImGui::SetCursorPos(parentCursorBackup);

								++i;
							}


							if (hoveredIndex >= 0 && hovered_icon_w && hovered_icon_h)
							{
								bool clicked = ImGui::IsItemClicked();

								if (_ViewerState_EnableDeleting)
								{
									if (hovered_icon_clicked)
									{
										// yeah slow (prob dumb), but it is for debug purposes, so there's no need to point out on that thing, seriously :/
										// upd: we don't need to make removeElement as const since it is obvious write operation and must be accessible only when we have non const pointer (like we don't read, but this viewer is for reading mainly)
										const_cast<CTextureAtlas*>(pAtlas)->removeElement(hovered_icon_w, hovered_icon_h);
									}
								}

								ImGui::BeginTooltip();
								ImGui::Text("Lookup id: %d", hoveredIndex);
								ImGui::SeparatorText("Dimensions");
								ImGui::Text("w=%.2f h=%.2f", float(hovered_icon_w), float(hovered_icon_h), hovered_icon_x, hovered_icon_y);
								ImGui::SeparatorText("Offset");
								ImGui::Text("x=%.2f y=%.2f", hovered_icon_x, hovered_icon_y);
								ImGui::SeparatorText("UV");
								ImGui::Text("u0=%.2f v0=%.2f\nu1=%.2f v1=%.2f", hovered_icon_u0, hovered_icon_v0, hovered_icon_u1, hovered_icon_v1);


								ImGui::EndTooltip();
							}
						}
					};

					p_atlas_draw(pDefault);
					const auto& atlases = pStorage->get_atlases();

					for (const auto& atlas : atlases)
					{
						p_atlas_draw(&atlas);
					}
				}

				if (ImGui::CollapsingHeader("Cache"))
				{
#ifdef DEBUG
					xr_vector<CSVGStorage::SvgDebugCacheTableRow> rows;
					pStorage->DebugCollectSvgCacheRows(rows);
					if (ImGui::Button("Invalidate document LRU"))
					{
						pStorage->InvalidateAllSvgDocuments();
					}
					ImGui::Text(
						"doc LRU hits: %llu misses: %llu",
						static_cast<unsigned long long>(pStorage->DebugGetSvgDocCacheHits()),
						static_cast<unsigned long long>(pStorage->DebugGetSvgDocCacheMisses())
					);
					ImGui::Text("new atlas allocations: %llu", static_cast<unsigned long long>(pStorage->DebugGetSvgNewAtlasAllocCount()));
					if (pStorage->DebugGetSvgRenderToBitmapSamples() > 0)
					{
						const double avgNs = static_cast<double>(pStorage->DebugGetSvgRenderToBitmapNsAccum()) /
											 static_cast<double>(pStorage->DebugGetSvgRenderToBitmapSamples());
						ImGui::Text("renderToBitmap avg ns: %.0f", avgNs);
					}
					if (ImGui::Button("Reset SVG metrics"))
					{
						pStorage->DebugResetSvgMetrics();
					}
					if (ImGui::BeginTable("svg_cache", 4, ImGuiTableFlags_Borders))
					{
						ImGui::TableSetupColumn("key");
						ImGui::TableSetupColumn("variants");
						ImGui::TableSetupColumn("pixels");
						ImGui::TableSetupColumn("last access");
						ImGui::TableHeadersRow();
						for (const auto& r : rows)
						{
							ImGui::TableNextRow();
							ImGui::TableNextColumn();
							ImGui::TextUnformatted(r.tableKey.c_str());
							ImGui::TableNextColumn();
							ImGui::Text("%u", r.variantCount);
							ImGui::TableNextColumn();
							ImGui::Text("%u", r.totalRasterPixels);
							ImGui::TableNextColumn();
							ImGui::Text("%llu", static_cast<unsigned long long>(r.lastAccessSeq));
						}
						ImGui::EndTable();
					}
#endif
				}
			}
		}
	}

	ImGui::End();
}

CDB::MODEL* CRender::GetHOMModel()
{
	return RImplementation.HOM.GetHOMModel();
}

xr_vector<u32>* CRender::GetHOMInvaltids()
{
	return RImplementation.HOM.get_invaltids();
}
