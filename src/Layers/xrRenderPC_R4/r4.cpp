#include "stdafx.h"
#include "r4.h"

#include "r1_GlowManager.h"
#include "FBasicVisual.h"
#include "FVisual.h"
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

#include "3DFluid/dx103DFluidManager.h"
#include "ShaderResourceTraits.h"
#include "blenders/Blender.h"

#include "RenderInterfaceShared.h"
#include "OverlayAPI/DLSSWrapper.h"
#include "../../xrEngine/EngineAPI.h"
#include "r1_LightPPA.h"

CRender PrimaryRender;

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

ShaderElement* CRender::rimp_select_sh_dynamic(dxRender_Visual* pVisual, float cdist_sq, bool is_hud)
{
	if (LightingModeIsStaticRender())
	{
		if (val_bUI && pVisual->shader->E[SE_R1_UI])
			return pVisual->shader->E[SE_R1_UI]._get();
		if (phase == PHASE_NORMAL)
			return pVisual->shader->E[L_Projector && L_Projector->shadowing() ? SE_R1_NORMAL_HQ : SE_R1_NORMAL_LQ]._get();
		return rimp_select_sh_static(pVisual, cdist_sq);
	}
	if (!!RImplementation.val_bUI)
	{
		if (auto* Element = pVisual->shader->UIElement._get())
		{
			return Element;
		}
		if (auto pSh = pVisual->shader->E[SE_R2_UI]._get())
		{
			return pSh;
		}

		return pVisual->shader->E[SE_R2_NORMAL_LQ]._get();
	}

	int id = SE_R2_SHADOW;

	if (CRender::PHASE_NORMAL == RImplementation.phase)
	{
		if (is_hud)
		{
			if (auto pSh = pVisual->shader->E[SE_R2_HUD]._get())
			{
				return pSh;
			}
		}

		id = ((_sqrt(cdist_sq) - pVisual->vis.sphere.R) < r_dtex_range || psDeviceFlags.test(rsClearBB)) ? SE_R2_NORMAL_HQ : SE_R2_NORMAL_LQ;
	}
	else if (CRender::PHASE_REFLECT == RImplementation.phase) 
	{
		id = SE_R2_REFLECTIONS;
	}

	return pVisual->shader->E[id]._get();
}

ShaderElement* CRender::rimp_select_sh_static(dxRender_Visual* pVisual, float cdist_sq)
{
	if (LightingModeIsStaticRender())
	{
		int id = SE_R1_NORMAL_LQ;
		if (phase == PHASE_POINT) id = SE_R1_LPOINT;
		else if (phase == PHASE_SPOT) id = SE_R1_LSPOT;
		else if (phase == PHASE_LMODELS) id = SE_R1_LMODELS;
		else if ((_sqrt(cdist_sq) - pVisual->vis.sphere.R) < r_dtex_range) id = SE_R1_NORMAL_HQ;
		return pVisual->shader->E[id]._get();
	}
	int id = SE_R2_SHADOW;

	if (CRender::PHASE_NORMAL == RImplementation.phase)
	{
		id = ((_sqrt(cdist_sq) - pVisual->vis.sphere.R) < r_dtex_range || psDeviceFlags.test(rsClearBB)) ? SE_R2_NORMAL_HQ : SE_R2_NORMAL_LQ;
	}
	else if (CRender::PHASE_REFLECT == RImplementation.phase)
	{
		id = SE_R2_REFLECTIONS;
	}

	return pVisual->shader->E[id]._get();
}

static class cl_parallax : public RHIShaderConstant::Setup 
{
	virtual void setup(RHIShaderConstant* C) override
	{
		float h = ps_r2_df_parallax_h;
		RCache.set_c(C, h, -h / 2.f, 1.f / r_dtex_range, 1.f / r_dtex_range);
	}
} binder_parallax;

static class cl_LOD : public RHIShaderConstant::Setup
{
	virtual void setup(RHIShaderConstant* C) override
	{
		RCache.LOD.set_LOD(C);
	}
} binder_LOD;

static class cl_pos_decompress_params2 : public RHIShaderConstant::Setup
{
	virtual void setup(RHIShaderConstant* C) override
	{
		RCache.set_c(C, RCache.get_width(), RCache.get_height(), 1.0f / RCache.get_width(), 1.0f / RCache.get_height());

	}
} binder_pos_decompress_params2;

static class cl_water_intensity : public RHIShaderConstant::Setup		
{
	virtual void setup	(RHIShaderConstant* C) override
	{
		CEnvDescriptor&	E = *g_pGamePersistent->Environment().CurrentEnv;
		float fValue = E.m_fWaterIntensity;

		RCache.set_c(C, fValue, fValue, fValue, 0);
	}
}	binder_water_intensity;

static class RainPuddleWaterBoundsSetup : public RHIShaderConstant::Setup
{
	virtual void setup(RHIShaderConstant* Constant) override
	{
		RCache.set_c(Constant, RImplementation.RainPuddleWater.GetBounds());
	}
} g_RainPuddleWaterBoundsBinder;

static class RainPuddleWaterHeightRangeSetup : public RHIShaderConstant::Setup
{
	virtual void setup(RHIShaderConstant* Constant) override
	{
		RCache.set_c(Constant, RImplementation.RainPuddleWater.GetHeightRange());
	}
} g_RainPuddleWaterHeightRangeBinder;

static class RainPuddleControlSetup : public RHIShaderConstant::Setup
{
	virtual void setup(RHIShaderConstant* Constant) override
	{
		const bool Enabled = RImplementation.o.RainPuddles && ps_r2_ls_flags_ext.test(R4FLAG_RAIN_PUDDLES);
		RCache.set_c(Constant, Enabled ? 1.0f : 0.0f, 0.0f, 0.0f, 0.0f);
	}
} g_RainPuddleControlBinder;

static class cl_invP : public RHIShaderConstant::Setup
{
	virtual void setup(RHIShaderConstant* C) override
	{
		if (RImplementation.IsScopeViewPass())
		{
			RCache.set_c(C, RImplementation.GetScopeView().GetCamera().GetInverseProject());
			return;
		}

		thread_local Fmatrix Projection{};
		thread_local Fmatrix Result{};
		thread_local bool Valid = false;
		if (!Valid || 0 != memcmp(&Projection, &Device.mProject_saved, sizeof(Fmatrix)))
		{
			Projection = Device.mProject_saved;
			Result.invert44(Projection);
			Valid = true;
		}

		RCache.set_c(C, Result);
	}
}	binder_invP;

static class cl_invP_hud : public RHIShaderConstant::Setup
{
	virtual void setup(RHIShaderConstant* C) override
	{
		if (RImplementation.GetScopeView().DrawsHud())
		{
			RCache.set_c(C, RImplementation.GetScopeView().GetHudInverseProject());
			return;
		}

		thread_local Fmatrix Projection{};
		thread_local Fmatrix Result{};
		thread_local bool Valid = false;
		if (!Valid || 0 != memcmp(&Projection, &Device.mProject_hud, sizeof(Fmatrix)))
		{
			Projection = Device.mProject_hud;
			Result.invert44(Projection);
			Valid = true;
		}

		RCache.set_c(C, Result);
	}
}	binder_invP_hud;

static class cl_sun_shafts_intensity : public RHIShaderConstant::Setup		
{
	virtual void setup	(RHIShaderConstant* C) override
	{
		CEnvDescriptor&	E = *g_pGamePersistent->Environment().CurrentEnv;
		float fValue = E.m_fSunShaftsIntensity;
		RCache.set_c(C, fValue, fValue, fValue, 0);
	}
}	binder_sun_shafts_intensity;

static class cl_alpha_ref	: public RHIShaderConstant::Setup 
{
	virtual void setup (RHIShaderConstant* C) override
	{
		auto Callback = [C](u32 m_uiAlphaRef)
		{
			RCache.set_c(C, (float)m_uiAlphaRef / 255.0f);
		};
		GRHI->StateManager->BindAlphaRefCallback(Callback);
	}
} binder_alpha_ref;

static class cl_m_shadow_sun : public RHIShaderConstant::Setup
{
	virtual void setup	(RHIShaderConstant* C) override
	{
		for(int i = 0; i < 3; i++)
		{
			Fmatrix Transform;
			Fvector4 Capture, Warp;
			RImplementation.GetSunShadowConstants(i, Transform, Capture, Warp);
			RCache.set_ca(C, i, Transform);
		}
	}
}	binder_m_shadow_sun;

class SunShadowArrayConstant final : public RHIShaderConstant::Setup
{
public:
	explicit SunShadowArrayConstant(bool IsWarpValue) : IsWarp(IsWarpValue) {}
	~SunShadowArrayConstant() override = default;

	virtual void setup(RHIShaderConstant* Constant) override
	{
		for (u32 Index = 0; Index < 3; ++Index)
		{
			Fmatrix Transform;
			Fvector4 Capture, Warp;
			RImplementation.GetSunShadowConstants(Index, Transform, Capture, Warp);
			RCache.set_ca(Constant, Index, IsWarp ? Warp : Capture);
		}
	}

private:
	bool IsWarp;
};

class SunShadowCacheConstant final : public RHIShaderConstant::Setup
{
public:
	SunShadowCacheConstant() = default;
	~SunShadowCacheConstant() override = default;

	virtual void setup(RHIShaderConstant* Constant) override
	{
		RCache.set_c(Constant, float(RImplementation.GetSunShadowCacheMode()), 0, 0, 0);
	}
};

static SunShadowArrayConstant g_SunCaptureConstant(false);
static SunShadowArrayConstant g_SunWarpConstant(true);
static SunShadowCacheConstant g_SunCacheConstant;

template <typename T>
class cl_m_dev_cal : public RHIShaderConstant::Setup
{
	T* value{};

public:
	cl_m_dev_cal(T* inval)
	{
		value = inval;
	}

	virtual void setup(RHIShaderConstant* C) override
	{
		RCache.set_c(C, *value, 0.f, 0.f, 0.f);
	}
};

//////////////////////////////////////////////////////////////////////////
thread_local CRender* g_R4SceneContext = nullptr;

CRenderSceneScope::CRenderSceneScope(CRender* Scene) : Previous(g_R4SceneContext), PreviousRender(::Render)
{
	if (Scene != nullptr)
	{
		g_R4SceneContext = Scene;
		::Render = Scene;
	}
}

CRenderSceneScope::~CRenderSceneScope()
{
	g_R4SceneContext = Previous;
	::Render = PreviousRender;
}

IRender_interface* CRender::create_scene()
{
	if (IsSecondaryScene || Device.IsEditorMode())
		return nullptr;

	xrCriticalSectionGuard contextGuard(&Engine.Sheduler.UpdateMutex());
	CRender* scene = new CRender();
	scene->IsSecondaryScene = true;
	// Definitions are immutable and owned by the primary renderer; scenes own
	// their particle instances, not a second global PAC library.
	scene->PSLibrary.ShareDefinitions(PrimaryRender.PSLibrary);
	string64 prefix;
	xr_sprintf(prefix, "scene_%p/", scene);
	scene->SceneResourcePrefix = prefix;
	IRender_interface* previous = ::Render;
	::Render = scene;
	try
	{
		scene->create();
	}
	catch (const std::exception& error)
	{
		Msg("! R4 scene initialization failed: %s; renderer=%p secondary=%d models=%p", error.what(), scene, scene->IsSecondaryScene, scene->Models);
		::Render = previous;
		scene->destroy();
		xr_delete(scene);
		return nullptr;
	}
	catch (...)
	{
		Msg("! R4 scene initialization failed with a non-standard exception; renderer=%p secondary=%d models=%p", scene, scene->IsSecondaryScene, scene->Models);
		::Render = previous;
		scene->destroy();
		xr_delete(scene);
		return nullptr;
	}
	::Render = previous;
#if defined(IXRAY_UNIT_TEST)
	Msg("* R4 scene created: renderer=%p secondary=%d models=%p", scene, scene->IsSecondaryScene, scene->Models);
#endif
	return scene;
}

namespace RenderSceneDetail
{
	class CCoreSizeScope
	{
	public:
		CCoreSizeScope(u32 width, u32 height) : Previous(HalfTarget)
		{
			HalfTarget.set(static_cast<int>(width), static_cast<int>(height));
		}
		~CCoreSizeScope()
		{
			HalfTarget = Previous;
		}

	private:
		Ivector2 Previous;
	};
}

bool CRender::resize_scene(u32 width, u32 height)
{
	if (!IsSecondaryScene || Target == nullptr || width == 0 || height == 0 || width > 16384 || height > 16384)
		return false;
	if (Target->get_width() == width && Target->get_height() == height)
		return true;

	SceneTextureLists.clear();
	CRenderSceneScope SceneScope(this);
	RenderSceneDetail::CCoreSizeScope CoreSize(width, height);
	CRHIOutputState Output;
	Output.Capture();
	CRHIOutputState::Unbind();
	const u32 savedWidth = Device.TargetWidth;
	const u32 savedHeight = Device.TargetHeight;
	Device.TargetWidth = width;
	Device.TargetHeight = height;
	CRenderTarget* previous = Target;
	const xr_string previousPrefix = SceneResourcePrefix;
	string64 resizePrefix;
	xr_sprintf(resizePrefix, "resize_%u/", ++SceneResizeRevision);
	SceneResourcePrefix += resizePrefix;
	Target = nullptr;
	try
	{
		Target = new CRenderTarget();
	}
	catch (...)
	{
		SceneResourcePrefix = previousPrefix;
		xr_delete(Target);
		Target = previous;
		Device.TargetWidth = savedWidth;
		Device.TargetHeight = savedHeight;
		Output.Restore();
		Msg("! R4 scene target allocation failed: %ux%u; retaining the previous target", width, height);
		return false;
	}
	SceneResourcePrefix = previousPrefix;
	Device.TargetWidth = savedWidth;
	Device.TargetHeight = savedHeight;
	CRHIOutputState::Unbind();
	xr_delete(previous);
	Output.Restore();
	m_bFirstFrameAfterReset = true;
	Msg("* R4 scene target resized to %ux%u", width, height);
	return true;
}

void CRender::destroy_scene()
{
	if (!IsSecondaryScene)
		return;
	destroy();
	xr_delete(this);
}

IRHIShaderResourceView* CRender::get_scene_color() const
{
	if (Target == nullptr || !Target->rt_Back_Buffer || Target->rt_Back_Buffer->pTexture == nullptr)
		return nullptr;
	return Target->rt_Back_Buffer->pTexture->get_SRView();
}

IRHIShaderResourceView* CRender::get_scene_ui_color() const
{
	if (Target == nullptr || !Target->rt_BackbufferLUT || Target->rt_BackbufferLUT->pTexture == nullptr)
		return nullptr;
	return Target->rt_BackbufferLUT->pTexture->get_SRView();
}

void CRender::set_scene_render_target()
{
	if (Target != nullptr)
		Target->u_setrt(Target->rt_BackbufferLUT, 0, 0, 0);
}

void CRender::set_scene_overlay_target()
{
	if (Target != nullptr)
	{
		Target->u_setrt(Target->rt_Back_Buffer, 0, 0, 0);
		rmNormal();
	}
}

IRHIShaderResourceView* CRender::get_scene_texture(const char* name) const
{
	if (Target == nullptr || name == nullptr)
		return nullptr;
	if (0 == xr_strcmp(name, "terrain_texture"))
	{
		if (RuntimeTerrainVisual == nullptr || RuntimeTerrainVisual->shader._get() == nullptr || RuntimeTerrainVisual->shader->E[0]._get() == nullptr)
			return nullptr;
		ShaderElement* element = RuntimeTerrainVisual->shader->E[0]._get();
		if (element->passes.empty() || element->passes[0] == nullptr || element->passes[0]->T._get() == nullptr)
			return nullptr;
		for (const auto& binding : *element->passes[0]->T)
		{
			if (binding.first == 0)
				return binding.second != nullptr ? binding.second->GetView() : nullptr;
		}
		return nullptr;
	}
	if (0 == xr_strcmp(name, "material"))
		return Target->t_material != nullptr ? Target->t_material->get_SRView() : nullptr;
	const CRT* texture = nullptr;
	if (0 == xr_strcmp(name, "final"))
		texture = Target->rt_Back_Buffer._get();
	else if (0 == xr_strcmp(name, "color"))
		texture = Target->rt_Color._get();
	else if (0 == xr_strcmp(name, "normal"))
		texture = Target->rt_Normal._get();
	else if (0 == xr_strcmp(name, "position"))
		texture = Target->rt_Position._get();
	else if (0 == xr_strcmp(name, "accumulator"))
		texture = Target->rt_Accumulator._get();
	else if (0 == xr_strcmp(name, "forward"))
		texture = Target->rt_Generic_0._get();
	else if (0 == xr_strcmp(name, "distortion"))
		texture = Target->rt_Generic_1._get();
	if (texture == nullptr || texture->pTexture == nullptr)
		return nullptr;
	return texture->pTexture->get_SRView();
}

shared_str CRender::scene_resource_name(const char* name) const
{
	if (name == nullptr || SceneResourcePrefix.empty() || strncmp(name, "$user$", 6) != 0)
		return shared_str(name);
	if (strncmp(name + 6, SceneResourcePrefix.c_str(), SceneResourcePrefix.size()) == 0)
		return shared_str(name);
	xr_string qualified = "$user$" + SceneResourcePrefix + (name + 6);
	return shared_str(qualified.c_str());
}

STextureList* CRender::resolve_scene_textures(STextureList* textures)
{
	if (textures == nullptr || SceneResourcePrefix.empty())
		return textures;
	const bool registered = (textures->dwFlags & xr_resource_flagged::RF_REGISTERED) != 0;
	if (const auto found = SceneTextureLists.find(textures); found != SceneTextureLists.end())
	{
		if (registered || textures->equal(*found->second.Source))
			return found->second.Resolved._get();
		SceneTextureLists.erase(found);
	}

	ref_texture_list source;
	if (registered)
		source = ref_texture_list(textures);
	else
	{
		source = ref_texture_list(new STextureList());
		source->_copy(*textures);
	}
	STextureList resolved;
	for (const auto& [stage, texture] : *textures)
	{
		if (texture == nullptr || strncmp(texture->cName.c_str(), "$user$", 6) != 0)
			resolved.emplace_back(stage, texture);
		else
			resolved.emplace_back(stage, DEV->_CreateTexture(scene_resource_name(texture->cName.c_str()).c_str()));
	}
	SSceneTextureList lists{ source, DEV->_CreateTextureList(resolved) };
	const auto [it, inserted] = SceneTextureLists.emplace(textures, lists);
	return it->second.Resolved._get();
}

void CRender::create()
{
	Engine.External.SetSkinningMode();
	if (!Device.IsEditorMode())
	{
		Models = new CModelPool(!IsSecondaryScene);
		Models->Owner = this;
#if defined(IXRAY_UNIT_TEST)
		Msg("* R4 model pool created: renderer=%p secondary=%d pool=%p", this, IsSecondaryScene, Models);
#endif
	}

	if (!IsSecondaryScene)
		Device.seqFrame.Add	(this,REG_PRIORITY_HIGH+0x12345678);

	// hardware
	o.smapsize			= ps_r2_smapsize;

	o.nullrt = false;

	// SMAP / DST
	o.HW_smap_FORMAT = DXGI_FORMAT_R24G8_TYPELESS; 

	// nvstencil on NV40 and up
	o.nvstencil = false;
	if (Core.ParamsData.test(ECoreParams::nonvs))
		o.nvstencil	= false;

	// nv-dbt
	o.nvdbt = false;

	// options
	o.sunstatic = LightingModeIsStaticRender() || !ps_r2_ls_flags.test(R2FLAG_SUN);
	// Volumetric fluid storage is still a device-wide service. A secondary
	// scene keeps the stock lighting and weather, but does not replace that service.
	o.volumetricfog = !IsSecondaryScene && LightingModeIsDynamicRender() && ps_r2_ls_flags.test(R3FLAG_VOLUMETRIC_SMOKE);
	o.noshadows = Core.ParamsData.test(ECoreParams::noshadows);
	o.distortion_enabled = !Core.ParamsData.test(ECoreParams::nodistort);
	o.distortion = o.distortion_enabled;
	o.disasm = Core.ParamsData.test(ECoreParams::disasm);

	if(LightingModeIsDynamicRender() && !EngineExternal().ShadersOptions.contains(xr_string("USE_LEGACY_LIGHT")))
	{
		o.deffered_reflecitons = true; //!!ps_r2_ls_flags_ext.test(R4FLAG_SSLR_ON_WORLD);
		o.offscreen_reflecitons = true; //!!ps_r2_ls_flags_ext.test(R4FLAG_OFFSCREEN_REFLECTIONS);
		o.dx11_use_legacy_light = false;
	}
	else
	{
		o.deffered_reflecitons = o.offscreen_reflecitons = false;
		o.dx11_use_legacy_light = true;
	}

	if (LightingModeIsStaticRender())
		o.deffered_reflecitons = o.offscreen_reflecitons = false;

	o.RainPuddles = LightingModeIsDynamicRender() && ps_r2_ls_flags_ext.test(R4FLAG_RAIN_PUDDLES);
	UpdateRainPuddleMode();

	o.dx11_disable_motion_vectors = MotionVectorsDisabled();
	UpdateDefaultShaderOptions();

	o.dx11_allow_wboit_transparency = LightingModeIsDynamicRender() && !!EngineExternal().ShadersOptions.contains(xr_string("ALLOW_WBOIT_TRANSPARENCY"));

	o.dx11_enable_tessellation = LightingModeIsDynamicRender() && RFeatureLevel >= D3D_FEATURE_LEVEL_11_0 && ps_r2_ls_flags_ext.test(R2FLAGEXT_ENABLE_TESSELLATION);

	// Constant binders dispatch through the active scene; register them once.
	if (!IsSecondaryScene)
	{
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("pos_decompression_params2", &binder_pos_decompress_params2);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("sun_shafts_intensity", &binder_sun_shafts_intensity);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("water_intensity", &binder_water_intensity);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("RainPuddleWaterBounds", &g_RainPuddleWaterBoundsBinder);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("RainPuddleWaterHeightRange", &g_RainPuddleWaterHeightRangeBinder);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("RainPuddleControl", &g_RainPuddleControlBinder);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("m_shadow_sun", &binder_m_shadow_sun);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("SunCaptureDirectionDepth", &g_SunCaptureConstant);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("SunReceiverWarpBias", &g_SunWarpConstant);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("SunCacheParams", &g_SunCacheConstant);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("m_AlphaRef", &binder_alpha_ref);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("parallax", &binder_parallax);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("triLOD", &binder_LOD);

	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("m_invP_hud", &binder_invP_hud);
	dxRenderDeviceRender::Instance().Resources->RegisterConstantSetup("m_invP", &binder_invP);

	static cl_m_dev_cal m_dev_cal1(&ps_r__test_exp_to_shaders_1);
	static cl_m_dev_cal m_dev_cal2(&ps_r__test_exp_to_shaders_2);
	static cl_m_dev_cal m_dev_cal3(&ps_r__test_exp_to_shaders_3);
	static cl_m_dev_cal m_dev_cal4(&ps_r__test_exp_to_shaders_4);

	DEV->RegisterConstantSetup("test_exp_to_shaders_1", &m_dev_cal1);
	DEV->RegisterConstantSetup("test_exp_to_shaders_2", &m_dev_cal2);
	DEV->RegisterConstantSetup("test_exp_to_shaders_3", &m_dev_cal3);
	DEV->RegisterConstantSetup("test_exp_to_shaders_4", &m_dev_cal4);

	}

	c_lmaterial = "L_material";
	c_sbase = "s_base";

	m_bMakeAsyncSS = false;

	if (LightingModeIsDynamicRender())
	{
		if (!IsSecondaryScene)
			g_DLSSWrapper.Create();
	}
	else
		L_Dynamic = new CLightR_Manager();

	if (o.ProceduralRainPuddles)
	{
		RainPuddleWater.Build();
	}
	Target = new CRenderTarget();	// Main target

	// The editor device owns the model pool and the particle library (see r4_editor.cpp);
	// without a level the editors also need their own sun.
	if (Device.IsEditorMode())
	{
		Lights.LoadEditor();
		EditorCreate();
	}
	else
	{
		if (!IsSecondaryScene)
			PSLibrary.OnCreate();
	}
	HWOCC.occq_create(occq_size);

	rmNormal();
	marker = 0;

	xrRender_apply_tf();
	if (!IsSecondaryScene)
	{
		::PortalTraverser.initialize();
		if (LightingModeIsDynamicRender())
		{
			FluidManager.Initialize(70, 70, 70);
			FluidManager.SetScreenSize((u32)RCache.get_width(), (u32)RCache.get_height());
			Device.ScopeView.SetSupported(EngineExternal().SupportsScopePiP());
		}
		Device.ModelDefferClear = xr_make_delegate(Models, &CModelPool::DeleteQueuedDeffer);
	}
}

bool CRender::begin_scene_render()
{
	if (!IsSecondaryScene)
		return true;
	if (SceneRenderActive || Target == nullptr || Target->SceneDepth == nullptr || Target->SceneDepth->pZRT == nullptr)
		return false;
	PreviousSceneOutput.Capture();
	PreviousSceneCoreSize = HalfTarget;
	SceneRenderActive = true;
	CRHIOutputState::Unbind();
	HalfTarget.set(static_cast<int>(Target->get_width()), static_cast<int>(Target->get_height()));
	GRHI->DevicePtr->RenderDSV = Target->SceneDepth->pZRT;
	return true;
}

void CRender::end_scene_render()
{
	if (!SceneRenderActive)
		return;
	PreviousSceneOutput.Restore();
	PreviousSceneOutput.Reset();
	SceneRenderActive = false;
	HalfTarget = PreviousSceneCoreSize;
	PreviousSceneCoreSize.set(0, 0);
}

void CRender::destroy() 
{
	CRenderSceneScope SceneScope(this);
#if defined(IXRAY_UNIT_TEST)
	Msg("* R4 destroy: renderer=%p secondary=%d models=%p", this, IsSecondaryScene, Models);
#endif
	end_scene_render();
	if (!IsSecondaryScene)
	{
		Device.ScopeView.SetSupported(false);
	}
	ScopeView.Reset();
	ResetSunShadowCache();
	DestroyRuntimeTerrainScene();
	if (!IsSecondaryScene)
	{
		DetailLayers_EditorDestroy();
		if (LightingModeIsDynamicRender())
			FluidManager.Destroy();
		::PortalTraverser.destroy();
	}
	RainPuddleWater.Destroy();

	m_bMakeAsyncSS = false;
	xr_delete(L_Dynamic);
	xr_delete(L_Projector);
	xr_delete(L_Shadows);
	if (L_Glows != nullptr)
		L_Glows->Unload();
	xr_delete(L_Glows);

	HWOCC.occq_destroy();
	if (IsSecondaryScene)
	{
		IRHIDepthStencilView* PreviousDepth = GRHI->DevicePtr->RenderDSV;
		CRHIOutputState::Unbind();
		GRHI->DevicePtr->RenderDSV = PreviousDepth;
	}
	SceneTextureLists.clear();
	xr_delete(Target);
	if (Device.IsEditorMode())
	{
		EditorDestroy();
		Lights.Unload();
	}
	else
	{
		xr_delete(Models);
		if (!IsSecondaryScene)
			PSLibrary.OnDestroy();
	}
	Device.seqFrame.Remove(this);
	r_dsgraph_destroy();
	if (!IsSecondaryScene)
	{
		Device.ModelDefferClear = nullptr;
		if (LightingModeIsDynamicRender())
			g_DLSSWrapper.Destroy();
	}
}

void CRender::reset_begin() {
	ScopeView.Reset();
	ResetSunShadowCache();
	// Its compute pass reads the scene depth target, which is recreated
	if (Device.IsEditorMode())
	{
		EditorHiZ.Destroy();
	}

	xr_delete(L_Projector);
	xr_delete(L_Shadows);
	// Update incremental shadowmap-visibility solver
	// BUG-ID: 10646
	{
		u32 it = 0;
		for(it = 0; it < Lights_LastFrame.size(); it++) {
			if(0 == Lights_LastFrame[it])	continue;
			try {
				Lights_LastFrame[it]->svis.resetoccq();
			}
			catch(...) {
				Msg("! Failed to flush-OCCq on light [%d] %X", it, *(u32*)(&Lights_LastFrame[it]));
			}
		}
		Lights_LastFrame.clear();
	}

	if (b_loaded)
	{
		Details->Unload();
		xr_delete(Details);
	}
	xr_delete(Target);
	HWOCC.occq_destroy();

	if(LightingModeIsDynamicRender() && !EngineExternal().ShadersOptions.contains(xr_string("USE_LEGACY_LIGHT"))) 
	{
		o.deffered_reflecitons = !!ps_r2_ls_flags_ext.test(R4FLAG_SSLR_ON_WORLD);
		o.offscreen_reflecitons = !!ps_r2_ls_flags_ext.test(R4FLAG_OFFSCREEN_REFLECTIONS);
	}
	else
	{
		o.deffered_reflecitons = o.offscreen_reflecitons = false;
	}
	o.RainPuddles = LightingModeIsDynamicRender() && ps_r2_ls_flags_ext.test(R4FLAG_RAIN_PUDDLES);
	UpdateRainPuddleMode();
}

void CRender::reset_end() {
	//	Prevent error on first get data
	if (o.ProceduralRainPuddles)
	{
		RainPuddleWater.Build(b_loaded && g_pGameLevel ? &g_pGameLevel->ObjectSpace : nullptr);
	}
	else
	{
		RainPuddleWater.Destroy();
	}

	HWOCC.occq_create(occq_size);

	if (b_loaded)
	{
		Details = new CDetailManager();
		Details->Load();
	}
	Target = new CRenderTarget();
	if (b_loaded)
		EnsureStaticLightingResources();


	if (L_Glows) L_Glows->reset_geometry();

	xrRender_apply_tf();
	if (LightingModeIsDynamicRender())
		FluidManager.SetScreenSize((u32)RCache.get_width(), (u32)RCache.get_height());

	// Set this flag true to skip the first render frame,
	// that some data is not ready in the first frame (for example device camera position)
	m_bFirstFrameAfterReset = true;
}

void CRender::OnFrame()
{
	ResetLightSelection();
	if (!IsSecondaryScene)
	{
		CKinematics::SyncTireDeformation();
	}
	Models->DeleteQueue();

	//Lights Delete queue
	for (light* L : v_all_lights_dque)
		xr_delete(L);
	v_all_lights_dque.clear();
}

// Implementation
IRender_ObjectSpecific* CreateEditorObjectSpecific();

void CRender::get_blender_names(xr_vector<shared_str>& names)
{
	if (dxRenderDeviceRender::Instance().Resources == nullptr)
		return;
	for (const auto& [name, blender] : dxRenderDeviceRender::Instance().Resources->_GetBlenders())
		names.emplace_back(name);
}

bool CRender::GetShaderMetadata(const char* name, const char* baseTexture, SShaderMetadata& metadata)
{
	metadata = {};
	if (name == nullptr || name[0] == 0 || dxRenderDeviceRender::Instance().Resources == nullptr)
		return false;
	CResourceManager& resources = *dxRenderDeviceRender::Instance().Resources;
	IBlender* blender = resources._FindBlender(name);
	metadata.Name = name;
	metadata.Description = blender != nullptr ? blender->getComment() : "XML blend script";
	metadata.XmlBased = blender == nullptr;
	if (blender != nullptr)
	{
		metadata.SupportsLightmaps = blender->canBeLMAPped();
		metadata.SupportsDetail = blender->canBeDetailed();
		metadata.SupportsSteepParallax = blender->canUseSteepParallax();
	}

	ref_shader shader = resources.Create(name, baseTexture);
	if (shader._get() == nullptr)
		return false;
	metadata.InputTextures = shader->InputTextures;
	const auto appendList = [](const shared_str& source, xr_vector<xr_string>& destination)
	{
		xr_string current;
		const char* text = source.c_str();
		for (const char* cursor = text != nullptr ? text : "";; ++cursor)
		{
			if (*cursor != 0 && *cursor != ',')
			{
				current += *cursor;
				continue;
			}
			if (!current.empty())
			{
				if (std::find(destination.begin(), destination.end(), current) == destination.end())
					destination.push_back(current);
				current.clear();
			}
			if (*cursor == 0)
				break;
		}
	};
	appendList(shader->src_constants, metadata.Constants);
	appendList(shader->src_matrices, metadata.Matrices);
	if (metadata.InputTextures.empty())
	{
		xr_vector<xr_string> input;
		appendList(shader->src_textures, input);
		for (const xr_string& texture : input)
			metadata.InputTextures.emplace_back(texture.c_str());
	}

	ShaderElement* element = shader->E[0]._get();
	if (element == nullptr)
		element = shader->UIElement._get();
	if (element == nullptr)
		return true;
	metadata.PassCount = element->passes.size();
	const auto appendTexture = [&metadata](const SShaderTextureMetadata& texture)
	{
		const auto duplicate = std::find_if(metadata.Textures.begin(), metadata.Textures.end(), [&texture](const SShaderTextureMetadata& existing)
		{
			return existing.SourceIndex == texture.SourceIndex && existing.ResourceName == texture.ResourceName && existing.TextureName == texture.TextureName;
		});
		if (duplicate == metadata.Textures.end())
			metadata.Textures.push_back(texture);
	};
	for (const SShaderTextureBinding& binding : element->TextureBindings)
		appendTexture({binding.ResourceName.c_str(), binding.TextureName.c_str(), binding.SourceIndex});
	if (element->TextureBindings.empty())
	{
		for (const ref_pass& passRef : element->passes)
		{
			const SPass* pass = passRef._get();
			if (pass == nullptr || pass->T._get() == nullptr)
				continue;
			for (const auto& [stage, texture] : *pass->T._get())
			{
				SShaderTextureMetadata info;
				info.TextureName = texture._get() != nullptr ? texture->cName.c_str() : "$null";
				if (pass->constants._get() != nullptr)
				{
					for (const ref_constant& constant : pass->constants->table)
					{
						if (constant->type == RC_dx10texture && constant->samp.index == stage)
						{
							info.ResourceName = constant->name.c_str();
							break;
						}
					}
				}
				appendTexture(info);
			}
		}
	}
	for (const ref_pass& passRef : element->passes)
	{
		const SPass* pass = passRef._get();
		if (pass == nullptr)
			continue;
		if (pass->M._get() != nullptr)
		{
			for (const ref_matrix& matrix : *pass->M._get())
			{
				if (matrix._get() == nullptr || matrix->cName.size() == 0)
					continue;
				const xr_string matrixName = matrix->cName.c_str();
				if (std::find(metadata.Matrices.begin(), metadata.Matrices.end(), matrixName) == metadata.Matrices.end())
					metadata.Matrices.push_back(matrixName);
			}
		}
		if (pass->constants._get() == nullptr)
			continue;
		for (const ref_constant& constant : pass->constants->table)
		{
			if (constant->handler == nullptr || constant->type == RC_dx10texture || constant->type == RC_sampler || constant->type == RC_dx11UAV)
				continue;
			const xr_string constantName = constant->name.c_str();
			if (std::find(metadata.Constants.begin(), metadata.Constants.end(), constantName) == metadata.Constants.end())
				metadata.Constants.push_back(constantName);
		}
	}
	std::sort(metadata.Constants.begin(), metadata.Constants.end());
	std::sort(metadata.Matrices.begin(), metadata.Matrices.end());
	return true;
}

IRender_ObjectSpecific* CRender::ros_create(IRenderable* parent) {
	if (Device.IsEditorMode())
	{
		return CreateEditorObjectSpecific();
	}

	return new CROS_impl();
}

void CRender::ros_destroy(IRender_ObjectSpecific*& p) {
	xr_delete(p);
}

IRenderVisual* CRender::model_Create(const char* name, IReader* data) {
	return Models->Create(name, data);
}

IRenderVisual* CRender::model_CreateChild(const char* name, IReader* data) {
	if (Models == nullptr)
	{
		Msg("! R4 model child requested without a model pool: renderer=%p secondary=%d name='%s'", this, IsSecondaryScene, name != nullptr ? name : "<null>");
		return nullptr;
	}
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
		// Missing particle data must not take the game down: the game side
		// (CParticlesObject) already tolerates a null visual.
		if (!SG) {
			Msg("! CRender::model_CreateParticles: particle effect or group '%s' doesn't exist", name);
			return nullptr;
		}
		return Models->CreatePG(SG);
	}
}

RHIInputElementDesc* CRender::getVB_Format(int id, size_t* Count, bool	_alt)
{
	auto& declarations = _alt ? xDC : nDC;
	if (id < 0 || id >= int(declarations.size()))
	{
		if (Count != nullptr)
			*Count = 0;
		return nullptr;
	}
	if (Count != nullptr)
		*Count = declarations[id].size();
	return declarations[id].begin();
}

IRHIBuffer* CRender::getVB(int id, bool	_alt) {
	const auto& buffers = _alt ? xVB : nVB;
	return id >= 0 && id < int(buffers.size()) ? buffers[id] : nullptr;
}

IRHIBuffer* CRender::getIB(int id, bool	_alt) {
	const auto& buffers = _alt ? xIB : nIB;
	return id >= 0 && id < int(buffers.size()) ? buffers[id] : nullptr;
}

FSlideWindowItem* CRender::getSWI(int id)
{
	return id >= 0 && id < int(SWIs.size()) ? &SWIs[id] : nullptr;
}

IRender_Light* CRender::light_create()
{
	return Lights.Create();
}

IRender_Glow* CRender::glow_create()
{
	return LightingModeIsStaticRender() ? static_cast<IRender_Glow*>(new CGlow()) : new CDynamicGlow();
}

void CRender::set_Object(IRenderable* O)
{
	val_pObject = O;
	if (L_Projector) L_Projector->set_object(phase == PHASE_NORMAL ? O : nullptr);
	if (L_Shadows) L_Shadows->set_object(phase == PHASE_NORMAL ? O : nullptr);
}

CRender::SurfaceParams CRender::getSurface(const char* nameTexture)
{
	CTexture* texture = DEV->_GetPinnedTexture(nameTexture);
	texture->Load();
	SurfaceParams surface = {};
	surface.Surface = texture->GetView()->GetRawSRV();
	surface.w = (float)texture->get_Width();
	surface.h = (float)texture->get_Height();

	return surface;
}

//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////

CRender::CRender() : m_bFirstFrameAfterReset(false)
{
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
	u32	ict = stats.ic_total + stats.ic_culled;
	F.OutNext(" **** iCULL(%03.1f) **** ", 100.f * f32(stats.ic_culled) / f32(ict ? ict : 1));
	F.OutNext(" visible: %2d", stats.ic_total);	stats.ic_total = 0;
	F.OutNext(" culled : %2d", stats.ic_culled);	stats.ic_culled = 0;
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

xr_string CRender::getShaderParams() 
{
	static thread_local xr_vector<xr_string> crc_vector;

	crc_vector.resize(0);
	crc_vector.reserve(16);

	const ShaderExternalMap& ShaderOptions = CurrentShaderOptions();
	if(!ShaderOptions.empty())
	{
		for(const auto& [Name, Value] : ShaderOptions)
		{
			crc_vector.push_back(Name);
			crc_vector.back().append(Value);
		}

		u32 start_crc = 0xffffffff;
		std::sort(crc_vector.begin(), crc_vector.end());

		for (const auto& Value : crc_vector)
		{
			start_crc = crc32(Value.data(), Value.size(), start_crc);
		}

		xr_string params = "_";
		params += xr_string::ToString(start_crc);

		// Match the procedural permutation in the in-memory shader resource cache.
		if (o.ProceduralRainPuddles)
		{
			params += "_puddles";
		}

		if (IsEditorInstancing())
		{
			params += "_inst";
		}

		return params;
	}

	if (o.ProceduralRainPuddles)
	{
		return IsEditorInstancing() ? "_puddles_inst" : "_puddles";
	}

	return IsEditorInstancing() ? "_inst" : "";
}

xr_string CRender::getShaderParamsDebug() 
{
	const ShaderExternalMap& ShaderOptions = CurrentShaderOptions();
	if (!ShaderOptions.empty())
	{
		xr_string params = "";

		for (auto& [Name, Value] : ShaderOptions)
		{
			params += Name + (Value[0] ? "_" + Value : "") + ",";
		}

		params[params.size() - 1] = ' ';

		if (IsEditorInstancing())
		{
			params += "[inst]";
		}

		return params;
	}

	return IsEditorInstancing() ? "[inst]" : "";
}

bool CRender::NeedMotionVectors() const
{
	if (LightingModeIsStaticRender() || IsSecondaryScene)
		return false;

	return (ps_r_scale_mode >= 2) || 
	       (ps_r2_aa_type == 3) || 
	       ps_r4_mblur_quality > 0 || 
	       o.deffered_reflecitons;
}

IRender_interface::GenerationLevel CRender::get_generation()
{
	return LightingModeIsStaticRender() ? IRender_interface::GENERATION_R1 : IRender_interface::GENERATION_R2;
}

bool CRender::MotionVectorsDisabled() const
{
	// The editors draw no velocity-dependent effects
	if (Device.IsEditorMode())
	{
		return true;
	}

	return !NeedMotionVectors() || EngineExternal().ShadersOptions.contains(xr_string("DISABLE_MOTION_VECTORS"));
}

void CRender::SyncMotionVectors()
{
	if (o.dx11_disable_motion_vectors == MotionVectorsDisabled())
		return;

	o.dx11_disable_motion_vectors = !o.dx11_disable_motion_vectors;
	UpdateDefaultShaderOptions();
	dxRenderDeviceRender::Instance().Resources->RecompileShaders();
}

void CRender::SyncReflections()
{
	if (o.dx11_use_legacy_light || LightingModeIsStaticRender())
	{
		return;
	}

	// USE_SSLR_REFLECTIONS and USE_SSLR_ON_WATER are shader defines
	o.deffered_reflecitons = !!ps_r2_ls_flags_ext.test(R4FLAG_SSLR_ON_WORLD);
	UpdateDefaultShaderOptions();
	dxRenderDeviceRender::Instance().Resources->RecompileShaders();
	SyncMotionVectors();
}

namespace
{
	xrSRWLock DefaultShaderOptionsLock;
	ShaderExternalMap DefaultShaderOptions;

	struct ThreadShaderOptions
	{
		bool IsInitialized = false;
		ShaderExternalMap Options;
	};
	thread_local ThreadShaderOptions CurrentThreadShaderOptions;

	void CopyDefaultShaderOptions(ThreadShaderOptions& Target)
	{
		xrSRWLockGuard Guard(DefaultShaderOptionsLock, true);
		Target.Options = DefaultShaderOptions;
		Target.IsInitialized = true;
	}
}

void CRender::UpdateDefaultShaderOptions()
{
	ShaderExternalMap Options = EngineExternal().ShadersOptions;
	if (LightingModeIsStaticRender())
	{
		Options["USE_R1_STATIC_LIGHTING"] = "2";
		Options["USE_LEGACY_LIGHT"] = "1";
	}

	if (o.dx11_disable_motion_vectors)
	{
		Options["DISABLE_MOTION_VECTORS"] = "1";
	}

	{
		xrSRWLockGuard Guard(DefaultShaderOptionsLock);
		if (!DefaultShaderOptions.empty() && DefaultShaderOptions != Options)
		{
			Msg("* Default shader options changed: %u -> %u", u32(DefaultShaderOptions.size()), u32(Options.size()));
		}
		DefaultShaderOptions = std::move(Options);
	}
	clearAllShaderOptions();
}

ShaderExternalMap& CRender::CurrentShaderOptions()
{
	ThreadShaderOptions& Current = CurrentThreadShaderOptions;
	if (!Current.IsInitialized)
	{
		CopyDefaultShaderOptions(Current);
	}
	return Current.Options;
}

void CRender::clearAllShaderOptions()
{
	CopyDefaultShaderOptions(CurrentThreadShaderOptions);
}

void CRender::addShaderOption(const char* name, const char* value) 
{
	CurrentShaderOptions()[name] = value;
}

size_t CRender::ShaderOptionsCount()
{
	return CurrentShaderOptions().size();
}

template <typename T>
static HRESULT create_shader(
		const char* const pTarget,
		DWORD const* buffer,
		u32	const buffer_size,
		const char* const file_name,
		T*& result,
		bool const disasm
) {
	result->sh = ShaderTypeTraits<T>::CreateHWShader(buffer, buffer_size);

	ID3DShaderReflection* pReflection = 0;

	HRESULT const _hr = D3DReflect(buffer, buffer_size, IID_ID3DShaderReflection, (void**)&pReflection);
	if(SUCCEEDED(_hr) && pReflection) {
		// Parse constant table data
		result->constants.parse(pReflection, ShaderTypeTraits<T>::GetShaderDest());

		_RELEASE(pReflection);
	}
	else {
		Msg("! D3DReflectShader %s hr == 0x%08x", file_name, _hr);
	}

	return _hr;
}

static HRESULT create_shader(
		const char* const pTarget,
		DWORD const* buffer,
		u32	const buffer_size,
		const char* const file_name,
		void*& result,
		bool const disasm
) {
	HRESULT		_result = E_FAIL;
	if(pTarget[0] == 'p') {
		SPS* sps_result = (SPS*)result;
		sps_result->Texture2DSlots = 0;
		_result = RDevice->CreatePixelShader(buffer, buffer_size, 0, &sps_result->ps);
		if(!SUCCEEDED(_result)) {
			Msg("! PS: %s", file_name);
			Msg("! CreatePixelShader hr == 0x%08x", _result);
			return		E_FAIL;
		}

		ID3DShaderReflection* pReflection = 0;

		_result = D3DReflect(buffer, buffer_size, IID_ID3DShaderReflection, (void**)&pReflection);

		//	Parse constant, texture, sampler binding
		//	Store input signature blob
		if(SUCCEEDED(_result) && pReflection) {
			//	Let constant table parse it's data
			sps_result->constants.parse(pReflection, RC_dest_pixel);

			D3D11_SHADER_DESC ShaderDesc = {};
			if (SUCCEEDED(pReflection->GetDesc(&ShaderDesc)))
			{
				for (u32 Index = 0; Index < ShaderDesc.BoundResources; ++Index)
				{
					D3D11_SHADER_INPUT_BIND_DESC Resource = {};
					if (FAILED(pReflection->GetResourceBindingDesc(Index, &Resource)) ||
						Resource.Type != D3D_SIT_TEXTURE || Resource.Dimension != D3D_SRV_DIMENSION_TEXTURE2D)
					{
						continue;
					}

					for (u32 Slot = Resource.BindPoint; Slot < Resource.BindPoint + Resource.BindCount && Slot < CBackend::mtMaxPixelShaderTextures; ++Slot)
					{
						sps_result->Texture2DSlots |= 1u << Slot;
					}
				}
			}

			_RELEASE(pReflection);
		}
		else {
			Msg("! PS: %s", file_name);
			Msg("! D3DReflectShader hr == 0x%08x", _result);
		}
	}
	else if(pTarget[0] == 'v') {
		SVS* svs_result = (SVS*)result;
		_result = RDevice->CreateVertexShader(buffer, buffer_size, 0, &svs_result->vs);

		if(!SUCCEEDED(_result)) {
			Msg("! VS: %s", file_name);
			Msg("! CreatePixelShader hr == 0x%08x", _result);
			return		E_FAIL;
		}

		ID3DShaderReflection* pReflection = 0;
		_result = D3DReflect(buffer, buffer_size, IID_ID3DShaderReflection, (void**)&pReflection);

		//	Parse constant, texture, sampler binding
		//	Store input signature blob
		if(SUCCEEDED(_result) && pReflection) {
			//	TODO: DX10: share the same input signatures

			//	Store input signature (need only for VS)
			//CHK_DX( D3DxxGetInputSignatureBlob(pShaderBuf->GetBufferPointer(), pShaderBuf->GetBufferSize(), &_vs->signature) );
			ID3DBlob* pSignatureBlob;
			CHK_DX(D3DGetInputSignatureBlob(buffer, buffer_size, &pSignatureBlob));
			VERIFY(pSignatureBlob);

			svs_result->signature = dxRenderDeviceRender::Instance().Resources->_CreateInputSignature(pSignatureBlob);

			_RELEASE(pSignatureBlob);

			//	Let constant table parse it's data
			svs_result->constants.parse(pReflection, RC_dest_vertex);

			// Structured instance buffers (detail instancing and editor instancing)
			D3D11_SHADER_INPUT_BIND_DESC BindDesc{};
			if (SUCCEEDED(pReflection->GetResourceBindingDescByName("detail_buffer", &BindDesc)) && BindDesc.Type == D3D_SIT_STRUCTURED)
			{
				svs_result->instance_buffer_slot = BindDesc.BindPoint;
			}

			if (SUCCEEDED(pReflection->GetResourceBindingDescByName("editor_instances", &BindDesc)) && BindDesc.Type == D3D_SIT_STRUCTURED)
			{
				svs_result->editor_instance_slot = BindDesc.BindPoint;
			}

			// Rain owns its instance stream independently of detail/editor instancing.
			if (SUCCEEDED(pReflection->GetResourceBindingDescByName("RainInstances", &BindDesc)) && BindDesc.Type == D3D_SIT_STRUCTURED)
			{
				svs_result->RainInstanceSlot = BindDesc.BindPoint;
			}

			// The Shader Editor reflects VS inputs from the full bytecode
			if (Device.IsEditorMode())
			{
				ID3DBlob* pCodeBlob = nullptr;
				if (SUCCEEDED(D3DCreateBlob(buffer_size, &pCodeBlob)))
				{
					CopyMemory(pCodeBlob->GetBufferPointer(), buffer, buffer_size);
					svs_result->vs_code = pCodeBlob;
				}
			}

			_RELEASE(pReflection);
		}
		else {
			Msg("! VS: %s", file_name);
			Msg("! D3DXFindShaderComment hr == 0x%08x", _result);
		}
	}
	else if(pTarget[0] == 'g') {
		SGS* sgs_result = (SGS*)result;
		_result = RDevice->CreateGeometryShader(buffer, buffer_size, 0, &sgs_result->gs);
		if(!SUCCEEDED(_result)) {
			Msg("! GS: %s", file_name);
			Msg("! CreateGeometryShaderhr == 0x%08x", _result);
			return		E_FAIL;
		}

		ID3DShaderReflection* pReflection = 0;

		_result = D3DReflect(buffer, buffer_size, IID_ID3DShaderReflection, (void**)&pReflection);

		//	Parse constant, texture, sampler binding
		//	Store input signature blob
		if(SUCCEEDED(_result) && pReflection) {
			//	Let constant table parse it's data
			sgs_result->constants.parse(pReflection, RC_dest_geometry);

			_RELEASE(pReflection);
		}
		else {
			Msg("! PS: %s", file_name);
			Msg("! D3DReflectShader hr == 0x%08x", _result);
		}
	}
	else if(pTarget[0] == 'c') {
		_result = create_shader(pTarget, buffer, buffer_size, file_name, (SCS*&)result, disasm);
	}
	else if(pTarget[0] == 'h') {
		_result = create_shader(pTarget, buffer, buffer_size, file_name, (SHS*&)result, disasm);
	}
	else if(pTarget[0] == 'd') {
		_result = create_shader(pTarget, buffer, buffer_size, file_name, (SDS*&)result, disasm);
	}
	else {
		NODEFAULT;
	}

	if (disasm) 
	{
		ID3DBlob* disasm_ = 0;
		D3DDisassemble(buffer, buffer_size, FALSE, 0, &disasm_);
		string_path		dname;
		xr_strconcat(dname, "disasm\\", file_name, ".", pTarget);
		IWriter* W = FS.w_open("$logs$", dname);
		W->w(disasm_->GetBufferPointer(), (u32)disasm_->GetBufferSize());
		FS.w_close(W);
		_RELEASE(disasm_);
	}

	return _result;
}


namespace ShaderSource
{
static xr_string_view ReadShaderCRCLine(IReader& Reader)
{
	const char* Data = static_cast<const char*>(Reader.pointer());
	const size_t Available = size_t(Reader.elapsed());
	size_t Length = 1;
	while (Length < Available && Data[Length] != '\r' && Data[Length] != '\n')
	{
		++Length;
	}
	size_t Consumed = Length;
	while (Consumed < Available && (Data[Consumed] == '\r' || Data[Consumed] == '\n'))
	{
		++Consumed;
	}
	Reader.advance(intptr_t(Consumed));
	xr_string_view Line(Data, Length);
	while (!Line.empty() && Line.front() != 0 && u8(Line.front()) <= u8(' '))
	{
		Line.remove_prefix(1);
	}
	while (Line.size() > 1 && u8(Line.back()) <= u8(' '))
	{
		Line.remove_suffix(1);
	}
	return Line;
}
}

void GetShaderCRC(IReader* F, u32& final_crc, SStringVec& files)
{
	string_path pFileName = {};
	string_path pFilePath = {};

	while (!F->eof())
	{
		const xr_string_view Line = ShaderSource::ReadShaderCRCLine(*F);

		if (Line.starts_with('#') &&
			Line.substr(0, Line.find('\0')).find("#include") != xr_string_view::npos)
		{
			const xr_string IncludeLine(Line.data(), u32(Line.size()));
			if (_GetItem(IncludeLine.c_str(), 1, pFileName, '"'))
			{
				if(std::find(files.begin(), files.end(), pFileName) == files.end())
				{
					xr_strconcat(pFilePath, ::Render->getShaderPath(), pFileName);

					IReader* R = FS.r_open(_game_shaders_, pFilePath);
					VERIFY3(R, "include file not found", pFilePath);

					files.push_back(pFileName);

					if (!R)
					{
						continue;
					}

					GetShaderCRC(R, final_crc, files);
					FS.r_close(R);
				}
			}
		}

		final_crc = crc32(Line.data(), Line.size(), final_crc);
	}
}

class includer : public ID3DInclude {
public:
	HRESULT  __stdcall Open(D3D_INCLUDE_TYPE IncludeType, const char* pFileName, LPCVOID pParentData, LPCVOID* ppData, UINT* pBytes) override
	{
		string_path pname;
		xr_strconcat(pname, ::Render->getShaderPath(), pFileName);
		IReader* R = FS.r_open(_game_shaders_, pname);
		if(0 == R) {
			// possibly in shared directory or somewhere else - open directly
			R = FS.r_open(_game_shaders_, pFileName);
			if(0 == R) {
				return E_FAIL;
			}
		}

		// duplicate and zero-terminate
		u32 size = R->length();
		u8* data = xr_alloc<u8>(size + 1);
		CopyMemory(data, R->pointer(), size);
		data[size] = 0;
		FS.r_close(R);

		*ppData = data;
		*pBytes = size;
		return	D3D_OK;
	}

	HRESULT __stdcall Close(LPCVOID pData) override
	{
		xr_free(pData);
		return D3D_OK;
	}
};

HRESULT	CRender::shader_compile(
	const char* name,
	DWORD const* pSrcData,
	UINT SrcDataLen,
	const char* pFunctionName,
	const char* pTarget,
	DWORD Flags,
	void*& result) 
{
	PROF_EVENT("CRender::shader_compile");
	PROF_EVENT_DYNAMIC(name);
	D3D_SHADER_MACRO defines[128];
	int def_it = 0;

	char c_smapsize[32];
	char c_sun_shafts[32];
	char c_sun_quality[32];

	char sh_name[MAX_PATH] = "";

	// options
	u32 len = xr_strlen(sh_name);
	
	for(auto& [Name, Value] : CurrentShaderOptions())
	{
		defines[def_it++] = {
			Name.c_str(),
			Value.c_str()
		};
	}
	
	// options
	// Only vertex shaders read SKIN_*: other stages compile and cache one variant for every skinning mode
	const int SkinningMode = (pTarget != nullptr && pTarget[0] == 'v') ? Engine.External.GetSkinningMode() : -1;
	const bool TireSkinning = SkinningMode >= 0 && (SkinningMode & CKinematics::TireSkinningFlag) != 0;
	const int m_skinning = TireSkinning ? SkinningMode & ~CKinematics::TireSkinningFlag : SkinningMode;
	{
		xr_sprintf(c_smapsize, "%04d", u32(o.smapsize));

		defines[def_it].Name = "SMAP_size";
		defines[def_it].Definition = c_smapsize;

		def_it++;

		VERIFY(xr_strlen(c_smapsize) == 4);
		xr_strcat(sh_name, c_smapsize); len += 4;
	}

	if(LightingModeIsDynamicRender() && ps_r2_ls_flags_ext.test(RFLAG_CLOUD_SHADOWS)) {
		defines[def_it].Name = "USE_SUNMASK";
		defines[def_it].Definition = "1";
		def_it++;
	}
	sh_name[len] = '0' + char(ps_r2_ls_flags_ext.test(RFLAG_CLOUD_SHADOWS)); ++len;

	if(LightingModeIsDynamicRender() && o.sunstatic) {
		defines[def_it].Name = "USE_R2_STATIC_SUN";
		defines[def_it].Definition = "1";
		def_it++;
	}
	sh_name[len] = '0' + char(o.sunstatic); ++len;

	// skinning
	if(m_skinning < 0) {
		defines[def_it].Name = "SKIN_NONE";
		defines[def_it].Definition = "1";
		def_it++;

		sh_name[len] = '1'; ++len;
	}
	else {
		sh_name[len] = '0'; ++len;
	}

	if(0 == m_skinning) {
		defines[def_it].Name = "SKIN_0";
		defines[def_it].Definition = "1";
		def_it++;
	}
	sh_name[len] = '0' + char(0 == m_skinning); ++len;

	if(1 == m_skinning) {
		defines[def_it].Name = "SKIN_1";
		defines[def_it].Definition = "1";
		def_it++;
	}
	sh_name[len] = '0' + char(1 == m_skinning); ++len;

	if(2 == m_skinning) {
		defines[def_it].Name = "SKIN_2";
		defines[def_it].Definition = "1";
		def_it++;
	}
	sh_name[len] = '0' + char(2 == m_skinning); ++len;

	if(3 == m_skinning) {
		defines[def_it].Name = "SKIN_3";
		defines[def_it].Definition = "1";
		def_it++;
	}
	sh_name[len] = '0' + char(3 == m_skinning); ++len;

	if(4 == m_skinning) {
		defines[def_it].Name = "SKIN_4";
		defines[def_it].Definition = "1";
		def_it++;
	}
	sh_name[len] = '0' + char(4 == m_skinning); ++len;

	//	Igor: need restart options
	if(LightingModeIsDynamicRender() && ps_r2_ls_flags.test(R2FLAG_SOFT_WATER)) {
		defines[def_it].Name = "USE_SOFT_WATER";
		defines[def_it].Definition = "1";

		def_it++;
		sh_name[len] = '1'; ++len;
	}
	else {
		sh_name[len] = '0';	++len;
	}

	if(!o.dx11_use_legacy_light && !!o.offscreen_reflecitons) {
		defines[def_it].Name = "USE_OFFSCREEN_REFLECTIONS";
		defines[def_it].Definition = "1";

		def_it++;
		sh_name[len] = '1'; ++len;
	}
	else {
		sh_name[len] = '0';	++len;
	}

	if(!o.dx11_use_legacy_light && !!o.deffered_reflecitons) {
		defines[def_it].Name = "USE_SSLR_REFLECTIONS";
		defines[def_it].Definition = "1";

		def_it++;
		sh_name[len] = '1'; ++len;
	}
	else {
		sh_name[len] = '0';	++len;
	}

	if (o.ProceduralRainPuddles)
	{
		defines[def_it].Name = "USE_RAIN_PUDDLES";
		defines[def_it].Definition = "1";
		++def_it;
		sh_name[len++] = 'P';
	}

	if(LightingModeIsDynamicRender() && ps_r2_ls_flags.test(R2FLAG_SOFT_PARTICLES)) {
		defines[def_it].Name = "USE_SOFT_PARTICLES";
		defines[def_it].Definition = "1";

		def_it++;
		sh_name[len] = '1'; ++len;
	}
	else {
		sh_name[len] = '0';	++len;
	}

	if (LightingModeIsDynamicRender()) {
		defines[def_it].Name = "USE_DOF";
		defines[def_it].Definition = "1";

		def_it++;
		sh_name[len] = '1'; ++len;
	}
	else {
		sh_name[len] = '0';	++len;
	}

	if(LightingModeIsDynamicRender() && ps_r2_ls_flags_ext.test(R4FLAG_SCREEN_SPACE_HUD_SHADOWS)) {
		defines[def_it].Name = "USE_HUD_SHADOWS";
		defines[def_it].Definition = "1";

		def_it++;
		sh_name[len] = '1'; ++len;
	}
	else {
		sh_name[len] = '0';	++len;
	}

	if(LightingModeIsDynamicRender() && ps_r2_ls_flags_ext.test(R4FLAG_HASHED_ALPHA_TEST)) {
		defines[def_it].Name = "USE_HASHED_AREF";
		defines[def_it].Definition = "1";

		def_it++;
		sh_name[len] = '1'; ++len;
	}
	else {
		sh_name[len] = '0';	++len;
	}

	if(LightingModeIsDynamicRender() && ps_r2_ls_flags_ext.test(R4FLAG_SSLR_ON_WATER)) {
		defines[def_it].Name = "USE_SSLR_ON_WATER";
		defines[def_it].Definition = "1";

		def_it++;
		sh_name[len] = '1'; ++len;
	}
	else {
		sh_name[len] = '0';	++len;
	}

	if(LightingModeIsDynamicRender() && ps_r_sun_shafts > 0) {
		xr_sprintf(c_sun_shafts, "%d", ps_r_sun_shafts);
		defines[def_it].Name = "SUN_SHAFTS_QUALITY";
		defines[def_it].Definition = c_sun_shafts;

		def_it++;
		sh_name[len] = '0' + static_cast<char>(ps_r_sun_shafts); ++len;
	}
	else {
		sh_name[len] = '0';	++len;
	}

	if(LightingModeIsDynamicRender() && ps_r_sun_quality > 0) {
		xr_sprintf(c_sun_quality, "%d", ps_r_sun_quality);
		defines[def_it].Name = "SUN_QUALITY";
		defines[def_it].Definition = c_sun_quality;

		def_it++;
		sh_name[len] = '0' + static_cast<char>(ps_r_sun_quality); ++len;
	}
	else {
		sh_name[len] = '0';	++len;
	}

	if(LightingModeIsDynamicRender() && ps_r2_ls_flags.test(R2FLAG_STEEP_PARALLAX)) {
		defines[def_it].Name = "ALLOW_STEEPPARALLAX";
		defines[def_it].Definition = "1";
		def_it++;
		sh_name[len] = '1'; ++len;
	}
	else {
		sh_name[len] = '0';	++len;
	}

	if(o.dx11_disable_motion_vectors) {
		// The macro is already provided by addShaderOption(); passing it twice makes
		// the shader compiler report a macro redefinition for every permutation.
		sh_name[len] = '1'; ++len;
	}
	else {
		sh_name[len] = '0';	++len;
	}

	if(RFeatureLevel == D3D_FEATURE_LEVEL_10_1) {
		defines[def_it].Name = "SM_4_1";
		defines[def_it].Definition = "1";
		def_it++;
	}
	sh_name[len] = '0' + char(RFeatureLevel == D3D_FEATURE_LEVEL_10_1); ++len;

	if(RFeatureLevel >= D3D_FEATURE_LEVEL_11_0) {
		defines[def_it].Name = "SM_5";
		defines[def_it].Definition = "1";
		def_it++;
	}
	sh_name[len] = '0' + char(RFeatureLevel >= D3D_FEATURE_LEVEL_11_0); ++len;

	if (TireSkinning)
	{
		defines[def_it++] = { "USE_TIRE_DEFORMATION", "1" };
		sh_name[len++] = 't';
	}

	// Editor-only defines are suffixed only when set, so the game shader cache names stay unchanged
	if (Device.IsEditorMode()) {
		defines[def_it].Name = "EDITOR_MODE";
		defines[def_it].Definition = "1";
		def_it++;
		sh_name[len] = 'e'; ++len;
	}

	if (IsEditorInstancing()) {
		defines[def_it].Name = "USE_EDITOR_INSTANCING";
		defines[def_it].Definition = "1";
		def_it++;
		sh_name[len] = '1'; ++len;
	}

#if defined(IXR_APPLE_SERIES)
	// vkd3d HLSL lacks some intrinsics (e.g. RWTexture2D::GetDimensions); shaders branch on this.
	// The shader cache is per platform, so sh_name needs no suffix.
	defines[def_it].Name = "IXR_VKD3D_COMPILER";
	defines[def_it].Definition = "1";
	def_it++;
#endif

	// finish
	defines[def_it].Name = 0;
	defines[def_it].Definition = 0;

	def_it++;
	sh_name[len] = 0;

	if(0 == xr_strcmp(pFunctionName, "main")) {
		if('v' == pTarget[0]) {
			if(RFeatureLevel == D3D_FEATURE_LEVEL_10_0) {
				pTarget = "vs_4_0";
			}
			else if(RFeatureLevel == D3D_FEATURE_LEVEL_10_1) {
				pTarget = "vs_4_1";
			}
			else if(RFeatureLevel == D3D_FEATURE_LEVEL_11_0) {
				pTarget = "vs_5_0";
			}
			else if(RFeatureLevel == D3D_FEATURE_LEVEL_11_1) {
				pTarget = "vs_5_0";
			}
		}
		else if('p' == pTarget[0]) {
			if(RFeatureLevel == D3D_FEATURE_LEVEL_10_0) {
				pTarget = "ps_4_0";
			}
			else if(RFeatureLevel == D3D_FEATURE_LEVEL_10_1) {
				pTarget = "ps_4_1";
			}
			else if(RFeatureLevel == D3D_FEATURE_LEVEL_11_0) {
				pTarget = "ps_5_0";
			}
			else if(RFeatureLevel == D3D_FEATURE_LEVEL_11_1) {
				pTarget = "ps_5_0";
			}
		}
		else if('g' == pTarget[0]) {
			if(RFeatureLevel == D3D_FEATURE_LEVEL_10_0) {
				pTarget = "gs_4_0";
			}
			else if(RFeatureLevel == D3D_FEATURE_LEVEL_10_1) {
				pTarget = "gs_4_1";
			}
			else if(RFeatureLevel == D3D_FEATURE_LEVEL_11_0) {
				pTarget = "gs_5_0";
			}
			else if(RFeatureLevel == D3D_FEATURE_LEVEL_11_1) {
				pTarget = "gs_5_0";
			}
		}
		else if('c' == pTarget[0]) {
			if(RFeatureLevel == D3D_FEATURE_LEVEL_11_0) {
				pTarget = "cs_5_0";
			}
			else if(RFeatureLevel == D3D_FEATURE_LEVEL_11_1) {
				pTarget = "cs_5_0";
			}
		}
	}

	HRESULT _result = E_FAIL;

	char extension[3];
	strncpy_s(extension, pTarget, 2);

	string_path file_name;
	{
		string_path file;
		xr_strcpy(file, "shaders_cache\\");
		xr_strcat(file, _VER);
		xr_strcat(file, "\\");
		xr_strcat(file, getShaderPath());
		xr_strcat(file, name);
		xr_strcat(file, ".");
		xr_strcat(file, extension);
		xr_strcat(file, "\\");
		xr_strcat(file, sh_name);
		FS.update_path(file_name, "$app_data_root$", file);
	}

	u32 RealCodeCRC = u32(-1);
	SStringVec crc_file_list;

	IReader R = IReader((char*)pSrcData, SrcDataLen);
	GetShaderCRC(&R, RealCodeCRC, crc_file_list);

	Flags |= D3DCOMPILE_OPTIMIZATION_LEVEL3;

	xr_resource_uniq* inShader = (xr_resource_uniq*)result;

	if(FS.exist(file_name) && ps_r__common_flags.test(RFLAG_USE_CACHE)) 
	{
#ifdef DEBUG
		Msg("compilied shader library found %s", file_name);
#endif // DEBUG
		IReader* file = FS.r_open(file_name);

		if(file != nullptr && file->length() > 4)
		{
			u32 ShaderCRC = file->r_u32();
			u32 CodeSRC = file->r_u32();

			if(RealCodeCRC == CodeSRC)
			{
				u32 const real_crc = crc32(file->pointer(), file->elapsed());

				if(real_crc == ShaderCRC) 
				{
					inShader->m_crc1 = ShaderCRC;
					inShader->m_crc2 = CodeSRC;

					_result = create_shader(pTarget, (DWORD*)file->pointer(), file->elapsed(), file_name, result, o.disasm);
				}
			}
		}

		if (file != nullptr)
			file->close();
		else
			Msg("! Shader cache file could not be opened: %s", file_name);
	}

	if(FAILED(_result)) 
	{
		LPD3DBLOB pShaderBuf = nullptr;
		LPD3DBLOB pErrorBuf = nullptr;

		includer Includer;

		{
			PROF_EVENT("CRender::D3DCompile");
			PROF_EVENT_DYNAMIC(name);
			_result = D3DCompile(
				pSrcData,
				SrcDataLen,
				name,
				defines,
				&Includer,
				pFunctionName,
				pTarget,
				Flags,
				0,
				&pShaderBuf,
				&pErrorBuf
			);
		}

		if (SUCCEEDED(_result))
		{
			IWriter* file = FS.w_open(file_name);
			u32 const crc = crc32(pShaderBuf->GetBufferPointer(), pShaderBuf->GetBufferSize());

			file->w_u32(crc);
			file->w_u32(RealCodeCRC);
			file->w(pShaderBuf->GetBufferPointer(), (u32)pShaderBuf->GetBufferSize());

			FS.w_close(file);

			inShader->m_crc1 = crc;
			inShader->m_crc2 = RealCodeCRC;

			_result = create_shader(pTarget, (DWORD*)pShaderBuf->GetBufferPointer(), (u32)pShaderBuf->GetBufferSize(), file_name, result, o.disasm);
		}

		if (pErrorBuf)
		{
			Msg("! error: %s\n%s", file_name, (LPCSTR)pErrorBuf->GetBufferPointer());
		}

		if (FAILED(_result) && !pErrorBuf)
		{
			Msg("Can't compile shader [%s] hr=0x%08x", file_name, _result);
		}
	}

	return _result;
}

