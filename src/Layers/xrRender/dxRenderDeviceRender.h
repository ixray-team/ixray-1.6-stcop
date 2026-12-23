#pragma once

#ifndef _EDITOR
#	define DEV dxRenderDeviceRender::Instance().Resources
#else
#	define DEV EDevice->Resources
#endif

#include "../../Include/xrRender/RenderDeviceRender.h"
#include "xr_effgamma.h"

class CResourceManager;

class dxRenderDeviceRender :
	public IRenderDeviceRender
{
public:
	static dxRenderDeviceRender& Instance() {  return *((dxRenderDeviceRender*)(&*Device.m_pRender));}

	dxRenderDeviceRender();

	void GetRenderScale(float& RenderScale) override;
	void Copy(IRenderDeviceRender &_in) override;
	void setGamma(float fGamma) override;
	void setBrightness(float fGamma) override;
	void setContrast(float fGamma) override;
	void updateGamma() override;
	void OnDeviceDestroy( bool bKeepTextures) override;
	void ValidateHW() override;
	void DestroyHW() override;
	void Reset(SDL_Window* window, u32 &dwWidth, u32 &dwHeight) override;
	void SetupStates() override;
	void OnDeviceCreate(const char* shName) override;
	void Create(SDL_Window* window, u32 &dwWidth, u32 &dwHeight, bool) override;
	void SetupGPU( bool bForceGPU_SW, bool bForceGPU_NonPure, bool bForceGPU_REF) override;
	void overdrawBegin() override;
	void overdrawEnd() override;
	void DeferredLoad(bool E) override;
	void ResourcesDeferredUpload() override;
	void ResourcesDeferredUnload() override;
	void ResourcesGetMemoryUsage(u32& m_base, u32& c_base, u32& m_lmaps, u32& c_lmaps) override;
	void ResourcesDestroyNecessaryTextures() override;
	void ResourcesStoreNecessaryTextures()override ;
	void ResourcesDumpMemoryUsage() override;
	bool HWSupportsShaderYUV2RGB() override;
	DeviceState GetDeviceState() override;
	bool GetForceGPU_REF() override;
	u32 GetCacheStatPolys() override;
	void GetCacheStats(u32& calls, u32& verts, u32& polys, u32& static_dips) override;
	void Begin() override;
	void Clear() override;
	void End() override;
	void ClearTarget() override;
	void SetupDefaultTarget() override;
	void InvalidateRenderCache() override;
	UIIconLighting* GetUIIconLighting() override;
	void SetCacheXform(Fmatrix &mView, Fmatrix &mProject) override;
	virtual void SetCacheXformOld(Fmatrix &mView, Fmatrix &mProject);
	void OnAssetsChanged() override;
	void ReloadTextures() override;
	void ApplyTextureProfiles(const xr_map<xr_string, xr_string>& Overrides) override;

	void PostCreate() override;

	const FactoryPtr<IUIShader>& GetSVGShader(const std::string_view& subpath, float width, float height, SVGTintRGBA tint) override;
	const FactoryPtr<IUIShader>& GetSVGShader(const char* pSubpath, float width, float height, SVGTintRGBA tint) override;
	const FactoryPtr<IUIShader>& GetSVGDefaultShader() override;

	Frect GetSVGUV(const std::string_view& subpath, float requested_width, float requested_height, SVGTintRGBA tint) override;

public:
	CResourceManager*	Resources;
	ref_shader			m_WireShader;
	ref_shader			m_SelectionShader;
	FactoryPtr<IUIShader> m_empty_default_shader;
	CGammaControl		m_Gamma;
	UIIconLighting IconLighting;
	// D3D9 icons have no UI post-process pass, so their shaders apply the tint directly.
	Fcolor UIIconTint = {1.0f, 1.0f, 1.0f, 1.0f};
	bool NeedScaleReset = false;
};
