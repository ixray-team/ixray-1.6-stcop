#pragma once

#include "SH_RT.h"
#include "Shader.h"

class CRender;

struct GrassTerrainTintSettings
{
	bool Enabled = false;
	bool GreenOnly = false;
	float Strength = 0.9f;
	float Brightness = 0.35f;
	float Saturation = 1.1f;
	float Contrast = 1.0f;
	float Tips = 0.9f;
	float ResolutionScale = 1.0f;
	float Radius = 0.25f;
	float HeightLimit = 1.5f;
	int Resolution = 0;
	int Mode = 1;
	int Debug = 0;
};

extern GrassTerrainTintSettings g_GrassTint;

class GrassTerrainTintMap
{
public:
	void Destroy();
	void RequestRebuild();
	void Update(CRender& Renderer);
	void DrawDebug(CRender& Renderer);
	void PrintInfo() const;
	bool IsReady() const { return Ready; }
	const Fvector4& GetBounds() const { return Bounds; }
	const Fvector4& GetHeightRange() const { return HeightRange; }
	Fvector4 GetParameters() const;
	Fvector4 GetOptions() const;
	Fvector4 GetAdjustment() const;

private:
	ref_rt Color;
	ref_rt Height;
	ref_shader DebugShader;
	Fvector4 Bounds{};
	Fvector4 HeightRange{};
	xr_atomic_bool RebuildPending = true;
	u32 Resolution = 0;
	u32 SourceResolution = 0;
	int RequestedResolution = -1;
	float RequestedScale = 0.0f;
	bool Ready = false;
};
