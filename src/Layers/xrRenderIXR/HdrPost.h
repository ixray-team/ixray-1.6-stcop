#pragma once

#include "SH_Texture.h"
#include "SH_RT.h"
#include "SH_Atomic.h"
#include "HdrSettings.h"

class GfxCmdList;
class CRenderTarget;

class HdrVolume final
{
public:
	HdrVolume() = default;
	HdrVolume(const HdrVolume&) = delete;
	HdrVolume& operator=(const HdrVolume&) = delete;
	~HdrVolume();

	bool Make(const char* Name, u32 Width, u32 Height, u32 Depth, ERHI_FORMAT Format);
	ref_texture Image;
	nri::Descriptor* Storage = nullptr;
};

class HdrPost final
{
public:
#ifdef DEBUG_DRAW
	~HdrPost();
	bool ShowHistograms = false;
	void DrawHistograms();
	void CaptureHistograms(GfxCmdList& Cmd, CRenderTarget& Target, bool Available, bool UseHdr);
	void CaptureOutput(GfxCmdList& Cmd, CRenderTarget& Target, IRHISurface* Output, const Fvector4& Controls);
#endif
	bool Prepare(GfxCmdList& Cmd, CRenderTarget& Target);
	void Bind(GfxCmdList& Cmd);
	void Reset() { HasHistory = false; }

private:
	bool Histogram(GfxCmdList& Cmd, IRHISurface* Source, const ref_rt& Depth, const ref_rt& Signal, const ref_rt& Range, const ref_rt& Previous, const ref_rt& Current, const ref_rt& Bins, ref_cs* DecodePass = nullptr);
	bool Meter(GfxCmdList& Cmd, CRenderTarget& Target);
	bool BakeGrade(GfxCmdList& Cmd);
	HdrVolume Grade;
	ref_cs GradePass;
	ref_texture Procedural, Mask, Masked;
	Fvector4 DepthRanges[2] = {};
	bool GradeReady = false;
	bool HasGrade = false;

	bool Local(GfxCmdList& Cmd, CRenderTarget& Target);
	HdrVolume Grid;
	ref_rt Broad[2];
	ref_cs GridPass, BlurPass;
	ref_rt Field, Distance, Bias, Stripes;
	ref_rt Stats[2], Eye[2];
	ref_cs FieldPass, StatsPass, BiasPass, HistogramPass, EyePass;
	bool HasBias = false;
	bool HasHistory = false;
	bool AutoHistory = false;
	u32 Index = 0;
	u32 Frame = 0;
	u32 SkyModel = 0;

	HdrVolume Display;
	ref_cs DisplayPass;
	bool HasDisplay = false;
	HdrToneSettings BakedTone;

#ifdef DEBUG_DRAW
	struct Plot
	{
		Fvector4 Bins[256]; // count, weight, lower edge, retained count
		Fvector4 Levels, Means, Comparison;
		Fvector4 Shared[256]; // count and weight on the linear and log2 axes
	};
	struct CaptureData
	{
		Plot Before, After, Output;
		Fvector4 State, Extra;
		Fvector4 Pixels[3]; // Unfiltered RGB in the native encoding of each stage.
	};
	struct Settings
	{
		u32 Frame, Sky, View;
		float SunScale, HemiScale, AmbientScale;
		Fvector4 SkyDiffuse;
		bool Occlusion;
		bool Decode;
		Fvector4 Size, Camera, Exposure, Time, White, Looks;
		Fvector4 Bloom, Scatter, Tone, Display;
		Fvector4 Render, DepthRow, Controls;
		HdrLocalSettings Local;
		HdrToneSettings Curve;
		bool FixedLocal;
		u32 X, Y;
		bool Hovered;
	};
	bool CapturePlot(GfxCmdList& Cmd, CRenderTarget& Target, IRHISurface* Source, u32 Stage);
	void DrawPixels() const;
	void DrawCameraControls();
	void DrawPlot(const char* Name, const Plot& Data, float Peak) const;
	float PlotPeak(const Plot& Data) const;
	Fvector4 PlotBin(const Plot& Data, u32 I) const;
	ref_rt DebugField, DebugDistance, DebugStats[2], DebugStripes, DebugOutput;
	Fvector2 Probe = { 0.5f, 0.5f };
	bool HoveredPicture = false;
	bool LockPixel = false;
	bool AwaitingOutput = false;
	ref_cs DebugPass, DecodeFieldPass;
	int PlotAxis = 0;
	bool Decode = true;
	Settings Pending = {}, Shown = {};
	CaptureData Capture = {};
	u32 Ticket = 0;
	u32 RequestedFrame = 0;
	bool Freeze = false;
	bool Weighted = true;
	bool Ready = false;
	bool Failed = false;
#endif
};
