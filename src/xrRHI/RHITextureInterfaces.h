/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Renderer
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#pragma once

#include <atomic>
#include "../Include/xrRender/RHI/RHISubresource.h"

class NriTarget;

namespace nri
{
struct Descriptor;
}

struct RHIRenderTargetViewDesc
{
	ERHI_FORMAT Format = ERHI_FORMAT::UNKNOWN;
	ERHI_RTV_DIMENSION ViewDimension = ERHI_RTV_DIMENSION::UNKNOWN;
	u32 MipSlice = 0;
	u32 FirstArraySlice = 0;
	u32 ArraySize = 1;
};

struct RHIDepthStencilViewDesc
{
	ERHI_FORMAT Format = ERHI_FORMAT::UNKNOWN;
	ERHI_DSV_DIMENSION ViewDimension = ERHI_DSV_DIMENSION::UNKNOWN;
	u32 Flags = 0;
	u32 MipSlice = 0;
	u32 FirstArraySlice = 0;
	u32 ArraySize = 1;
};

struct RHITextureDesc
{
	u32 Width = 0;
	u32 Height = 0;
	u32 Depth = 1;
	u32 MipLevels = 1;
	ERHI_FORMAT Format = ERHI_FORMAT::UNKNOWN;
	ERHI_USAGE Usage = ERHI_USAGE::USAGE_DEFAULT;
	ERHI_BIND_FLAG BindFlags = ERHI_BIND_FLAG::NOT_SET;
	u32 CPUAccessFlags = 0;
	u32 MiscFlags = 0;
	u32 ArraySize = 1;
	u32 SampleDescCount = 1;
	float ClearColor[4] = {};

	RHITextureDesc() = default;
	RHITextureDesc(u32 width, u32 height, ERHI_FORMAT format)
		: Width(width), Height(height), Format(format) {
	}
};

// What the engine calls a texture by. A target's owns the target; that of a texture shaders alone read names its view,
// which the texture takes back when it goes
class RHI_API IRHISurface final
{
public:
	explicit IRHISurface(const RHITextureDesc& Desc, NriTarget* Owner = nullptr, nri::Descriptor* ReadView = nullptr);

	void AddRef();
	u32 Release();

	u32 GetWidth() const { return Desc.Width; }
	u32 GetHeight() const { return Desc.Height; }
	u32 GetDepth() const { return Desc.Depth; }
	u32 GetMipLevels() const { return Desc.MipLevels; }
	u32 GetMiscFlags() const { return Desc.MiscFlags; }
	u32 GetSampleDescCount() const { return Desc.SampleDescCount; }
	u32 GetArraySize() const { return Desc.ArraySize; }
	ERHI_FORMAT GetFormat() const { return Desc.Format; }
	ERHI_USAGE GetUsage() const { return Desc.Usage; }
	ERHI_RESOURCE_DIMENSION GetTextureType() const { return Desc.Depth > 1 ? ERHI_RESOURCE_DIMENSION::TEXTURE3D : ERHI_RESOURCE_DIMENSION::TEXTURE2D; }
	bool IsFlat() const { return Desc.Depth == 1 && Desc.ArraySize == 1 && Desc.SampleDescCount == 1; }

	// The whole of a surface of one mip and one layer (the editors' pictures); Unlock writes what Lock gave
	bool Write(const void* Pixels, u32 RowPitch);
	void* Lock(u32 Mip = 0, u32* Pitch = nullptr);
	void Unlock();

	NriTarget* Owner = nullptr;
	nri::Descriptor* ReadView = nullptr;

private:
	~IRHISurface();

	RHITextureDesc Desc;
	xr_vector<u8> Locked;
	std::atomic<u32> References = 1;
};

// A part of a surface passes draw into
class RHI_API IRHIRenderTargetView final
{
public:
	IRHIRenderTargetView(IRHISurface& Surface, u32 Mip, u32 Layer);

	void AddRef();
	u32 Release();
	IRHISurface* GetSurface() const { return &Surface; }

	const u32 Mip;
	const u32 Layer;

private:
	~IRHIRenderTargetView();

	IRHISurface& Surface;
	std::atomic<u32> References = 1;
};

class RHI_API IRHIDepthStencilView final
{
public:
	IRHIDepthStencilView(IRHISurface& Surface, u32 Layer);

	void AddRef();
	u32 Release();
	IRHISurface* GetSurface() const { return &Surface; }

	const u32 Layer;

private:
	~IRHIDepthStencilView();

	IRHISurface& Surface;
	std::atomic<u32> References = 1;
};
