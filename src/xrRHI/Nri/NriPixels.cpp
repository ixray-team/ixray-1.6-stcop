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
#include "../RHI.h"
#include "NriPixels.h"
#include "NriDevice.h"

#include <DirectXTex.h>

#ifdef IXR_WINDOWS
#include <wincodec.h>
#else
// HACK: SAL's empty __null annotation breaks the standard NULL token inside stb.
#pragma push_macro("__null")
#undef __null
#define STB_IMAGE_WRITE_IMPLEMENTATION
#include <stb/stb_image_write.h>
#pragma pop_macro("__null")
#endif

#include <NRI.h>
#include <Extensions/NRIHelper.h>

namespace
{
u32 Align(u32 Value, u32 Alignment)
{
	return Alignment ? (Value + Alignment - 1) / Alignment * Alignment : Value;
}

} // namespace

bool NriPixels::Read(IRHIRenderTargetView* Target, xr_vector<u8>& Pixels, u32& Width, u32& Height)
{
	IRHISurface* Surface = Target ? Target->GetSurface() : nullptr;

	if (!Surface || !Surface->Owner || !GRHI->Nri)
	{
		return false;
	}

	NriDevice& Owner = *GRHI->Nri;
	const nri::CoreInterface& Api = Owner.CoreApi();
	const auto& Alignment = Api.GetDeviceDesc(*Owner.Device).memoryAlignment;
	Width = Surface->GetWidth();
	Height = Surface->GetHeight();
	const u32 Row = Width * nri::nriGetFormatProps(nri::nriConvertDXGIFormatToNRI(u32(Surface->GetFormat())))->stride;
	nri::TextureDataLayoutDesc Layout = {};
	Layout.rowPitch = Align(Row, Alignment.uploadBufferTextureRow);
	Layout.slicePitch = Align(Layout.rowPitch * Height, Alignment.uploadBufferTextureSlice);
	nri::TextureRegionDesc Region = {};
	Region.width = nri::Dim_t(Width);
	Region.height = nri::Dim_t(Height);
	Region.depth = 1;

	nri::CommandBuffer* Frame = GRHI->BeginPass();
	nri::CommandBuffer& Commands = Frame ? *Frame : Owner.Record();
	Surface->Owner->Move(Commands, ENriUse::CopyFrom);
	const u32 Ticket = Owner.ReadbackTexture(Commands, Surface->Owner->Texture, Region, Layout, Layout.slicePitch);
	Owner.Give(Commands);
	GRHI->EndPass();
	const u8* Data = static_cast<const u8*>(Owner.WaitReadback(Ticket));

	if (Data)
	{
		Pixels.resize(size_t(Row) * Height);

		for (u32 Line = 0; Line < Height; ++Line)
		{
			memcpy(Pixels.data() + size_t(Line) * Row, Data + size_t(Line) * Layout.rowPitch, Row);
		}

		if (Target == GRHI->SwapChainRTV && Surface->GetFormat() == ERHI_FORMAT::R8G8B8A8_UNORM)
		{
			for (size_t Pixel = 0; Pixel < Pixels.size(); Pixel += 4)
			{
				std::swap(Pixels[Pixel], Pixels[Pixel + 2]);
			}
		}
	}

	Owner.ReleaseReadback(Ticket);
	return Data != nullptr;
}

void NriPixels::Show(IRHIRenderTargetView* Target, const Piece* Pieces, u32 Count)
{
	IRHISurface* Surface = Target ? Target->GetSurface() : nullptr;

	if (!Surface || !Surface->Owner || !GRHI->Nri)
	{
		return;
	}

	NriDevice& Owner = *GRHI->Nri;
	const nri::CoreInterface& Api = Owner.CoreApi();
	const auto& Alignment = Api.GetDeviceDesc(*Owner.Device).memoryAlignment;
	NriTarget& Shown = *Surface->Owner;
	u64 Bytes = 0;
	xr_vector<nri::TextureDataLayoutDesc> Layouts(Count);

	for (u32 Index = 0; Index < Count; ++Index)
	{
		nri::TextureDataLayoutDesc& Layout = Layouts[Index];
		Layout.offset = Bytes;
		Layout.rowPitch = Align(Pieces[Index].Width * 4, Alignment.uploadBufferTextureRow);
		Layout.slicePitch = Align(Layout.rowPitch * Pieces[Index].Height, Alignment.uploadBufferTextureSlice);
		Bytes += Layout.slicePitch;
	}

	nri::BufferDesc Desc = {};
	// With any usage NRI makes it write-only on D3D11, which reads it on the processor
	Desc.size = Bytes;
	nri::Buffer* Upload = nullptr;
	u8* Data = Bytes && Api.CreateCommittedBuffer(*Owner.Device, nri::MemoryLocation::HOST_UPLOAD, 0.0f, Desc, Upload) == nri::Result::SUCCESS ? static_cast<u8*>(Api.MapBuffer(*Upload, 0, Bytes)) : nullptr;

	for (u32 Index = 0; Data && Index < Count; ++Index)
	{
		const Piece& Item = Pieces[Index];

		for (u32 Line = 0; Line < Item.Height; ++Line)
		{
			memcpy(Data + Layouts[Index].offset + size_t(Line) * Layouts[Index].rowPitch, Item.Pixels + size_t(Line) * Item.Width, size_t(Item.Width) * 4);
		}
	}

	if (Data)
	{
		Api.UnmapBuffer(*Upload);
	}

	nri::CommandBuffer* Frame = GRHI->BeginPass();
	nri::CommandBuffer& Commands = Frame ? *Frame : Owner.Record();
	Shown.Move(Commands, ENriUse::Colour);
	nri::AttachmentDesc Black = {};
	Black.descriptor = Shown.View(NriTarget::EView::Colour);
	Black.clearValue.color.f = { 0.0f, 0.0f, 0.0f, 1.0f };
	Black.loadOp = nri::LoadOp::CLEAR;
	nri::RenderingDesc Rendering = {};
	Rendering.colors = &Black;
	Rendering.colorNum = 1;
	Api.CmdBeginRendering(Commands, Rendering);
	Api.CmdEndRendering(Commands);
	Shown.Move(Commands, ENriUse::CopyTo);

	for (u32 Index = 0; Data && Index < Count; ++Index)
	{
		nri::TextureRegionDesc Region = {};
		Region.x = nri::Dim_t(Pieces[Index].X);
		Region.y = nri::Dim_t(Pieces[Index].Y);
		Region.width = nri::Dim_t(Pieces[Index].Width);
		Region.height = nri::Dim_t(Pieces[Index].Height);
		Region.depth = 1;
		Api.CmdUploadBufferToTexture(Commands, Shown.Texture, Region, *Upload, Layouts[Index]);
	}

	Owner.Give(Commands);
	GRHI->EndPass();
	Owner.Retire(Upload);
}

bool NriPixels::EncodeFrame(const u8* Pixels, u32 Width, u32 Height, u32 Pitch, xr_vector<u8>& Out, float Quality)
{
	const bool IsPng = Quality <= 0.0f;
	Out.clear();
	DirectX::ScratchImage Image;
	HRESULT Result = Image.Initialize2D(DXGI_FORMAT_B8G8R8A8_UNORM, Width, Height, 1, 1);
	if (FAILED(Result))
	{
		return false;
	}
	const DirectX::Image* Frame = Image.GetImage(0, 0, 0);
	for (u32 Row = 0; Row < Height; ++Row)
	{
		u8* Line = Frame->pixels + size_t(Row) * Frame->rowPitch;
		memcpy(Line, Pixels + size_t(Row) * Pitch, size_t(Width) * 4);
		for (u32 Pixel = 0; Pixel < Width; ++Pixel)
		{
			Line[Pixel * 4 + 3] = 0xff;
#ifndef IXR_WINDOWS
			std::swap(Line[Pixel * 4], Line[Pixel * 4 + 2]);
#endif
		}
	}
#ifdef IXR_WINDOWS
	DirectX::Blob Encoded;
	Result = DirectX::SaveToWICMemory(*Frame, DirectX::WIC_FLAGS_NONE, IsPng ? GUID_ContainerFormatPng : GUID_ContainerFormatJpeg, Encoded, IsPng ? &GUID_WICPixelFormat24bppBGR : nullptr, [IsPng, Quality](IPropertyBag2* Props)
	{
		if (IsPng)
		{
			return;
		}
		PROPBAG2 Options[2] = {};
		VARIANT Values[2] = {};
		Options[0].pstrName = const_cast<wchar_t*>(L"ImageQuality");
		Values[0].vt = VT_R4;
		Values[0].fltVal = Quality;
		Options[1].pstrName = const_cast<wchar_t*>(L"JpegYCrCbSubsampling");
		Values[1].vt = VT_UI1;
		Values[1].bVal = Quality >= 0.95f ? WICJpegYCrCbSubsampling422 : WICJpegYCrCbSubsampling420;
		Props->Write(2, Options, Values);
	});
	if (SUCCEEDED(Result))
	{
		const u8* Begin = static_cast<const u8*>(Encoded.GetBufferPointer());
		Out.assign(Begin, Begin + Encoded.GetBufferSize());
	}
	return SUCCEEDED(Result);
#else
	const auto Append = [](void* Context, void* Data, int Size)
	{
		const u8* Begin = static_cast<const u8*>(Data);
		static_cast<xr_vector<u8>*>(Context)->insert(static_cast<xr_vector<u8>*>(Context)->end(), Begin, Begin + Size);
	};
	const int Wide = static_cast<int>(Width), High = static_cast<int>(Height);
	const int IsWritten = IsPng ? stbi_write_png_to_func(Append, &Out, Wide, High, 4, Frame->pixels, static_cast<int>(Frame->rowPitch)) : stbi_write_jpg_to_func(Append, &Out, Wide, High, 4, Frame->pixels, static_cast<int>(Quality * 100.0f));
	return IsWritten != 0;
#endif
}

bool NriPixels::Encode(IRHIRenderTargetView* target, const Irect& area, u32 width, u32 height, u32 format, bool linear, bool srgb, xr_vector<u8>& out_data)
{
	out_data.clear();
	xr_vector<u8> pixels;
	u32 source_width = 0;
	u32 source_height = 0;
	if (!Read(target, pixels, source_width, source_height) || pixels.size() != size_t(source_width) * source_height * 4) {
		return false;
	}
	const u32 row_pitch = source_width * 4;
	// The swap chain's pixels come blue first, whatever the swap chain holds
	DXGI_FORMAT pixel_format = static_cast<DXGI_FORMAT>(target->GetSurface()->GetFormat());
	if (target == GRHI->SwapChainRTV && pixel_format == DXGI_FORMAT_R8G8B8A8_UNORM) {
		pixel_format = DXGI_FORMAT_B8G8R8A8_UNORM;
	}
	const u32 left = std::min(u32(std::max(area.x1, 0)), source_width);
	const u32 top = std::min(u32(std::max(area.y1, 0)), source_height);
	const u32 area_width = std::clamp(u32(std::max(area.x2, 0)), left, source_width) - left;
	const u32 area_height = std::clamp(u32(std::max(area.y2, 0)), top, source_height) - top;
	if (!area_width || !area_height) {
		return false;
	}
	DirectX::ScratchImage image;
	HRESULT result = image.Initialize2D(pixel_format, area_width, area_height, 1, 1);
	if (FAILED(result)) {
		return false;
	}
	const auto input = image.GetImage(0, 0, 0);
	if (input->rowPitch != size_t(area_width) * 4) {
		return false;
	}
	for (u32 row_idx = 0; row_idx < area_height; ++row_idx) {
		memcpy(image.GetPixels() + row_idx * input->rowPitch, pixels.data() + size_t(top + row_idx) * row_pitch + size_t(left) * 4, input->rowPitch);
	}
#ifndef IXR_WINDOWS
	for (u32 pixel_idx = 0; format != 3 && pixel_idx < area_width * area_height; ++pixel_idx) {
		std::swap(image.GetPixels()[pixel_idx * 4], image.GetPixels()[pixel_idx * 4 + 2]);
	}
#endif
	DirectX::ScratchImage resized;
	if (width && height) {
		result = DirectX::Resize(*input, width, height, linear ? DirectX::TEX_FILTER_LINEAR : DirectX::TEX_FILTER_DEFAULT, resized);
		if (FAILED(result)) {
			return false;
		}
	}
	const auto output = width && height ? resized.GetImage(0, 0, 0) : input;
	if (format == 3) {
		// The back buffer carries no meaningful alpha, while the load menu draws the save thumbnail with blending.
		for (size_t pixel_idx = 0; pixel_idx < output->width * output->height; ++pixel_idx) {
			output->pixels[pixel_idx * 4 + 3] = 0xff;
		}
	}
#ifdef IXR_WINDOWS
	DirectX::Blob encoded;
	switch (format) {
	case 0: result = DirectX::SaveToWICMemory(*output, srgb ? DirectX::WIC_FLAGS_FORCE_SRGB : DirectX::WIC_FLAGS_NONE, GUID_ContainerFormatJpeg, encoded); break;
	case 1: result = DirectX::SaveToTGAMemory(*output, srgb ? DirectX::TGA_FLAGS_FORCE_SRGB : DirectX::TGA_FLAGS_NONE, encoded); break;
	case 2: result = DirectX::SaveToWICMemory(*output, srgb ? DirectX::WIC_FLAGS_FORCE_SRGB : DirectX::WIC_FLAGS_NONE, GUID_ContainerFormatPng, encoded); break;
	case 3: result = DirectX::SaveToDDSMemory(*output, DirectX::DDS_FLAGS_NONE, encoded); break;
	default: return false;
	}
	if (SUCCEEDED(result)) {
		auto begin = static_cast<const u8*>(encoded.GetBufferPointer());
		out_data.assign(begin, begin + encoded.GetBufferSize());
	}
	return SUCCEEDED(result);
#else
	if (format == 3) {
		// The load menu reads save thumbnails as DDS on every platform.
		DirectX::Blob encoded;
		result = DirectX::SaveToDDSMemory(*output, DirectX::DDS_FLAGS_NONE, encoded);
		if (SUCCEEDED(result)) {
			auto begin = static_cast<const u8*>(encoded.GetBufferPointer());
			out_data.assign(begin, begin + encoded.GetBufferSize());
		}
		return SUCCEEDED(result);
	}
	auto callback = [](void* context, void* data, int size) {
		auto& bytes = *static_cast<xr_vector<u8>*>(context);
		auto begin = static_cast<u8*>(data);
		bytes.insert(bytes.end(), begin, begin + size);
	};
	int written = 0;
	if (format == 0) {
		written = stbi_write_jpg_to_func(callback, &out_data, output->width, output->height, 4, output->pixels, 90);
	} else if (format == 1) {
		written = stbi_write_tga_to_func(callback, &out_data, output->width, output->height, 4, output->pixels);
	} else {
		written = stbi_write_png_to_func(callback, &out_data, output->width, output->height, 4, output->pixels, output->rowPitch);
	}
	return written != 0;
#endif
}
