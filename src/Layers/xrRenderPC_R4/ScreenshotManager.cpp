#include "stdafx.h"
#include "ScreenshotManager.h"

#ifdef IXR_WINDOWS
#	include <wincodec.h>
#	include <memory>
#endif

#if defined(IXR_LINUX) || defined(IXR_APPLE_SERIES)
#	define STB_IMAGE_WRITE_IMPLEMENTATION
#	undef __null
#	define NULL 0
#	include <stb/stb_image_write.h>
#endif

extern int SM_FOR_SEND_WIDTH;
extern int SM_FOR_SEND_HEIGHT;
using namespace DirectX;


bool ScreenshotManager::SaveScreenshot(IRender_interface::ScreenshotMode Mode, const char* Name, CMemoryWriter* MemoryWriter)
{
	if (!GRHI || !GRHI->DevicePtr)
	{
		return false;
	}

	IRHIRenderTargetView* Rtv = GRHI->GetRenderTargetView(0);
	if (Rtv == nullptr)
	{
		Rtv = RTarget;

		if (Rtv == nullptr)
		{
			return false;
		}
	}

	u32 Width = 0;
	u32 Height = 0;
	u32 RowPitch = 0;

	// estimate buffer size: will be updated by ReadRenderTargetPixels
	u32 MaxSize = 4096 * 4096 * 4;
	xr_unique_ptr<u8[]> Buffer(new u8[MaxSize]);

	bool Ok = GRHI->DevicePtr->ReadRenderTargetPixels(Rtv, Buffer.get(), MaxSize, Width, Height, RowPitch);
	if (!Ok)
	{
		return false;
	}

	// Create ScratchImage in BGRA8 format and copy rows
	ScratchImage Img;
	HRESULT Hr = Img.Initialize2D((DXGI_FORMAT)Rtv->GetSurface()->GetFormat(), Width, Height, 1, 1);
	if (FAILED(Hr))
	{
		return false;
	}

	u8* DstPixels = reinterpret_cast<u8*>(Img.GetPixels());
	u32 DstRow = Width * 4;

	for (u32 Y = 0; Y < Height; ++Y)
	{
		memcpy(DstPixels + (size_t)Y * DstRow, Buffer.get() + (size_t)Y * RowPitch, DstRow);
	}

#ifdef IXR_LINUX
	// Convert BGRA to RGBA for stb_image_write
	for (u32 i = 0; i < Width * Height; ++i)
	{
		u8* pixel = DstPixels + i * 4;
		std::swap(pixel[0], pixel[2]);
	}
#endif

	Blob Saved = {};

	switch (Mode)
	{
	case IRender_interface::SM_FOR_GAMESAVE:
	{
		ScratchImage Small;
		Hr = Resize(*Img.GetImage(0,0,0), EngineExternal().gamesaveSize.x, EngineExternal().gamesaveSize.y, TEX_FILTER_FLAGS::TEX_FILTER_DEFAULT, Small);
		if (FAILED(Hr))
		{
			return false;
		}

		// The back buffer carries no meaningful alpha (the swap chain format ignores it and
		// the render target may be filled with zeroes there), while the load menu draws the
		// thumbnail with blending - an alpha of 0 turns every save preview into a black square.
		{
			u8* Pixels = reinterpret_cast<u8*>(Small.GetPixels());
			const size_t PixelCount = Small.GetPixelsSize() / 4;
			for (size_t i = 0; i < PixelCount; ++i)
			{
				Pixels[i * 4 + 3] = 0xff;
			}
		}

#ifdef IXR_LINUX
		{
			const Image* SmallImg = Small.GetImage(0, 0, 0);
			for (size_t Y = 0; Y < SmallImg->height; ++Y)
			{
				u8* Row = SmallImg->pixels + Y * SmallImg->rowPitch;
				for (size_t X = 0; X < SmallImg->width; ++X)
				{
					std::swap(Row[X * 4 + 0], Row[X * 4 + 2]);
				}
			}
		}
#endif

		// The load menu reads this file as DDS, so write DDS on every platform.
		// The old non-Windows path wrote PNG into a file named *.dds, and the
		// menu crashed parsing it.
		Hr = SaveToDDSMemory(*Small.GetImage(0,0,0), DirectX::DDS_FLAGS_NONE, Saved);
		if (FAILED(Hr))
		{
			return false;
		}

		auto Fs = FS.w_open(Name);
		R_ASSERT(Fs);
		Fs->w(Saved.GetBufferPointer(), (u32)Saved.GetBufferSize());
		FS.w_close(Fs, true);
	}
	break;

	case IRender_interface::SM_FOR_MPSENDING:
	{
		ScratchImage Small;
		Hr = Resize(*Img.GetImage(0,0,0), SM_FOR_SEND_WIDTH, SM_FOR_SEND_HEIGHT, TEX_FILTER_FLAGS::TEX_FILTER_DEFAULT, Small);
		if (FAILED(Hr))
		{
			return false;
		}

#ifdef IXR_WINDOWS
		Hr = SaveToDDSMemory(*Small.GetImage(0,0,0), DDS_FLAGS::DDS_FLAGS_NONE, Saved);
		if (FAILED(Hr))
		{
			return false;
		}
		
		if (!MemoryWriter)
		{
			auto Fs = FS.w_open(Name);
			R_ASSERT(Fs);
			Fs->w(Saved.GetBufferPointer(), (u32)Saved.GetBufferSize());
			FS.w_close(Fs, true);
		}
		else
		{
			MemoryWriter->w(Saved.GetBufferPointer(), (u32)Saved.GetBufferSize());
		}
#else
		// Linux: save directly to file or memory writer as PNG
		const Image* SrcImg = Small.GetImage(0,0,0);
		
		if (!MemoryWriter)
		{
			auto Fs = FS.w_open(Name);
			if (Fs)
			{
				struct CallbackData
				{
					IWriter* fs;
				} cbData = {Fs};
				
				stbi_write_png_to_func(
					[](void* context, void* data, int size) {
						CallbackData* cb = (CallbackData*)context;
						cb->fs->w(data, size);
					},
					&cbData, SrcImg->width, SrcImg->height, 4, SrcImg->pixels, SrcImg->width * 4
				);
				FS.w_close(Fs, true);
				Hr = S_OK;
			}
			else
			{
				Hr = E_FAIL;
			}
		}
		else
		{
			// Write to memory writer via custom callback
			struct CallbackData
			{
				CMemoryWriter* writer;
			} cbData = {MemoryWriter};
			
			stbi_write_png_to_func(
				[](void* context, void* data, int size) {
					CallbackData* cb = (CallbackData*)context;
					cb->writer->w(data, size);
				},
				&cbData, SrcImg->width, SrcImg->height, 4, SrcImg->pixels, SrcImg->width * 4
			);
			Hr = S_OK;
		}
		
		if (FAILED(Hr))
		{
			return false;
		}
#endif
	}
	break;

	case IRender_interface::SM_NORMAL:
	{
		string64 TStamp = {};
		string_path Buf = {};
		xr_string LvlName = "mainmenu";
		if (g_pGameLevel)
		{
			LvlName = g_pStringTable->translate(g_pGameLevel->name().c_str()).c_str();
		}

		const Image* SrcImg = Img.GetImage(0,0,0);
		int W = SrcImg->width;
		int H = SrcImg->height;

#ifdef IXR_WINDOWS
		if (ps_screenshot_format == 0)
		{
			xr_sprintf(Buf, sizeof(Buf), "ss_%s_%s_(%s).jpg", Core.UserName, timestamp(TStamp), LvlName.c_str());
			Hr = SaveToWICMemory(*SrcImg, WIC_FLAGS::WIC_FLAGS_FORCE_SRGB, GUID_ContainerFormatJpeg, Saved);
		}
		else if (ps_screenshot_format == 1)
		{
			xr_sprintf(Buf, sizeof(Buf), "ss_%s_%s_(%s).tga", Core.UserName, timestamp(TStamp), LvlName.c_str());
			Hr = SaveToTGAMemory(*SrcImg, TGA_FLAGS::TGA_FLAGS_FORCE_SRGB, Saved);
		}
		else // ps_screenshot_format == 2
		{
			xr_sprintf(Buf, sizeof(Buf), "ss_%s_%s_(%s).png", Core.UserName, timestamp(TStamp), LvlName.c_str());
			Hr = SaveToWICMemory(*SrcImg, WIC_FLAGS::WIC_FLAGS_FORCE_SRGB, GUID_ContainerFormatPng, Saved);
		}
		
		if (FAILED(Hr))
		{
			return false;
		}
		
		auto Fs = FS.w_open("$screenshots$", Buf);
		R_ASSERT(Fs);
		Fs->w(Saved.GetBufferPointer(), (u32)Saved.GetBufferSize());
		FS.w_close(Fs);
#else
		// Linux implementation using stb_image_write
		if (ps_screenshot_format == 0) // JPEG
		{
			xr_sprintf(Buf, sizeof(Buf), "ss_%s_%s_(%s).jpg", Core.UserName, timestamp(TStamp), LvlName.c_str());
			auto Fs = FS.w_open("$screenshots$", Buf);
			if (Fs)
			{
				struct CallbackData
				{
					IWriter* fs;
				} cbData = {Fs};
				
				stbi_write_jpg_to_func
				(
					[](void* context, void* data, int size)
					{
						CallbackData* cb = (CallbackData*)context;
						cb->fs->w(data, size);
					},
					&cbData, W, H, 4, SrcImg->pixels, 90
				);
				FS.w_close(Fs);
				Hr = S_OK;
			}
			else
			{
				Hr = E_FAIL;
			}
		}
		else if (ps_screenshot_format == 1) // TGA
		{
			xr_sprintf(Buf, sizeof(Buf), "ss_%s_%s_(%s).tga", Core.UserName, timestamp(TStamp), LvlName.c_str());
			auto Fs = FS.w_open("$screenshots$", Buf);
			if (Fs)
			{
				struct CallbackData
				{
					IWriter* fs;
				} cbData = {Fs};
				
				stbi_write_tga_to_func
				(
					[](void* context, void* data, int size)
					{
						CallbackData* cb = (CallbackData*)context;
						cb->fs->w(data, size);
					},
					&cbData, W, H, 4, SrcImg->pixels
				);
				FS.w_close(Fs);
				Hr = S_OK;
			}
			else
			{
				Hr = E_FAIL;
			}
		}
		else // ps_screenshot_format == 2, PNG
		{
			xr_sprintf(Buf, sizeof(Buf), "ss_%s_%s_(%s).png", Core.UserName, timestamp(TStamp), LvlName.c_str());
			auto Fs = FS.w_open("$screenshots$", Buf);
			if (Fs)
			{
				struct CallbackData
				{
					IWriter* fs;
				} cbData = {Fs};
				
				stbi_write_png_to_func
				(
					[](void* context, void* data, int size) 
					{
						CallbackData* cb = (CallbackData*)context;
						cb->fs->w(data, size);
					},
					&cbData, W, H, 4, SrcImg->pixels, W * 4
				);
				FS.w_close(Fs);
				Hr = S_OK;
			}
			else
			{
				Hr = E_FAIL;
			}
		}
		
		if (FAILED(Hr))
		{
			return false;
		}
#endif
	}
	break;

	case IRender_interface::SM_FOR_LEVELMAP:
	case IRender_interface::SM_FOR_CUBEMAP:
	{
		ScratchImage Small;
		Hr = Resize(*Img.GetImage(0,0,0), Device.TargetHeight, Device.TargetHeight, TEX_FILTER_FLAGS::TEX_FILTER_LINEAR, Small);
		if (FAILED(Hr))
		{
			return false;
		}

#ifdef IXR_WINDOWS
		Hr = SaveToTGAMemory(*Small.GetImage(0,0,0), TGA_FLAGS::TGA_FLAGS_NONE, Saved);
		if (FAILED(Hr))
		{
			return false;
		}
		
		string_path Buf;
		VERIFY(Name);
		xr_strconcat(Buf, Name, ".tga");
		auto Fs = FS.w_open("$screenshots$", Buf);
		R_ASSERT(Fs);
		Fs->w(Saved.GetBufferPointer(), (u32)Saved.GetBufferSize());
		FS.w_close(Fs);
#else
		// Linux: save as TGA directly to file
		const Image* SrcImg = Small.GetImage(0,0,0);
		string_path TgaBuf;
		VERIFY(Name);
		xr_strconcat(TgaBuf, Name, ".tga");
		
		auto Fs = FS.w_open("$screenshots$", TgaBuf);
		if (Fs)
		{
			struct CallbackData
			{
				IWriter* fs;
			} cbData = {Fs};
			
			stbi_write_tga_to_func(
				[](void* context, void* data, int size) {
					CallbackData* cb = (CallbackData*)context;
					cb->fs->w(data, size);
				},
				&cbData, SrcImg->width, SrcImg->height, 4, SrcImg->pixels
			);
			FS.w_close(Fs);
			Hr = S_OK;
		}
		else
		{
			Hr = E_FAIL;
		}
		
		if (FAILED(Hr))
		{
			return false;
		}
#endif
	}
	break;
	}

	return true;
}
bool ScreenshotManager::EncodeCinemaFrame(const u8* Pixels, u32 Width, u32 Height, u32 Pitch, xr_vector<u8>& Encoded, float Quality)
{
	Encoded.clear();
	const bool IsPng = Quality <= 0.0f;
#ifdef IXR_WINDOWS
	ScratchImage Frame;
	if (FAILED(Frame.Initialize2D(DXGI_FORMAT_B8G8R8A8_UNORM, Width, Height, 1, 1)))
	{
		return false;
	}
	const Image* FrameImage = Frame.GetImage(0, 0, 0);
	for (u32 Y = 0; Y < Height; ++Y)
	{
		u8* Row = FrameImage->pixels + size_t(Y) * FrameImage->rowPitch;
		memcpy(Row, Pixels + size_t(Y) * Pitch, size_t(Width) * 4);
		for (u32 X = 0; X < Width; ++X)
		{
			Row[X * 4 + 3] = 0xff;
		}
	}
	Blob File;
	const HRESULT Result = SaveToWICMemory(*FrameImage, WIC_FLAGS_NONE, IsPng ? GUID_ContainerFormatPng : GUID_ContainerFormatJpeg,
		File, IsPng ? &GUID_WICPixelFormat24bppBGR : nullptr, [IsPng, Quality](IPropertyBag2* Properties)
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
			Properties->Write(2, Options, Values);
		});
	if (FAILED(Result))
	{
		return false;
	}
	const u8* Begin = static_cast<const u8*>(File.GetBufferPointer());
	Encoded.assign(Begin, Begin + File.GetBufferSize());
	return true;
#else
	xr_vector<u8> Rgb(size_t(Width) * Height * 3);
	for (u32 Y = 0; Y < Height; ++Y)
	{
		const u8* Input = Pixels + size_t(Y) * Pitch;
		u8* Output = Rgb.data() + size_t(Y) * Width * 3;
		for (u32 X = 0; X < Width; ++X)
		{
			Output[X * 3] = Input[X * 4 + 2];
			Output[X * 3 + 1] = Input[X * 4 + 1];
			Output[X * 3 + 2] = Input[X * 4];
		}
	}
	const auto Append = [](void* Context, void* Data, int Size)
	{
		const u8* Begin = static_cast<const u8*>(Data);
		auto& Buffer = *static_cast<xr_vector<u8>*>(Context);
		Buffer.insert(Buffer.end(), Begin, Begin + Size);
	};
	if (IsPng)
	{
		return stbi_write_png_to_func(Append, &Encoded, Width, Height, 3, Rgb.data(), Width * 3);
	}
	return stbi_write_jpg_to_func(Append, &Encoded, Width, Height, 3, Rgb.data(), static_cast<int>(std::lround(Quality * 100.0f)));
#endif
}

