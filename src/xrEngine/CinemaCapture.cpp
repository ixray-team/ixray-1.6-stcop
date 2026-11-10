#include "stdafx.h"
#include "CinemaCapture.h"
#include "../xrRHI/RHI.h"

namespace CinemaCapture
{
namespace
{
	xr_vector<u8> Pixels;
	xr_vector<u8> Encoded;
	string_path FramePath = {};
	float FrameAspect = 0.0f;
	float VideoQuality = 0.9f;
	s32 Status = 0;

	class MjpegAvi
	{
	public:
		~MjpegAvi() { Close(); }

		bool Open(const char* Path, double Rate)
		{
			xr_strcpy(Base, Path);
			Parts = Width = Height = 0;
			FrameRate = Rate;
			return Start();
		}

		bool Add(const xr_vector<u8>& Jpeg, u32 FrameWidth, u32 FrameHeight)
		{
			const u32 Size = static_cast<u32>(Jpeg.size());
			if (!File || Jpeg.size() > MaxMovie || (Frames && (FrameWidth != Width || FrameHeight != Height)))
			{
				return false;
			}
			if (Moved + 8u + Size + 1u > MaxMovie && (!Finish() || !Start()))
			{
				return false;
			}
			Width = FrameWidth;
			Height = FrameHeight;
			Index.push_back({ Moved + 4, Size });
			File->w("00dc", 4);
			File->w_u32(Size);
			File->w(Jpeg.data(), Size);
			if (Size & 1)
			{
				File->w_u8(0);
			}
			Moved += 8 + Size + (Size & 1);
			Largest = std::max(Largest, Size);
			++Frames;
			return true;
		}

		u32 Close()
		{
			Finish();
			return Parts;
		}

		bool IsOpen() const
		{
			return File != nullptr;
		}

	private:
		struct Entry
		{
			u32 Offset;
			u32 Size;
		};

		static constexpr u32 HeaderSize = 224, MaxMovie = 1u << 30;

		bool Start()
		{
			string_path Path;
			const size_t Stem = xr_strlen(Base) > 4 ? xr_strlen(Base) - 4 : xr_strlen(Base);
			xr_sprintf(Path, Parts ? "%.*s_%u.avi" : "%.*s", static_cast<int>(Parts ? Stem : xr_strlen(Base)), Base, Parts + 1);
			File = FS.w_open(Path);
			if (File && !File->valid())
			{
				FS.w_close(File);
			}
			if (!File)
			{
				return false;
			}
			++Parts;
			Index.clear();
			Frames = Moved = Largest = 0;
			WriteHeader();
			return true;
		}

		bool Finish()
		{
			if (!File)
			{
				return false;
			}
			File->w("idx1", 4);
			File->w_u32(16 * Frames);
			for (const Entry& Item : Index)
			{
				File->w("00dc", 4);
				File->w_u32(0x10);
				File->w_u32(Item.Offset);
				File->w_u32(Item.Size);
			}
			File->seek(0);
			WriteHeader();
			FS.w_close(File);
			return true;
		}

		void WriteHeader()
		{
			const u32 Scale = 1000, Rate = static_cast<u32>(std::lround(FrameRate * Scale));
			const auto Tag = [this](const char* Code) { File->w(Code, 4); };
			Tag("RIFF");
			File->w_u32(HeaderSize - 8 + Moved + 8 + 16 * Frames);
			Tag("AVI ");
			Tag("LIST");
			File->w_u32(192);
			Tag("hdrl");
			Tag("avih");
			File->w_u32(56);
			const u32 Main[14] = { static_cast<u32>(std::lround(1000000.0 / FrameRate)), static_cast<u32>(Largest * FrameRate), 0, 0x10, Frames, 0, 1, Largest, Width, Height, 0, 0, 0, 0 };
			File->w(Main, sizeof(Main));
			Tag("LIST");
			File->w_u32(116);
			Tag("strl");
			Tag("strh");
			File->w_u32(56);
			Tag("vids");
			Tag("MJPG");
			const u32 Stream[10] = { 0, 0, 0, Scale, Rate, 0, Frames, Largest, u32(-1), 0 };
			File->w(Stream, sizeof(Stream));
			const u16 Frame[4] = { 0, 0, static_cast<u16>(Width), static_cast<u16>(Height) };
			File->w(Frame, sizeof(Frame));
			Tag("strf");
			File->w_u32(40);
			File->w_u32(40);
			File->w_u32(Width);
			File->w_u32(Height);
			File->w_u16(1);
			File->w_u16(24);
			Tag("MJPG");
			const u32 Bitmap[5] = { Width * Height * 3, 0, 0, 0, 0 };
			File->w(Bitmap, sizeof(Bitmap));
			Tag("LIST");
			File->w_u32(4 + Moved);
			Tag("movi");
		}

		IWriter* File = nullptr;
		string_path Base = {};
		xr_vector<Entry> Index;
		double FrameRate = 30.0;
		u32 Parts = 0, Frames = 0, Moved = 0, Largest = 0, Width = 0, Height = 0;
	};

	MjpegAvi Video;


	bool Readback(IRHIRenderTargetView* Target, xr_vector<u8>& Buffer, u32& Width, u32& Height, u32& Pitch)
	{
		if (!Target || !GRHI || !GRHI->DevicePtr)
		{
			return false;
		}
		IRHISurface* Surface = Target->GetSurface();
		if (!Surface)
		{
			return false;
		}
		const u64 Size = u64(Surface->GetWidth()) * Surface->GetHeight() * 4;
		if (!Size || Size > std::numeric_limits<u32>::max())
		{
			return false;
		}
		Buffer.resize(static_cast<size_t>(Size));
		return GRHI->DevicePtr->ReadRenderTargetPixels(Target, Buffer.data(), static_cast<u32>(Size), Width, Height, Pitch);
	}

	// Swapchain is DXGI_FORMAT_B8G8R8A8_UNORM, which is TGA's native byte order.
	bool WriteTGA(const xr_vector<u8>& Pixels, const char* name, u32 x, u32 y, u32 w, u32 h, u32 pitch)
	{
		IWriter* W = FS.w_open(name);
		if (W && !W->valid())
			FS.w_close(W);
		if (!W)
			return false;

		u8 hdr[18] = { 0 };
		hdr[2]	= 2;
		hdr[12]	= u8(w & 0xff);		hdr[13] = u8(w >> 8);
		hdr[14]	= u8(h & 0xff);		hdr[15] = u8(h >> 8);
		hdr[16]	= 32;
		hdr[17]	= 8 | 0x20;

		W->w(hdr, sizeof(hdr));

		// Nothing writes swapchain alpha, so it reads back as 0 and every viewer shows the
		// dump as fully transparent. Force it opaque.
		xr_vector<u8> row(size_t(w) * 4);
		for (u32 row_y = 0; row_y < h; ++row_y)
		{
			CopyMemory(row.data(), Pixels.data() + size_t(y + row_y) * pitch + size_t(x) * 4, row.size());
			for (size_t alpha = 3; alpha < row.size(); alpha += 4)
				row[alpha] = 0xff;

			W->w(row.data(), (u32)row.size());
		}

		FS.w_close(W);
		return true;
	}

}

void RequestFrame(const char* Path, float Aspect)
{
	xr_strcpy(FramePath, Path);
	FrameAspect = Aspect;
	Status = 1;
}

s32 FrameStatus()
{
	return Status;
}

void CancelFrame()
{
	Status = 0;
	Pixels.clear();
	Encoded.clear();
}

void CaptureFrame(IRHIRenderTargetView* Target, FrameEncoder Encode)
{
	if (Status != 1)
	{
		return;
	}
	Status = -1;
	u32 Width = 0, Height = 0, Pitch = 0;
	if (!Readback(Target, Pixels, Width, Height, Pitch) || !Width || !Height)
	{
		return;
	}

	const float Screen = float(Width) / float(Height);
	u32 CropWidth = FrameAspect > 0.0f && FrameAspect < Screen ? std::max(u32(std::lround(Height * FrameAspect)), 1u) : Width;
	u32 CropHeight = FrameAspect > Screen ? std::max(u32(std::lround(Width / FrameAspect)), 1u) : Height;
	if (Video.IsOpen())
	{
		CropWidth &= ~1u;
		CropHeight &= ~1u;
		if (!CropWidth || !CropHeight)
		{
			return;
		}
	}
	const u32 Left = (Width - CropWidth) / 2, Top = (Height - CropHeight) / 2;
	const char* Extension = strext(FramePath);
	const bool IsPng = !Video.IsOpen() && Extension && !xr_strcmp(Extension, ".png");
	if (!Video.IsOpen() && !IsPng)
	{
		Status = WriteTGA(Pixels, FramePath, Left, Top, CropWidth, CropHeight, Pitch) ? 0 : -1;
		return;
	}
	if (!Encode(Pixels.data() + size_t(Top) * Pitch + size_t(Left) * 4, CropWidth, CropHeight, Pitch, Encoded, IsPng ? 0.0f : VideoQuality))
	{
		return;
	}
	if (Video.IsOpen())
	{
		Status = Video.Add(Encoded, CropWidth, CropHeight) ? 0 : -1;
		return;
	}
	IWriter* File = FS.w_open(FramePath);
	if (File)
	{
		if (File->valid())
		{
			File->w(Encoded.data(), static_cast<u32>(Encoded.size()));
			Status = 0;
		}
		FS.w_close(File);
	}
}

bool OpenVideo(const char* Path, double Rate, float Quality)
{
	Video.Close();
	VideoQuality = std::clamp(Quality, 0.05f, 1.0f);
	return std::isfinite(Rate) && Rate > 0.0 && Video.Open(Path, Rate);
}

u32 CloseVideo()
{
	return Video.Close();
}

bool ReadColor(IRHIRenderTargetView* Target, float X, float Y, float (&Color)[3])
{
	if (X < 0.0f || X >= 1.0f || Y < 0.0f || Y >= 1.0f)
	{
		return false;
	}
	xr_vector<u8> Buffer;
	u32 Width = 0, Height = 0, Pitch = 0;
	if (!Readback(Target, Buffer, Width, Height, Pitch) || !Width || !Height)
	{
		return false;
	}
	const u32 Column = std::min(u32(X * Width), Width - 1);
	const u32 Row = std::min(u32(Y * Height), Height - 1);
	const u8* Pixel = Buffer.data() + size_t(Row) * Pitch + size_t(Column) * 4;
	Color[0] = Pixel[2] / 255.0f;
	Color[1] = Pixel[1] / 255.0f;
	Color[2] = Pixel[0] / 255.0f;
	return true;
}
}

