#pragma once
#include "../ScriptOgfPreview.h"
#include "../../xrRHI/RHI.h"

namespace ScriptPlacement
{
// Draw a small bind-pose preview without instantiating an ALife object or using the game camera.
struct Thumbnail
{
	static constexpr int W = 208, H = 144;
	IRHISurface* Surface = nullptr;
	IRHIShaderResourceView* View = nullptr;
	~Thumbnail()
	{
		if (View)
		{
			View->Release();
		}
		if (Surface)
		{
			Surface->Release();
		}
	}
	static bool Relative(const xr_string& Name)
	{
		return !Name.empty() && Name.size() < 240 && Name[0] != '/' && Name[0] != '\\' &&
			   Name.find("..") == xr_string::npos && Name.find(':') == xr_string::npos;
	}
	struct Sampler
	{
		static constexpr u32 DdsMagic = 0x20534444, Dxt1 = 0x31545844, Dxt3 = 0x33545844, Dxt5 = 0x35545844;
		static constexpr size_t HeaderSize = 128;
		IReader* File = nullptr;
		u32 Width = 0, Height = 0, Block = 0, Codec = 0;
		explicit Sampler(IReader* Source)
		{
			u32 Magic = 0;
			if (!Source || !ScriptOgfPreview::Fits(*Source, 0, HeaderSize) || !ScriptOgfPreview::ReadAt(*Source, 0, Magic) ||
				Magic != DdsMagic || !ScriptOgfPreview::ReadAt(*Source, 12, Height) || !ScriptOgfPreview::ReadAt(*Source, 16, Width) ||
				!Width || !Height || Width > 16384 || Height > 16384 || !ScriptOgfPreview::ReadAt(*Source, 84, Codec))
			{
				return;
			}
			const u32 Size = Codec == Dxt1 ? 8 : Codec == Dxt3 || Codec == Dxt5 ? 16 : 0;
			// The texture reader is untrusted; all block reads stay inside the first mip level checked here.
			if (Size && ScriptOgfPreview::Fits(*Source, HeaderSize, size_t((Width + 3) / 4) * ((Height + 3) / 4) * Size))
			{
				File = Source;
				Block = Size;
			}
		}
		static Fvector Unpack(u16 C)
		{
			return Fvector().set(float((C >> 11) & 31) * 255 / 31, float((C >> 5) & 63) * 255 / 63, float(C & 31) * 255 / 31);
		}
		bool Sample(float U, float V, Fvector& Result) const
		{
			if (!Block || !_valid(U) || !_valid(V))
			{
				return true;
			}
			const u32 X = u32((U - std::floor(U)) * Width) % Width, Y = u32((V - std::floor(V)) * Height) % Height;
			u8 Data[16]{};
			File->seek(intptr_t(HeaderSize + size_t(Y / 4 * ((Width + 3) / 4) + X / 4) * Block));
			File->r(Data, Block);
			const u32 Texel = (Y % 4) * 4 + X % 4;
			if (Codec == Dxt3 && ((Data[Texel / 2] >> ((Texel % 2) * 4)) & 15) < 6)
			{
				return false;
			}
			if (Codec == Dxt5)
			{
				const u32 A = Data[0], B = Data[1];
				u64 Bits = 0;
				std::memcpy(&Bits, Data, sizeof(Bits));
				const u32 I = u32(Bits >> (16 + 3 * Texel)) & 7;
				const u32 Alpha = I == 0 ? A : I == 1 ? B
										   : A > B	  ? ((8 - I) * A + (I - 1) * B) / 7
										   : I >= 6	  ? (I == 6 ? 0 : 255)
													  : ((6 - I) * A + (I - 1) * B) / 5;
				if (Alpha < 92)
				{
					return false;
				}
			}
			const u8* Color = Data + Block - 8;
			u16 C0 = 0, C1 = 0;
			u32 Codes = 0;
			std::memcpy(&C0, Color, sizeof(C0));
			std::memcpy(&C1, Color + 2, sizeof(C1));
			std::memcpy(&Codes, Color + 4, sizeof(Codes));
			const u32 Index = (Codes >> (2 * Texel)) & 3;
			const bool Transparent = Block == 8 && C0 <= C1;
			if (Transparent && Index == 3)
			{
				return false;
			}
			const float Fraction = Index == 0 ? 0.f : Index == 1 ? 1.f
												  : Transparent	 ? .5f
																 : (Index - 1) / 3.f;
			Result.lerp(Unpack(C0), Unpack(C1), Fraction);
			return true;
		}
	};
	void Build(const xr_string& Path)
	{
		if (!GRHI || !Relative(Path) || !FS.exist("$game_meshes$", Path.c_str()))
		{
			return;
		}
		CReaderGuarded Source(FS.r_open("$game_meshes$", Path.c_str()));
		ScriptOgfPreview::Mesh Mesh;
		if (!Source || !ScriptOgfPreview::Load(*Source, Mesh))
		{
			return;
		}
		float MinX = FLT_MAX, MaxX = -FLT_MAX, MinY = FLT_MAX, MaxY = -FLT_MAX;
		for (auto& Group : Mesh.Groups)
		{
			for (auto& P : Group.Points)
			{
				const float X = P.x * .8575f + P.z * .5145f;
				const float D = P.z * .8575f - P.x * .5145f;
				const float Y = -P.y * .9063f - D * .4226f;
				P.z = D * .9063f - P.y * .4226f;
				P.x = X;
				P.y = Y;
				MinX = std::min(MinX, X);
				MaxX = std::max(MaxX, X);
				MinY = std::min(MinY, Y);
				MaxY = std::max(MaxY, Y);
			}
		}
		const float Scale = std::min((W - 14) / std::max(.0001f, MaxX - MinX), (H - 14) / std::max(.0001f, MaxY - MinY));
		xr_vector<u32> Pixels(W * H, 0);
		xr_vector<float> Depth(W * H, FLT_MAX);
		int Budget = W * H * 200;
		for (auto& Group : Mesh.Groups)
		{
			auto Name = Group.Texture;
			if (Name.size() < 4 || Name.substr(Name.size() - 4) != ".dds")
			{
				Name += ".dds";
			}
			CReaderGuarded Image(Relative(Name) && FS.exist("$game_textures$", Name.c_str()) ? FS.r_open("$game_textures$", Name.c_str()) : nullptr);
			Sampler Texture(Image ? Image.operator->() : nullptr);
			auto& Points = Group.Points;
			for (auto& P : Points)
			{
				P.x = (P.x - (MinX + MaxX) * .5f) * Scale + W * .5f;
				P.y = (P.y - (MinY + MaxY) * .5f) * Scale + H * .5f;
				P.z *= Scale;
			}
			for (size_t I = 2; I < Points.size() && Budget > 0; I += 3)
			{
				const auto& A = Points[I - 2];
				const auto& B = Points[I - 1];
				const auto& C = Points[I];
				const float Dx = B.x - A.x, Dy = B.y - A.y, Dz = B.z - A.z, Ex = C.x - A.x, Ey = C.y - A.y, Ez = C.z - A.z;
				const float Area = Dx * Ey - Dy * Ex;
				if (std::abs(Area) < .001f)
				{
					continue;
				}
				const float Nx = Dy * Ez - Dz * Ey, Ny = Dz * Ex - Dx * Ez;
				const float Light = .70f + .67f * std::abs(.32f * Nx + .72f * Ny + .61f * Area) / std::sqrt(Nx * Nx + Ny * Ny + Area * Area);
				const int X0 = std::max(0, int(std::min({A.x, B.x, C.x}))), X1 = std::min(W - 1, int(std::max({A.x, B.x, C.x})));
				const int Y0 = std::max(0, int(std::min({A.y, B.y, C.y}))), Y1 = std::min(H - 1, int(std::max({A.y, B.y, C.y})));
				Budget -= (X1 - X0 + 1) * (Y1 - Y0 + 1);
				for (int Y = Y0; Y <= Y1; ++Y)
				{
					for (int X = X0; X <= X1; ++X)
					{
						const float P = X + .5f - A.x, Q = Y + .5f - A.y;
						const float V = (P * Ey - Q * Ex) / Area, T = (Dx * Q - Dy * P) / Area, U = 1.f - V - T;
						if (U < 0 || V < 0 || T < 0)
						{
							continue;
						}
						const int Offset = Y * W + X;
						const float Z = A.z + V * Dz + T * Ez;
						if (Z >= Depth[Offset])
						{
							continue;
						}
						Fvector RGB = {170.f, 167.f, 153.f};
						if (!Texture.Sample(U * A.u + V * B.u + T * C.u, U * A.v + V * B.v + T * C.v, RGB))
						{
							continue;
						}
						Depth[Offset] = Z;
						const auto Lit = [Light](float Value)
						{ return u32(std::clamp(Value * Light + 14.f, 0.f, 255.f)); };
						Pixels[Offset] = 0xff000000 | (Lit(RGB.x) << 16) | (Lit(RGB.y) << 8) | Lit(RGB.z);
					}
				}
			}
		}
		RHITextureDesc Desc{};
		Desc.Width = W;
		Desc.Height = H;
		Desc.Format = ERHI_FORMAT::B8G8R8A8_UNORM;
		Desc.MipLevels = 1;
		Desc.ArraySize = 1;
		Desc.Usage = ERHI_USAGE::USAGE_DEFAULT;
		Desc.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE;
		RHISubResource Data{};
		Data.Width = W;
		Data.Height = H;
		Data.TextureFormat = Desc.Format;
		Data.RowPitch = W * 4;
		Data.DataSize = Data.RowPitch;
		Data.Data = Pixels.data();
		Surface = GRHI->CreateTexture2D(Desc, Data);
		if (Surface)
		{
			RHIShaderResourceViewDesc SRV{};
			SRV.MipLevels = 1;
			SRV.Format = Desc.Format;
			SRV.ViewDimension = ERHI_SRV_DIMENSION::TEXTURE2D;
			SRV.ArraySize = 1;
			View = GRHI->CreateShaderResourceView(Surface, &SRV);
		}
	}
};
} // namespace ScriptPlacement
