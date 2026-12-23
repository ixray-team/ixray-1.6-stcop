#include "../StdAfx.h"
#include "BuildTextureLoader.h"
#include <algorithm>
#include <bit>
#include <climits>
#include <cstring>

namespace BuildTextureDds
{
	struct Dxt1Block
	{
		u16 Color0;
		u16 Color1;
		u32 Indices;
	};
	static_assert(sizeof(Dxt1Block) == 8);

	constexpr u32 MakeFourCC(char A, char B, char C, char D)
	{
		return u32(u8(A)) | (u32(u8(B)) << 8) | (u32(u8(C)) << 16) | (u32(u8(D)) << 24);
	}

	constexpr u32 DdsMagic = MakeFourCC('D', 'D', 'S', ' ');
	constexpr u32 DdsHeaderSize = 124;
	constexpr u32 DdsHeaderDx10Size = 20;

	// Offsets inside the file (magic included)
	constexpr u32 DdsOffsetHeight = 12;
	constexpr u32 DdsOffsetWidth = 16;
	constexpr u32 DdsOffsetPfSize = 76;
	constexpr u32 DdsOffsetPfFlags = 80;
	constexpr u32 DdsOffsetPfFourCC = 84;
	constexpr u32 DdsOffsetPfAlphaMask = 104;
	constexpr u32 DdsOffsetDx10Format = 128;

	constexpr u32 DdpfAlphaPixels = 0x1;
	constexpr u32 DdpfAlpha = 0x2;
	constexpr u32 DdpfFourCC = 0x4;

	u32 ReadU32At(IReader& F, u32 Offset)
	{
		F.seek(Offset);
		return F.r_u32();
	}

	bool DxgiFormatHasAlpha(u32 Format, bool& OneBit)
	{
		OneBit = false;
		switch (Format)
		{
		case 70: // BC1_TYPELESS
		case 71: // BC1_UNORM
		case 72: // BC1_UNORM_SRGB
			OneBit = true;
			return true;
		case 2:  // R32G32B32A32_FLOAT
		case 10: // R16G16B16A16_FLOAT
		case 11: // R16G16B16A16_UNORM
		case 23: // R10G10B10A2_TYPELESS
		case 24: // R10G10B10A2_UNORM
		case 25: // R10G10B10A2_UINT
		case 27: // R8G8B8A8_TYPELESS
		case 28: // R8G8B8A8_UNORM
		case 29: // R8G8B8A8_UNORM_SRGB
		case 65: // A8_UNORM
		case 73: // BC2_TYPELESS
		case 74: // BC2_UNORM
		case 75: // BC2_UNORM_SRGB
		case 76: // BC3_TYPELESS
		case 77: // BC3_UNORM
		case 78: // BC3_UNORM_SRGB
		case 86: // B5G5R5A1_UNORM
		case 87: // B8G8R8A8_UNORM
		case 90: // B8G8R8A8_TYPELESS
		case 91: // B8G8R8A8_UNORM_SRGB
		case 97: // BC7_TYPELESS
		case 98: // BC7_UNORM
		case 99: // BC7_UNORM_SRGB
		case 115: // B4G4R4A4_UNORM
			return true;
		default:
			return false;
		}
	}
}

CBuildTextureLoader::CBuildTextureLoader(const SOptions& InOptions) :
	Options(InOptions)
{
}

void CBuildTextureLoader::LoadProject(IReader& Project, xr_vector<b_BuildTexture>& Textures) const
{
	Status("Processing textures...");
	CReaderGuarded Chunk(Project.open_chunk(EB_Textures));
	CHECK_OR_EXIT(Chunk && Chunk->length() % sizeof(b_texture_real) == 0, "Invalid texture list in build.prj");

	const size_t Count = Chunk->length() / sizeof(b_texture_real);
	Textures.reserve(Textures.size() + Count);
	for (size_t Index = 0; Index < Count; ++Index)
	{
		Progress(float(Index) / float(Count));
		b_texture_real Source;
		Chunk->r(&Source, sizeof(Source));
		b_BuildTexture& Texture = Textures.emplace_back();
		Source.name[sizeof(Source.name) - 1] = 0;
		xr_strcpy(Texture.name, Source.name);
		Load(Texture);
	}
}

bool CBuildTextureLoader::ReadThm(b_BuildTexture& BT, const char* Path)
{
	auto Thm = FS.rg_open(Path);
	if (!Thm)
	{
		return false;
	}

	if (Thm->length() < 8 || !Thm->find_chunk(THM_CHUNK_VERSION) ||
		Thm->find_chunk(THM_CHUNK_TEXTUREPARAM) < 32 || Thm->elapsed() < 32)
	{
		clMsg("! Invalid texture THM: %s", Path);
		return false;
	}

	BT.THM.fmt = static_cast<STextureParams::ETFormat>(Thm->r_u32());
	BT.THM.flags.assign(Thm->r_u32());
	BT.THM.border_color = Thm->r_u32();
	BT.THM.fade_color = Thm->r_u32();
	BT.THM.fade_amount = Thm->r_u32();
	BT.THM.mip_filter = Thm->r_u32();
	BT.THM.width = Thm->r_u32();
	BT.THM.height = Thm->r_u32();
	return BT.THM.width > 0 && BT.THM.height > 0;
}

void CBuildTextureLoader::Load(b_BuildTexture& BT) const
{
	char* Name = BT.name;
	if (char* Ext = strext(Name))
	{
		*Ext = 0;
	}
	xr_strlwr(Name);

	BT.dwWidth = BT.THM.width = 1024;
	BT.dwHeight = BT.THM.height = 1024;
	BT.bHasAlpha = false;
	BT.SetHasSurface(false);
	if (0 == xr_strcmp(Name, "level_lods"))
	{
		// HACK: merged LOD textures are generated during compilation.
		BT.bHasAlpha = Options.LevelLodsHasAlpha;
		return;
	}

	string_path ThmPath;
	FS.update_path(ThmPath, "$game_textures$", (xr_string(Name) + ".thm").c_str());
	const bool GameThm = ReadThm(BT, ThmPath);
	bool HasThm = GameThm;
	if (!GameThm)
	{
		// SDK rawdata is outside the game paths scanned by fsgame.ltx.
		FS.update_path(ThmPath, "$fs_root$", (xr_string("rawdata\\textures\\") + Name + ".thm").c_str());
		HasThm = !FS.CheckSkip(xr_path(ThmPath)) && FS.TryLoad(ThmPath) && ReadThm(BT, ThmPath);
	}

	if (HasThm)
	{
		BT.dwWidth = BT.THM.width;
		BT.dwHeight = BT.THM.height;
		BT.bHasAlpha = BT.THM.HasAlphaChannel();
		BT.SetHasSurface(false);
		if (IsLodTexture(Name))
		{
			return;
		}
	}
	else
	{
		BT.THM.flags.zero();
		BT.THM.fmt = STextureParams::tfDXT1;
		BT.THM.width = BT.dwWidth;
		BT.THM.height = BT.dwHeight;
	}

	const bool Implicit = BT.THM.flags.test(STextureParams::flImplicitLighted);
	if (GameThm && !Options.AiCovers && !BT.bHasAlpha && !Implicit)
	{
		return;
	}

	string_path DdsName;
	xr_strconcat(DdsName, Name, ".dds");
	auto Dds = FS.rg_open("$game_textures$", DdsName);
	SDdsInfo Info;
	if (!Dds || !ParseDdsHeader(*Dds, Info))
	{
		clMsg("! Missing or invalid DDS texture: %s", DdsName);
		BT.THM.flags.set(STextureParams::flImplicitLighted, false);
		if (Options.DropAlphaWithoutSurface)
		{
			BT.bHasAlpha = false;
		}
		return;
	}

	if (HasThm && (BT.dwWidth != Info.Width || BT.dwHeight != Info.Height))
	{
		clMsg("! THM size mismatch for %s: %ux%u -> %ux%u", Name, BT.dwWidth, BT.dwHeight, Info.Width, Info.Height);
	}
	BT.dwWidth = BT.THM.width = Info.Width;
	BT.dwHeight = BT.THM.height = Info.Height;

	// Source thumbnails can predate DDS conversion. Check actual alpha for these files.
	const bool CheckAlpha = !GameThm && Info.Alpha != EAlphaKind::None;
	const bool AlphaOnly = !Implicit || Options.AiCovers;
	if (IsLodTexture(Name))
	{
		BT.bHasAlpha = Info.Alpha != EAlphaKind::None;
	}
	else if (Info.Alpha == EAlphaKind::OneBit && AlphaOnly)
	{
		if (!LoadDxt1Alpha(BT, *Dds, Info))
		{
			clMsg("! Invalid BC1 texture: %s", DdsName);
			BT.bHasAlpha = false;
		}
		BT.SetHasSurface(BT.bHasAlpha);
	}
	else if (CheckAlpha || BT.bHasAlpha || Implicit)
	{
		if (!LoadSurface(BT, *Dds))
		{
			clMsg("! Cannot decode DDS texture: %s", DdsName);
			BT.THM.flags.set(STextureParams::flImplicitLighted, false);
			if (Options.DropAlphaWithoutSurface)
			{
				BT.bHasAlpha = false;
			}
			return;
		}
		if (CheckAlpha)
		{
			BT.bHasAlpha = SurfaceUsesAlpha(BT);
			if (!BT.bHasAlpha && !Implicit)
			{
				BT.pSurface.Clear();
				BT.SetHasSurface(false);
			}
		}
	}

	if (!HasThm)
	{
		if (BT.bHasAlpha)
		{
			BT.THM.fmt = Info.Alpha == EAlphaKind::OneBit ? STextureParams::tfADXT1 : STextureParams::tfDXT5;
		}
		clMsg("* No THM for %s, using DDS: %ux%u, alpha: %s, implicit lighting unknown", Name, BT.dwWidth, BT.dwHeight, BT.bHasAlpha ? "yes" : "no");
	}
}

bool CBuildTextureLoader::LoadSurface(b_BuildTexture& BT, IReader& Dds)
{
	if (!BT.pSurface.LoadFromMemory(Dds.pointer(), size_t(Dds.length())) ||
		BT.pSurface.GetWidth() != BT.dwWidth || BT.pSurface.GetHeight() != BT.dwHeight)
	{
		BT.pSurface.Clear();
		BT.SetHasSurface(false);
		return false;
	}

	BT.pSurface.ClearMipLevels();
	BT.pSurface.Convert(RedImageTool::RedTexturePixelFormat::R8G8B8A8);
	BT.pSurface.SwapRB();
	BT.SetHasSurface(true);
	return true;
}

bool CBuildTextureLoader::ParseDdsHeader(IReader& Dds, SDdsInfo& Info)
{
	if (u32(Dds.length()) < Info.DataOffset)
	{
		return false;
	}

	Dds.seek(0);
	if (Dds.r_u32() != BuildTextureDds::DdsMagic || Dds.r_u32() != BuildTextureDds::DdsHeaderSize ||
		BuildTextureDds::ReadU32At(Dds, BuildTextureDds::DdsOffsetPfSize) != 32)
	{
		return false;
	}

	Info.Height = BuildTextureDds::ReadU32At(Dds, BuildTextureDds::DdsOffsetHeight);
	Info.Width = BuildTextureDds::ReadU32At(Dds, BuildTextureDds::DdsOffsetWidth);

	const u32 Flags = BuildTextureDds::ReadU32At(Dds, BuildTextureDds::DdsOffsetPfFlags);
	const u32 FourCC = BuildTextureDds::ReadU32At(Dds, BuildTextureDds::DdsOffsetPfFourCC);
	const u32 AlphaMask = BuildTextureDds::ReadU32At(Dds, BuildTextureDds::DdsOffsetPfAlphaMask);
	Dds.seek(0);

	Info.Alpha = EAlphaKind::None;
	if (Flags & BuildTextureDds::DdpfFourCC)
	{
		if (FourCC == BuildTextureDds::MakeFourCC('D', 'X', 'T', '1'))
		{
			Info.Alpha = EAlphaKind::OneBit;
		}
		else if (FourCC == BuildTextureDds::MakeFourCC('D', 'X', 'T', '2') || FourCC == BuildTextureDds::MakeFourCC('D', 'X', 'T', '3') || FourCC == BuildTextureDds::MakeFourCC('D', 'X', 'T', '4') || FourCC == BuildTextureDds::MakeFourCC('D', 'X', 'T', '5'))
		{
			Info.Alpha = EAlphaKind::Full;
		}
		else if (FourCC == BuildTextureDds::MakeFourCC('D', 'X', '1', '0'))
		{
			if (u32(Dds.length()) < Info.DataOffset + BuildTextureDds::DdsHeaderDx10Size)
			{
				return false;
			}

			Info.DataOffset += BuildTextureDds::DdsHeaderDx10Size;
			bool OneBit = false;
			if (BuildTextureDds::DxgiFormatHasAlpha(BuildTextureDds::ReadU32At(Dds, BuildTextureDds::DdsOffsetDx10Format), OneBit))
			{
				Info.Alpha = OneBit ? EAlphaKind::OneBit : EAlphaKind::Full;
			}
			Dds.seek(0);
		}
	}
	else if ((Flags & (BuildTextureDds::DdpfAlphaPixels | BuildTextureDds::DdpfAlpha)) && AlphaMask != 0)
	{
		Info.Alpha = EAlphaKind::Full;
	}

	return Dds.length() > Info.DataOffset && Info.Width != 0 && Info.Height != 0 && Info.Width <= INT_MAX && Info.Height <= INT_MAX &&
		Info.Width <= SIZE_MAX / sizeof(u32) / Info.Height;
}

bool CBuildTextureLoader::LoadDxt1Alpha(b_BuildTexture& Texture, IReader& File, const SDdsInfo& Info)
{
	const auto* Data = static_cast<const u8*>(File.pointer());
	const size_t Size = File.length();
	size_t Offset = Info.DataOffset;
	const size_t Width = Info.Width;
	const size_t Height = Info.Height;
	const size_t Columns = (Width + 3) / 4;
	const size_t Rows = (Height + 3) / 4;
	if (Columns * Rows > (Size - Offset) / sizeof(BuildTextureDds::Dxt1Block))
	{
		return false;
	}

	// Only the base mip is sampled by rays. Allocate the RGBA surface
	// lazily and populate just the alpha values consumed by ray tracers.
	u32* Pixels = nullptr;
	size_t Transparent = 0;
	for (size_t Y = 0; Y < Height; Y += 4)
	{
		for (size_t X = 0; X < Width; X += 4)
		{
			BuildTextureDds::Dxt1Block Block;
			std::memcpy(&Block, Data + Offset, sizeof(Block));
			Offset += sizeof(Block);
			if (Block.Color0 > Block.Color1)
			{
				continue;
			}

			// In three-color mode only selector 3 (binary 11) is transparent.
			u32 Mask = Block.Indices & (Block.Indices >> 1) & 0x55555555u;
			while (Mask)
			{
				const u32 Index = std::countr_zero(Mask) / 2;
				Mask &= Mask - 1;
				const size_t Column = X + Index % 4;
				const size_t Row = Y + Index / 4;
				if (Column >= Width || Row >= Height)
				{
					continue;
				}

				if (!Pixels)
				{
					Texture.pSurface.Create(Width, Height, 1, 1, RedImageTool::RedTexturePixelFormat::R8G8B8A8);
					Pixels = static_cast<u32*>(*Texture.pSurface);
					std::fill_n(Pixels, Width * Height, 0xff000000u);
				}
				Pixels[Row * Width + Column] = 0;
				++Transparent;
			}
		}
	}

	Texture.bHasAlpha = Transparent != 0;
	if (Texture.bHasAlpha)
	{
		clMsg("* DXT1: %s, %zu/%zu transparent texels", Texture.name, Transparent, Width * Height);
	}
	return true;
}

bool CBuildTextureLoader::SurfaceUsesAlpha(const b_BuildTexture& BT)
{
	const u32* Texels = static_cast<const u32*>(*BT.pSurface);
	const size_t Count = BT.pSurface.GetWidth() * BT.pSurface.GetHeight();
	for (size_t Index = 0; Index < Count; ++Index)
	{
		if ((Texels[Index] >> 24) != 0xFF)
		{
			return true;
		}
	}
	return false;
}

bool CBuildTextureLoader::IsLodTexture(const char* Name)
{
	return 0 == strncmp(Name, "lod\\", 4);
}
