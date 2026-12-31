#include "StdAfx.h"
#include "TextureAssetPreview.h"
#include "../xrEngine/Render.h"
#include <magic_enum/magic_enum.hpp>

namespace ImUtils::TextureAssetPreview
{
	namespace
	{
		const char* CompressionName(ERHI_FORMAT format)
		{
			switch (format)
			{
			case ERHI_FORMAT::BC1_TYPELESS:
			case ERHI_FORMAT::BC1_UNORM:
			case ERHI_FORMAT::BC1_UNORM_SRGB:
				return "BC1 / DXT1";
			case ERHI_FORMAT::BC2_TYPELESS:
			case ERHI_FORMAT::BC2_UNORM:
			case ERHI_FORMAT::BC2_UNORM_SRGB:
				return "BC2 / DXT3";
			case ERHI_FORMAT::BC3_TYPELESS:
			case ERHI_FORMAT::BC3_UNORM:
			case ERHI_FORMAT::BC3_UNORM_SRGB:
				return "BC3 / DXT5";
			case ERHI_FORMAT::BC4_TYPELESS:
			case ERHI_FORMAT::BC4_UNORM:
			case ERHI_FORMAT::BC4_SNORM:
				return "BC4";
			case ERHI_FORMAT::BC5_TYPELESS:
			case ERHI_FORMAT::BC5_UNORM:
			case ERHI_FORMAT::BC5_SNORM:
				return "BC5";
			case ERHI_FORMAT::BC6H_TYPELESS:
			case ERHI_FORMAT::BC6H_UF16:
			case ERHI_FORMAT::BC6H_SF16:
				return "BC6H";
			case ERHI_FORMAT::BC7_TYPELESS:
			case ERHI_FORMAT::BC7_UNORM:
			case ERHI_FORMAT::BC7_UNORM_SRGB:
				return "BC7";
			default:
				return "Uncompressed or non-BC format";
			}
		}
	}

	void CPreview::Reset()
	{
		if (View != nullptr)
			View->Release();
		View = nullptr;
		if (Surface != nullptr)
			Surface->Release();
		Surface = nullptr;
		Path.clear();
		Bytes = 0;
		Info = {};
	}

	void* CPreview::ViewSRV() const
	{
		return View != nullptr ? View->GetRawSRV() : nullptr;
	}

	void* CPreview::Load(IRender_interface* renderer, const char* path)
	{
		if (path == nullptr || path[0] == 0 || renderer == nullptr || GRHI->APILevel != D3D11)
			return nullptr;
		xr_string normalized = path;
		if (strext(normalized.c_str()) == nullptr)
			normalized += ".dds";
		if (Path == normalized)
			return ViewSRV();
		Reset();
		Path = normalized;

		string_path resolved;
		if (FS.exist(resolved, _game_textures_, normalized.c_str()))
			Info.ResolvedPath = resolved;
		else if (FS.exist(normalized.c_str()))
			Info.ResolvedPath = normalized;
		else
			Info.ResolvedPath = normalized;
		Info.Valid = renderer->get_texture_metadata(Info.ResolvedPath.c_str(), &Info.Header);
		if (IReader* reader = FS.r_open(Info.ResolvedPath.c_str()); reader != nullptr)
		{
			Info.FileBytes = reader->length();
			FS.r_close(reader);
		}

		Surface = renderer->load_texture(normalized.c_str(), Bytes);
		if (Surface == nullptr)
			return nullptr;

		RHIShaderResourceViewDesc description;
		description.MipLevels = 1;
		description.Format = Surface->GetFormat();
		description.MostDetailedMip = 0;
		description.ViewDimension = ERHI_SRV_DIMENSION::TEXTURE2D;
		description.FirstArraySlice = 0;
		description.ArraySize = 1;
		description.ElementWidth = 0;
		View = GRHI->CreateShaderResourceView(Surface, &description);
		if (View == nullptr)
		{
			const SMetadata metadata = Info;
			Reset();
			Info = metadata;
			return nullptr;
		}
		return ViewSRV();
	}

	void DrawDetails(const SMetadata& metadata)
	{
		ImGui::SeparatorText("Texture metadata");
		if (!metadata.Valid)
		{
			ImGui::TextWrapped("DDS metadata is unavailable. Path: %s", metadata.ResolvedPath.c_str());
			return;
		}
		ImGui::Text("Resolution: %u x %u pixels", metadata.Header.width, metadata.Header.height);
		ImGui::Text("Mip levels: %u", metadata.Header.mipmap_count);
		const ERHI_FORMAT format = static_cast<ERHI_FORMAT>(metadata.Header.format);
		const std::string_view formatName = magic_enum::enum_name(format);
		ImGui::Text("Format: %.*s (%d)", int(formatName.size()), formatName.data(), metadata.Header.format);
		ImGui::Text("Compression: %s", CompressionName(format));
		ImGui::Text("File size: %.2f KiB (%llu bytes)", double(metadata.FileBytes) / 1024.0, static_cast<unsigned long long>(metadata.FileBytes));
		ImGui::TextWrapped("VFS path: %s", metadata.ResolvedPath.c_str());
	}

	void DrawPreview(CPreview& preview, IRender_interface* renderer, const char* path, float size)
	{
		void* texture = preview.Load(renderer, path);
		if (texture != nullptr)
			ImGui::Image(texture, ImVec2(size, size));
		else
			ImGui::TextWrapped("The texture preview could not be loaded.");
		DrawDetails(preview.Metadata());
	}
}
