#pragma once
#include "b_build_texture.h"

// Shared texture loading for xrLC, xrDO and xrAI.
// Reads texture parameters from the .thm file. When the .thm file is missing,
// derives as much as possible (size, alpha usage) from the real .dds texture.
class CBuildTextureLoader
{
public:
	struct SOptions
	{
		// Alpha flag for the merged "level_lods" texture
		bool LevelLodsHasAlpha = true;
		// Reset the alpha flag when the surface that needs it cannot be loaded
		bool DropAlphaWithoutSurface = false;
		bool AiCovers = false;
	};

	CBuildTextureLoader() = default;
	explicit CBuildTextureLoader(const SOptions& InOptions);

	void LoadProject(IReader& Project, xr_vector<b_BuildTexture>& Textures) const;

private:
	enum class EAlphaKind
	{
		None,
		OneBit,
		Full
	};

	struct SDdsInfo
	{
		u32 Width = 0;
		u32 Height = 0;
		u32 DataOffset = 128;
		EAlphaKind Alpha = EAlphaKind::None;
	};

	void Load(b_BuildTexture& BT) const;
	static bool ReadThm(b_BuildTexture& BT, const char* Path);
	static bool LoadSurface(b_BuildTexture& BT, IReader& Dds);
	static bool LoadDxt1Alpha(b_BuildTexture& Texture, IReader& File, const SDdsInfo& Info);
	static bool ParseDdsHeader(IReader& Dds, SDdsInfo& Info);
	static bool SurfaceUsesAlpha(const b_BuildTexture& BT);
	static bool IsLodTexture(const char* Name);

	SOptions Options;
};
