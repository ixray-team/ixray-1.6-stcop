#pragma once

#include "../../xrRHI/RHITextureInterfaces.h"

class IRender_interface;
class IRHISurface;
class IRHIShaderResourceView;

namespace ImUtils::TextureAssetPreview
{
	struct SMetadata
	{
		RHITextureMetadata Header;
		xr_string ResolvedPath;
		u64 FileBytes = 0;
		bool Valid = false;
	};

	class CPreview
	{
	public:
		~CPreview() { Reset(); }
		CPreview() = default;
		CPreview(const CPreview&) = delete;
		CPreview& operator=(const CPreview&) = delete;

		void* Load(IRender_interface* renderer, const char* path);
		void Reset();
		void* ViewSRV() const;
		bool IsReady() const { return View != nullptr; }
		const SMetadata& Metadata() const { return Info; }

	private:
		xr_string Path;
		IRHISurface* Surface = nullptr;
		IRHIShaderResourceView* View = nullptr;
		u32 Bytes = 0;
		SMetadata Info;
	};

	void DrawDetails(const SMetadata& metadata);
	void DrawPreview(CPreview& preview, IRender_interface* renderer, const char* path, float size = 256.f);
}
