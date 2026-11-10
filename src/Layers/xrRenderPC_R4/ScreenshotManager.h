#pragma once

#include "../../xrEngine/string_table.h"
#include "../../xrEngine/Render.h"
#include "../../xrRHI/RHI.h"

#include <DirectXTex.h>

class ScreenshotManager
{
public:
	static bool EncodeCinemaFrame(const u8* Pixels, u32 Width, u32 Height, u32 Pitch, xr_vector<u8>& Encoded, float Quality);

    // Save screenshot by reading pixels from current RHI render target (RTV 0)
    static bool SaveScreenshot(IRender_interface::ScreenshotMode Mode, const char* Name, CMemoryWriter* MemoryWriter = nullptr);
};

