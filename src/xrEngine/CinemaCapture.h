#pragma once

class IRHIRenderTargetView;

namespace CinemaCapture
{
	ENGINE_API void RequestFrame(const char* Path, float Aspect);
	ENGINE_API s32 FrameStatus();
	using FrameEncoder = bool (*)(const u8* Pixels, u32 Width, u32 Height, u32 Pitch, xr_vector<u8>& Encoded, float Quality);
	ENGINE_API void CaptureFrame(IRHIRenderTargetView* Target, FrameEncoder Encode);
	ENGINE_API bool OpenVideo(const char* Path, double Rate, float Quality);
	ENGINE_API u32 CloseVideo();
	ENGINE_API void CancelFrame();

	bool ReadColor(IRHIRenderTargetView* Target, float X, float Y, float (&Color)[3]);
}

