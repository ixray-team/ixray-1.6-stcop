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
#pragma once

class IRHIRenderTargetView;

// The pixels of a target, read and written by the processor: both wait or copy, neither is for a frame's work
namespace NriPixels
{
	struct Piece
	{
		const u32* Pixels;
		u32 X;
		u32 Y;
		u32 Width;
		u32 Height;
	};

	// The rows one after another, waited for. The swap chain holds red first; what reads the back buffer takes blue first
	RHI_API bool Read(IRHIRenderTargetView* Target, xr_vector<u8>& Pixels, u32& Width, u32& Height);
	// The target black, with the pieces over it
	RHI_API void Show(IRHIRenderTargetView* Target, const Piece* Pieces, u32 Count);
	// Format: 0 jpg, 1 tga, 2 png, 3 dds; Area: the part of the target to encode, cut to its size
	RHI_API bool Encode(IRHIRenderTargetView* Target, const Irect& Area, u32 Width, u32 Height, u32 Format, bool IsLinear, bool IsSrgb, xr_vector<u8>& Out);
	// Blue first; png where Quality is zero, else jpg
	RHI_API bool EncodeFrame(const u8* Pixels, u32 Width, u32 Height, u32 Pitch, xr_vector<u8>& Out, float Quality);
} // namespace NriPixels
