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

namespace nri
{
struct Texture;
struct Descriptor;
struct CommandBuffer;
} // namespace nri

struct RHITextureDesc;
class NriTarget;

enum class ENriUse : u8
{
	None,
	Read,
	Colour,
	Depth,
	// Tested against and read by shaders at once
	DepthRead,
	Storage,
	CopyFrom,
	CopyTo,
	ResolveFrom,
	ResolveTo,
	Present,
	Count
};

struct NriUse
{
	NriTarget* Target;
	ENriUse Use;
};

// A texture passes draw into or write: made through NRI, or a swap chain's. It knows what each of its subresources was
// last used for, and whoever records commands says what they need of it: nothing hands it back. The thread that records
// the frame alone moves it; command buffers recorded elsewhere find it as that thread left it
class RHI_API NriTarget
{
public:
	enum class EView : u8
	{
		Read,
		Colour,
		Depth,
		Storage
	};

	static constexpr u32 All = ~0u;

	// Null, logged, when the device cannot make it
	static NriTarget* Create(const RHITextureDesc& Desc, const char* Name);
	NriTarget(nri::Texture& Given, const RHITextureDesc& Desc, bool IsOwned, ENriUse Use);
	~NriTarget();

	NriTarget(const NriTarget&) = delete;
	NriTarget& operator=(const NriTarget&) = delete;

	// Made once and kept. Read: the whole of it, the depth plane of a depth target; the others one mip of one layer
	nri::Descriptor* View(EView Kind, u32 Mip = 0, u32 Layer = 0);
	// Every pixel of a target of one mip and one layer, read from then on
	bool Fill(const void* Pixels, u32 RowPitch);
	u32 RowBytes() const;
	// The whole of each; two uses of one target are one use
	static void Move(nri::CommandBuffer& Commands, const NriUse* Uses, u32 Count);
	void Move(nri::CommandBuffer& Commands, ENriUse Use, u32 Mip = 0, u32 MipCount = All, u32 Layer = 0, u32 LayerCount = All);

	nri::Texture& Texture;

private:
	struct Made
	{
		EView Kind;
		u32 Mip;
		u32 Layer;
		nri::Descriptor* View;
	};

	u32 Mips;
	u32 Layers;
	bool IsCube;
	bool IsDepth;
	bool IsOwned;
	// The use of every subresource while they are one, else of each: the mips of a layer after those of the one before
	ENriUse Whole;
	xr_vector<ENriUse> Parts;
	xr_vector<Made> Views;
};
