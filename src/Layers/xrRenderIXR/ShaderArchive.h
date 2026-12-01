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

// Compiled shader code, compressed and kept once however many permutations compile to it. Two files: the one shipped
// beside the shaders ($game_shaders$\cache), which the game only reads, and the player's ($app_data_root$)
namespace ShaderArchive
{
	enum class EMode
	{
		Player,   // reads both files, writes the player's
		Memory,   // neither is read or written
		Shipping, // writes the shipped one
	};

	// The folder of the shipped archive, once it is mounted
	inline constexpr const char* Folder = "$shaders_cache$";
	void Mount();

	// Kind: "dxbc", "dxil", with "_debug" for code with its debug information
	void Open(const char* Kind, EMode Mode);
	// Ends a shipping build: the file keeps the codes it asked for, and those the last build of every other variant (set of
	// shader options) did: the games may share one folder
	void Finish(u64 Variant);

	// Hash names the code: the keys of one code get the same
	bool Find(u64 Key, u64& Hash);
	bool Load(u64 Hash, xr_vector<u8>& Code);
	u64 Store(u64 Key, const void* Code, size_t Size);
	// Key compiles to what Of does; false: there is no code for Of
	bool Alias(u64 Key, u64 Of);

	void Log();
}
