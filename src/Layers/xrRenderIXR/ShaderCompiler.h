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

// DXC for the shaders of D3D12, FXC for the rest
namespace ShaderCompiler
{
	// The API takes DXIL; a stage named in IXR_DXBC_STAGES is compiled to DXBC all the same
	bool UsesDXIL(char Stage = 0);
	// Text: what the compiler says, empty when it says nothing
	bool Compile(const char* Source, size_t Size, const char* Name, const RHIShaderMacro* Macros, const char* Entry, const char* Target, u32 Flags, xr_vector<u8>& Code, xr_string& Text);
	bool Reflect(const xr_vector<u8>& Code, RHIShaderReflection& Reflection);
	// DXBC only
	bool Disassemble(const xr_vector<u8>& Code, xr_string& Text);
}
