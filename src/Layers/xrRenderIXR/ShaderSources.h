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

// The text of the shader stages: a stage's own file and everything it includes
namespace ShaderSources
{
	// The defines the text names: any other cannot change what the stage compiles to, whatever else is defined
	ShaderExternalMap Relevant(const char* Name, const char* Extension, const ShaderExternalMap& Defines);
	u64 Checksum(const char* Name, const char* Extension);
	// The files are read again when they are next asked for
	void Forget();

	u64 HashBytes(const void* Data, size_t Size, u64 Hash = 14695981039346656037ull);
	u64 HashDefines(const ShaderExternalMap& Defines, u64 Hash);

	// What an #include of a shader names; null when there is no such file
	IReader* OpenInclude(const char* Name);
}
