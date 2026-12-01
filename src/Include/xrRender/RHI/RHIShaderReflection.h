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
#include "RHIEnums.h"

struct RHIShaderMacro
{
	const char* Name;
	const char* Definition;
};

enum class ERHI_SHADER_RESOURCE_TYPE : u32
{
	CBUFFER,
	TBUFFER,
	TEXTURE,
	SAMPLER,
	UAV_RWTYPED,
	STRUCTURED,
	UAV_RWSTRUCTURED,
	BYTEADDRESS,
	UAV_RWBYTEADDRESS
};

struct RHIShaderResourceDesc
{
	shared_str Name;
	ERHI_SHADER_RESOURCE_TYPE Type;
	u32 BindPoint;
	u32 BindCount;
	ERHI_SRV_DIMENSION Dimension;
	u32 ReturnType;
};

struct RHIShaderInputDesc
{
	shared_str SemanticName;
	u32 SystemValueType;
};

struct RHIShaderReflection
{
	xr_vector<RHIShaderResourceDesc> Resources;
	xr_vector<RHIShaderInputDesc> Inputs;
};

constexpr u32 RHI_SHADER_DEBUG = 1 << 0;
constexpr u32 RHI_SHADER_SKIP_OPTIMIZATION = 1 << 2;
constexpr u32 RHI_SHADER_PACK_MATRIX_ROW_MAJOR = 1 << 3;
constexpr u32 RHI_SHADER_OPTIMIZATION_LEVEL3 = 1 << 15;
constexpr u32 RHI_SHADER_DEBUG_NAME_FOR_SOURCE = 1 << 22;
constexpr u32 RHI_FEATURE_LEVEL_11_1 = 0xb100;
