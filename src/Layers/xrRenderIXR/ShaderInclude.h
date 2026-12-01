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
#include "ShaderSources.h"
#include <d3dcompiler.h>

// What a shader includes, read through the engine's file system
class ShaderInclude final : public ID3DInclude
{
public:
	HRESULT __stdcall Open(D3D_INCLUDE_TYPE, LPCSTR Name, LPCVOID, LPCVOID* Data, UINT* Size) override
	{
		IReader* Reader = ShaderSources::OpenInclude(Name);

		if (!Reader)
		{
			return E_FAIL;
		}

		*Size = UINT(Reader->length());
		void* Copy = xr_malloc(*Size + 1);
		CopyMemory(Copy, Reader->pointer(), *Size);
		FS.r_close(Reader);
		*Data = Copy;
		return S_OK;
	}

	HRESULT __stdcall Close(LPCVOID Data) override
	{
		void* Copy = const_cast<void*>(Data);
		xr_free(Copy);
		return S_OK;
	}
};
