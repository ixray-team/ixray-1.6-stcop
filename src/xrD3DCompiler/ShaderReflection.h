// ID3D11ShaderReflection for Linux: wraps the reflection object of d3dcompiler_47.dll.
#pragma once

struct ID3D11ShaderReflection;

namespace ShaderReflection
{
// Native ABI reflection over a Win64 ID3D11ShaderReflection created by the DLL;
// takes over the reference of Win64Object
ID3D11ShaderReflection* Wrap(void* Win64Object);
} // namespace ShaderReflection
