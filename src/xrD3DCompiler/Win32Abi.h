// Shared definitions for running a Win64 PE image (d3dcompiler_47.dll) inside a Linux process.
//
// Based on trumank/libd3dcompiler (https://github.com/trumank/libd3dcompiler),
// Copyright (c) 2026 Truman Kilen, MIT License (see LICENSE); rewritten in C++ for IX-Ray.
#pragma once

#include <cstddef>
#include <cstdint>

// Calling convention of every function the DLL calls or exports
#define WIN64API __attribute__((ms_abi))

namespace Win32
{
using Bool = int32_t;
using Dword = uint32_t;

// A function the DLL imports, implemented on our side
struct ImportEntry
{
	const char* Name;
	void* Function;
};

// Tables of implemented imports, terminated by {nullptr, nullptr}
extern const ImportEntry Kernel32Imports[];
extern const ImportEntry MsvcrtImports[];

// SRWLOCK: 8 bytes that are zero while the lock is free; the lock is not recursive
void AcquireExclusive(void* Lock);
void ReleaseExclusive(void* Lock);

// Implementation of DllName!FunctionName (DllName in lower case), or nullptr
void* FindImport(const char* DllName, const char* FunctionName);

// Function that stops the process with "d3dcompiler_47.dll called unimplemented <name>";
// nullptr when the trap pool is exhausted
void* MakeImportTrap(const char* QualifiedName);

// Windows printf core over a Win64 va_list (8-byte argument slots); msvcrt _vsnprintf semantics
int FormatWin64(char* Buffer, size_t Count, const char* Format, const uint64_t* Args);
} // namespace Win32
