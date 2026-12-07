# xrD3DCompiler (Linux x86-64)

Runs Microsoft's `d3dcompiler_47.dll` inside the Linux engine process and exports `D3DCompile`,
`D3DReflect`, `D3DGetInputSignatureBlob`, `D3DDisassemble` and `D3DCreateBlob` with the signatures from
`d3dcompiler.h`. No Wine and no `fxc.exe`; a C++ rewrite of
[trumank/libd3dcompiler](https://github.com/trumank/libd3dcompiler) (MIT, see `LICENSE`).

`xrRHI` links this library on Linux x86-64 and calls `D3DCompile` directly, as on Windows; the R4
renderer also reflects its shaders through it. Other
non-Windows targets keep the `wine fxc.exe` path.

## d3dcompiler_47.dll

The DLL is not part of the repository and the build does not download it. The Windows SDK license
(section 2.a.iii) does not allow distributing its redistributable files to run on a platform other
than Windows, so every user takes the 64-bit `d3dcompiler_47.dll` from their own Windows 10/11
installation (`C:\Windows\System32`) or Windows SDK (`Redist\D3D\x64`); the 32-bit copy (`SysWOW64`,
`Redist\D3D\x86`) does not work. It is read at run time from next to the executable
(`bin/<Config>/d3dcompiler_47.dll`) or from the path in `$IXR_D3DCOMPILER_DLL`. Tested with `10.0.15063.674`.

## Files

| File | Role |
| --- | --- |
| `PeImage` | maps the PE image, applies relocations, binds imports, sets page protections, calls `DllMain` |
| `ThreadEnvironment` | per-thread fake TEB behind the GS base (`arch_prctl`), set on every call into the DLL |
| `Kernel32.cpp`, `Msvcrt.cpp` | the Win32/CRT functions the DLL calls, with the Win64 calling convention (`ms_abi`) |
| `ImportTraps.cpp` | any other import stops the process with `called unimplemented import dll!name` |
| `D3DCompilerApi.cpp` | the exports: adapts `ID3DInclude`, copies results into native `ID3DBlob` objects |
| `ShaderReflection` | native `ID3D11ShaderReflection` (with its constant buffer, variable and type objects) over the DLL's |

Of the 198 imports of the tested DLL, compiling every R1/R2/D3D11 shader calls 66. Cheap pure functions
(math, strings, characters, conversions, sorting) are implemented beyond those; files, registry, crypto,
wide-character APIs and C++ exception unwinding are traps.
