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
(`bin/<Config>/d3dcompiler_47.dll`) or from the path in `$IXR_D3DCOMPILER_DLL`.

The launcher of the Linux publish (`ixray.sh`, made by [util/bundle_unix.py](../../util/bundle_unix.py)) downloads
version 10.0.26100.10248 from Microsoft's symbol server when the file is missing and checks its SHA-256. In a terminal
it asks first, without one it downloads silently. The URL contains the `TimeDateStamp` and `SizeOfImage` of the DLL, both in hexadecimal.

There are two families of the DLL, both work:

- Windows SDK (`Redist\D3D`, also shipped with browsers and Electron applications): imports `kernel32.dll`; the CRT
  is linked in (older ones import `msvcrt.dll`);
- `System32`: imports API sets (`api-ms-win-core-*`, `api-ms-win-crt-*`), since Windows 11 also `msvcp_win.dll`.

The bytecode, reflection and messages of all R2 and D3D11 shaders match the same DLL on Windows for
`System32` 10.0.19041.3636 and SDK 10.0.19041.1001, 10.0.22621.5040, 10.0.26100.4654, 10.0.26100.6901,
10.0.28000.2270 and 10.0.28000.2957. `System32` 10.0.26100.10248 (Windows 11) does not load on Windows 10, its
output was compared with SDK 10.0.26100.6901 and is the same. Older ones (6.3.9600.16384, 10.0.10150.0) give the same bytecode, only
some numbers in the disassembly text are printed differently.

## Files

| File | Role |
| --- | --- |
| `PeImage` | maps the PE image, applies relocations, binds imports, sets up static TLS (no delay-load imports), sets page protections, calls `DllMain` |
| `ThreadEnvironment` | per-thread fake TEB and static TLS block behind the GS base (`arch_prctl`), set on every call into the DLL; runs the TLS callbacks once per thread |
| `Kernel32.cpp`, `Msvcrt.cpp` | the Win32, CRT and C++ library functions the DLL calls, with the Win64 calling convention (`ms_abi`) |
| `ImportTraps.cpp` | any other import stops the process with `called unimplemented import dll!name` |
| `D3DCompilerApi.cpp` | the exports: adapts `ID3DInclude`, copies results into native `ID3DBlob` objects |
| `ShaderReflection` | native `ID3D11ShaderReflection` (with its constant buffer, variable and type objects) over the DLL's |

Only the imports that start-up and shader compilation call are implemented. Cheap pure functions
(math, strings, characters, conversions, sorting) are implemented beyond those; files, registry, crypto,
wide-character APIs and C++ exception unwinding are traps.
