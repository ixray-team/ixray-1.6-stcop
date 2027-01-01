# Build

CMake ≥ 3.30, C++23. Compiler settings: `cmake/msvc.cmake` for MSVC, `cmake/clang.cmake` for Clang or Apple, `cmake/gcc.cmake` otherwise. Generate into `build/`. Startup project: `xrEngine` (`xrCompress` if `IXRAY_COMPRESSOR_ONLY`). Output: `build/bin/<Config>/`. Edit `src/` and `cmake/`. `build/` is generated.

Default Windows targets (`src/CMakeLists.txt`). Compressor-only builds retain `xrCore` and omit the other listed engine targets:

| Project | Output | Source |
| --- | --- | --- |
| `xrCore` | `xrCore.dll` | `src/xrCore` |
| `xrSound` | `xrSound.dll` | `src/xrSound` |
| `xrNetServer` | `xrNetServer.dll` | `src/xrNetServer` |
| `xrEngineCore` | `xrEngineCore.dll` | `src/xrEngine` |
| `xrPhysics` | `xrPhysics.dll` | `src/xrPhysics` |
| `xrScripts` | `xrScripts.dll` | `src/xrScripts` |
| `xrUI` | `xrUI.dll` | `src/xrUI` |
| `xrRHI` | `xrRHI.dll` | `src/xrRHI` |
| `xrRender_R1` | `xrRender_R1.dll` | `src/Layers/xrRenderPC_R1` |
| `xrRender_R2` | `xrRender_R2.dll` | `src/Layers/xrRenderPC_R2` |
| `xrRender_R4` | `xrRender_R4.dll` | `src/Layers/xrRenderPC_R4` |
| `xrGame` | `xrGame.dll` | `src/xrGame` |
| `xrEngine` | `xrEngine.exe` | `src/xrPlay` |
| `xrCrashDumpHelper` | `xrCrashDumpHelper.exe` | `src/xrCrashDumpHelper` |

`xrCrashDumpHelper` is Windows-only and is built with `xrPlay`. R1/R2 are controlled by `IXRAY_USE_R1` / `IXRAY_USE_R2`. R4, `xrGame`, and `xrPlay` are added when `IXR_TEST_CI` is true; all are skipped in compressor-only builds. `xrRHI` includes D3D9 and D3D11 backends (DXVK Native on Linux). Missing R4 triggers an R2 load attempt; if no renderer loaded, `CEngineAPI::Initialize` falls back to R1. See [rendering.md](rendering.md).

## Linux toolchain

Clang with libc++ 20 or newer (`cmake/clang.cmake` adds `-stdlib=libc++`; libc++ packages from apt.llvm.org work with the distribution Clang). libc++ 18 does not build the engine: it lacks floating-point `std::from_chars` (used in `script_xr_logic.cpp`). Configure with `cmake -B build -G Ninja -DCMAKE_C_COMPILER=clang -DCMAKE_CXX_COMPILER=clang++ -DCMAKE_BUILD_TYPE=Release`. Configure warns when libc++ lacks it (tools such as `xrCompress` still build); missing distribution packages are reported as warnings (`cmake/packages/linux/`).

`bin/<Config>/` is self-contained: binaries are linked with RPATH `$ORIGIN:$ORIGIN/runtime-libs`, and the `ixray_runtime_libs` target ([cmake/linux_runtime.cmake](../../cmake/linux_runtime.cmake)) copies the third-party libraries into `bin/<Config>/runtime-libs/`: libc++/libc++abi/libunwind, oneTBB, LuaJIT, DXVK Native and Steam API. Start `bin/<Config>/xrEngine` directly, no `LD_LIBRARY_PATH` needed; the folder can be copied to another machine as is.

## Linux and macOS publish

`build-engine.yml` publishes `ixray-<variant>-<linux|macos>-<arch>.tar.gz` for CoP, CS, SoC and CoC: `bin/`, `gamedata/`, `fsgame.ltx` and a launcher. [util/bundle_unix.py](../../util/bundle_unix.py) makes `bin/` relocatable: it copies third-party libraries (Homebrew ones on macOS) and stops the job when the renderer or a library is missing.

Extract the archive into the folder of the original game, then:

- Linux: run `./ixray.sh`. Without `bin/d3dcompiler_47.dll` ([why it is not included](../../src/xrD3DCompiler/README.md)) it downloads the file from Microsoft, in a terminal after a question, otherwise (started from a file manager) silently; the 64-bit one from `C:\Windows\System32` can be put there by hand instead. The build machine is Ubuntu 24.04, older distributions may lack the required glibc.
- macOS (arm64): run `./ixray.command`. The binaries are only ad-hoc signed, so Gatekeeper blocks a downloaded copy until the user allows it.

## Options

Root `CMakeLists.txt`.

| Option | Default | Effect |
| --- | --- | --- |
| `IXRAY_USE_R1` | ON | D3D9 static renderer |
| `IXRAY_USE_R2` | ON | D3D9 dynamic renderer |
| `IXRAY_UTILS` | OFF | `xrAI`, `xrLC`, `xrCompress`, other tools |
| `IXRAY_UTILS_OPTIX` | OFF | Require CUDA/OptiX lighting in Windows x64 MSVC `xrLevelBuilder` |
| `IXRAY_EDITORS` | OFF | `src/Editors` |
| `IXRAY_PLUGINS` | OFF | Max / Maya |
| `IXRAY_TESTS` | OFF | `src/test` |
| `IXRAY_MP` | OFF | `xrRender_DS0`; `xrServer`, `xrServerCLI`, `xrGameSpy` also require `IXR_TEST_CI` |
| `IXRAY_MP_SQL` | OFF | FreeMP SQL |
| `IXRAY_ASAN` | OFF | Full rebuild required. Clang on Linux: engine code in `src/` only, with the shared runtime, which is copied to `runtime-libs/` |
| `IXRAY_UBSAN` | OFF | Clang on Linux: `-fsanitize=undefined` (without `vptr`, `function`, `alignment`) for engine code in `src/`, reports and keeps running; may be combined with `IXRAY_ASAN`. The runtime is copied to `runtime-libs/`. Full rebuild required |
| `IXRAY_INIT_PATTERN` | OFF | Clang on Linux: `-ftrivial-auto-var-init=pattern` for engine code in `src/`, uninitialized local variables hold `0xAA` bytes. Diagnostic, full rebuild required |
| `IXRAY_USE_MIMALLOC` | ON | mimalloc 3.5.3 engine heap; automatically bypassed with `IXRAY_ASAN=ON`. Set OFF for CRT comparison |
| `IXRAY_LDEBUG` | OFF | `LUABIND_DEBUG_SCRIPTS`; affects MSVC Debug exception flags |
| `IXRAY_UNITYBUILD` | ON | `xrGame` unity batches. `IXRAY_BUILD_BATCH_SIZE` default 32 |
| `IXRAY_MSVC_LTCG_RELWITHDEBINFO` | OFF | Enable `/GL` and `/LTCG:incremental` in MSVC RelWithDebInfo |
| `IXRAY_PROFILER` | ON | Built-in trace recorder (`Kernel/Trace`): `PROF_EVENT`, `PROF_FRAME`, `PROF_MESSAGE`, `PROF_MEM_TAG` and heap allocations go to `.ixtrace` captures in Debug and RelWithDebInfo; see [insights.md](insights.md). The in-game flame graph (Debug > Profiler, `Kernel/FrameProfiler.h`) works whatever this option is |
| `IXRAY_INSIGHTS` | ON | `xrInsights`, the `.ixtrace` viewer |
| `IXRAY_USE_COMPRESSOR` | ON | `xrCompress` target, even with `IXRAY_UTILS=OFF` |
| `IXRAY_COMPRESSOR_ONLY` | OFF | CI: compressor target only |
| `DEVIXRAY_ENABLE_SHIPPING` | OFF | Shipping cfg |

Defines: Debug = `DEBUG` + `DEBUG_DRAW`. RelWithDebInfo = `DEBUG_DRAW`. Release = `MASTER_GOLD`. Shipping defines `MASTER_GOLD` and `SHIPPING_BUILD`.

Unity errors point at the batch, not the `.cpp`. Set `IXRAY_UNITYBUILD=OFF` to map them.

Native MSVC unity builds of `xrGame` use a C++ precompiled header. MSVC RelWithDebInfo retains compiler optimizations and PDBs, with link-time code generation available through `-DIXRAY_MSVC_LTCG_RELWITHDEBINFO=ON`. MSVC Release always uses link-time code generation.

With the Visual Studio generator, native MSVC unity builds compile `xrGame` in the `xrGame_obj` project after Lua bindings are generated. The `xrGame` project links those objects after its DLL dependencies are ready.

Use the `xrEngine` target to build the Windows game executable, `xrGame.dll`, the R4 renderer, and their dependencies. Separate solution targets such as LevelEditor and xrLevelBuilder are outside this build. Native MSVC Visual Studio projects compile engine DLL sources in object projects while their link dependencies build. The `xrScripts` object project waits for Lua binding generation and uses a precompiled header for C++ sources. In the solution the object project carries the module name and lists its sources, so IntelliSense uses the settings that compile them. The project that links the DLL is shown as `<module>_link` in the `CustomTargets/Link` folder; build it (or `xrEngine`) to get an up-to-date DLL, since building the object project alone only compiles. Executables are not split. Ninja builds skip the object projects, since Ninja already compiles a module while its dependencies link.

Deps: `src/3rd-party`, `cmake/modules.cmake` (LuaJIT, luabind, ODE, Ogg/Vorbis, FreeType, ImGui, Theora, OpenAL). Windows packages via NuGet, except DLSS 310.9.1: CMake downloads the official NVIDIA release tag archive, verifies SHA-256, and extracts it into `build/dep/DLSS-310.9.1`. Offline builds require the extracted SDK or the cached `build/dep/DLSS-310.9.1.zip` archive. The release DLL and `DLSS-LICENSE.txt` are copied to the output directory. SDL: window and input. Audio playback uses OpenAL.

## xrLevelBuilder CUDA/OptiX

Enable the NVIDIA backend to download its build dependencies automatically:

```powershell
cmake -S . -B build/x64/Utilities-Windows -G "Visual Studio 17 2022" -A x64 -DIXRAY_UTILS=ON -DIXRAY_MP=ON -DIXRAY_UTILS_OPTIX=ON
cmake --build build/x64/Utilities-Windows --config RelWithDebInfo --target xrLevelBuilder
```

Without explicit SDK roots, configuration downloads SHA-256-pinned OptiX 9.0.0 headers
and the NVCC, CRT, CUDA Runtime, NVML development, CCCL and NVVM components of CUDA 13.4.3.
The NVIDIA release manifest is also pinned by SHA-256.
They are extracted under `build/x64/Utilities-Windows/_deps/nvidia/`, outside the published
NuGet packages. No system-wide CUDA installation or GPU is needed to compile PTX.
MSVC must be supported by the selected CUDA version; use the Visual Studio 17 2022 generator for the
downloaded CUDA 13.4.3 toolchain. The NVIDIA backend requires a compatible GPU and
driver at runtime. Use a driver supporting CUDA 13.4 PTX (R615 or newer); the lower
OptiX 9.0.0 driver minimum alone does not guarantee compatibility with newer PTX.

To use installed SDKs or an offline setup, pass `-DCUDAToolkit_ROOT=<cuda-root>` and
`-DOptiX_ROOT=<optix-root>` (the directory containing
`include/`). CUDA must be at least 12.8 and OptiX at least 9. Their accompanying licenses
must be present; nonstandard layouts can specify `IXRAY_CUDA_LICENSE_FILE` and
`IXRAY_OPTIX_LICENSE_FILE`. An enabled OptiX backend fails configuration if a required
dependency is missing. Leave `IXRAY_UTILS_OPTIX=OFF` for CPU-only builds.

Ship `CuTrace.ptx` beside `xrLevelBuilder.exe` and preserve `licenses/NVIDIA/` from the
build output. Driver DLLs and the `_deps/nvidia/` build directory must not be included in
the utility archive. CI builds both Debug and RelWithDebInfo with OptiX enabled and
preserves these runtime files when publishing. GPU execution needs a separate GPU test.

Downloading and using the SDKs is governed by the [CUDA license](https://docs.nvidia.com/cuda/eula/index.html)
and [OptiX license](https://github.com/NVIDIA/optix-dev/blob/v9.0.0/LICENSE.txt).
See [NVIDIA distribution requirements](../../doc/NVIDIA-Dependencies.txt) when publishing utilities.

Sources: [root options](../../CMakeLists.txt), [engine targets](../../src/CMakeLists.txt), [sound dependencies](../../src/xrSound/CMakeLists.txt).
