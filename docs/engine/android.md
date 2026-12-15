# Android port (work in progress)

Status: CMake configures for arm64-v8a and `xrCore` and `xrSound` build (AArch64). Nothing has run on a device yet. The renderer is planned on NRI (Vulkan); D3D9/D3D11 renderers are not targeted.

## Platform

- Android is a Linux variant: `IXR_LINUX` and `IXR_ANDROID` are both defined. Shared Linux code is reused; Android-only differences go under `IXR_ANDROID`.
- `IXR_ARM64` is defined for `__aarch64__` on Linux and Android. `IXR_X64` stays defined and means a 64-bit build, as on Windows ARM64.
- Audio goes through SDL3, so there is no OpenAL dependency.
- SSE intrinsics map to NEON through sse2neon.
- bionic has no glibc `bits/` headers.
- bionic differences handled under `IXR_ANDROID` with API 26 as the minimum:
  - stack traces use the unwinder (`backtrace()` needs API 33), with no raw stderr dump in the crash handler;
  - the user name comes from the environment (`getlogin_r` needs API 28, and there is no login session);
  - thread affinity uses `sched_setaffinity` (no `pthread_setaffinity_np`);
  - the allocator uses bionic's `struct mallinfo`, which `stdlib.h` already declares.

## CMake

`ANDROID` sets `LINUX` for the rest of the configuration, skips the Linux package manager and runtime copying, and turns off profiler, Discord, editors, utilities and MP. Dependencies are built from sources: the NDK sysroot has no system packages, so modules fall back to FetchContent (oneTBB included).

Not built on Android:

| Component | Reason |
| --- | --- |
| DXVK | Replaced by NRI; `xrRHI` links the NDK `libvulkan` as a placeholder |
| RedImage | Tools and MP only; its ISPC step has no Android target |
| Embree | Level builder only |
| Steamworks | No Android SDK; the Steam overlay stays inactive |

Host tools: `xrReflectTool` generates sources during the build, so a cross build runs a build of it for the build machine, passed as `IXRAY_HOST_REFLECT_TOOL`. A Windows build of the engine produces one in `build/bin/<Config>/xrReflectTool.exe`; rebuild it when the generator changes.

Theora: a cross build compiles the libtheora 1.1.1 decoder with CMake (the engine uses the legacy `theora.h` decoder API only); autotools cannot cross-build from a Windows host.

LuaJIT (`luajit-ixray`): in a cross build, `minilua` and `buildvm` are built at configure time with the build machine's default generator and compiler, `buildvm` targeting arm64 Linux. Set `LUAJIT_HOST_GENERATOR` to pick another generator.

Configure with the CMake and Ninja that Android Studio installs (SDK Tools: NDK, CMake), PowerShell:

```powershell
$Sdk = "$env:LOCALAPPDATA/Android/Sdk"; & "$Sdk/cmake/4.1.2/bin/cmake.exe" -S . -B build/arm64/Android -G Ninja -DCMAKE_MAKE_PROGRAM="$Sdk/cmake/4.1.2/bin/ninja.exe" -DCMAKE_TOOLCHAIN_FILE="$Sdk/ndk/30.0.16248370/build/cmake/android.toolchain.cmake" -DANDROID_ABI=arm64-v8a -DANDROID_PLATFORM=android-26 -DCMAKE_BUILD_TYPE=Debug -DCMAKE_POLICY_VERSION_MINIMUM=3.5 -DIXRAY_HOST_REFLECT_TOOL="$PWD/build/bin/RelWithDebInfo/xrReflectTool.exe"
```

`CMAKE_POLICY_VERSION_MINIMUM=3.5` is required by CMake 4.x for older dependencies such as libogg. Adjust the CMake and NDK versions to the installed ones.

Build a target:

```powershell
& "$env:LOCALAPPDATA/Android/Sdk/cmake/4.1.2/bin/cmake.exe" --build build/arm64/Android --target xrCore
```

## Open work

1. `xrEngineCore` compiles; it links once `xrRHI` builds without D3D11 (NRI), and `xrScripts` follows it. `xrRHI` also pulls DirectXMesh, which needs `aligned_alloc` (bionic: API 28).
2. Next targets: `xrPhysics`, `xrGame`.
3. NRI render backend.
4. Gradle project with `SDLActivity`; `xrPlay` becomes `libmain.so`; engine DLLs load from the APK library directory.
5. `fsgame.ltx` and gamedata paths on external storage.
6. Touch and gamepad input.
