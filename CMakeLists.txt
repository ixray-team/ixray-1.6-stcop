cmake_minimum_required(VERSION 3.26)
project(IXRay)
set(CMAKE_POLICY_VERSION_MINIMUM 3.5)

if(APPLE)
	# Needed for src/xrRHI/D3D11/MacMetalBridge.mm (DXMT native host bridge).
	enable_language(OBJCXX)
endif()

if(ANDROID)
	# Android reuses the Linux code paths. Dependencies are built from sources:
	# the NDK sysroot has no system packages, so find_* falls back to FetchContent.
	set(LINUX TRUE)
	set(IXRAY_PROFILER OFF)
	set(IXRAY_INSIGHTS OFF)
	set(IXRAY_DISCORD_RPC OFF)
	set(IXRAY_EDITORS OFF)
	set(IXRAY_UTILS OFF)
	set(IXRAY_MP OFF)
	message(STATUS "Target platform: Android ${ANDROID_ABI}, API ${ANDROID_PLATFORM}")
endif()

# CMake options
option(IXRAY_UTILS "Apply utils to solution" OFF)
option(IXRAY_TESTS "Apply tests to solution" OFF)
option(IXRAY_UNIT_TEST "Enable in-engine unit, UI and simulation stress tests" OFF)
option(IXRAY_UTILS_OPTIX "Enable NVIDIA OptiX support" OFF)
option(IXRAY_UTILS_VULKAN "Enable Vulkan ray query lighting in xrLevelBuilder (when the Vulkan SDK is found)" ON)
option(IXRAY_EDITORS "Apply editors to solution" OFF)
option(IXRAY_MP "Apply multiplayer xrGame and multiplayer utilities to solution" OFF)
option(IXRAY_MP_SQL "Use SQL Database system for FreeMP mode" OFF)
option(IXRAY_PLUGINS "Enable X-Ray Plugins" OFF)
option(IXRAY_ASAN "Enable Address Sanitizer" OFF)
option(IXRAY_UBSAN "Enable Undefined Behavior Sanitizer (Clang, Linux; may be combined with IXRAY_ASAN)" OFF)
option(IXRAY_INIT_PATTERN "Fill uninitialized local variables with a 0xAA pattern (Clang, Linux, diagnostic)" OFF)
option(IXRAY_USE_MIMALLOC "Use mimalloc for the engine heap (disabled with ASAN)" ON)
option(IXRAY_LDEBUG "Enable LUA_DEBUG mode" OFF)
option(IXRAY_USE_COMPRESSOR "Enable xrCompresor" ON)
option(IXRAY_UNITYBUILD "Enable UnityBuild for xrGame and xrECore" ON)
option(IXRAY_PROFILER "Enable the trace recorder (CPU + memory .ixtrace captures) in DEBUG_DRAW builds" ON)
option(IXRAY_INSIGHTS "Build xrInsights, the .ixtrace viewer" ON)
option(IXRAY_DISCORD_RPC "Enable Discord activity" ${WIN32})
option(IXRAY_CROSS_COMPILATION "Enable cross-compilation" OFF)

set(IXRAY_PHYSICS_BACKEND "ODE" CACHE STRING "Physics backend for xrPhysics: ODE or Box3D")
set_property(CACHE IXRAY_PHYSICS_BACKEND PROPERTY STRINGS ODE Box3D)

set(IXRAY_BUILD_BATCH_SIZE "32" CACHE STRING "UNITY_BUILD_BATCH_SIZE")

# CI trash
option(IXRAY_COMPRESSOR_ONLY "Build only compressor" OFF)
option(IXRAY_CI "GitHub Actions build" OFF)
set(IXR_TEST_CI NOT IXRAY_UTILS OR NOT IXRAY_CI)

# CMake Dev options
option(DEVIXRAY_ENABLE_SHIPPING "Enable shipping build cfg" OFF)

# CXX options
set(CMAKE_CXX_STANDARD 23)
set(CMAKE_CXX_EXTENSIONS OFF)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

if (CMAKE_CXX_COMPILER_ID STREQUAL "Clang" OR APPLE)
	include("cmake/clang.cmake")
elseif (MSVC)
    include("cmake/msvc.cmake")
else()
    include("cmake/gcc.cmake")
endif()

# Add new build types
include("cmake/shipping.cmake")

# Wrap CMake general configs
set(CMAKE_CONFIGURATION_TYPES ${IXR_CONFIGURATIONS_STR} CACHE STRING "" FORCE)
set(PREDEFINED_TARGETS_FOLDER "CustomTargets")

# ASan
if (IXRAY_ASAN AND WIN32)
    add_compile_options(-fsanitize=address)
endif()

## Disable user-cheats for Release/Shipping build
add_compile_definitions("$<$<CONFIG:Debug>:DEBUG>")
add_compile_definitions("$<$<CONFIG:Debug>:DEBUG_DRAW>")
add_compile_definitions("$<$<CONFIG:RelWithDebInfo>:DEBUG_DRAW>")
if (IXRAY_UNIT_TEST)
	add_compile_definitions("$<$<CONFIG:Debug>:IXRAY_UNIT_TEST>" "$<$<CONFIG:RelWithDebInfo>:IXRAY_UNIT_TEST>")
endif()
add_compile_definitions("$<$<CONFIG:Release>:MASTER_GOLD>")
if (DEVIXRAY_ENABLE_SHIPPING)
    add_compile_definitions("$<$<CONFIG:Shipping>:MASTER_GOLD>")
    add_compile_definitions("$<$<CONFIG:Shipping>:SHIPPING_BUILD>")
endif()

# Help functions
include("cmake/functions.cmake")
include("cmake/network.cmake")

# Configure Package Manager
if (WIN32)
	include("cmake/packages/nuget/nuget.cmake")
elseif (LINUX AND NOT ANDROID)
	include("cmake/packages/linux/manager.cmake")
endif()

# Formatter
if (NOT IXRAY_CI)
    include("cmake/clangtidy.cmake")
endif()

# SDK folders
set(IXRAY_SDK_LIB ${CMAKE_CURRENT_SOURCE_DIR}/sdk/libraries/${CMAKE_VS_PLATFORM_NAME}/)
set(IXRAY_SDK_BIN ${CMAKE_CURRENT_SOURCE_DIR}/sdk/binaries/${CMAKE_VS_PLATFORM_NAME}/)
set(IXRAY_SDK_INC ${CMAKE_CURRENT_SOURCE_DIR}/sdk/include/)

if (LINUX)
	set(CMAKE_BUILD_WITH_INSTALL_RPATH ON)
	set(CMAKE_INSTALL_RPATH "$ORIGIN:$ORIGIN/runtime-libs")
	add_link_options("LINKER:--disable-new-dtags")
endif()

if(CMAKE_CXX_COMPILER_ID MATCHES "Clang")
	set(IXRAY_OUTPUT ${CMAKE_RUNTIME_OUTPUT_DIRECTORY})
else()
	set(IXRAY_OUTPUT ${CMAKE_RUNTIME_OUTPUT_DIRECTORY}/$<CONFIG>/)
endif()

# Modules (Nuget or Src)
set(EXTERNAL_INCLUDE_DIR ${CMAKE_BINARY_DIR}/_deps_header_only/)
file(MAKE_DIRECTORY "${EXTERNAL_INCLUDE_DIR}")
include("cmake/modules.cmake")

# CMake targets
set_property(GLOBAL PROPERTY USE_FOLDERS ON)
# ALL_BUILD, INSTALL, PACKAGE, ZERO_CHECK
set_property(GLOBAL PROPERTY PREDEFINED_TARGETS_FOLDER "${PREDEFINED_TARGETS_FOLDER}")

# 3rd libraries
if(APPLE)
    include_directories("${CMAKE_SOURCE_DIR}/src/3rd-party/macos-compat")
endif()

add_subdirectory("src/3rd-party")
# Embree hardcodes the CMakePredefinedTargets folder for its uninstall target
if(TARGET uninstall)
    set_property(TARGET uninstall PROPERTY FOLDER "${PREDEFINED_TARGETS_FOLDER}")
endif()

# Engine libraries
add_subdirectory("src")

# Plugins
add_subdirectory("src/plugins")

# Test
if (IXRAY_TESTS)
	add_subdirectory("src/test")
endif()

# Utils
add_subdirectory("src/utils")

if (LINUX AND NOT ANDROID)
	include("cmake/linux_runtime.cmake")
endif()

# Editors
add_subdirectory("src/Editors")

# Startup project (Visual Studio only)
if (WIN32)
    if (IXRAY_COMPRESSOR_ONLY)
        if (TARGET xrCompress)
            set_property(DIRECTORY ${CMAKE_SOURCE_DIR}
                PROPERTY VS_STARTUP_PROJECT xrCompress)
        endif()
    else()
        if (TARGET xrEngine)
            set_property(DIRECTORY ${CMAKE_SOURCE_DIR}
                PROPERTY VS_STARTUP_PROJECT xrEngine)
        endif()
    endif()
endif()
