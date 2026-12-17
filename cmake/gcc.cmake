# General build options
add_compile_options(-Wno-switch -Wno-unused-result)

add_compile_options(-fms-extensions)
#add_compile_options(-fexperimental-library) # stacktrace
add_compile_options(
    -Wno-null-dereference -Wno-nonnull -Wno-format-truncation -Wno-attributes -Wno-format
    -Wno-macro-redefined -Wno-int-to-pointer-cast -Wno-deprecated-declarations
    -Wno-template-body -Wno-unknown-warning-option
)
# SSE4.2 (crc32) exists only on x86; arm64 gets crc32 from sse2neon.
if (NOT CMAKE_SYSTEM_PROCESSOR MATCHES "^(arm64|aarch64|ARM64)$" AND NOT CMAKE_OSX_ARCHITECTURES MATCHES "arm64")
    add_compile_options(-msse4.2)
endif()
add_compile_definitions(_GNU_SOURCE) # mremap

if(LINUX)
    set(CMAKE_DISABLE_FIND_PACKAGE_OpenMP TRUE)
    add_link_options(-lstdc++exp)
    string(APPEND CMAKE_SHARED_LINKER_FLAGS " -Wl,-Bsymbolic-functions")
    set(GccCompatibilityHeader "${CMAKE_CURRENT_BINARY_DIR}/gcc_compatibility.h")
    file(CONFIGURE OUTPUT "${GccCompatibilityHeader}" CONTENT [=[
#pragma once

#ifdef __cplusplus
#include <cstdint>
#include <cstring>
#include <limits>
#endif

#define __declspec(t) __attribute__((visibility("default")))
#define _declspec(t) __attribute__((visibility("default")))
#define __forceinline inline
#define __debugbreak() __builtin_trap()
#define _cdecl
#define __cdecl
#define __stdcall
#define _stdcall
#define __fastcall
]=] @ONLY)
    add_compile_options("$<$<COMPILE_LANGUAGE:C,CXX>:-include${GccCompatibilityHeader}>")
endif()

find_program(LLD_PROGRAM lld)
if(LLD_PROGRAM)
    add_link_options("-fuse-ld=lld")
    link_directories(/usr/lib64 /usr/local/lib64)
endif(LLD_PROGRAM)

# Setup build patches
set(CMAKE_LIBRARY_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/bin/$<CONFIG>)
set(CMAKE_RUNTIME_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/bin/$<CONFIG>)
set(CMAKE_ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib/$<CONFIG>)

# Hack for COPY
set(CMAKE_RUNTIME_OUTPUT_DIRECTORY_EX ${CMAKE_RUNTIME_OUTPUT_DIRECTORY})

# Other 
function(target_validate_pch target target_path)
endfunction()