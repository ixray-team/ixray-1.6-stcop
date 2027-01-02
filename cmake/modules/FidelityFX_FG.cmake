set(FFX_FG_VERSION "2.3.0")
set(FFX_FG_SDK_URL "https://github.com/GPUOpen-LibrariesAndSDKs/FidelityFX-SDK/releases/download/v${FFX_FG_VERSION}/FidelityFX-Samples-v${FFX_FG_VERSION}-prebuilt.zip")
set(FFX_FG_SDK_SHA256 "f90890b9323bb2f4f2404ac4cdc9395e8495ecdac6f7aa0bcdf1ad1848422273")
set(FFX_FG_SDK_ZIP "${DEP_DIR}/FidelityFX-Samples-v${FFX_FG_VERSION}-prebuilt.zip")
set(FFX_FG_DIR "${DEP_DIR}/FidelityFX-FG-${FFX_FG_VERSION}")
set(FFX_FG_INCLUDE_DIR "${CMAKE_SOURCE_DIR}/src/3rd-party/FidelityFX-FG/include")
set(FFX_FG_BIN_DIR "${FFX_FG_DIR}/Samples/Upscalers/FidelityFX_FSR/dx12/x64/Release")

set(FFX_FG_DLL_LIST
    "${FFX_FG_BIN_DIR}/amd_fidelityfx_loader_dx12.dll"
    "${FFX_FG_BIN_DIR}/amd_fidelityfx_framegeneration_dx12.dll"
)

set(FFX_FG_NEED_EXTRACT FALSE)
foreach(FFX_FILE IN LISTS FFX_FG_DLL_LIST)
    if(NOT EXISTS "${FFX_FILE}")
        set(FFX_FG_NEED_EXTRACT TRUE)
    endif()
endforeach()

if(FFX_FG_NEED_EXTRACT)
    file(MAKE_DIRECTORY "${DEP_DIR}")
    if(NOT EXISTS "${FFX_FG_SDK_ZIP}")
        if(IXRAY_OFFLINE)
            message(FATAL_ERROR "FidelityFX FG ${FFX_FG_VERSION} is missing and IXRAY_OFFLINE=ON. Place the SDK archive at ${FFX_FG_SDK_ZIP}, or configure once with network access.")
        endif()
        message(STATUS "Downloading AMD FidelityFX FG ${FFX_FG_VERSION}...")
        file(DOWNLOAD "${FFX_FG_SDK_URL}" "${FFX_FG_SDK_ZIP}"
            TLS_VERIFY ON
            TIMEOUT 600
            INACTIVITY_TIMEOUT 30
            STATUS FFX_FG_DOWNLOAD_STATUS
        )
        list(GET FFX_FG_DOWNLOAD_STATUS 0 FFX_FG_DOWNLOAD_CODE)
        if(NOT FFX_FG_DOWNLOAD_CODE EQUAL 0)
            file(REMOVE "${FFX_FG_SDK_ZIP}")
            list(GET FFX_FG_DOWNLOAD_STATUS 1 FFX_FG_DOWNLOAD_ERROR)
            message(FATAL_ERROR "Failed to download FidelityFX FG: ${FFX_FG_DOWNLOAD_ERROR}")
        endif()
    endif()

    file(SHA256 "${FFX_FG_SDK_ZIP}" FFX_FG_ARCHIVE_SHA256)
    if(NOT FFX_FG_ARCHIVE_SHA256 STREQUAL FFX_FG_SDK_SHA256)
        file(REMOVE "${FFX_FG_SDK_ZIP}")
        message(FATAL_ERROR "FidelityFX FG archive SHA256 mismatch. Configure again with network access to download a fresh archive.")
    endif()

    file(MAKE_DIRECTORY "${FFX_FG_DIR}")
    file(ARCHIVE_EXTRACT INPUT "${FFX_FG_SDK_ZIP}" DESTINATION "${FFX_FG_DIR}"
        PATTERNS "Samples/Upscalers/FidelityFX_FSR/dx12/x64/Release/amd_fidelityfx_loader_dx12.dll"
                 "Samples/Upscalers/FidelityFX_FSR/dx12/x64/Release/amd_fidelityfx_framegeneration_dx12.dll"
    )
endif()

foreach(FFX_FILE IN LISTS FFX_FG_DLL_LIST)
    if(NOT EXISTS "${FFX_FILE}")
        message(FATAL_ERROR "FidelityFX FG SDK is incomplete: ${FFX_FILE}")
    endif()
endforeach()

add_library(AMD::FidelityFX_FG INTERFACE IMPORTED)
set_target_properties(AMD::FidelityFX_FG PROPERTIES
    INTERFACE_INCLUDE_DIRECTORIES "${FFX_FG_INCLUDE_DIR}"
)
foreach(FFX_DLL IN LISTS FFX_FG_DLL_LIST)
    add_runtime_file("${FFX_DLL}")
endforeach()
add_dependencies(AMD::FidelityFX_FG copy_all_dlls)
