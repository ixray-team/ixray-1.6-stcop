set(XELL_SDK_VERSION "3.0.2")
set(XELL_SDK_URL "https://github.com/intel/xess/releases/download/v${XELL_SDK_VERSION}/XeSS_SDK_${XELL_SDK_VERSION}.zip")
set(XELL_SDK_SHA256 "88b8a373f30e33f3558a77a93e634f11b8132fc3047ea1a8edeead32b8471990")
set(XELL_SDK_ZIP "${DEP_DIR}/XeSS_SDK_${XELL_SDK_VERSION}.zip")
set(XELL_DIR "${DEP_DIR}/IntelXeLL-${XELL_SDK_VERSION}")

file(GLOB_RECURSE XELL_HEADER_FOUND "${XELL_DIR}/*xell_d3d12.h")
file(GLOB_RECURSE XELL_DLL_FOUND "${XELL_DIR}/*libxell.dll")

if(NOT XELL_HEADER_FOUND OR NOT XELL_DLL_FOUND)
    file(MAKE_DIRECTORY "${DEP_DIR}")
    if(NOT EXISTS "${XELL_SDK_ZIP}")
        if(IXRAY_OFFLINE)
            message(FATAL_ERROR "Intel XeLL (XeSS SDK ${XELL_SDK_VERSION}) is missing and IXRAY_OFFLINE=ON. Place the SDK archive at ${XELL_SDK_ZIP}, or configure once with network access.")
        endif()
        message(STATUS "Downloading Intel XeSS/XeLL SDK ${XELL_SDK_VERSION}...")
        file(DOWNLOAD "${XELL_SDK_URL}" "${XELL_SDK_ZIP}"
            TLS_VERIFY ON
            TIMEOUT 600
            INACTIVITY_TIMEOUT 30
            STATUS XELL_DOWNLOAD_STATUS
        )
        list(GET XELL_DOWNLOAD_STATUS 0 XELL_DOWNLOAD_CODE)
        if(NOT XELL_DOWNLOAD_CODE EQUAL 0)
            file(REMOVE "${XELL_SDK_ZIP}")
            list(GET XELL_DOWNLOAD_STATUS 1 XELL_DOWNLOAD_ERROR)
            message(FATAL_ERROR "Failed to download Intel XeLL SDK: ${XELL_DOWNLOAD_ERROR}")
        endif()
    endif()

    file(SHA256 "${XELL_SDK_ZIP}" XELL_ARCHIVE_SHA256)
    if(NOT XELL_ARCHIVE_SHA256 STREQUAL XELL_SDK_SHA256)
        file(REMOVE "${XELL_SDK_ZIP}")
        message(FATAL_ERROR "Intel XeLL SDK archive SHA256 mismatch. Configure again with network access to download a fresh archive.")
    endif()

    file(MAKE_DIRECTORY "${XELL_DIR}")
    file(ARCHIVE_EXTRACT INPUT "${XELL_SDK_ZIP}" DESTINATION "${XELL_DIR}")

    file(GLOB_RECURSE XELL_HEADER_FOUND "${XELL_DIR}/*xell_d3d12.h")
    file(GLOB_RECURSE XELL_DLL_FOUND "${XELL_DIR}/*libxell.dll")
endif()

if(NOT XELL_HEADER_FOUND OR NOT XELL_DLL_FOUND)
    message(FATAL_ERROR "Intel XeLL SDK is incomplete in ${XELL_DIR}")
endif()

list(GET XELL_HEADER_FOUND 0 XELL_HEADER_PATH)
list(GET XELL_DLL_FOUND 0 XELL_DLL_PATH)
get_filename_component(XELL_SUBDIR "${XELL_HEADER_PATH}" DIRECTORY)
get_filename_component(XELL_INCLUDE_DIR "${XELL_SUBDIR}" DIRECTORY)

add_library(Intel::XeLL INTERFACE IMPORTED)
set_target_properties(Intel::XeLL PROPERTIES
    INTERFACE_INCLUDE_DIRECTORIES "${XELL_INCLUDE_DIR}"
)
add_runtime_file("${XELL_DLL_PATH}")
file(GLOB_RECURSE XELL_LICENSE_FOUND "${XELL_DIR}/*MIT.txt" "${XELL_DIR}/*LICENSE*")
if(XELL_LICENSE_FOUND)
    list(GET XELL_LICENSE_FOUND 0 XELL_LICENSE_PATH)
    add_runtime_file("${XELL_LICENSE_PATH}" "XeLL-LICENSE.txt")
endif()
add_dependencies(Intel::XeLL copy_all_dlls)
