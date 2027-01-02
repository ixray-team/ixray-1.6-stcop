set(STREAMLINE_VERSION "2.14.16")
set(STREAMLINE_SDK_URL "https://github.com/NVIDIAGameWorks/Streamline/releases/download/v${STREAMLINE_VERSION}/streamline-sdk-v${STREAMLINE_VERSION}.zip")
set(STREAMLINE_SDK_SHA256 "32041e51db0cab709a271b72a352281b690c2abbd669a827809401a5dd23956b")
set(STREAMLINE_SDK_ZIP "${DEP_DIR}/streamline-sdk-v${STREAMLINE_VERSION}.zip")
set(STREAMLINE_DIR "${DEP_DIR}/Streamline-${STREAMLINE_VERSION}")
set(STREAMLINE_INCLUDE_DIR "${STREAMLINE_DIR}/include")
set(STREAMLINE_BIN_DIR "${STREAMLINE_DIR}/bin/x64")

set(STREAMLINE_DLL_LIST
    "${STREAMLINE_BIN_DIR}/sl.interposer.dll"
    "${STREAMLINE_BIN_DIR}/sl.common.dll"
    "${STREAMLINE_BIN_DIR}/sl.pcl.dll"
    "${STREAMLINE_BIN_DIR}/sl.reflex.dll"
    "${STREAMLINE_BIN_DIR}/sl.dlss_g.dll"
    "${STREAMLINE_BIN_DIR}/nvngx_dlssg.dll"
)

set(STREAMLINE_REQUIRED_FILES
    "${STREAMLINE_INCLUDE_DIR}/sl.h"
    "${STREAMLINE_INCLUDE_DIR}/sl_dlss_g.h"
    "${STREAMLINE_INCLUDE_DIR}/sl_reflex.h"
    ${STREAMLINE_DLL_LIST}
)

set(STREAMLINE_NEED_EXTRACT FALSE)
foreach(SL_FILE IN LISTS STREAMLINE_REQUIRED_FILES)
    if(NOT EXISTS "${SL_FILE}")
        set(STREAMLINE_NEED_EXTRACT TRUE)
    endif()
endforeach()

if(STREAMLINE_NEED_EXTRACT)
    file(MAKE_DIRECTORY "${DEP_DIR}")
    if(NOT EXISTS "${STREAMLINE_SDK_ZIP}")
        if(IXRAY_OFFLINE)
            message(FATAL_ERROR "Streamline ${STREAMLINE_VERSION} is missing and IXRAY_OFFLINE=ON. Place the SDK archive at ${STREAMLINE_SDK_ZIP}, or configure once with network access.")
        endif()
        message(STATUS "Downloading NVIDIA Streamline ${STREAMLINE_VERSION}...")
        file(DOWNLOAD "${STREAMLINE_SDK_URL}" "${STREAMLINE_SDK_ZIP}"
            TLS_VERIFY ON
            TIMEOUT 600
            INACTIVITY_TIMEOUT 30
            STATUS STREAMLINE_DOWNLOAD_STATUS
        )
        list(GET STREAMLINE_DOWNLOAD_STATUS 0 STREAMLINE_DOWNLOAD_CODE)
        if(NOT STREAMLINE_DOWNLOAD_CODE EQUAL 0)
            file(REMOVE "${STREAMLINE_SDK_ZIP}")
            list(GET STREAMLINE_DOWNLOAD_STATUS 1 STREAMLINE_DOWNLOAD_ERROR)
            message(FATAL_ERROR "Failed to download Streamline: ${STREAMLINE_DOWNLOAD_ERROR}")
        endif()
    endif()

    file(SHA256 "${STREAMLINE_SDK_ZIP}" STREAMLINE_ARCHIVE_SHA256)
    if(NOT STREAMLINE_ARCHIVE_SHA256 STREQUAL STREAMLINE_SDK_SHA256)
        file(REMOVE "${STREAMLINE_SDK_ZIP}")
        message(FATAL_ERROR "Streamline SDK archive SHA256 mismatch. Configure again with network access to download a fresh archive.")
    endif()

    file(MAKE_DIRECTORY "${STREAMLINE_DIR}")
    file(ARCHIVE_EXTRACT INPUT "${STREAMLINE_SDK_ZIP}" DESTINATION "${STREAMLINE_DIR}"
        PATTERNS "include/*" "bin/x64/sl.interposer.dll" "bin/x64/sl.common.dll" "bin/x64/sl.pcl.dll" "bin/x64/sl.reflex.dll" "bin/x64/sl.dlss_g.dll" "bin/x64/nvngx_dlssg.dll" "bin/x64/reflex.license.txt"
    )
endif()

foreach(SL_FILE IN LISTS STREAMLINE_REQUIRED_FILES)
    if(NOT EXISTS "${SL_FILE}")
        message(FATAL_ERROR "Streamline SDK is incomplete: ${SL_FILE}")
    endif()
endforeach()

add_library(NVIDIA::Streamline INTERFACE IMPORTED)
set_target_properties(NVIDIA::Streamline PROPERTIES
    INTERFACE_INCLUDE_DIRECTORIES "${STREAMLINE_INCLUDE_DIR}"
)
foreach(SL_DLL IN LISTS STREAMLINE_DLL_LIST)
    add_runtime_file("${SL_DLL}")
endforeach()
if(EXISTS "${STREAMLINE_BIN_DIR}/reflex.license.txt")
    add_runtime_file("${STREAMLINE_BIN_DIR}/reflex.license.txt" "Streamline-Reflex-LICENSE.txt")
endif()
add_dependencies(NVIDIA::Streamline copy_all_dlls)
