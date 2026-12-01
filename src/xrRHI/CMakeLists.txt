project(xrRHI)

set(XRHI_SRC_FILES)

# Files import
file(GLOB XRHI_SOURCE_ALL_FILES CONFIGURE_DEPENDS
	"*.cpp" "*.h"
)
file(GLOB_RECURSE XRHI_SOURCE_NRI_FILES CONFIGURE_DEPENDS "Nri/*.cpp" "Nri/*.h")
file(GLOB XRHI_SOURCE_TYPES_FILES CONFIGURE_DEPENDS "../Include/xrRender/RHI/*.h")

# File groups
source_group("Core" FILES ${XRHI_SOURCE_ALL_FILES})
source_group("Nri" FILES ${XRHI_SOURCE_NRI_FILES})
source_group("Types" FILES ${XRHI_SOURCE_TYPES_FILES})

# Apply list
list(APPEND XRHI_SRC_FILES ${XRHI_SOURCE_ALL_FILES})
list(APPEND XRHI_SRC_FILES ${XRHI_SOURCE_NRI_FILES})
list(APPEND XRHI_SRC_FILES ${XRHI_SOURCE_TYPES_FILES})

# xrRHI project
add_library(xrRHI SHARED ${XRHI_SRC_FILES})
target_include_directories(xrRHI PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}")
target_include_directories(xrRHI PRIVATE "${IXRAY_SDK_INC}")
target_include_directories(xrRHI PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}/../xrCore/")
target_compile_definitions(xrRHI PRIVATE XR_RHI_EXPORTS)
target_precompile_headers(xrRHI PRIVATE "$<$<COMPILE_LANGUAGE:CXX>:${CMAKE_CURRENT_SOURCE_DIR}/RHI.h>")

# Project defines
target_compile_definitions(xrRHI PRIVATE "$<$<CONFIG:Debug>:DEBUG>")

# -----------------------------------------------------------------------------
# Linux + DXVK Native поддержка
# -----------------------------------------------------------------------------
if(APPLE)
    target_include_directories(xrRHI PUBLIC ${DXMT_INCLUDE_DIRS})
    target_compile_definitions(xrRHI PRIVATE XR_USE_NATIVE_D3D11=1)
    target_link_libraries(xrRHI PUBLIC ${DXMT_LIBRARIES})
    target_link_libraries(xrRHI PRIVATE "-framework Cocoa" "-framework Metal" "-framework QuartzCore")
    target_link_libraries(xrRHI PRIVATE ${VKD3D_LIBRARIES})
elseif(UNIX AND NOT APPLE)
    target_include_directories(xrRHI PUBLIC ${DXVK_INCLUDE_DIRS})
    target_compile_definitions(xrRHI PRIVATE XR_USE_NATIVE_D3D11=1 DXVK_WSI_DRIVER_SDL3=1)
    target_link_libraries(xrRHI PUBLIC ${DXVK_LIBRARIES} Vulkan::Vulkan pthread dl)
    target_link_libraries(xrRHI PRIVATE ${VKD3D_LIBRARIES})
    set_property(TARGET xrRHI APPEND PROPERTY BUILD_RPATH "$ORIGIN")
    foreach(VKD3D_RUNTIME_LIBRARY IN LISTS VKD3D_RUNTIME_LIBRARIES)
        target_copy_dependency(xrRHI "${VKD3D_RUNTIME_LIBRARY}")
    endforeach()
elseif(WIN32)
    target_link_libraries(xrRHI PRIVATE WindowsSDK::D3D11 WindowsSDK::D3D12)
    target_link_libraries(xrRHI PRIVATE WindowsSDK::DXGI)
    target_link_libraries(xrRHI PRIVATE WindowsSDK::DXGUID)
endif()

target_link_libraries(xrRHI PUBLIC xrCore)
target_link_libraries(xrRHI PUBLIC imgui)
target_link_libraries(xrRHI PRIVATE DirectX::Mesh)
target_link_libraries(xrRHI PRIVATE DirectX::Tex)

# Public: the renderers record their command lists through NRI directly.
target_link_libraries(xrRHI PUBLIC NRI)
