project(xrInsights)

# Files import
file(GLOB INSIGHTS_SOURCE_FILES CONFIGURE_DEPENDS "*.cpp" "*.h")
set(INSIGHTS_IMGUI_FILES
    "${CMAKE_CURRENT_SOURCE_DIR}/../../Editors/xrEUI/imgui_impl_sdl3.cpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../../Editors/xrEUI/imgui_impl_sdl3.h"
    "${CMAKE_CURRENT_SOURCE_DIR}/../xrLevelBuilder/UI/imgui_impl_sdlrenderer3.cpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../xrLevelBuilder/UI/imgui_impl_sdlrenderer3.h"
    # Hinted font rasterization; selected at run time, so the shared imgui library is unchanged
    "${CMAKE_CURRENT_SOURCE_DIR}/../../3rd-party/imgui/misc/freetype/imgui_freetype.cpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../../3rd-party/imgui/misc/freetype/imgui_freetype.h"
)

# Source groups
source_group("core" FILES ${INSIGHTS_SOURCE_FILES})
source_group("imgui" FILES ${INSIGHTS_IMGUI_FILES})

# xrInsights project
if (WIN32)
    add_executable(xrInsights WIN32 ${INSIGHTS_SOURCE_FILES} ${INSIGHTS_IMGUI_FILES})
else()
    add_executable(xrInsights ${INSIGHTS_SOURCE_FILES} ${INSIGHTS_IMGUI_FILES})
endif()

target_include_directories(xrInsights PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}")
target_include_directories(xrInsights PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}/../../xrCore/")
# Font Awesome icons and font data shared with the editors
target_include_directories(xrInsights PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}/../../Editors/xrEUI/")
set_target_properties(xrInsights PROPERTIES DISABLE_PRECOMPILE_HEADERS ON)

# Linker list
target_link_libraries(xrInsights PRIVATE xrCore)
target_link_libraries(xrInsights PRIVATE imgui)
target_link_libraries(xrInsights PRIVATE SDL3-shared)
target_link_libraries(xrInsights PRIVATE FreeType::FreeType)
target_include_directories(xrInsights PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}/../../3rd-party/imgui/")

# Symbols of recorded call stacks
if (WIN32)
    target_link_libraries(xrInsights PRIVATE dbghelp)
endif()

# UI font (Roboto Mono, shared with the editors) next to the executable
add_custom_command(TARGET xrInsights POST_BUILD
    COMMAND ${CMAKE_COMMAND} -E copy_if_different "${CMAKE_SOURCE_DIR}/gamedata/fonts/editors/robotomono.ttf" "$<TARGET_FILE_DIR:xrInsights>/robotomono.ttf"
)
