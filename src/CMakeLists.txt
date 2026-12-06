# Solution folders
set(IXRAY_FOLDER_ENGINE FOLDER "Engine")
set(IXRAY_FOLDER_PREBUILD FOLDER "${PREDEFINED_TARGETS_FOLDER}/Pre Build")
set(IXRAY_FOLDER_RENDER FOLDER "Engine/Renders")
set(IXRAY_FOLDER_GAME FOLDER "Engine/Game")

if(IXRAY_UBSAN AND CMAKE_CXX_COMPILER_ID MATCHES "Clang" AND NOT WIN32)
    add_compile_options(-fsanitize=undefined -fno-sanitize=vptr,function,alignment -fno-omit-frame-pointer)
    add_link_options(-fsanitize=undefined -shared-libsan)
endif()

if(IXRAY_ASAN AND CMAKE_CXX_COMPILER_ID MATCHES "Clang" AND NOT WIN32)
    add_compile_options(-fsanitize=address -fno-omit-frame-pointer)
    add_link_options(-fsanitize=address -shared-libsan)
endif()

if(IXRAY_INIT_PATTERN AND CMAKE_CXX_COMPILER_ID MATCHES "Clang" AND NOT WIN32)
    add_compile_options(-ftrivial-auto-var-init=pattern)
endif()

# Engine libraries
add_subdirectory("xrCore")

if(NOT IXRAY_COMPRESSOR_ONLY)
    # Build-time generator for XREFLECT Lua bindings
    add_subdirectory("utils/xrReflectTool")
    set_target_properties(xrReflectTool PROPERTIES ${IXRAY_FOLDER_PREBUILD})

    add_subdirectory("xrSound")
    add_subdirectory("xrNetServer")
    add_subdirectory("xrEngine")
    add_subdirectory("xrPhysics")
    add_subdirectory("xrScripts")
    add_subdirectory("xrUI")

    if(LINUX AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64)$")
        set(IXRAY_D3DCOMPILER_LOADER ON)
        add_subdirectory("xrD3DCompiler")
    endif()
    add_subdirectory("xrRHI")
endif()

if(NOT IXRAY_COMPRESSOR_ONLY)
    if(IXRAY_MP)
        add_subdirectory("Layers/xrRenderDS_R0")
    endif()

    # The editors render through xrRender_R4 as well
    if(IXR_TEST_CI OR IXRAY_EDITORS)
        add_subdirectory("Layers/xrRenderPC_R4")
    endif()

    if(IXR_TEST_CI)
        add_subdirectory("xrGame")
    endif()
endif()

if(IXRAY_MP AND NOT IXRAY_COMPRESSOR_ONLY AND IXR_TEST_CI)
    add_subdirectory("xrServer")
    add_subdirectory("xrServerCLI")
    add_subdirectory("xrGameSpy")
endif()

if(NOT IXRAY_COMPRESSOR_ONLY AND IXR_TEST_CI)
    if(WIN32)
        add_subdirectory("xrCrashDumpHelper")
    endif()
    add_subdirectory("xrPlay")
endif()

# Move libraries
set_target_properties(xrCore PROPERTIES ${IXRAY_FOLDER_ENGINE})

if(NOT IXRAY_COMPRESSOR_ONLY)
    set_target_properties(xrSound PROPERTIES ${IXRAY_FOLDER_ENGINE})
    set_target_properties(xrNetServer PROPERTIES ${IXRAY_FOLDER_ENGINE})
    set_target_properties(xrPhysics PROPERTIES ${IXRAY_FOLDER_ENGINE})
    set_target_properties(xrEngineCore PROPERTIES ${IXRAY_FOLDER_ENGINE})
    set_target_properties(xrScripts PROPERTIES ${IXRAY_FOLDER_ENGINE})
    set_target_properties(xrUI PROPERTIES ${IXRAY_FOLDER_ENGINE})

    if(IXR_TEST_CI)
        set_target_properties(xrGame PROPERTIES ${IXRAY_FOLDER_GAME})
    endif()
    
    if(IXRAY_MP)
        set_target_properties(xrRender_DS0 PROPERTIES ${IXRAY_FOLDER_RENDER})
    endif()
endif()

if(IXRAY_MP AND NOT IXRAY_COMPRESSOR_ONLY AND IXR_TEST_CI)
    set_target_properties(xrGameSpy PROPERTIES ${IXRAY_FOLDER_GAME})
endif()

if(WIN32)

    if (NOT IXRAY_COMPRESSOR_ONLY AND (IXR_TEST_CI OR IXRAY_EDITORS))
        set_target_properties(xrRender_R4 PROPERTIES ${IXRAY_FOLDER_RENDER})
        set_target_properties(xrRHI PROPERTIES ${IXRAY_FOLDER_RENDER})
    endif()
endif()
