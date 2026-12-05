# Solution folders
set(IXRAY_FOLDER_ENGINE FOLDER "Engine")
set(IXRAY_FOLDER_PREBUILD FOLDER "Engine/Pre Build")
set(IXRAY_FOLDER_RENDER FOLDER "Engine/Renders")
set(IXRAY_FOLDER_GAME FOLDER "Engine/Game")

# UBSan for engine code only: third-party build tools (LuaJIT minilua, configure
# checks) run during the build and cannot find the sanitizer runtime.
# vptr and function checks are off: false reports across shared libraries and
# on luabind/fastdelegate casts. alignment is off: #pragma pack(4) classes with
# 8-byte members are laid out as with MSVC and are fine on x86-64.
if(IXRAY_UBSAN AND CMAKE_CXX_COMPILER_ID MATCHES "Clang" AND NOT WIN32)
    add_compile_options(-fsanitize=undefined -fno-sanitize=vptr,function,alignment -fno-omit-frame-pointer)
    add_link_options(-fsanitize=undefined -shared-libsan)
endif()

# ASan on Linux (may be combined with UBSan): engine code only, like UBSan (third-party
# build tools such as LuaJIT's buildvm run during the build and cannot find the sanitizer
# runtime). The shared runtime is needed because the engine is split into shared libraries
# linked with --no-undefined; malloc/free are intercepted for the whole process anyway.
if(IXRAY_ASAN AND CMAKE_CXX_COMPILER_ID MATCHES "Clang" AND NOT WIN32)
    add_compile_options(-fsanitize=address -fno-omit-frame-pointer)
    add_link_options(-fsanitize=address -shared-libsan)
endif()

# Uninitialized locals filled with 0xAA bytes instead of whatever the stack held: a read of an
# uninitialized variable gives the same visible garbage on every run (MSVC and clang leave different
# stack contents, so such bugs may show only in one of the builds). Engine code only, like the sanitizers.
if(IXRAY_INIT_PATTERN AND CMAKE_CXX_COMPILER_ID MATCHES "Clang" AND NOT WIN32)
    add_compile_options(-ftrivial-auto-var-init=pattern)
endif()

# Engine libraries
add_subdirectory("xrCore")

if(NOT IXRAY_COMPRESSOR_ONLY)
    add_subdirectory("xrSound")
    add_subdirectory("xrNetServer")
    add_subdirectory("xrEngine")
    add_subdirectory("xrPhysics")
    add_subdirectory("xrScripts")
    add_subdirectory("xrUI")
    add_subdirectory("xrRHI")
endif()

if(NOT IXRAY_COMPRESSOR_ONLY)
    if(IXRAY_MP)
        add_subdirectory("Layers/xrRenderDS_R0")
    endif()
    if(IXRAY_USE_R1)
        add_subdirectory("Layers/xrRenderPC_R1")
    endif()

    if(IXRAY_USE_R2)
        add_subdirectory("Layers/xrRenderPC_R2")
    endif()

    if(IXR_TEST_CI)
        add_subdirectory("Layers/xrRenderPC_R4")
        add_subdirectory("xrGame")
    endif()
endif()

if(IXRAY_MP AND NOT IXRAY_COMPRESSOR_ONLY AND IXR_TEST_CI)
    add_subdirectory("xrServer")
    add_subdirectory("xrServerCLI")
    add_subdirectory("xrGameSpy")
endif()

if(NOT IXRAY_COMPRESSOR_ONLY AND IXR_TEST_CI)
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
    if (IXRAY_USE_R1 AND NOT IXRAY_COMPRESSOR_ONLY)
        set_target_properties(xrRender_R1 PROPERTIES ${IXRAY_FOLDER_RENDER})
    endif()

    if (IXRAY_USE_R2 AND NOT IXRAY_COMPRESSOR_ONLY)
        set_target_properties(xrRender_R2 PROPERTIES ${IXRAY_FOLDER_RENDER})
    endif()

    if (NOT IXRAY_COMPRESSOR_ONLY AND IXR_TEST_CI)
        set_target_properties(xrRender_R4 PROPERTIES ${IXRAY_FOLDER_RENDER})
        set_target_properties(xrRHI PROPERTIES ${IXRAY_FOLDER_RENDER})
    endif()
endif()
