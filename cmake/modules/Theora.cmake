if(WIN32)
    set(ENGINE_THRA ${CMAKE_BINARY_DIR}/packages/ImeSense.Packages.LibTheora.1.1.1.3/)
    
    add_imported_lib(
        Theora::theora
        "${ENGINE_THRA}/native/include"
        "${ENGINE_THRA}/native/lib/${CMAKE_VS_PLATFORM_NAME}/Release/libtheora.lib"
        "${ENGINE_THRA}/native/bin/${CMAKE_VS_PLATFORM_NAME}/Release/libtheora.dll"
    )
else()
    if(PkgConfig_FOUND)
        pkg_check_modules(THEORA QUIET IMPORTED_TARGET theora)
    endif()
endif()

if(NOT WIN32 AND CMAKE_CROSSCOMPILING AND NOT THEORA_FOUND)
    # autotools cannot cross-build from every host (Windows among them): build the decoder with CMake.
    # The engine plays video through the legacy theora.h decoder API only.
    include(FetchContent)
    FetchContent_Declare(
        theora
        URL
            https://downloads.xiph.org/releases/theora/libtheora-1.1.1.tar.gz
            https://ftp.osuosl.org/pub/xiph/releases/theora/libtheora-1.1.1.tar.gz
        URL_HASH SHA256=40952956c47811928d1e7922cda3bc1f427eb75680c3c37249c91e949054916b
        DOWNLOAD_EXTRACT_TIMESTAMP TRUE
    )
    FetchContent_GetProperties(theora)
    if(NOT theora_POPULATED)
        FetchContent_Populate(theora)
    endif()

    set(THEORA_LIB_DIR ${theora_SOURCE_DIR}/lib)
    add_library(theora STATIC
        ${THEORA_LIB_DIR}/apiwrapper.c
        ${THEORA_LIB_DIR}/bitpack.c
        ${THEORA_LIB_DIR}/decapiwrapper.c
        ${THEORA_LIB_DIR}/decinfo.c
        ${THEORA_LIB_DIR}/decode.c
        ${THEORA_LIB_DIR}/dequant.c
        ${THEORA_LIB_DIR}/fragment.c
        ${THEORA_LIB_DIR}/huffdec.c
        ${THEORA_LIB_DIR}/idct.c
        ${THEORA_LIB_DIR}/info.c
        ${THEORA_LIB_DIR}/internal.c
        ${THEORA_LIB_DIR}/quant.c
        ${THEORA_LIB_DIR}/state.c
        ${THEORA_LIB_DIR}/encoder_disabled.c
    )
    set_target_properties(theora PROPERTIES POSITION_INDEPENDENT_CODE ON FOLDER "3rd Party")
    target_include_directories(theora PUBLIC ${theora_SOURCE_DIR}/include)
    target_link_libraries(theora PUBLIC Ogg::ogg)
    # 1.1.1 predates modern warnings defaults.
    target_compile_options(theora PRIVATE -w)
    add_library(Theora::theora ALIAS theora)
    message(STATUS "Theora: decoder built from sources (cross build)")
    return()
endif()

if(NOT WIN32 AND THEORA_FOUND)
    message(STATUS "Using system Theora from pkg-config")
    add_library(Theora::theora INTERFACE IMPORTED)
    target_link_libraries(Theora::theora INTERFACE PkgConfig::THEORA Ogg::ogg)
elseif(NOT WIN32)
    message(STATUS "Setting up Theora build...")
    
    set(THEORA_BUILD_DIR ${CMAKE_BINARY_DIR}/theora_build)
    set(THEORA_INSTALL_DIR ${THEORA_BUILD_DIR}/install)
    
    if(NOT EXISTS ${THEORA_INSTALL_DIR}/lib/libtheora.a OR NOT EXISTS ${THEORA_INSTALL_DIR}/include/theora/theora.h)
        message(STATUS "Theora not found, will build from source...")
        
        file(MAKE_DIRECTORY ${THEORA_INSTALL_DIR}/include)
        file(MAKE_DIRECTORY ${THEORA_INSTALL_DIR}/lib)

        add_custom_command(
            OUTPUT 
                ${THEORA_INSTALL_DIR}/lib/libtheora.a
                ${THEORA_INSTALL_DIR}/include/theora/theora.h
            COMMAND ${CMAKE_COMMAND} -E make_directory ${THEORA_BUILD_DIR}
            COMMAND ${CMAKE_COMMAND} -DTHEORA_BUILD_DIR=${THEORA_BUILD_DIR} -P ${CMAKE_CURRENT_LIST_DIR}/DownloadTheora.cmake
            COMMAND cd ${THEORA_BUILD_DIR} &&
                tar -xzf libtheora-1.1.1.tar.gz &&
                cd libtheora-1.1.1 &&
                CC=${CMAKE_C_COMPILER}
                CXX=${CMAKE_CXX_COMPILER}
                CFLAGS=${CMAKE_C_FLAGS}
                ./configure --prefix=${THEORA_INSTALL_DIR} --disable-shared --enable-static --with-pic --disable-examples &&
                make -j${CMAKE_BUILD_PARALLEL_LEVEL} &&
                make install
            COMMENT "Building Theora from source"
            VERBATIM
        )
        
        add_custom_target(theora_build_target DEPENDS ${THEORA_INSTALL_DIR}/lib/libtheora.a)
    else()
        message(STATUS "Theora already built, skipping...")
        add_custom_target(theora_build_target ALL)
    endif()
    
    add_library(Theora::theora INTERFACE IMPORTED)
    add_dependencies(Theora::theora theora_build_target)
    
    target_include_directories(Theora::theora INTERFACE $<BUILD_INTERFACE:${THEORA_INSTALL_DIR}/include> $<INSTALL_INTERFACE:include>)
    target_link_libraries(Theora::theora INTERFACE $<BUILD_INTERFACE:${THEORA_INSTALL_DIR}/lib/libtheora.a> $<INSTALL_INTERFACE:-ltheora> Ogg::ogg)
    
    message(STATUS "Theora will be built during compilation")
endif()