# TBB
if (WIN32)
    set(IXR_TBB_SDK ${CMAKE_BINARY_DIR}/packages/ImeSense.Packages.OneTbb.Runtimes.win7-${NUGET_PACKAGE_PLATFORM}.2021.11.0)
    set(IXR_TBB_INC ${IXR_TBB_SDK}/build/native/include)
    set(IXR_TBB_LIB ${IXR_TBB_SDK}/runtimes/win7-${NUGET_PACKAGE_PLATFORM}/native/Release/tbb12.lib)
    set(IXR_TBB_BIN ${IXR_TBB_SDK}/runtimes/win7-${NUGET_PACKAGE_PLATFORM}/native/Release/tbb12.dll)

    add_imported_lib(
        TBB::tbb
        "${IXR_TBB_INC}"
        "${IXR_TBB_LIB}"
        "${IXR_TBB_BIN}"
    )
else()
    find_package(TBB QUIET)
    if (NOT TBB_FOUND)
        message(STATUS "System oneTBB not found, building it from sources")
        include(FetchContent)
        set(TBB_TEST OFF CACHE BOOL "" FORCE)
        set(TBB_EXAMPLES OFF CACHE BOOL "" FORCE)
        set(TBB_STRICT OFF CACHE BOOL "" FORCE)
        set(TBBMALLOC_BUILD OFF CACHE BOOL "" FORCE)
        FetchContent_Declare(
            onetbb
            GIT_REPOSITORY https://github.com/uxlfoundation/oneTBB.git
            GIT_TAG v2021.11.0
            GIT_SHALLOW TRUE
        )
        FetchContent_MakeAvailable(onetbb)
    endif()
endif()