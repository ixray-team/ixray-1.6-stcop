project(xrPhysics)
set(XPH_SRC_FILES)

# Files import
file(GLOB_RECURSE XPH_SOURCE_ALL_FILES
    "*.cpp"
    "*.h"
)
file(GLOB_RECURSE XPH_SOURCE_COMP_FILES
    "PH*.cpp"
    "PH*.h"
)
file(GLOB XPH_SOURCE_NET_FILES
    "../xrServerEntities/PH*.cpp"
    "../xrServerEntities/PH*.h"
)
file(GLOB_RECURSE XPH_SOURCE_CORE_FILES
    "Physics*.cpp"
    "Physics*.h"
    "xrPhysics.*"
)
file(GLOB_RECURSE XPH_SOURCE_DTRI_FILES
    "dTri*.*"
    "dCylinder*.*"
    "dxTriList*.*"
    "dcTriangle*.*"
    "TriPrimitiveCollideClassDef*.*"
    "dSortTriPrimitive*.*"
)

# Source groups
source_group("kernel" FILES ${XPH_SOURCE_ALL_FILES})
source_group("components" FILES ${XPH_SOURCE_COMP_FILES})
source_group("core" FILES ${XPH_SOURCE_CORE_FILES})
source_group("net" FILES ${XPH_SOURCE_NET_FILES})
source_group("dTri" FILES ${XPH_SOURCE_DTRI_FILES})
file(GLOB_RECURSE XPH_SOURCE_ODE_FILES "ODE/*.cpp" "ODE/*.h")
source_group("ODE" FILES ${XPH_SOURCE_ODE_FILES})

# Apply list
list(APPEND XPH_SRC_FILES ${XPH_SOURCE_ALL_FILES})
list(APPEND XPH_SRC_FILES ${XPH_SOURCE_NET_FILES})
list(FILTER XPH_SRC_FILES EXCLUDE REGEX "/Tests/")

# One backend per build: ODE/ or Box3D/
if(IXRAY_PHYSICS_BACKEND STREQUAL "Box3D")
    list(FILTER XPH_SRC_FILES EXCLUDE REGEX "/ODE/")
    set(XPH_BACKEND_DIR "Box3D")
else()
    list(FILTER XPH_SRC_FILES EXCLUDE REGEX "/Box3D/")
    set(XPH_BACKEND_DIR "ODE")
endif()

# Remove unused files (well... Actually used)
#list(FILTER XPH_SRC_FILES EXCLUDE REGEX "tri-colliderknoopc/dcTriListCollider.*")

# xrPhysics project
add_library(xrPhysics SHARED ${XPH_SRC_FILES})

# Include directories
target_include_directories(xrPhysics PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}")
target_include_directories(xrPhysics PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}/${XPH_BACKEND_DIR}")
target_include_directories(xrPhysics PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}/../xrCore/")
target_include_directories(xrPhysics PUBLIC "${IXRAY_SDK_INC}")

# Project defines
target_compile_definitions(xrPhysics PRIVATE XRPHYSICS_EXPORTS)
# PhysicsShell.h includes ODE headers, so consumers need the same precision
target_compile_definitions(xrPhysics PUBLIC dSINGLE)
target_compile_definitions(xrPhysics PRIVATE _USRDLL)

# Linker list
target_link_libraries(xrPhysics PUBLIC xrCore)
if(IXRAY_PHYSICS_BACKEND STREQUAL "Box3D")
    target_link_libraries(xrPhysics PRIVATE box3d::box3d)
    target_compile_definitions(xrPhysics PRIVATE IXRAY_PHYSICS_BOX3D)
else()
    add_subdirectory("../3rd-party/opcode" "${CMAKE_CURRENT_BINARY_DIR}/opcode")
    set_target_properties(opcode-prosectors PROPERTIES POSITION_INDEPENDENT_CODE ON UNITY_BUILD OFF)
    target_link_libraries(xrPhysics PUBLIC ODE PRIVATE opcode-prosectors)
    set_source_files_properties(ODE/PHOpcode.cpp PROPERTIES SKIP_UNITY_BUILD_INCLUSION ON)
endif()
target_link_libraries(xrPhysics PUBLIC xrEngineCore)

# Move precompiled header
target_validate_pch(xrPhysics ${CMAKE_CURRENT_SOURCE_DIR})

if(IXRAY_TESTS AND IXRAY_PHYSICS_BACKEND STREQUAL "Box3D")
    # Compile the same backend into the test: its internal classes are not DLL exports.
    add_executable(TestBox3DCollision EXCLUDE_FROM_ALL Tests/Box3DCollision.cpp ${XPH_SRC_FILES})
    target_include_directories(TestBox3DCollision PRIVATE
        "${CMAKE_CURRENT_SOURCE_DIR}" "${CMAKE_CURRENT_SOURCE_DIR}/Box3D"
        "${CMAKE_CURRENT_SOURCE_DIR}/../xrCore/" "${IXRAY_SDK_INC}")
    target_compile_definitions(TestBox3DCollision PRIVATE XRPHYSICS_EXPORTS dSINGLE IXRAY_PHYSICS_BOX3D)
    target_link_libraries(TestBox3DCollision PRIVATE xrCore xrEngineCore box3d::box3d)
    target_validate_pch(TestBox3DCollision ${CMAKE_CURRENT_SOURCE_DIR})
    set_target_properties(TestBox3DCollision PROPERTIES FOLDER "Test")
endif()

ixray_split_compile_for_msvc(xrPhysics)
