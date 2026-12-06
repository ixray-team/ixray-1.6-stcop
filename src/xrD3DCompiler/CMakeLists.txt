project(xrD3DCompiler)

# Linux x86-64 only: runs Microsoft's d3dcompiler_47.dll (read from disk next to the engine) in-process.
# Self-contained on purpose (no xrCore), so it can be tested without starting the engine.
file(GLOB XRD3DCOMPILER_SRC_FILES CONFIGURE_DEPENDS "*.cpp" "*.h")

add_library(xrD3DCompiler SHARED ${XRD3DCOMPILER_SRC_FILES})
target_include_directories(xrD3DCompiler PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}")
target_include_directories(xrD3DCompiler PRIVATE ${DXVK_INCLUDE_DIRS})
target_compile_definitions(xrD3DCompiler PRIVATE XRD3DCOMPILER_EXPORTS)
target_link_libraries(xrD3DCompiler PRIVATE pthread m)
set_target_properties(xrD3DCompiler PROPERTIES DISABLE_PRECOMPILE_HEADERS ON)
