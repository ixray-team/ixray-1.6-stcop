# Linux: make bin/<Config>/ self-contained.
# Engine binaries find each other and runtime-libs/ through RPATH $ORIGIN (set in the root
# CMakeLists.txt); this target copies the third-party shared libraries they need into
# bin/<Config>/runtime-libs/, so the folder runs as is on a machine without them.

set(IXRAY_RUNTIME_LIBS_DIR "${CMAKE_BINARY_DIR}/bin/$<CONFIG>/runtime-libs")

add_custom_target(ixray_runtime_libs ALL
	COMMAND ${CMAKE_COMMAND} -E make_directory "${IXRAY_RUNTIME_LIBS_DIR}"
	COMMENT "Copying runtime libraries to bin/<Config>/runtime-libs"
)
set_target_properties(ixray_runtime_libs PROPERTIES FOLDER "Pre-Build")

# Copy SRC to runtime-libs/NAME (cmake -E copy follows symlinks, so NAME gets the real file)
function(ixray_runtime_lib SRC NAME)
	add_custom_command(TARGET ixray_runtime_libs POST_BUILD
		COMMAND ${CMAKE_COMMAND} -E copy_if_different "${SRC}" "${IXRAY_RUNTIME_LIBS_DIR}/${NAME}"
	)
endfunction()

# LLVM C++ runtime: the engine is built with -stdlib=libc++, which few distributions install
foreach(_cxx_runtime libc++.so.1 libc++abi.so.1 libunwind.so.1)
	execute_process(
		COMMAND ${CMAKE_CXX_COMPILER} -stdlib=libc++ -print-file-name=${_cxx_runtime}
		OUTPUT_VARIABLE _cxx_runtime_path
		OUTPUT_STRIP_TRAILING_WHITESPACE
	)
	if (IS_ABSOLUTE "${_cxx_runtime_path}" AND EXISTS "${_cxx_runtime_path}")
		ixray_runtime_lib("${_cxx_runtime_path}" ${_cxx_runtime})
	else()
		message(WARNING "${_cxx_runtime} not found by ${CMAKE_CXX_COMPILER}; it is not copied to runtime-libs")
	endif()
endforeach()

# ASan runtime: IXRAY_ASAN links the engine with -shared-libsan
if (IXRAY_ASAN)
	execute_process(
		COMMAND ${CMAKE_CXX_COMPILER} -print-file-name=libclang_rt.asan-x86_64.so
		OUTPUT_VARIABLE _asan_runtime_path
		OUTPUT_STRIP_TRAILING_WHITESPACE
	)
	if (IS_ABSOLUTE "${_asan_runtime_path}" AND EXISTS "${_asan_runtime_path}")
		ixray_runtime_lib("${_asan_runtime_path}" libclang_rt.asan-x86_64.so)
	else()
		message(WARNING "ASan runtime not found by ${CMAKE_CXX_COMPILER}; it is not copied to runtime-libs")
	endif()
endif()

# UBSan runtime: IXRAY_UBSAN links the engine with -shared-libsan; with IXRAY_ASAN the ASan runtime
# contains UBSan and the standalone one is not used
if (IXRAY_UBSAN AND NOT IXRAY_ASAN)
	execute_process(
		COMMAND ${CMAKE_CXX_COMPILER} -print-file-name=libclang_rt.ubsan_standalone-x86_64.so
		OUTPUT_VARIABLE _ubsan_runtime_path
		OUTPUT_STRIP_TRAILING_WHITESPACE
	)
	if (IS_ABSOLUTE "${_ubsan_runtime_path}" AND EXISTS "${_ubsan_runtime_path}")
		ixray_runtime_lib("${_ubsan_runtime_path}" libclang_rt.ubsan_standalone-x86_64.so)
	else()
		message(WARNING "UBSan runtime not found by ${CMAKE_CXX_COMPILER}; it is not copied to runtime-libs")
	endif()
endif()

# oneTBB (system package)
if (TARGET TBB::tbb)
	ixray_runtime_lib("$<TARGET_FILE:TBB::tbb>" "$<TARGET_SONAME_FILE_NAME:TBB::tbb>")
endif()

# LuaJIT (built from source)
if (TARGET libluajit)
	add_dependencies(ixray_runtime_libs libluajit)
	ixray_runtime_lib("$<TARGET_FILE:libluajit>" "$<TARGET_SONAME_FILE_NAME:libluajit>")
endif()

# DXVK Native (built at configure time); d3d11 needs dxgi
if (DXVK_D3D9)
	get_filename_component(_dxvk_lib_dir "${DXVK_D3D9}" DIRECTORY)
	foreach(_dxvk_lib libdxvk_d3d9.so.0 libdxvk_d3d11.so.0 libdxvk_dxgi.so.0)
		ixray_runtime_lib("${_dxvk_lib_dir}/${_dxvk_lib}" ${_dxvk_lib})
	endforeach()
endif()

# Steamworks: the engine links against it; Steam itself starts only when steam_appid.txt exists
if (STEAMWORKS_LIBRARY AND EXISTS "${STEAMWORKS_LIBRARY}")
	ixray_runtime_lib("${STEAMWORKS_LIBRARY}" libsteam_api.so)
endif()

foreach(_runtime_user xrEngine xrCompress)
	if (TARGET ${_runtime_user})
		add_dependencies(${_runtime_user} ixray_runtime_libs)
	endif()
endforeach()
