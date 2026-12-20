
set(IXRAY_RUNTIME_LIBS_DIR "${CMAKE_BINARY_DIR}/bin/$<CONFIG>/runtime-libs")

add_custom_target(ixray_runtime_libs ALL
	COMMAND ${CMAKE_COMMAND} -E make_directory "${IXRAY_RUNTIME_LIBS_DIR}"
	COMMENT "Copying runtime libraries to bin/<Config>/runtime-libs"
)
set_target_properties(ixray_runtime_libs PROPERTIES FOLDER "Pre-Build")

function(ixray_runtime_lib SRC NAME)
	add_custom_command(TARGET ixray_runtime_libs POST_BUILD
		COMMAND ${CMAKE_COMMAND} -E copy_if_different "${SRC}" "${IXRAY_RUNTIME_LIBS_DIR}/${NAME}"
	)
endfunction()

if (CMAKE_CXX_COMPILER_ID MATCHES "Clang")
	set(IXRAY_CXX_RUNTIME_NAMES libc++.so.1 libc++abi.so.1 libunwind.so.1)
	set(IXRAY_CXX_STDLIB_FLAG -stdlib=libc++)
else()
	set(IXRAY_CXX_RUNTIME_NAMES libstdc++.so.6 libgcc_s.so.1)
	set(IXRAY_CXX_STDLIB_FLAG)
endif()

foreach(_cxx_runtime IN LISTS IXRAY_CXX_RUNTIME_NAMES)
	execute_process(
		COMMAND ${CMAKE_CXX_COMPILER} ${IXRAY_CXX_STDLIB_FLAG} -print-file-name=${_cxx_runtime}
		OUTPUT_VARIABLE _cxx_runtime_path
		OUTPUT_STRIP_TRAILING_WHITESPACE
	)
	if (IS_ABSOLUTE "${_cxx_runtime_path}" AND EXISTS "${_cxx_runtime_path}")
		ixray_runtime_lib("${_cxx_runtime_path}" ${_cxx_runtime})
	else()
		message(WARNING "${_cxx_runtime} not found by ${CMAKE_CXX_COMPILER}; it is not copied to runtime-libs")
	endif()
endforeach()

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

if (TARGET TBB::tbb)
	ixray_runtime_lib("$<TARGET_FILE:TBB::tbb>" "$<TARGET_SONAME_FILE_NAME:TBB::tbb>")
endif()

if (TARGET libluajit)
	add_dependencies(ixray_runtime_libs libluajit)
	ixray_runtime_lib("$<TARGET_FILE:libluajit>" "$<TARGET_SONAME_FILE_NAME:libluajit>")
endif()

if (DXVK_D3D11)
	get_filename_component(_dxvk_lib_dir "${DXVK_D3D11}" DIRECTORY)
	foreach(_dxvk_lib libdxvk_d3d11.so.0 libdxvk_dxgi.so.0)
		ixray_runtime_lib("${_dxvk_lib_dir}/${_dxvk_lib}" ${_dxvk_lib})
	endforeach()
endif()

if (STEAMWORKS_LIBRARY AND EXISTS "${STEAMWORKS_LIBRARY}")
	ixray_runtime_lib("${STEAMWORKS_LIBRARY}" libsteam_api.so)
endif()

foreach(_runtime_user xrEngine xrCompress)
	if (TARGET ${_runtime_user})
		add_dependencies(${_runtime_user} ixray_runtime_libs)
	endif()
endforeach()
