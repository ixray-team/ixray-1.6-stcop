function(add_runtime_file Source)
    if(ARGC GREATER 1)
        set(FileName "${ARGV1}")
    else()
        cmake_path(GET Source FILENAME FileName)
    endif()

    cmake_path(APPEND IXRAY_OUTPUT "${FileName}" OUTPUT_VARIABLE Destination)
    add_custom_command(
        OUTPUT "${Destination}"
        COMMAND ${CMAKE_COMMAND} -E make_directory "${IXRAY_OUTPUT}"
        COMMAND ${CMAKE_COMMAND} -E copy_if_different "${Source}" "${Destination}"
        DEPENDS "${Source}"
        VERBATIM
    )
    set_property(DIRECTORY APPEND PROPERTY IXRAY_RUNTIME_FILES "${Destination}")
endfunction()

function(add_imported_lib name include_dir lib_path dll_paths)
    add_library(${name} INTERFACE IMPORTED)
    set_target_properties(${name} PROPERTIES
        INTERFACE_INCLUDE_DIRECTORIES "${include_dir}"
        INTERFACE_LINK_LIBRARIES "${lib_path}"
    )

    foreach(dll_file IN LISTS dll_paths)
        if(EXISTS "${dll_file}")
            add_runtime_file("${dll_file}")
        endif()
    endforeach()

    add_dependencies(${name} copy_all_dlls)
endfunction()

function(target_copy_dependency TARGET_NAME FILE_PATH)
    if(WIN32)
        add_custom_command(TARGET ${TARGET_NAME} POST_BUILD
            COMMAND ${CMAKE_COMMAND} -E copy_if_different
                    ${FILE_PATH}
                    ${IXRAY_OUTPUT}
        )
    else()
        get_filename_component(FILE_NAME ${FILE_PATH} NAME)
    
        add_custom_command(TARGET ${TARGET_NAME} POST_BUILD
            COMMAND ${CMAKE_COMMAND} -E echo "Copying ${FILE_NAME}"
            COMMAND ${CMAKE_COMMAND} -E copy_if_different 
                ${FILE_PATH} 
                $<TARGET_FILE_DIR:${TARGET_NAME}>/${FILE_NAME}
            COMMENT "Copying ${FILE_NAME} to output directory"
        )
    endif()
endfunction()

function(download_single_header url filename)
    set(full_path "${EXTERNAL_INCLUDE_DIR}${filename}")
    
    if(NOT EXISTS "${full_path}")
        message(STATUS "Downloading ${filename}...")
        
        file(DOWNLOAD 
            "${url}" 
            "${full_path}"
            TLS_VERIFY ON
            STATUS download_status
            TIMEOUT 60
        )
        
        list(GET download_status 0 status_code)
        if(NOT status_code EQUAL 0)
            message(WARNING "Failed to download ${filename}")
        else()
            message(STATUS "Successfully downloaded ${filename}")
        endif()
    endif()
endfunction()

find_package(PkgConfig QUIET)

# Общая функция для скачивания и распаковки SDK
function(download_and_extract_sdk url zip_file out_dir)
	if(NOT EXISTS "${zip_file}")
		message(STATUS "Downloading ${url} ...")
		file(DOWNLOAD
			"${url}"
			"${zip_file}"
			SHOW_PROGRESS
		)

		file(MAKE_DIRECTORY "${out_dir}")

		execute_process(
			COMMAND ${CMAKE_COMMAND} -E tar -xzf "${zip_file}"
			WORKING_DIRECTORY "${out_dir}"
		)
	endif()
endfunction()

# Папка с зависимостями
set(DEP_DIR ${CMAKE_BINARY_DIR}/dep)