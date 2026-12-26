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
    if(EXISTS "${full_path}")
        # Failed downloads used to leave empty files or just the NVAPI pragma.
        file(READ "${full_path}" prefix LIMIT 128)
        string(STRIP "${prefix}" prefix)
        if(NOT prefix STREQUAL "" AND NOT prefix STREQUAL "#pragma once")
            return()
        endif()
    endif()

    set(temp_path "${full_path}.part")
    set(source "${url}")
    set(headers "")
    foreach(attempt RANGE 1 3)
        if(attempt GREATER 1)
            execute_process(COMMAND "${CMAKE_COMMAND}" -E sleep 1)
        endif()

        # Use GitHub's contents API if the raw endpoint keeps failing.
        if(attempt EQUAL 3 AND url MATCHES "^https://raw[.]githubusercontent[.]com/([^/]+/[^/]+)/(refs/heads/)?([^/]+)/(.+)$")
            set(source "https://api.github.com/repos/${CMAKE_MATCH_1}/contents/${CMAKE_MATCH_4}?ref=${CMAKE_MATCH_3}")
            set(headers HTTPHEADER "Accept: application/vnd.github.raw+json" HTTPHEADER "User-Agent: IXRay-CMake")
        endif()

        message(STATUS "Downloading ${filename} from ${source} (attempt ${attempt}/3)")
        file(DOWNLOAD "${source}" "${temp_path}"
            ${headers}
            TLS_VERIFY ON
            STATUS download_status
            TIMEOUT 60
        )
        list(GET download_status 0 status_code)
        list(GET download_status 1 reason)
        if(status_code EQUAL 0)
            file(SIZE "${temp_path}" size)
            if(size GREATER 0)
                file(RENAME "${temp_path}" "${full_path}")
                return()
            endif()
            set(reason "empty response")
        endif()

        file(REMOVE "${temp_path}")
        message(STATUS "Download failed: ${reason}")
    endforeach()
    message(FATAL_ERROR "Failed to download ${filename} after 3 attempts. Last URL: ${source} (${reason})")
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