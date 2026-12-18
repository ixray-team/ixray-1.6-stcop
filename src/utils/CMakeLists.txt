# Solution folders
set(IXRAY_FOLDER_UTILS FOLDER "Utils")

# Compressor
if(IXRAY_USE_COMPRESSOR OR IXRAY_UTILS)
    add_subdirectory("xrCompress")
    set_target_properties(xrCompress PROPERTIES ${IXRAY_FOLDER_UTILS})
endif()

# Engine Utils
if(IXRAY_UTILS AND NOT IXRAY_COMPRESSOR_ONLY)
    add_subdirectory("xrDXT")
    add_subdirectory("xrLevelBuilder")
    add_subdirectory("xrSE_Factory")
    add_subdirectory("TextureCloner")
    add_subdirectory("xrCformConvert")

    if(IXRAY_MP)
        add_subdirectory("mp_balancer")
        add_subdirectory("mp_configs_verifyer")
        add_subdirectory("mp_screenshots_info")
        add_subdirectory("mp_gpprof_server")
        if (IXRAY_MP_SQL)
            add_subdirectory("SQLGen")
        endif()
    endif()
else()
    if(IXRAY_EDITORS AND NOT IXRAY_COMPRESSOR_ONLY)
        add_subdirectory("xrSE_Factory")
        add_subdirectory("xrDXT")
    endif()
endif()

# Trace viewer for .ixtrace captures
if(IXRAY_INSIGHTS AND NOT IXRAY_COMPRESSOR_ONLY)
    add_subdirectory("xrInsights")
    set_target_properties(xrInsights PROPERTIES ${IXRAY_FOLDER_UTILS})
endif()

# Setup properties
if(IXRAY_UTILS AND NOT IXRAY_COMPRESSOR_ONLY)
    set_target_properties(xrDXT PROPERTIES ${IXRAY_FOLDER_UTILS})
    set_target_properties(xrSE_Factory PROPERTIES ${IXRAY_FOLDER_UTILS})
    set_target_properties(xrLevelBuilder PROPERTIES ${IXRAY_FOLDER_UTILS})
    set_target_properties(TextureCloner PROPERTIES ${IXRAY_FOLDER_UTILS})
    set_target_properties(xrLevelFilesConverter PROPERTIES ${IXRAY_FOLDER_UTILS})

    if(IXRAY_MP)
        if (IXRAY_MP_SQL)
            set_target_properties(SQL_Gen PROPERTIES ${IXRAY_FOLDER_UTILS})
        endif()
        set_target_properties(mp_balancer PROPERTIES ${IXRAY_FOLDER_UTILS})
        set_target_properties(mp_configs_verifyer PROPERTIES ${IXRAY_FOLDER_UTILS})
        set_target_properties(mp_screenshots_info PROPERTIES ${IXRAY_FOLDER_UTILS})
        set_target_properties(mp_gpprof_server PROPERTIES ${IXRAY_FOLDER_UTILS})
    endif()
endif()
