project(xrGame)
set(XGM_SRC_FILES)

# Files import
file(GLOB_RECURSE XGM_SOURCE_ALL_FILES CONFIGURE_DEPENDS
	"*.cpp"
	"*.cxx"
	"*.c"
	"*.h"
	"Vehicles/Car/Tests/*.inl"
	"../xrServerEntities/*.*"
	"../xrGameSpy/gamespy/md5c.c"
)

file(GLOB_RECURSE XGM_SOURCE_AI_PLANNERS
	"*_planner_*.*"
	"planner_*.*"
	"*_planner.*"
	"planner.*"

	"action_*.*"
	"*_action.*"
	"*_action_*.*"
	"action.*"

	"squad_hierarchy_holder.*"
)

file(GLOB_RECURSE XGM_SOURCE_AI_SCRIPT
	"*script*.*"
)

file(GLOB_RECURSE XGM_SOURCE_AI_STALKER_AI_Brains
	"ai_*.*"
	"aimers_*.*"
	"agent_*.*"
	"property*.*"
	"stalker_*.*" 
)

file(GLOB_RECURSE XGM_SOURCE_AI_STALKER_AI_Pathes
	"abstract_location_selector*.*"
	"abstract_path_manager*.*"
	"movement_manager*.*"
	"moving*.*"
	"patrol_*"
	"path_manager_params.h"

)

file(GLOB_RECURSE XGM_SOURCE_AI_STALKER_AI_Controls
	"control_*.*"
	"monster_*.*"
)
 
file(GLOB_RECURSE XGM_SOURCE_AI_FILES
	"ai/*.*"
	"ai_*.*"
)
file(GLOB_RECURSE XGM_SOURCE_SC_FILES
	"smart_cover*.*"
)
file(GLOB_RECURSE XGM_SOURCE_SR_FILES
	"space_restriction*.*"
)
file(GLOB_RECURSE XGM_SOURCE_UI_FILES
	"ui/*.*"
	"ui*.*"
	"UI*.*"
)
file(GLOB_RECURSE XGM_SOURCE_IKAN_FILES
	"ik/*.*"
	"ik_*.*"
	"IK*.*"
)
file(GLOB_RECURSE XGM_SOURCE_ACTOR_FILES
	"Actor*.*"
)
file(GLOB_RECURSE XGM_SOURCE_LEVEL_FILES
	"Level*.*"
	"level*.*"
)
file(GLOB_RECURSE XGM_SOURCE_INV_FILES
	"inventory*.*"
	"Inventory*.*"
)
file(GLOB_RECURSE XGM_SOURCE_CAR_FILES "Vehicles/Car/*.*")
file(GLOB XGM_SOURCE_CAR_TEST_FILES "Vehicles/Car/Tests/*.cpp" "Vehicles/Car/Tests/*.inl")
file(GLOB_RECURSE XGM_SOURCE_HELICOPTER_FILES "Vehicles/Helicopter/*.*")
file(GLOB XGM_SOURCE_ALIFE_FILES
	"../xrServerEntities/alife_*.*"
	"alife_*.*"
)
file(GLOB_RECURSE XGM_SOURCE_SCRIPT_FILES
	"../xrServerEntities/script_*.*"
	"script_*.*"
)
file(GLOB_RECURSE XGM_SOURCE_SERV_FILES
	"../xrServerEntities/xrServer*.*"
	"xrServer*.*"
	"game_*.*"
)
file(GLOB_RECURSE XGM_SOURCE_SERVER_ENTITIES_WRAPPER_FILES
    "../../xrServerEntities/server_entity_wrapper.h"
    "../../xrServerEntities/server_entity_wrapper.cpp"
    "../../xrServerEntities/server_entity_wrapper_inline.h"
)
file(GLOB_RECURSE XGM_SOURCE_STORY_ID_FILES "ScriptsSubsystems/StoryID/*.*")
file(GLOB_RECURSE XGM_SOURCE_CONDLIST_ID_FILES "ScriptsSubsystems/Condlist/*.*")

file(GLOB_RECURSE XGM_SOURCE_AI_STALKER_FILES "ai/stalker/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_TRADER_FILES "ai/trader/*.*")
file(GLOB_RECURSE XGM_SOURCE_CONDLIST_ID_FILES "ScriptsSubsystems/Condlist/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_BASE_FILES "ai/monsters/base_monster/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_GS_FILES "ai/monsters/group_states/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_STATE_FILES "ai/monsters/states/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_BS_FILES "ai/monsters/bloodsucker/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_DOG_FILES "ai/monsters/dog/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_BOAR_FILES "ai/monsters/boar/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_BURER_FILES "ai/monsters/burer/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_CAT_FILES "ai/monsters/cat/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_CHIM_FILES "ai/monsters/chimera/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_CONT_FILES "ai/monsters/controller/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_FLSH_FILES "ai/monsters/flesh/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_FACT_FILES "ai/monsters/fracture/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_POLT_FILES "ai/monsters/poltergeist/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_PDOG_FILES "ai/monsters/pseudodog/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_PGIG_FILES "ai/monsters/pseudogigant/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_RATS_FILES "ai/monsters/rats/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_SNORK_FILES "ai/monsters/snork/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_TUSH_FILES "ai/monsters/tushkano/*.*")
file(GLOB_RECURSE XGM_SOURCE_AI_ZOMB_FILES "ai/monsters/zombie/*.*")
file(GLOB_RECURSE XGM_SOURCE_WPN_FILES "Weapon*.*")

file(GLOB_RECURSE XGM_SOURCE_LEGACY_FILES "Legacy/*.*")

file(GLOB_RECURSE XGM_SOURCE_IMGUI_INGAME_FILES "ImUtils/*.*")
file(GLOB_RECURSE XGM_SOURCE_ANIM_NOTIFY_FILES "AnimNotify/*.*")

# Source groups
source_group("core" FILES ${XGM_SOURCE_ALL_FILES})
source_group("ui" FILES ${XGM_SOURCE_UI_FILES})
#source_group("ai" FILES ${XGM_SOURCE_AI_FILES})
source_group("Vehicles/Car" FILES ${XGM_SOURCE_CAR_FILES})
source_group("Vehicles/Car/Tests" FILES ${XGM_SOURCE_CAR_TEST_FILES})
source_group("Vehicles/Helicopter" FILES ${XGM_SOURCE_HELICOPTER_FILES})
source_group("ai/trader" FILES ${XGM_SOURCE_AI_TRADER_FILES})
source_group("ai/stalker" FILES ${XGM_SOURCE_AI_STALKER_FILES})
source_group("ai/smart_cover" FILES ${XGM_SOURCE_SC_FILES})
source_group("ai/space_restictor" FILES ${XGM_SOURCE_SR_FILES})
source_group("ai/monsters/base" FILES ${XGM_SOURCE_AI_BASE_FILES})
source_group("ai/monsters/base/group_states" FILES ${XGM_SOURCE_AI_GS_FILES})
source_group("ai/monsters/base/states" FILES ${XGM_SOURCE_AI_STATE_FILES})
source_group("ai/monsters/boar" FILES ${XGM_SOURCE_AI_BOAR_FILES})
source_group("ai/monsters/bloodsucker" FILES ${XGM_SOURCE_AI_BS_FILES})
source_group("ai/monsters/dog" FILES ${XGM_SOURCE_AI_DOG_FILES})
source_group("ai/monsters/burer" FILES ${XGM_SOURCE_AI_BURER_FILES})
source_group("ai/monsters/cat" FILES ${XGM_SOURCE_AI_CAT_FILES})
source_group("ai/monsters/chimera" FILES ${XGM_SOURCE_AI_CHIM_FILES})
source_group("ai/monsters/controller" FILES ${XGM_SOURCE_AI_CONT_FILES})
source_group("ai/monsters/flesh" FILES ${XGM_SOURCE_AI_FLSH_FILES})
source_group("ai/monsters/fracture" FILES ${XGM_SOURCE_AI_FACT_FILES})
source_group("ai/monsters/poltergeist" FILES ${XGM_SOURCE_AI_POLT_FILES})
source_group("ai/monsters/pseudodog" FILES ${XGM_SOURCE_AI_PDOG_FILES})
source_group("ai/monsters/pseudogigant" FILES ${XGM_SOURCE_AI_PGIG_FILES})
source_group("ai/monsters/rats" FILES ${XGM_SOURCE_AI_RATS_FILES})
source_group("ai/monsters/snork" FILES ${XGM_SOURCE_AI_SNORK_FILES})
source_group("ai/monsters/tushkano" FILES ${XGM_SOURCE_AI_TUSH_FILES})
source_group("ai/monsters/zombie" FILES ${XGM_SOURCE_AI_ZOMB_FILES})
source_group("alife" FILES ${XGM_SOURCE_ALIFE_FILES})
source_group("client&server" FILES ${XGM_SOURCE_SERV_FILES})
source_group("actor" FILES ${XGM_SOURCE_ACTOR_FILES})
source_group("level" FILES ${XGM_SOURCE_LEVEL_FILES})
source_group("ikan" FILES ${XGM_SOURCE_IKAN_FILES})
source_group("inventory" FILES ${XGM_SOURCE_INV_FILES})
source_group("weapons" FILES ${XGM_SOURCE_WPN_FILES})
source_group("ai/legacy_planner" FILES ${XGM_SOURCE_LEGACY_FILES})
source_group("AnimNotify" FILES ${XGM_SOURCE_ANIM_NOTIFY_FILES})
source_group("scripts/story_id" FILES ${XGM_SOURCE_STORY_ID_FILES})
source_group("scripts/condlist" FILES ${XGM_SOURCE_CONDLIST_ID_FILES})
source_group("scripts/others" FILES ${XGM_SOURCE_SCRIPT_FILES})

source_group("imgui/utils" FILES ${XGM_SOURCE_IMGUI_INGAME_FILES})
source_group("ai/scripting" FILES ${XGM_SOURCE_AI_SCRIPT})

source_group("ai_brains/planners" FILES ${XGM_SOURCE_AI_PLANNERS} )
source_group("ai_brains/stalker/brains" FILES ${XGM_SOURCE_AI_STALKER_AI_Brains} )
source_group("ai_brains/stalker/pathes" FILES ${XGM_SOURCE_AI_STALKER_AI_Pathes})
source_group("ai_brains/monsters" FILES ${XGM_SOURCE_AI_STALKER_AI_Controls} )

# Apply list
list(APPEND XGM_SRC_FILES ${XGM_SOURCE_ALL_FILES})
if (NOT IXRAY_UNIT_TEST)
	list(REMOVE_ITEM XGM_SRC_FILES ${XGM_SOURCE_CAR_TEST_FILES})
endif()

# Remove unused files
list(FILTER XGM_SRC_FILES EXCLUDE REGEX "DynamicHeightMap.*")
list(FILTER XGM_SRC_FILES EXCLUDE REGEX "WeaponMounted.*")
list(FILTER XGM_SRC_FILES EXCLUDE REGEX "LevelFogOfWar.*")
list(FILTER XGM_SRC_FILES EXCLUDE REGEX "ai/monsters/rats/ai_rat_fsm.*")
list(FILTER XGM_SRC_FILES EXCLUDE REGEX "ui/UIRankFraction.*")

# xrGame project
add_library(xrGame SHARED ${XGM_SRC_FILES})

# XREFLECT Lua bindings
ixray_reflect_lua(xrGame xrGame PCH "StdAfx.h" SOURCES ${XGM_SRC_FILES})

if (IXRAY_UNITYBUILD)
	set_target_properties(xrGame PROPERTIES UNITY_BUILD ON UNITY_BUILD_BATCH_SIZE ${IXRAY_BUILD_BATCH_SIZE})
	set_source_files_properties(../xrServerEntities/script_engine_export.cpp PROPERTIES SKIP_UNITY_BUILD_INCLUSION ON)
	set_source_files_properties(CActorAuraPostEffectsBalancer.cpp PROPERTIES SKIP_UNITY_BUILD_INCLUSION ON)
	set_source_files_properties(ImUtils/Viewer/ViewerRenderer.cpp PROPERTIES SKIP_UNITY_BUILD_INCLUSION ON)
	set_source_files_properties(${XGM_SOURCE_CAR_TEST_FILES} PROPERTIES SKIP_UNITY_BUILD_INCLUSION ON)
endif()
if(MSVC)
    target_compile_options(xrGame PRIVATE /bigobj)
endif()

if (WIN32 AND IXRAY_UNITYBUILD AND IXRAY_CROSS_COMPILATION)
	target_precompile_headers(xrGame PUBLIC "stdafx.h")
	target_include_directories(xrGame PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}/src/xrGame")
	target_compile_options(xrGame PRIVATE "$<$<COMPILE_LANGUAGE:CXX>:/FI${CMAKE_CURRENT_SOURCE_DIR}/stdafx.h>")
endif()

# Include directories
target_include_directories(xrGame PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}")
target_include_directories(xrGame PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}/../xrServerEntities/")
target_include_directories(xrGame PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}/ui/")
target_include_directories(xrGame PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}/../xrPhysics/")
target_include_directories(xrGame PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}/../xrPhysics/ODE/")
target_include_directories(xrGame PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}/../xrUI/")
target_include_directories(xrGame PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}/../xrScripts/")
target_include_directories(xrGame PUBLIC "${IXRAY_SDK_INC}")

# Project defines
target_compile_definitions(xrGame PRIVATE _USRDLL)
target_compile_definitions(xrGame PRIVATE XRGAME_EXPORTS)
target_compile_definitions(xrGame PRIVATE dSINGLE)
if(IXRAY_PHYSICS_BACKEND STREQUAL "Box3D")
    target_compile_definitions(xrGame PRIVATE IXRAY_PHYSICS_BOX3D)
endif()

target_compile_definitions(xrGame PRIVATE "$<$<CONFIG:Debug>:DEBUG>")

# Linker list
target_link_libraries(xrGame PUBLIC xrEngineCore)
target_link_libraries(xrGame PUBLIC xrPhysics)
target_link_libraries(xrGame PUBLIC xrScripts)
target_link_libraries(xrGame PUBLIC xrUI)
target_link_libraries(xrGame PUBLIC luabind)
target_link_libraries(xrGame PUBLIC IKAN)

if (IXRAY_MP)
	target_link_libraries(xrGame PUBLIC crypto)

	if (WIN32)
		target_link_libraries(xrGame PRIVATE "shlwapi.lib")
	endif()
endif()

# Reuse the game precompiled header across native MSVC unity batches.
if (IXRAY_UNITYBUILD AND CMAKE_CXX_COMPILER_ID STREQUAL "MSVC" AND NOT IXRAY_CROSS_COMPILATION)
	target_precompile_headers(xrGame PRIVATE
		"$<$<COMPILE_LANGUAGE:CXX>:${CMAKE_CURRENT_SOURCE_DIR}/StdAfx.h>"
		"$<$<COMPILE_LANGUAGE:CXX>:${CMAKE_CURRENT_SOURCE_DIR}/xrServer.h>"
	)
else()
	set_target_properties(xrGame PROPERTIES DISABLE_PRECOMPILE_HEADERS ON)
endif()

if (WIN32)
	target_link_libraries(xrGame PRIVATE WindowsSDK::DBGHELP)
endif()

if (NOT IXRAY_UNITYBUILD AND WIN32)
	set_target_properties(xrGame PROPERTIES COMPILE_FLAGS "/Yustdafx.h")
	set_source_files_properties(stdafx.cpp PROPERTIES COMPILE_FLAGS "/Ycstdafx.h")
	target_precompile_headers(xrGame PUBLIC "stdafx.h")

	file(GLOB_RECURSE GAME_SOURCE_ALL_C_FILES "*.c" "../xrGameSpy/gamespy/md5c.c")
	set_source_files_properties(${GAME_SOURCE_ALL_C_FILES} PROPERTIES SKIP_PRECOMPILE_HEADERS ON)
endif()

file(GLOB_RECURSE GAME_SOURCE_PCH_FILES "stdafx.*")
source_group("pch" FILES ${GAME_SOURCE_PCH_FILES})

# RedImage
if(IXRAY_MP)
	target_link_libraries(xrGame PUBLIC RedImage::RedImage)
endif()

if (IXRAY_UNITYBUILD)
	ixray_split_compile_for_msvc(xrGame)
endif()
