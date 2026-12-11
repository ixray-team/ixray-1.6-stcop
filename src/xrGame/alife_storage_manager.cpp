////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_storage_manager.cpp
//	Created 	: 25.12.2002
//  Modified 	: 12.05.2004
//	Author		: Dmitriy Iassenev
//	Description : ALife Simulator storage manager
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "alife_storage_manager.h"
#include "alife_simulator_header.h"
#include "alife_time_manager.h"
#include "alife_spawn_registry.h"
#include "alife_object_registry.h"
#include "alife_graph_registry.h"
#include "alife_group_registry.h"
#include "alife_registry_container.h"
#include "xrServer.h"
#include "Level.h"
#include "../xrEngine/x_ray.h"
#include "saved_game_wrapper.h"
#include "../xrEngine/IGame_Persistent.h"
#include "autosave_manager.h"
#include "../xrEngine/string_table.h"

#include <chrono>
#include <filesystem>
#include <fstream>

XRCORE_API string_path g_bug_report_file;
extern bool valid_saved_game_name(const char* FileName);

using namespace ALife;

namespace
{
bool WriteGameSave(const char* FileName, u32 SourceSize, const void* Data, u32 DataSize)
{
	namespace fs = std::filesystem;
	const fs::path Destination(Platform::ANSI_TO_TCHAR_U8(Platform::ValidPath(FileName)));
	std::error_code Error;
	fs::create_directories(Destination.parent_path(), Error);
	if (Error)
	{
		Msg("! Cannot create save directory for '%s': %s", FileName, Error.message().c_str());
		return false;
	}

	// Exclusive creation keeps a concurrent writer or an abandoned temporary save intact.
	const auto Stamp = std::chrono::steady_clock::now().time_since_epoch().count();
	const fs::path Temporary = Destination.parent_path() / ("ixray-saving-" + std::to_string(Stamp) + ".tmp");
	std::ofstream Writer(Temporary, std::ios::binary | std::ios::noreplace);
	if (!Writer.is_open())
	{
		Msg("! Cannot open temporary save for '%s'", FileName);
		return false;
	}

	const u32 Header[] = {u32(-1), ALIFE_VERSION, SourceSize};
	Writer.write(reinterpret_cast<const char*>(Header), sizeof(Header));
	Writer.write(static_cast<const char*>(Data), DataSize);
	Writer.flush();
	Writer.close();
	if (Writer)
	{
		// Standard filesystem rename replaces the destination atomically on the same filesystem.
		fs::rename(Temporary, Destination, Error);
		if (!Error)
		{
			return true;
		}
		Msg("! Cannot replace save '%s': %s", FileName, Error.message().c_str());
	}
	else
	{
		Msg("! Cannot write save '%s'", FileName);
	}

	fs::remove(Temporary, Error);
	return false;
}
}

CALifeStorageManager::~CALifeStorageManager()
{
}

xr_string CALifeStorageManager::save(const char* save_name_no_check, bool update_name)
{
	clear_last_written_save();
	const auto* SavesPath = FS.get_path("$game_saves$");
	string_path SaveName = {};
	const auto NameLimit = sizeof(SaveName) - 5 - xr_strlen(IXRAY_DEF_SAVE_EXTENSION);
	const auto DirectoryLength = xr_strlen(SavesPath->m_Path);
	if (DirectoryLength >= NameLimit)
	{
		Log("! Save directory leaves no space for a save name");
		return {};
	}
	if (save_name_no_check)
	{
		strncpy_s(SaveName, sizeof(SaveName), save_name_no_check, NameLimit - DirectoryLength);
	}

	string_path PreviousName;
	xr_strcpy(PreviousName, m_save_name);
	if (SaveName[0])
	{
		if (!valid_saved_game_name(SaveName))
		{
			Msg("! Save failed: invalid file name - %s", SaveName);
			return {};
		}
		xr_strconcat(m_save_name, SaveName, IXRAY_DEF_SAVE_EXTENSION);
	}
	else if (!m_save_name[0])
	{
		Log("! There is no file name specified!");
		return {};
	}

	string_path SaveFile;
	xr_strcpy(SaveFile, m_save_name);
	string_path FullPath;
	FS.update_path(FullPath, "$game_saves$", SaveFile);
	xr_strlwr(FullPath);
	// To get the savegame fname to make our own custom save state
	luabind::functor<void> funct1;
	if (ai().script_engine().functor("alife_storage_manager.CALifeStorageManager_before_save", funct1))
	{
		funct1((const char*)SaveFile);
	}

	u32 source_count;
	u32 dest_count;
	void* dest_data;
	{
		CMemoryWriter stream;
		header().save(stream);
		{
			stream.open_chunk(MARSHAL_CHUNK_DATA);
			stream.w_u32(marshal_save_data.size());
			stream.w(marshal_save_data.data(), marshal_save_data.size());
			stream.close_chunk();
		}
		time_manager().save(stream);
		spawns().save(stream);
		objects().save(stream);
		SaveSmartSquads(stream);
		registry().save(stream);

		source_count = stream.tell();
		void* source_data = stream.pointer();
		dest_count = rtc_csize(source_count);
		dest_data = xr_malloc(dest_count);
		dest_count = (u32)rtc_compress(dest_data, dest_count, source_data, source_count);
	}

	const bool Written = WriteGameSave(FullPath, source_count, dest_data, dest_count);
	xr_free(dest_data);
	if (!Written)
	{
		xr_strcpy(m_save_name, PreviousName);
		return {};
	}

	// Update the virtual filesystem before any save-complete callback or immediate load.
	FS.rescan_path(SavesPath->m_Path, false, false);
	xr_strcpy(m_save_name, SaveFile);
#ifdef DEBUG
	Msg("* Game %s is successfully saved to file '%s' (%d bytes compressed to %d)", SaveFile, FullPath, source_count, dest_count + 4);
#else
	Msg("* Game %s is successfully saved to file '%s'", SaveFile, FullPath);
#endif

	luabind::functor<void> AfterSave;
	if (ai().script_engine().functor("alife_storage_manager.CALifeStorageManager_after_save", AfterSave))
	{
		AfterSave((const char*)SaveFile);
	}

	if (!update_name)
	{
		xr_strcpy(m_save_name, PreviousName);
	}
	m_last_written_save.assign(SaveFile, xr_strlen(SaveFile) - xr_strlen(IXRAY_DEF_SAVE_EXTENSION));
	return m_last_written_save;
}

void CALifeStorageManager::load(void* buffer, const u32& buffer_size, const char* file_name)
{
	clear_last_written_save();
	IReader source(buffer, buffer_size);
	header().load(source);
	
	if (auto MarshalChunk = source.open_chunk(MARSHAL_CHUNK_DATA); MarshalChunk)
	{
		marshal_save_data.resize(MarshalChunk->r_u32());
		std::memcpy(marshal_save_data.data(), MarshalChunk->pointer(), marshal_save_data.size());
	}
	
	// So we can get the fname to make our own custom save states
	luabind::functor<void> funct;
	ai().script_engine().functor("alife_storage_manager.CALifeStorageManager_load", funct);
	if (funct)
	{
		funct(file_name);
	}

	time_manager().load(source);
	spawns().load(source, file_name);
	graph().on_load();
	objects().load(source);
	LoadSmartSquads(source);

	VERIFY(can_register_objects());
	can_register_objects(false);
	CALifeObjectRegistry::OBJECT_REGISTRY::iterator	B = objects().objects().begin();
	CALifeObjectRegistry::OBJECT_REGISTRY::iterator	E = objects().objects().end();
	CALifeObjectRegistry::OBJECT_REGISTRY::iterator	I;
	for (I = B; I != E; ++I) {
		ALife::_OBJECT_ID id = (*I).second->ID;
		(*I).second->ID = server().PerformIDgen(id);
		VERIFY(id == (*I).second->ID);
		register_object((*I).second, false);
	}

	registry().load(source);

	can_register_objects(true);

	for (I = B; I != E; ++I)
		(*I).second->on_register();

	if (!g_pGameLevel)
		return;

	Level().autosave_manager().on_game_loaded();
}

bool CALifeStorageManager::load(const char* save_name_no_check)
{
	const char* game_saves_path		= FS.get_path("$game_saves$")->m_Path;

	string_path					save_name;
	strncpy_s					(save_name, sizeof(save_name), save_name_no_check, sizeof(save_name)-5-xr_strlen(IXRAY_DEF_SAVE_EXTENSION)-xr_strlen(game_saves_path));

	CTimer timer;
	timer.Start();

	string_path					saveBackup;
	xr_strcpy					(saveBackup,m_save_name);
	if (!save_name[0]) {
		if (!xr_strlen(m_save_name))
		{
			Log("There is no file name specified!");
			return false;
		}
	}
	else
	{
		xr_strconcat(m_save_name, save_name, IXRAY_DEF_SAVE_EXTENSION);
	}

	string_path file_name;
	FS.update_path(file_name, "$game_saves$", m_save_name);

	xr_strcpy(g_bug_report_file, file_name);

    IReader* stream = FS.r_open(file_name);
    if (!stream)
    {
        Msg("* Cannot open saved game %s", file_name);
        xr_strcpy(m_save_name, saveBackup);
        return false;
    }

	constexpr const char* mismatch = "Saved game version mismatch or saved game is corrupted";
	const bool gameSaveIsValid = CSavedGameWrapper::valid_saved_game(*stream);
	VERIFY3(gameSaveIsValid, mismatch, file_name);

	if (!gameSaveIsValid)
	{
		Msg("! %s [%s]", mismatch, file_name);

		xr_strcpy(m_save_name, saveBackup);
		return false;
	}

	string512					temp;
	xr_strconcat(temp, g_pStringTable->translate("st_loading_saved_game").c_str(), " \"", save_name, IXRAY_DEF_SAVE_EXTENSION, "\"");
	g_pGamePersistent->SetLoadStageTitle(temp);
	g_pGamePersistent->LoadTitle();

	unload();
	reload(m_section);

	u32 source_count = stream->r_u32();
	void* source_data = xr_malloc(source_count);
	rtc_decompress(source_data, source_count, stream->pointer(), stream->length() - 3 * sizeof(u32));
	FS.r_close(stream);
	load(source_data, source_count, file_name);
	xr_free(source_data);

	groups().on_after_game_load();

	VERIFY(graph().actor());

	Msg("* Game %s is successfully loaded from file '%s' (%.3fs)", save_name, file_name, timer.GetElapsed_sec());

	return true;
}

xr_string CALifeStorageManager::save(NET_Packet& net_packet)
{
	prepare_objects_for_save();

	shared_str game_name;
	net_packet.r_stringZ(game_name);
	return save(*game_name, !!net_packet.r_u8());
}

void CALifeStorageManager::prepare_objects_for_save()
{
	Level().ClientSend();
	Level().ClientSave();
}
