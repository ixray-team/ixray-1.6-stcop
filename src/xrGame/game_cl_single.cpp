#include "StdAfx.h"
#include "pch_script.h"
#include "game_cl_single.h"
#include "UIGameSP.h"
#include "Actor.h"
#include "clsid_game.h"
#include "Level.h"
#include "../xrCore/EngineExternal.h"

using namespace luabind;

ESingleGameDifficulty g_SingleGameDifficulty = egdStalker;

xr_token	difficulty_type_token						[ ]={
	{ "gd_novice",						egdNovice									},
	{ "gd_stalker",						egdStalker									},
	{ "gd_veteran",						egdVeteran									},
	{ "gd_master",						egdMaster									},
	{ 0,							0											}
};

GameDifficultySettings g_GameDifficultySettings;

bool GameDifficultySettings::Contains(ESingleGameDifficulty Difficulty) const
{
	for (u32 Index = 0; Index < Count; ++Index)
	{
		if (Available[Index].id == static_cast<int>(Difficulty))
		{
			return true;
		}
	}
	return false;
}

bool GameDifficultySettings::HasCustomList() const
{
	for (u32 Index = 0; Index < Count; ++Index)
	{
		if (Available[Index].id != difficulty_type_token[Index].id)
		{
			return true;
		}
	}
	return Count != egdCount;
}

bool GameDifficultySettings::CanChange() const
{
	return Count > 1 && AllowChange;
}

void GameDifficultySettings::Apply(ESingleGameDifficulty Difficulty) const
{
	g_SingleGameDifficulty = Difficulty;
	if (g_pGameLevel && Level().game && IsGameTypeSingle())
	{
		Level().game->cast_game_cl_single()->OnDifficultyChanged();
	}
}

void GameDifficultySettings::Set(ESingleGameDifficulty Difficulty) const
{
	if (!Contains(Difficulty) || (g_pGameLevel && (!IsGameTypeSingle() || !AllowChange)))
	{
		Msg("! Game difficulty change rejected");
		return;
	}
	Apply(Difficulty);
}

void GameDifficultySettings::Restore(u32 Id) const
{
	if (Id >= egdCount || !Contains(static_cast<ESingleGameDifficulty>(Id)))
	{
		Msg("! Saved difficulty %u unavailable, using %s", Id, get_token_name(difficulty_type_token, Default));
		Apply(Default);
		return;
	}
	Apply(static_cast<ESingleGameDifficulty>(Id));
}

void GameDifficultySettings::Load()
{
	*this = GameDifficultySettings{};
	constexpr const char* Section = "game_difficulty";
	const auto* Ini = EngineExternal().GetIniFile();
	if (Ini->line_exist(Section, "available"))
	{
		const char* List = Ini->r_string(Section, "available");
		const int Size = List ? _GetItemCount(List) : 0;
		for (int Index = 0; Index < Size; ++Index)
		{
			xr_string Item;
			const char* Name = _GetItem(List, Index, Item);
			const int Id = get_token_id(difficulty_type_token, Name);
			if (Id < 0)
			{
				Msg("! [game_difficulty] Unknown difficulty '%s', using standard list", Name);
				Count = 0;
				break;
			}
			if (!Contains(static_cast<ESingleGameDifficulty>(Id)))
			{
				Available[Count++] = difficulty_type_token[Id];
			}
		}
		if (Size == 0)
		{
			Msg("! [game_difficulty] Empty available list, using standard list");
		}
	}
	if (Count == 0)
	{
		std::copy_n(difficulty_type_token, static_cast<u32>(egdCount), Available);
		Count = egdCount;
	}

	if (!Contains(Default))
	{
		Default = static_cast<ESingleGameDifficulty>(Available[0].id);
	}
	if (Ini->line_exist(Section, "default"))
	{
		const char* Name = Ini->r_string(Section, "default");
		const int Id = Name ? get_token_id(Available, Name) : -1;
		if (Id >= 0)
		{
			Default = static_cast<ESingleGameDifficulty>(Id);
		}
		else
		{
			Msg("! [game_difficulty] Invalid default, using %s", get_token_name(Available, Default));
		}
	}
	const char* Change = READ_IF_EXISTS(Ini, r_string, Section, "allow_change", nullptr);
	if (Change && xr_strlen(Change) <= 5)
	{
		AllowChange = Ini->r_bool(Section, "allow_change");
	}
	g_SingleGameDifficulty = Default;
}

game_cl_Single::game_cl_Single()
{
}

CUIGameCustom* game_cl_Single::createGameUI()
{
	CLASS_ID clsid			= CLSID_GAME_UI_SINGLE;
	CUIGameSP*	pUIGame		= smart_cast<CUIGameSP*> ( NEW_INSTANCE ( clsid ) );
	R_ASSERT				(pUIGame);
	pUIGame->Load			();
	pUIGame->SetClGame		(this);
	pUIGame->Init			(0);
	pUIGame->Init			(1);
	pUIGame->Init			(2);
	return					pUIGame;
}

char*	game_cl_Single::getTeamSection(int Team)
{
	return nullptr;
};

void game_cl_Single::OnDifficultyChanged()
{
	Actor()->OnDifficultyChanged();
}

#include "ai_space.h"
#include "alife_simulator.h"
#include "alife_time_manager.h"

void game_cl_Single::SetGameTimeFactor(const float fTimeFactor)
{
	Level().Server->game->SetGameTimeFactor(fTimeFactor);
}

void game_cl_Single::SetEnvironmentGameTimeFactor		(const float fTimeFactor)
{
	if (ai().get_alife() && ai().alife().initialized())
		Level().Server->game->SetGameTimeFactor(fTimeFactor);
	else
		inherited::SetEnvironmentGameTimeFactor(fTimeFactor);
}

#pragma optimize("s",on)
template<>
void CScriptGameDifficulty::script_register(lua_State *L)
{
	module(L)
		[
			class_<enum_exporter<ESingleGameDifficulty> >("game_difficulty")
			.enum_("game_difficulty")
			[
				value("novice",				int(egdNovice			)),
				value("stalker",			int(egdStalker			)),
				value("veteran",			int(egdVeteran			)),
				value("master",				int(egdMaster			))
			]
		];
}