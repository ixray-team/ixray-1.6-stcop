#pragma once
#include "game_cl_base.h"
#include "../xrScripts/script_export_space.h"

class game_cl_Single final : public game_cl_GameState
{
	using inherited = game_cl_GameState;
public :
										game_cl_Single			();
	virtual		CUIGameCustom*			createGameUI			();
	virtual		char*					getTeamSection			(int Team);
	virtual		bool					IsServerControlHits		()	{return true;};

	virtual		void					SetGameTimeFactor		(const float fTimeFactor);

	virtual		void				SetEnvironmentGameTimeFactor(const float fTimeFactor);

	virtual game_cl_Single* cast_game_cl_single() override { return this; }

	void		OnDifficultyChanged		();
};


// game difficulty
enum ESingleGameDifficulty{
	egdNovice			= 0,
	egdStalker			= 1,
	egdVeteran			= 2,
	egdMaster			= 3,
	egdCount,
	egd_force_u32		= u32(-1)
};

extern ESingleGameDifficulty g_SingleGameDifficulty;
extern xr_token difficulty_type_token[];

class GameDifficultySettings
{
public:
	void Load();
	bool CanChange() const;
	bool HasCustomList() const;
	void Set(ESingleGameDifficulty Difficulty) const;
	void Restore(u32 Id) const;

	xr_token Available[egdCount + 1] = {};
	u32 Count = 0;
	ESingleGameDifficulty Default = egdStalker;

private:
	bool Contains(ESingleGameDifficulty Difficulty) const;
	void Apply(ESingleGameDifficulty Difficulty) const;
	bool AllowChange = true;
};

extern GameDifficultySettings g_GameDifficultySettings;

typedef enum_exporter<ESingleGameDifficulty> CScriptGameDifficulty;