#include "StdAfx.h"
#include "UIGameFreeMP.h"
#include "game_cl_freemp.h"

#include "../xrEngine/xr_input.h"
#include "../xrEngine/xr_level_controller.h"

#include "../xrUI/Widgets/UIStatic.h"
#include "../xrUI/UIXmlInit.h"

#include "Actor.h"
#include "Level.h"

bool g_cl_draw_mp_statistic = false;

CUIGameFMP::CUIGameFMP()
{
	m_game = nullptr;
}

CUIGameFMP::~CUIGameFMP()
{
}

void CUIGameFMP::Init(int stage)
{
	CUIXml uiXml;
	uiXml.Load(CONFIG_PATH, UI_PATH, "ui_game_fmp.xml");

	if (stage == 0)
	{
		//shared
		m_stats = new CUIStatic();
		m_stats->SetAutoDelete(true);

		inherited::Init(stage);

		CUIXmlInit::InitWindow(uiXml, "global", 0, m_window);
		CUIXmlInit::InitStatic(uiXml, "stats", 0, m_stats);
		m_stats->Show(false);
	}
	else if (stage == 1)
	{
		//unique

	}
	else if (stage == 2)
	{
		//after
		inherited::Init(stage);
		m_window->AttachChild(m_stats);
	}
}

void CUIGameFMP::SetClGame(game_cl_GameState* g)
{
	inherited::SetClGame(g);
	m_game = g->cast_game_cl_freemp();
	R_ASSERT(m_game);
}

bool CUIGameFMP::IR_UIOnKeyboardPress(int dik)
{
	if (inherited::IR_UIOnKeyboardPress(dik)) return true;
	if (Device.Paused()) return false;

	CObject* current_entity = Level().CurrentEntity();

	CInventoryOwner* pInvOwner = current_entity != nullptr ? current_entity->cast_inventory_owner() : nullptr;
	if (!pInvOwner)			return false;

	CEntityAlive* EA = current_entity != nullptr ? current_entity->cast_entity_alive() : nullptr;
	if (!EA || !EA->g_Alive())	return false;

	CActor* pActor = pInvOwner != nullptr ? pInvOwner->cast_actor() : nullptr;
	if (!pActor)
		return false;

	if (!pActor->g_Alive())
		return false;

	switch (get_binded_action(dik))
	{
	case kACTIVE_JOBS:
	{
		if (!pActor->pda_disabled())
			ShowPdaMenu();
	} break;
	case kSCORES:
		if (!pActor->pda_disabled() && !TopInputReceiver())
		{
			IsActiveTaskShown = ShowActiveTask();
			return IsActiveTaskShown;
		}
		break;
	case kINVENTORY:
	{
		if (!pActor->inventory_disabled())
			ShowActorMenu();
	} break;
	default:
		break;
	}
	return false;
}

void CUIGameFMP::HideActiveTask()
{
	if (IsActiveTaskShown)
	{
		RemoveCustomStatic("main_task");
		RemoveCustomStatic("secondary_task");
		IsActiveTaskShown = false;
	}
}

void CUIGameFMP::HideShownDialogs()
{
	HideActiveTask();
	inherited::HideShownDialogs();
}

void _BCL CUIGameFMP::OnFrame()
{
	inherited::OnFrame();

	if (IsActiveTaskShown)
	{
		const int PrimaryKey = get_action_dik(kSCORES, 0);
		const int SecondaryKey = get_action_dik(kSCORES, 1);
		const bool IsScoresHeld = (PrimaryKey != 0 && pInput->iGetAsyncKeyState(PrimaryKey)) ||
			(SecondaryKey != 0 && pInput->iGetAsyncKeyState(SecondaryKey));
		auto* Entity = Level().CurrentEntity();
		const auto* CurrentActor = Entity ? Entity->cast_actor() : nullptr;
		if (!IsScoresHeld || Device.Paused() || TopInputReceiver() ||
			!CurrentActor || !CurrentActor->g_Alive() || CurrentActor->pda_disabled())
		{
			HideActiveTask();
		}
	}

	if (g_cl_draw_mp_statistic && Level().game && Level().game->local_player)
	{
		IClientStatistic& stats = Level().GetStatistic();

		string1024 outstr;
		if (UseDirectPlay())
		{
			xr_sprintf(
				outstr,
				"ping: %u/%u\\n"
				"in/out: %.1f/%.2f KB/s\\n"
				"packets dropped: %u\\n"
				"packets retried: %u\\n",
			
				Level().game->local_player->ping,
				
				stats.getPing(),
				stats.getReceivedPerSec() / 1000.0f,
				stats.getSendedPerSec() / 1000.0f,
				stats.getDroppedCount(),
				stats.getRetriedCount()
			);
		}
		else
		{
			xr_sprintf(
				outstr,
				"ping: %u/%u\\n"
				"in/out: %.1f/%.2f KB/s\\n"
				"packets in/out: %.0f/%.0f\\n"
				"quality local: %.2f\\n"
				"quality remote: %.2f\\n",

				Level().game->local_player->ping,

				stats.getPing(),
				stats.getReceivedPerSec() / 1000.0f,
				stats.getSendedPerSec() / 1000.0f,
				stats.getPacketsInPerSec(),
				stats.getPacketsOutPerSec(),
				stats.getQualityLocal(),
				stats.getQualityRemote()
			);
		}

		m_stats->SetTextST(outstr);
		m_stats->Show(true);
	}
	else if (m_stats->IsShown())
	{
		m_stats->SetTextST("");
		m_stats->Show(false);
	}
}
