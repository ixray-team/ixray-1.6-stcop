#include "StdAfx.h"
#include "pch_script.h"
#include "trade.h"
#include "ScriptsSubsystems/Compability/LostAlphaLuaLayer.h"
#include "Actor.h"
#include "ai/stalker/ai_stalker.h"
#include "ai/trader/ai_trader.h"
#include "Artefact.h"
#include "Inventory.h"
#include "InventoryBox.h"
#include "xrMessages.h"
#include "character_info.h"
#include "relation_registry.h"
#include "Level.h"
#include "script_game_object.h"
#include "game_object_space.h"
#include "trade_parameters.h"
#include "../xrScripts/script_callback_ex.h"

bool CTrade::CanTrade()
{
	CEntity* pEntity;

	g_SpatialSpace->q_sphere(m_nearest, 0, ESPATIAL_TYPE::STALKER_ALIVE, pThis.base->Position(), 2.f);
	if (!m_nearest.empty())
	{
		for (ISpatialShared& SS : m_nearest)
		{
			ISpatial* S = SS.get();
			if (!S) continue;
			CObject* object = S->dcast_CObject();
			if (!object || object->getDestroy()) continue;
			// Может ли объект торговать
			pEntity = object->cast_entity();
			if (pEntity && !pEntity->g_Alive())
			{
				return false;
			}

			if (SetPartner(pEntity))
			{
				break;
			}
		}
	}

	if (pPartner.base == nullptr)
	{
		return false;
	}

	// Объект рядом
	float dist = pPartner.base->Position().distance_to(pThis.base->Position());
	if (dist < 0.5f || dist > 4.5f)
	{
		RemovePartner();
		return false;
	}

	// Объект смотрит на меня
	float yaw, pitch;
	float yaw2, pitch2;

	pThis.base->Direction().getHP(yaw, pitch);
	pPartner.base->Direction().getHP(yaw2, pitch2);
	yaw = angle_normalize(yaw);
	yaw2 = angle_normalize(yaw2);

	float Res = rad2deg(std::abs(yaw - yaw2) < PI ? std::abs(yaw - yaw2) :
		PI_MUL_2 - std::abs(yaw - yaw2));
	if (Res < 165.f || Res > 195.f)
	{
		RemovePartner();
		return false;
	}

	return true;
}

void CTrade::TransferItem(CInventoryItem* pItem, bool bBuying, bool bFree)
{
	// сумма сделки учитывая ценовой коэффициент
	// актер цену не говорит никогда, все делают за него
	u32 dwTransferMoney = GetItemPrice(pItem, bBuying, bFree);

	if (bBuying)
	{
		pPartner.inv_owner->on_before_sell(pItem);
		pThis.inv_owner->on_before_buy(pItem);
	}
	else
	{
		pThis.inv_owner->on_before_sell(pItem);
		pPartner.inv_owner->on_before_buy(pItem);
	}

	CGameObject* O1 = pPartner.inv_owner->cast_game_object();
	CGameObject* O2 = pThis.inv_owner->cast_game_object();

	if (!bBuying)
	{
		swap(O1, O2);
	}
	if (!bBuying)
	{
		IVERIFY(O2->cast_actor());
		if (O1->ID() != pItem->parent_id())
		{
			auto ObjParent = Level().Objects.net_Find(pItem->parent_id());
			if (IVERIFY(ObjParent))
			{
				auto Casted = ObjParent->cast_game_object();
				if (IVERIFY(Casted))
				{
					O1 = Casted;
				}
			}
		}
	} else
	{
		IVERIFY(O1->cast_actor());
		auto CastedInv = O2->cast_inventory_owner();
		if (IVERIFY(CastedInv))
		{
			auto Inv = CastedInv->inventory();
			if (Inv.GetTraderExternalStorageMode())
			{
				O2 = Inv.FindSuitableStorage(pItem->m_section_id);
			}
		}
	}

	NET_Packet P;
	O1->u_EventGen(P, GE_TRADE_SELL, O1->ID());
	P << pItem->object().ID();
	O1->u_EventSend(P);

	if (bBuying)
	{
		pPartner.inv_owner->set_money(pPartner.inv_owner->get_money() + dwTransferMoney, false);
	}
	else
	{
		pThis.inv_owner->set_money(pThis.inv_owner->get_money() + dwTransferMoney, false);
	}

	// взять у партнера
	O2->u_EventGen(P, GE_TRADE_BUY, O2->ID());
	P << pItem->object().ID();
	O2->u_EventSend(P);

	if (bBuying)
	{
		pThis.inv_owner->set_money(pThis.inv_owner->get_money() - dwTransferMoney, false);
	}
	else
	{
		pPartner.inv_owner->set_money(pPartner.inv_owner->get_money() - dwTransferMoney, false);
	}


	if (pThis.type == TT_TRADER && bBuying)
	{
		if (CArtefact* pArtefact = pItem->cast_artefact())
		{
			CAI_Trader* pTrader = pThis.base->cast_trader();
			m_bNeedToUpdateArtefactTasks |= pTrader->BuyArtefact(pArtefact);
		}
	}

	if ((pPartner.type == TT_ACTOR) || (pThis.type == TT_ACTOR))
	{
		bool bDir = (pThis.type != TT_ACTOR) && bBuying;
		Actor()->callback(GameObject::eTradeSellBuyItem)(pItem->object().lua_game_object(), bDir, dwTransferMoney);
	}
}

CInventory& CTrade::GetTradeInv(SInventoryOwner owner)
{
	R_ASSERT(TT_NONE != owner.type);

	//return ((TT_TRADER == owner.type) ? (*owner.inv_owner->m_trade_storage) : (owner.inv_owner->inventory()));
	return owner.inv_owner->inventory();
}

CTrade*	CTrade::GetPartnerTrade()
{
	return pPartner.inv_owner->GetTrade();
}
CInventory*	CTrade::GetPartnerInventory()
{
	return &GetTradeInv(pPartner);
}

CInventoryOwner* CTrade::GetPartner()
{
	return pPartner.inv_owner;
}

u32	CTrade::GetItemPrice(PIItem pItem, bool b_buying, bool b_free)
{
	if (b_free)
		return 0;

	CArtefact* pArtefact = pItem->cast_artefact();

	// computing base_cost
	float base_cost = 0.0f;
	if (pArtefact != nullptr && (pThis.type == TT_ACTOR) && (pPartner.type == TT_TRADER))
	{
		CAI_Trader* pTrader = pPartner.inv_owner->cast_trader();
		VERIFY(pTrader);
		base_cost = (float)pTrader->ArtefactPrice(pArtefact);
	}
	else
	{
		base_cost = (float)pItem->Cost();
	}

	// computing condition factor
	// for "dead" weapon we use 10% from base cost, for "good" weapon we use full base cost
	float condition_factor = powf(pItem->GetCondition() * 0.9f + .1f, 0.75f);

	// computing relation factor
	float relation_factor = 0.0f;

	s32 attitude = RELATION_REGISTRY().GetAttitude(pThis.inv_owner, pPartner.inv_owner);

	if (-type_max(s32) != attitude)
	{
		relation_factor = float(attitude + 1000.f) / 2000.f;
	}

	clamp(relation_factor, 0.0f, 1.0f);

	bool buying = true;
	bool is_actor = (pThis.type == TT_ACTOR) || (pPartner.type == TT_ACTOR);

	if (is_actor)
	{
		buying = b_buying;
	}

	// computing action factor
	const CTradeFactors* p_trade_factors = nullptr;

	if (buying)
	{
		if (!pThis.inv_owner->trade_parameters().enabled(CTradeParameters::action_buy(0), pItem->object().cNameSect()))
		{
			return 0;
		}

		p_trade_factors = &pThis.inv_owner->trade_parameters().factors(CTradeParameters::action_buy(0), pItem->object().cNameSect());
	}
	else
	{
		if (!pThis.inv_owner->trade_parameters().enabled(CTradeParameters::action_sell(0), pItem->object().cNameSect()))
		{
			return 0;
		}

		p_trade_factors = &pThis.inv_owner->trade_parameters().factors(CTradeParameters::action_sell(0), pItem->object().cNameSect());
	}
	const CTradeFactors& trade_factors = *p_trade_factors;

	float action_factor = 0.0f;

	if (trade_factors.friend_factor() <= trade_factors.enemy_factor())
	{
		action_factor = trade_factors.friend_factor() + (trade_factors.enemy_factor() - trade_factors.friend_factor()) * (1.f - relation_factor);
	}
	else
	{
		action_factor = trade_factors.enemy_factor() + (trade_factors.friend_factor() - trade_factors.enemy_factor()) * relation_factor;
	}

	clamp(action_factor, std::min(trade_factors.enemy_factor(), trade_factors.friend_factor()), std::max(trade_factors.enemy_factor(), trade_factors.friend_factor()));

	if (action_factor == 0.0f)
	{
		return 0;
	}

	// computing deficit_factor
	float deficit_factor = 1.f;

	// total price calculation
	float actor_factor = 1.0f;
	if (is_actor)
	{
		actor_factor = LostAlpha::PriceFactor();
		if (b_buying && actor_factor > 0.0f)
		{
			actor_factor = 1.0f / actor_factor;
		}
	}

	u32	result = iFloor(base_cost * condition_factor * action_factor * deficit_factor * actor_factor);
	// use some script discounts
	luabind::functor<float>	func;

	if (b_buying)
	{
		ai().script_engine().functor("trade_manager.get_buy_discount", func);
	}
	else
	{
		ai().script_engine().functor("trade_manager.get_sell_discount", func);
	}

	if (func)
	{
		result = iFloor(result * func(pThis.inv_owner->cast_game_object()->ID()));
	}

	clamp<u32>(result, 1, 1000000);
	return result;
}
