#include "StdAfx.h"
#include "UIActorMenuBase.h"
#include "../../xrUI/Widgets/UIPropertiesBox.h"
#include "../../xrEngine/xr_input.h"
#include "../InventoryOwner.h"
#include "../InventoryBox.h"
#include "../PowerBank.h"
#include "../IPowerManager.h"
#include "../nvg.h"
#include "../../xrUI/UICursor.h"
#include "UICellItem.h"
#include "../medkit.h"
#include "../antirad.h"
#include "../BottleItem.h"
#include "../eatable_item_object.h"
#include "../WeaponMagazined.h"
#include "../PDA.h"
#include "../Inventory.h"
#include "../../xrEngine/string_table.h"
#include "../ai_object_location.h"
#include "../game_sv_single.h"
#include "../InventoryWeaponSlotLayout.h"
#include "Vehicles/Car/Car.h"
#include "../Actor.h"
#include "../WeaponCustomizeScript.h"

void move_item_from_to(ALife::_OBJECT_ID from_id, ALife::_OBJECT_ID to_id, ALife::_OBJECT_ID what_id);
void OpenWeaponCustomize(u32 id);

namespace
{
CCar* GetActorCar()
{
	CActor* ActorPtr = Actor();
	CHolderCustom* Holder = ActorPtr ? ActorPtr->Holder() : nullptr;
	return Holder ? Holder->cast_car() : nullptr;
}

bool IsCarRepairItem(const CCar* Car, const char* Section)
{
	if (Car == nullptr || Section == nullptr)
		return false;

	const shared_str& RepairItem = Car->GetRepairItem();
	return RepairItem.size() > 0 && xr_strcmp(RepairItem, Section) == 0;
}

float GetCarRefuelAmount(const CCar* Car, const char* Section)
{
	if (Car == nullptr || Section == nullptr)
		return 0.f;

	const shared_str& RefuelItem = Car->GetRefuelItem();
	if (RefuelItem.size() == 0 || xr_strcmp(RefuelItem, Section) != 0)
		return 0.f;

	const float Amount = Car->GetRefuelAmount();
	return Amount < 0.f ? 10.f : Amount;
}
}

void CUIActorMenuBase::TryHidePropertiesBox()
{
	if (m_UIPropertiesBox->IsShown())
	{
		m_UIPropertiesBox->Hide();
	}
}

void CUIActorMenuBase::ActivatePropertiesBox()
{
	TryHidePropertiesBox();

	if(!(m_currMenuMode == mmInventory || m_currMenuMode == mmDeadBodySearch || m_currMenuMode == mmUpgrade || m_currMenuMode == mmTrade)) 
	{
		return;
	}

	PIItem item = CurrentIItem();
	if(!item) 
	{
		return;
	}

	CUICellItem* cell_item = CurrentItem();
	m_UIPropertiesBox->RemoveAll();
	bool b_show = false;

	PropertiesBoxForSlots(cell_item, item, b_show);
	if (!(m_currMenuMode == mmTrade && (GetTradePartnerBagList()->IsOwner(cell_item) || GetTradePartnerList()->IsOwner(cell_item))))
	{
		PropertiesBoxForWeapon(cell_item, item, b_show);
	}
	PropertiesBoxForAddon(item, b_show);
	if (m_currMenuMode == mmInventory || m_currMenuMode == mmDeadBodySearch)
	{
		PropertiesBoxForUsing(item, b_show);
		PropertiesBoxForQuickSlots(cell_item, item, b_show);
		PropertiesBoxForPlaying(item, b_show);
		PropertiesBoxForParse(item, b_show);
		PropertiesBoxForDrop(cell_item, item, b_show);
		PropertiesBoxForCar(item, b_show);
	}
	else if(m_currMenuMode == mmUpgrade) 
	{
		PropertiesBoxForRepair(item, b_show);
		PropertiesBoxForUpgrade(item, b_show);
	}
	else if (m_currMenuMode == mmTrade)
	{
		PropertiesBoxForTrade(cell_item, item, b_show);
		if (m_isDonateCurrentItem)
		{
			CUIDragDropListEx* invlist = GetListByType(iActorBag);
			if (invlist->IsOwner(cell_item))
				PropertiesBoxForDonate(item, b_show);
		}
	}

	//-Alundaio

	if(b_show) 
	{
		m_UIPropertiesBox->AutoUpdateSize();

		Fvector2 cursor_pos_;
		Frect vis_rect;
		GetAbsoluteRect(vis_rect);

		if (!pInput->GetControllerMode())
			cursor_pos_ = GetUICursor().GetCursorPosition();
		else
			cell_item->GetAbsolutePos(cursor_pos_);
		
		cursor_pos_.sub(vis_rect.lt);
		m_UIPropertiesBox->Show(vis_rect, cursor_pos_);
		PlaySnd(eProperties);
	}
}

void CUIActorMenuBase::PropertiesBoxForUsing(PIItem item, bool& b_show)
{
	const char* act_str = nullptr;
	CGameObject* GO = smart_cast<CGameObject*>(item);
	shared_str	section_name = GO->cNameSect();

	//ability to set eat string from settings
	act_str = pSettings->read_if_exists<str_c>(section_name, "default_use_text", 0);
	if (act_str)
	{
		m_UIPropertiesBox->AddItem(act_str, nullptr, INVENTORY_EAT_ACTION);
		b_show = true;
	}
	else
	{
		CMedkit* pMedkit = smart_cast<CMedkit*>		(item);
		CAntirad* pAntirad = smart_cast<CAntirad*>		(item);
		CEatableItem* pEatableItem = smart_cast<CEatableItem*>	(item);
		CBottleItem* pBottleItem = smart_cast<CBottleItem*>	(item);

		if (pMedkit || pAntirad)
		{
			act_str = "st_use";
		}
		else if (pBottleItem)
		{
			act_str = "st_drink";
		}
		else if (pEatableItem)
		{
			act_str = *pEatableItem->EatableDesc().UseText;
		}
		if (act_str)
		{
			m_UIPropertiesBox->AddItem(act_str, nullptr, INVENTORY_EAT_ACTION);
			b_show = true;
		}
	}

	if (IAntigas* pAntigas = smart_cast<IAntigas*>(item))
	{
		if (pAntigas->OnPropertiesBoxForUsing(m_UIPropertiesBox))
		{
			b_show = true;
		}
	}

	if (PowerBank* oPowerBank = smart_cast<PowerBank*>(item))
	{
		if (oPowerBank->OnPropertiesBoxForUsing(m_UIPropertiesBox))
		{
			b_show = true;
		}
	}

	if (IPowerManager* oPowerManager = smart_cast<IPowerManager*>(item))
	{
		if (oPowerManager->OnPropertiesBoxForUsing(m_UIPropertiesBox))
		{
			b_show = true;
		}
	}

	if (CNVG* oCNVG = smart_cast<CNVG*>(item))
	{
		if (oCNVG->OnVNGPropertiesBoxForUsing(m_UIPropertiesBox))
		{
			b_show = true;
		}
	}

	for (u32 i = 1; i <= 4; ++i)
	{
		string32 text_key, functor_key, action_key;
		xr_sprintf(text_key, "use%u_text", i);
		xr_sprintf(functor_key, "use%u_functor", i);
		xr_sprintf(action_key, "use%u_action_functor", i);

		act_str = pSettings->read_if_exists<str_c>(section_name, text_key, 0);
		if (pSettings->line_exist(section_name, action_key))
		{
			const char* functor_name = pSettings->read_if_exists<str_c>(section_name, functor_key, 0);
			luabind::functor<const char*> label;
			if (functor_name && ai().script_engine().functor(functor_name, label))
			{
				act_str = label(GO->lua_game_object());
			}
		}

		if (act_str)
		{
			m_UIPropertiesBox->AddItem(act_str, nullptr, INVENTORY_EAT2_ACTION + i - 1);
			b_show = true;
		}
	}
}

void CUIActorMenuBase::PropertiesBoxForQuickSlots(CUICellItem* cell_item, PIItem item, bool& b_show)
{
	if (cell_item == nullptr || m_pQuickSlot == nullptr)
	{
		return;
	}
	if (item->parent_id() != GetInventoryOwner()->object_id())
	{
		return;
	}

	CEatableItemObject* eatableObject = smart_cast<CEatableItemObject*>(item);
	if (eatableObject == nullptr)
	{
		return;
	}

	const Ivector2 itemGrid = item->GetInvGridRect().rb;
	if (itemGrid.x > 1 || itemGrid.y > 1)
	{
		return;
	}

	if (!item->Useful())
	{
		return;
	}

	m_UIPropertiesBox->AddItem("st_put_in_quick_slot_1", nullptr, INVENTORY_TO_QUICK_SLOT_1);
	m_UIPropertiesBox->AddItem("st_put_in_quick_slot_2", nullptr, INVENTORY_TO_QUICK_SLOT_2);
	m_UIPropertiesBox->AddItem("st_put_in_quick_slot_3", nullptr, INVENTORY_TO_QUICK_SLOT_3);
	m_UIPropertiesBox->AddItem("st_put_in_quick_slot_4", nullptr, INVENTORY_TO_QUICK_SLOT_4);
	b_show = true;
}

void CUIActorMenuBase::PropertiesBoxForPlaying(PIItem item, bool& b_show)
{
	CPda* pPda = item->cast_pda();
	if (!pPda || !pPda->CanPlayScriptFunction())
		return;

	const char* act_str = "st_play";
	m_UIPropertiesBox->AddItem(act_str, nullptr, INVENTORY_PLAY_ACTION);
	b_show = true;
}

void CUIActorMenuBase::PropertiesBoxForSlots(CUICellItem* cell_item, PIItem item, bool& b_show)
{
	R_ASSERT(GetInventoryOwner());
	if (item->parent_id() != GetInventoryOwner()->object_id())
	{
		return;
	}

	CCustomOutfit* pOutfit = item->cast_outfit();
	CHelmet* pHelmet = item->cast_helmet();
	CBackpack* pBackpack = item->cast_backpack();
	CInventory* pInv = GetInventory();

	// Флаг-признак для невлючения пункта контекстного меню: Dreess Outfit, если костюм уже надет
	bool bAlreadyDressed = false;
	u16 cur_slot = item->BaseSlot();

	if (cur_slot == GRENADE_SLOT && IsSlotHiddenInUi(cur_slot))
	{
		return;
	}

	if (!pOutfit && !pHelmet && !pBackpack && cur_slot != NO_ACTIVE_SLOT && !pInv->SlotIsPersistent(cur_slot) && pInv->CanPutInSlot(item, cur_slot, true))
	{
		if (item && item->cast_weapon() && !InventorySecondarySlotPairingStrict() && (item->BaseSlot() == INV_SLOT_2 || item->BaseSlot() == INV_SLOT_3))
		{
			if (cell_item->OwnerList() != m_pInvList[INV_SLOT_2])
			{
				shared_str str = g_pStringTable->translate("st_move_to_slot");
				str.printf("%s 1", str.c_str());
				m_UIPropertiesBox->AddItem(str.c_str(), (void*)INV_SLOT_2, INVENTORY_TO_SLOT_ACTION);
			}
			if (cell_item->OwnerList() != m_pInvList[INV_SLOT_3])
			{
				shared_str str = g_pStringTable->translate("st_move_to_slot");
				str.printf("%s 2", str.c_str());
				m_UIPropertiesBox->AddItem(str.c_str(), (void*)INV_SLOT_3, INVENTORY_TO_SLOT_ACTION);
			}
		}
		else
		{
			m_UIPropertiesBox->AddItem("st_move_to_slot", (void*)item->BaseSlot(), INVENTORY_TO_SLOT_ACTION);
		}
		b_show = true;
	}
	if (item->Belt() && pInv->CanPutInBelt(item))
	{
		m_UIPropertiesBox->AddItem("st_move_on_belt", nullptr, INVENTORY_TO_BELT_ACTION);
		b_show = true;
	}

	if (item->Ruck() && pInv->CanPutInRuck(item) && (cur_slot == NO_ACTIVE_SLOT || !pInv->SlotIsPersistent(cur_slot)))
	{
		if (!pOutfit)
		{
			if (!pHelmet)
			{
				if (!pBackpack)
				{
					m_UIPropertiesBox->AddItem("st_move_to_bag", nullptr, INVENTORY_TO_BAG_ACTION);
				}
				else
				{
					m_UIPropertiesBox->AddItem("st_undress_backpack", nullptr, INVENTORY_TO_BAG_ACTION);
				}
			}
			else
			{
				m_UIPropertiesBox->AddItem("st_undress_helmet", nullptr, INVENTORY_TO_BAG_ACTION);
			}
		}
		else
		{
			m_UIPropertiesBox->AddItem("st_undress_outfit", nullptr, INVENTORY_TO_BAG_ACTION);
		}

		bAlreadyDressed = true;
		b_show = true;
	}

	if (pOutfit && !bAlreadyDressed)
	{
		m_UIPropertiesBox->AddItem("st_dress_outfit", (void*)item->BaseSlot(), INVENTORY_TO_SLOT_ACTION);
		b_show = true;
	}

	CCustomOutfit* outfit_in_slot = GetInventoryOwner()->GetOutfit();
	if (pHelmet && !bAlreadyDressed && (!outfit_in_slot || outfit_in_slot->IsHelmetAvailable()))
	{
		m_UIPropertiesBox->AddItem("st_dress_helmet", (void*)item->BaseSlot(), INVENTORY_TO_SLOT_ACTION);
		b_show = true;
	}

	if (pBackpack && !bAlreadyDressed)
	{
		m_UIPropertiesBox->AddItem("st_dress_backpack", (void*)item->BaseSlot(), INVENTORY_TO_SLOT_ACTION);
		b_show = true;
	}
}

void CUIActorMenuBase::PropertiesBoxForDrop(CUICellItem* cell_item, PIItem item, bool& b_show)
{
	if (!item->IsQuestItem())
	{
		if (m_currMenuMode != mmDeadBodySearch)
		{
			m_UIPropertiesBox->AddItem("st_drop", nullptr, INVENTORY_DROP_ACTION);
			b_show = true;

			if (cell_item->ChildsCount())
			{
				if (m_pItemDropAmountWnd && m_pItemDropAmountWnd->HasInitializedLayout())
				{
					m_UIPropertiesBox->AddItem("st_drop_amount", (void*)INVENTORY_AMOUNT_CODE, INVENTORY_DROP_ACTION);
				}
				m_UIPropertiesBox->AddItem("st_drop_all", (void*)INVENTORY_ALL_CODE, INVENTORY_DROP_ACTION);
			}
		}
		else
		{
			if (item->parent_id() == GetInventoryOwner()->object_id())
			{
				m_UIPropertiesBox->AddItem("st_move_to", nullptr, INVENTORY_DROP_ACTION);
				b_show = true;

				if (cell_item->ChildsCount())
				{
					if (m_pItemDropAmountWnd && m_pItemDropAmountWnd->HasInitializedLayout())
					{
						m_UIPropertiesBox->AddItem("st_move_amount", (void*)INVENTORY_AMOUNT_CODE, INVENTORY_DROP_ACTION);
					}
					m_UIPropertiesBox->AddItem("st_move_all", (void*)INVENTORY_ALL_CODE, INVENTORY_DROP_ACTION);
				}
			}
		}
	}
	if (item->parent_id() != GetInventoryOwner()->object_id())
	{
		m_UIPropertiesBox->AddItem("st_take_to", nullptr, INVENTORY_DROP_ACTION);
		b_show = true;

		if (cell_item->ChildsCount())
		{
			if (m_pItemDropAmountWnd && m_pItemDropAmountWnd->HasInitializedLayout())
			{
				m_UIPropertiesBox->AddItem("st_take_amount", (void*)INVENTORY_AMOUNT_CODE, INVENTORY_DROP_ACTION);
			}
			m_UIPropertiesBox->AddItem("st_take_all", (void*)INVENTORY_ALL_CODE, INVENTORY_DROP_ACTION);
		}
	}
}

void CUIActorMenuBase::PropertiesBoxForParse(PIItem item, bool& b_show)
{
	if (pSettings->line_exist(item->m_section_id, "parse_spawn_items") && pSettings->line_exist(item->m_section_id, "parse_spawn_chances"))
	{
		m_UIPropertiesBox->AddItem("st_parse", nullptr, INVENTORY_PARSE_ITEM);
		b_show = true;
	}
}

void CUIActorMenuBase::PropertiesBoxForAddon(PIItem item, bool& b_show)
{
	//присоединение аддонов к слотам

	CInventory* inv = GetInventory();
	R_ASSERT(inv);

	PIItem	item_in_slot_2 = inv->ItemFromSlot(INV_SLOT_2);
	PIItem	item_in_slot_3 = inv->ItemFromSlot(INV_SLOT_3);
	PIItem	item_in_slot_pistol_new = inv->ItemFromSlot(PISTOL_SLOT_NEW);

	if (!item_in_slot_2 && !item_in_slot_3 && !item_in_slot_pistol_new)
		return;

	if (item_in_slot_pistol_new && item_in_slot_pistol_new->CanAttach(item))
	{
		shared_str str1 = g_pStringTable->translate("st_attach");
		shared_str str2 = g_pStringTable->translate(item->NameItem());
		shared_str str3 = g_pStringTable->translate("st_to");
		shared_str str;
		str.printf("%s %s %s %s", str1.c_str(), str2.c_str(), str3.c_str(), item_in_slot_pistol_new->m_name.c_str());

		m_UIPropertiesBox->AddItem(str.c_str(), (void*)item_in_slot_pistol_new, INVENTORY_ATTACH_ADDON);
		b_show = true;
	}
	else if (item_in_slot_2 && item_in_slot_2->CanAttach(item))
	{
		shared_str str1 = g_pStringTable->translate("st_attach");
		shared_str str2 = g_pStringTable->translate(item->NameItem());
		shared_str str3 = g_pStringTable->translate("st_to");
		shared_str str; str.printf("%s %s %s %s", str1.c_str(), str2.c_str(), str3.c_str(), item_in_slot_2->m_name.c_str());

		m_UIPropertiesBox->AddItem(str.c_str(), (void*)item_in_slot_2, INVENTORY_ATTACH_ADDON);
		b_show = true;
	}
	else if (item_in_slot_3 && item_in_slot_3->CanAttach(item))
	{
		shared_str str1 = g_pStringTable->translate("st_attach");
		shared_str str2 = g_pStringTable->translate(item->NameItem());
		shared_str str3 = g_pStringTable->translate("st_to");
		shared_str str; str.printf("%s %s %s %s", str1.c_str(), str2.c_str(), str3.c_str(), item_in_slot_3->m_name.c_str());

		m_UIPropertiesBox->AddItem(str.c_str(), (void*)item_in_slot_3, INVENTORY_ATTACH_ADDON);
		b_show = true;
	}
}

void CUIActorMenuBase::PropertiesBoxForWeapon(CUICellItem* cell_item, PIItem item, bool& b_show)
{
	// отсоединение аддонов от вещи
	CWeapon* pWeapon = item->cast_weapon();
	if (!item->ItemDesc().m_customize_bones.empty())
	{
		const shared_str Label = g_pStringTable->translate("st_weapon_customize");
		m_UIPropertiesBox->AddItem(xr_strcmp(Label.c_str(), "st_weapon_customize") ? Label.c_str() : "Customize", nullptr, INVENTORY_CUSTOMIZE);
		b_show = true;
	}
	if (pWeapon && pWeapon->IsGrenadeLauncherAttachable() && pWeapon->IsGrenadeLauncherAttached())
	{
		m_UIPropertiesBox->AddItem("st_detach_gl", nullptr, INVENTORY_DETACH_GRENADE_LAUNCHER_ADDON);
		b_show = true;
	}
	if (pWeapon && pWeapon->IsScopeAttachable() && pWeapon->IsScopeAttached())
	{
		m_UIPropertiesBox->AddItem("st_detach_scope", nullptr, INVENTORY_DETACH_SCOPE_ADDON);
		b_show = true;
	}
	if (pWeapon && pWeapon->IsSilencerAttachable() && pWeapon->IsSilencerAttached())
	{
		m_UIPropertiesBox->AddItem("st_detach_silencer", nullptr, INVENTORY_DETACH_SILENCER_ADDON);
		b_show = true;
	}

	if (pWeapon && pWeapon->cast_weapon_magazined() != nullptr && IsGameTypeSingleCompatible())
	{
		bool b = (pWeapon->GetAmmoElapsed() || pWeapon->IsChamber() && pWeapon->GetAmmoChamberElapsed());
		if (!b)
		{
			for (u32 i = 0; i < cell_item->ChildsCount(); ++i)
			{
				CWeapon* data = (CWeapon*)cell_item->Child(i)->m_pData;
				CWeaponMagazined* weap_mag = data != nullptr ? data->cast_weapon_magazined() : nullptr;
				if (weap_mag != nullptr && (weap_mag->GetAmmoElapsed() || weap_mag->IsChamber() && weap_mag->GetAmmoChamberElapsed()))
				{
					b = true;
					break; // for
				}
			}
		}
		if (b)
		{
			m_UIPropertiesBox->AddItem("st_unload_magazine", nullptr, INVENTORY_UNLOAD_MAGAZINE);
			b_show = true;
		}
	}
}

//Alundaio: Ability to donate item during trade
void CUIActorMenuBase::PropertiesBoxForDonate(PIItem item, bool& b_show)
{
	m_UIPropertiesBox->AddItem("st_donate", nullptr, INVENTORY_DONATE_ACTION);
	b_show = true;
}
//-Alundaio

void CUIActorMenuBase::PropertiesBoxForTrade(CUICellItem* cell_item, PIItem item, bool& b_show)
{
	CUIDragDropListEx* pOwnerList = cell_item->OwnerList();
	if (pOwnerList == GetTradeActorList())
	{
		m_UIPropertiesBox->AddItem("st_remove_from_offer", nullptr, INVENTORY_TO_BAG_ACTION);
		if (cell_item->ChildsCount())
		{
			if (m_pItemDropAmountWnd && m_pItemDropAmountWnd->HasInitializedLayout())
			{
				m_UIPropertiesBox->AddItem("st_remove_from_offer_amount", (void*)INVENTORY_AMOUNT_CODE, INVENTORY_TO_BAG_ACTION);
			}
			m_UIPropertiesBox->AddItem("st_remove_from_offer_all", (void*)INVENTORY_ALL_CODE, INVENTORY_TO_BAG_ACTION);
		}
		b_show = true;
	}
	else if (pOwnerList == GetTradeActorBagList())
	{
		if (CanMoveToPartner(item))
		{
			m_UIPropertiesBox->AddItem("st_move_to_offer", nullptr, INVENTORY_SHOP_OFFER_ITEM_ACTION);
			if (cell_item->ChildsCount())
			{
				if (m_pItemDropAmountWnd && m_pItemDropAmountWnd->HasInitializedLayout())
				{
					m_UIPropertiesBox->AddItem("st_move_to_offer_amount", (void*)INVENTORY_AMOUNT_CODE, INVENTORY_SHOP_OFFER_ITEM_ACTION);
				}
				m_UIPropertiesBox->AddItem("st_move_to_offer_all", (void*)INVENTORY_ALL_CODE, INVENTORY_SHOP_OFFER_ITEM_ACTION);
			}
			b_show = true;
		}
	}
	else if (pOwnerList == GetTradePartnerList())
	{
		m_UIPropertiesBox->AddItem("st_remove_from_cart", nullptr, INVENTORY_SHOP_UNCHOOSE_ITEM_ACTION);
		if (cell_item->ChildsCount())
		{
			if (m_pItemDropAmountWnd && m_pItemDropAmountWnd->HasInitializedLayout())
			{
				m_UIPropertiesBox->AddItem("st_remove_from_cart_amount", (void*)INVENTORY_AMOUNT_CODE, INVENTORY_SHOP_UNCHOOSE_ITEM_ACTION);
			}
			m_UIPropertiesBox->AddItem("st_remove_from_cart_all", (void*)INVENTORY_ALL_CODE, INVENTORY_SHOP_UNCHOOSE_ITEM_ACTION);
		}
		b_show = true;
	}
	else if (pOwnerList == GetTradePartnerBagList())
	{
		SInvItemPlace	pl;
		pl.type = eItemPlaceRuck;
		if (GetPartner()->AllowItemToTrade(item, pl))
		{
			m_UIPropertiesBox->AddItem("st_move_to_cart", nullptr, INVENTORY_SHOP_CHOOSE_ITEM_ACTION);
			if (cell_item->ChildsCount())
			{
				if (m_pItemDropAmountWnd && m_pItemDropAmountWnd->HasInitializedLayout())
				{
					m_UIPropertiesBox->AddItem("st_move_to_cart_amount", (void*)INVENTORY_AMOUNT_CODE, INVENTORY_SHOP_CHOOSE_ITEM_ACTION);
				}
				m_UIPropertiesBox->AddItem("st_move_to_cart_all", (void*)INVENTORY_ALL_CODE, INVENTORY_SHOP_CHOOSE_ITEM_ACTION);
			}
			b_show = true;
		}
	}
}

void CUIActorMenuBase::PropertiesBoxForUpgrade(PIItem item, bool& b_show)
{
	if (CanUpgradeItem(item))
	{
		m_UIPropertiesBox->AddItem("st_upgrade", nullptr, INVENTORY_UPGRADE);
		b_show = true;
	}
}

void CUIActorMenuBase::PropertiesBoxForRepair(PIItem item, bool& b_show)
{
	CCustomOutfit* pOutfit = item->cast_outfit();
	CWeapon*       pWeapon = item->cast_weapon();
	CHelmet*       pHelmet = item->cast_helmet();

	if ( (pOutfit || pWeapon || pHelmet) && item->GetCondition() < 0.99f )
	{
		m_UIPropertiesBox->AddItem( "st_repair", nullptr, INVENTORY_REPAIR );
		b_show = true;
	}
}

void CUIActorMenuBase::PropertiesBoxForCar(PIItem item, bool& b_show)
{
	if (!IsGameTypeSingle() || !item)
		return;

	CCar* Car = GetCarForActions();
	if (!CanUseCarActions(Car))
		return;

	CUICellItem* Cell = CurrentItem();
	if (!Cell || !Cell->OwnerList())
		return;

	const bool InActorBag = GetActorList() && GetActorList()->IsOwner(Cell);
	const bool InCarBag = GetPartnerList() && GetPartnerList()->IsOwner(Cell);
	if (!InActorBag && !InCarBag)
		return;

	const char* Section = item->m_section_id.c_str();

	if (IsCarRepairItem(Car, Section)
		&& (Car->GetfHealth() < Car->GetMaxHealth() || Car->HasDamagedParts()))
	{
		m_UIPropertiesBox->AddItem("st_repair", nullptr, INVENTORY_CAR_REPAIR_ACTION);
		b_show = true;
	}

	if (Car->CanReplaceBattery(Section))
	{
		m_UIPropertiesBox->AddItem("st_car_replace_battery", nullptr, INVENTORY_CAR_BATTERY_ACTION);
		b_show = true;
	}

	if (GetCarRefuelAmount(Car, Section) > 0.f && Car->GetFuelAmount() < Car->m_fuel_tank)
	{
		m_UIPropertiesBox->AddItem("st_car_refuel", nullptr, INVENTORY_CAR_REFUEL_ACTION);
		b_show = true;
	}
}

bool CUIActorMenuBase::CanUseCarActions(CCar* Car)
{
	if (Car == nullptr || Car->getDestroy() || Car->b_exploded)
		return false;

	// Vehicle maintenance requires a stationary car.
	if (Car->GetSpeedKmH() > 1.f)
		return false;

	// Maintenance is available while the actor is inside the car or
	// while the car trunk UI is open for this car.
	if (m_currMenuMode == mmInventory)
		return true;

	return m_currMenuMode == mmDeadBodySearch && GetPartner() == Car;
}

CCar* CUIActorMenuBase::GetCarForActions()
{
	if (CCar* Car = GetActorCar())
		return Car;

	if (m_currMenuMode == mmDeadBodySearch && GetPartner())
		return GetPartner()->cast_car();

	return nullptr;
}

bool CUIActorMenuBase::ConsumeCarItem(CUICellItem* cell_item)
{
	if (!cell_item || !cell_item->OwnerList())
		return false;

	PIItem Item = (PIItem)cell_item->m_pData;
	if (!Item)
		return false;

	CUIDragDropListEx* List = cell_item->OwnerList();
	SetCurrentItem(nullptr);

	if (cell_item->ChildsCount() > 0)
	{
		// The cell represents a stack. Pop one child, destroy that item and
		// keep the rest of the stack in place.
		CUICellItem* Consumed = cell_item->PopChild(nullptr);
		if (!Consumed)
			return false;

		PIItem ConsumedItem = (PIItem)Consumed->m_pData;
		Consumed->SetOwnerList(nullptr);
		ConsumedItem->object().DestroyObject();
		delete_data(Consumed);
	}
	else
	{
		CUICellItem* Removed = List->RemoveItem(cell_item, false);
		Item->object().DestroyObject();
		delete_data(Removed);
	}

	UpdateItemsPlace();
	UpdateConditionProgressBars();
	return true;
}

bool CUIActorMenuBase::TryCarRepair(CUICellItem* cell_item)
{
	if (!IsGameTypeSingle() || !cell_item)
		return false;

	PIItem Item = (PIItem)cell_item->m_pData;
	CCar* Car = GetCarForActions();
	if (!Item || !CanUseCarActions(Car))
		return false;

	if (!IsCarRepairItem(Car, Item->m_section_id.c_str()))
		return false;
	if (Car->GetfHealth() >= Car->GetMaxHealth() && !Car->HasDamagedParts())
		return false;
	if (!Car->RepairFromItem())
		return false;

	if (!ConsumeCarItem(cell_item))
		return false;

	PlaySnd(eItemUse);

	// TODO MP: apply and consume the item through a server event.
	return true;
}

bool CUIActorMenuBase::TryCarBattery(CUICellItem* Cell)
{
	if (!IsGameTypeSingle() || !Cell || !Cell->OwnerList())
	{
		return false;
	}
	CCar* Car = GetCarForActions();
	const auto Item = static_cast<PIItem>(Cell->m_pData);
	if (!Item || Item->object().getDestroy() || !CanUseCarActions(Car) || !Car->CanReplaceBattery(Item->m_section_id.c_str()))
	{
		return false;
	}
	const bool InActorBag = GetActorList() && GetActorList()->IsOwner(Cell);
	const bool InCarBag = GetPartnerList() && GetPartnerList()->IsOwner(Cell);
	if ((!InActorBag && !InCarBag) || !ConsumeCarItem(Cell))
	{
		return false;
	}

	Car->SetBatteryCharge(1.f);
	PlaySnd(eItemUse);
	return true;
}

bool CUIActorMenuBase::TryCarRefuel(CUICellItem* cell_item)
{
	if (!IsGameTypeSingle() || !cell_item)
		return false;

	PIItem Item = (PIItem)cell_item->m_pData;
	CCar* Car = GetCarForActions();
	if (!Item || !CanUseCarActions(Car))
		return false;

	const float Amount = GetCarRefuelAmount(Car, Item->m_section_id.c_str());
	if (Amount <= 0.f || Car->GetFuelAmount() >= Car->m_fuel_tank)
		return false;

	if (Car->AddFuelAmount(Amount) <= 0.f)
		return false;

	if (!ConsumeCarItem(cell_item))
		return false;

	PlaySnd(eItemUse);

	// TODO MP: apply and consume the item through a server event.
	return true;
}

void CUIActorMenuBase::ProcessPropertiesBoxClicked(CUIWindow* w, void* d)
{
	PIItem item	= CurrentIItem();
	CUICellItem* cell_item = CurrentItem();
	if (!m_UIPropertiesBox->GetClickedItem() || !item || !cell_item || !cell_item->OwnerList())
	{
		return;
	}
	CWeapon* weapon = item->cast_weapon();
	
	// we dont want to clear selection all the time. If for example DROP-ONE was selected
	// for a stack of items and we still have remaining items (we need that selection).
	// So for dropall we clear selection, for drop 1 item we check how many items are left in stack.
	// Same for eat, use, move
	bool bClearCurrentItem = true;

	if (IAntigas* oAntigas = smart_cast<IAntigas*>(item->cast_inventory_item()))
	{
		if (oAntigas->OnProcessPropertiesBoxClicked(m_UIPropertiesBox))
		{
			return;
		}
	}

	if (PowerBank* oPowerBank = smart_cast<PowerBank*>(item->cast_inventory_item()))
	{
		if (oPowerBank->OnProcessPropertiesBoxClicked(m_UIPropertiesBox))
		{
			return;
		}
	}

	if (IPowerManager* oPowerManager = smart_cast<IPowerManager*>(item->cast_inventory_item()))
	{
		if (oPowerManager->OnProcessPropertiesBoxClicked(m_UIPropertiesBox))
		{
			return;
		}
	}

	if (CNVG* oCNVG = smart_cast<CNVG*>(item->cast_inventory_item()))
	{
		if (oCNVG->OnVNGPropertiesBoxClicked(m_UIPropertiesBox))
		{
			return;
		}
	}

	switch ( m_UIPropertiesBox->GetClickedItem()->GetTAG() )
	{
	case INVENTORY_TO_SLOT_ACTION:	ToSlot( cell_item, true, (u16)(uintptr_t)m_UIPropertiesBox->GetClickedItem()->GetData() );		break;
	case INVENTORY_TO_BELT_ACTION:	
		ToBelt( cell_item, false );		break;
	case INVENTORY_TO_BAG_ACTION:
	{
		void* d = m_UIPropertiesBox->GetClickedItem()->GetData();
		if (d == (void*)INVENTORY_ALL_CODE)
		{
			ToBagAll(cell_item->ChildsCount() + 1);
		}
		else if (d == (void*)INVENTORY_AMOUNT_CODE)
		{
			if (m_pItemDropAmountWnd && m_pItemDropAmountWnd->HasInitializedLayout())
			{
				m_pItemDropAmountWnd->ShowDropAmount(cell_item->ChildsCount(), CUIItemDropAmountWnd::eModeFromOffer, item, cell_item);
			}
		}
		else
		{
			ToBag(cell_item, false);
		}
		break;
	}
	case INVENTORY_DONATE_ACTION:
	{
		DonateCurrentItem(cell_item);
		break;
	}
	case INVENTORY_EAT_ACTION:
	{
		TryUseItem(cell_item);
		break;
	}
	case INVENTORY_EAT2_ACTION:
	case INVENTORY_EAT3_ACTION:
	case INVENTORY_EAT4_ACTION:
	case INVENTORY_EAT5_ACTION:
	{
		CGameObject* GO = item->cast_game_object();
		const u32 index = u32(m_UIPropertiesBox->GetClickedItem()->GetTAG() - INVENTORY_EAT2_ACTION) + 1;

		string32 functor_key, action_key;
		xr_sprintf(functor_key, "use%u_functor", index);
		xr_sprintf(action_key, "use%u_action_functor", index);

		const char* functor_name = pSettings->read_if_exists<str_c>(GO->cNameSect(), action_key, 0);
		if (!functor_name)
			functor_name = pSettings->read_if_exists<str_c>(GO->cNameSect(), functor_key, 0);

		if (functor_name)
		{
			luabind::functor<bool> funct;
			if (ai().script_engine().functor(functor_name, funct))
			{
				if (funct(GO->lua_game_object()))
					TryUseItem(cell_item);
			}
		}
		break;
	}
	case INVENTORY_DROP_ACTION:
		{
			void* d_ = m_UIPropertiesBox->GetClickedItem()->GetData();
			if(m_currMenuMode != mmDeadBodySearch) 
			{
				if(d_ == (void*)INVENTORY_ALL_CODE)
				{
					DropAllCurrentItem(cell_item->ChildsCount() + 1);
				}
				else if (m_pItemDropAmountWnd != nullptr && m_pItemDropAmountWnd->HasInitializedLayout() && d_ == (void*)INVENTORY_AMOUNT_CODE)
				{
					m_pItemDropAmountWnd->ShowDropAmount(cell_item->ChildsCount(), CUIItemDropAmountWnd::eModeDrop, item, cell_item);
				}
				else
				{
					SendEvent_Item_Drop(item, GetInventoryOwner()->object_id());
				}
			}
			else 
			{
				if(item->parent_id() == GetInventoryOwner()->object_id())
				{
					auto ownerID = GetPartner() ? GetPartner()->object_id() : GetInvBox()->ID();
					bool isAllowPlace = IsAllowPlaceToInvBox(cell_item);

					if(d_ == (void*)INVENTORY_ALL_CODE && isAllowPlace)
					{
						MoveAllCurrentItem(cell_item->ChildsCount() + 1);
					}
					else if (m_pItemDropAmountWnd != nullptr && m_pItemDropAmountWnd->HasInitializedLayout() && d_ == (void*)INVENTORY_AMOUNT_CODE && isAllowPlace)
					{
						m_pItemDropAmountWnd->ShowDropAmount(cell_item->ChildsCount(), CUIItemDropAmountWnd::eModeMove, item, cell_item);
					}
					else if (isAllowPlace) 
					{
						move_item_from_to(item->parent_id(), ownerID, item->object_id());
					}
				}
				else 
				{
					if(d_ == (void*)INVENTORY_ALL_CODE)
					{
						TakeAllCurrentItem(cell_item->ChildsCount() + 1);
					}
					else if (m_pItemDropAmountWnd != nullptr && m_pItemDropAmountWnd->HasInitializedLayout() && d_ == (void*)INVENTORY_AMOUNT_CODE)
					{
						m_pItemDropAmountWnd->ShowDropAmount(cell_item->ChildsCount(), CUIItemDropAmountWnd::eModeTake, item, cell_item);
					}
					else
					{
						ToBag(cell_item, false);
					}
				}
			}
			break;
		}
	case INVENTORY_ATTACH_ADDON:
		{
			PIItem item_ = CurrentIItem(); // temporary storing because of AttachAddon is setting curiitem to nullptr
			AttachAddon((PIItem)(m_UIPropertiesBox->GetClickedItem()->GetData()));
			if(m_currMenuMode==mmDeadBodySearch)
				RemoveItemFromList(GetPartnerList(), item_);
			
			break;
		}
	case INVENTORY_DETACH_SCOPE_ADDON:
	case INVENTORY_DETACH_SILENCER_ADDON:
	case INVENTORY_DETACH_GRENADE_LAUNCHER_ADDON:
		if (weapon)
		{
			const auto addon_name = [action = m_UIPropertiesBox->GetClickedItem()->GetTAG()](CWeapon* wpn)
			{
				return action == INVENTORY_DETACH_SCOPE_ADDON ? wpn->GetScopeName() : action == INVENTORY_DETACH_SILENCER_ADDON ? wpn->GetSilencerName() : wpn->GetGrenadeLauncherName();
			};
			DetachAddon(addon_name(weapon).c_str(), weapon);
			for (u32 i = 0; i < cell_item->ChildsCount(); ++i)
			{
				PIItem child_iitm = (PIItem)(cell_item->Child(i)->m_pData);
				if (CWeapon* wpn = child_iitm ? child_iitm->cast_weapon() : nullptr)
				{
					DetachAddon(addon_name(wpn).c_str(), child_iitm);
				}
			}
		}
		break;
	case INVENTORY_RELOAD_MAGAZINE:
		if ( weapon )
		{
			weapon->Action( kWPN_RELOAD, CMD_START );
		}
		break;
	case INVENTORY_UNLOAD_MAGAZINE:
		{
			CWeapon* weapon = (CWeapon*)cell_item->m_pData;
			CWeaponMagazined* weap_mag = weapon ? weapon->cast_weapon_magazined() : nullptr;
			if (weap_mag == nullptr)
			{
				break;
			}

			UnloadWeaponItem(weap_mag);

			for (u32 i = 0; i < cell_item->ChildsCount(); ++i)
			{
				CUICellItem* child_itm = cell_item->Child(i);
				weapon = (CWeapon*)child_itm->m_pData;
				CWeaponMagazined* child_weap_mag = weapon ? weapon->cast_weapon_magazined() : nullptr;
				if (child_weap_mag != nullptr)
				{
					UnloadWeaponItem(child_weap_mag);
				}
			}

			PlaySnd(eUnloadMagazine);
			break;
		}
	case INVENTORY_REPAIR:
		{
			TryRepairItem(this,0);
			return;
			break;
		}
	case INVENTORY_CAR_REPAIR_ACTION:
		{
			TryCarRepair(cell_item);
			return;
		}
	case INVENTORY_CAR_BATTERY_ACTION:
		{
			TryCarBattery(cell_item);
			return;
		}
	case INVENTORY_CAR_REFUEL_ACTION:
		{
			TryCarRefuel(cell_item);
			return;
		}
	case INVENTORY_UPGRADE:
	{
		SetAuxMode(eAuxMode_Upgrade);
		if (pInput->GetControllerMode()) 
			return;
		break;
	}
	case INVENTORY_CUSTOMIZE:
		{
			if (!WeaponCustomizeScript::TryOpen(item))
			{
				OpenWeaponCustomize(item->object_id());
			}
			break;
		}
	case INVENTORY_PLAY_ACTION:
		{
			if (CPda* pPda = item->cast_pda())
			{
				pPda->PlayScriptFunction();
			}
			break;
		}
	case INVENTORY_PARSE_ITEM:
	{
		game_sv_Single* tpGame = Level().Server->game != nullptr ? Level().Server->game->cast_game_sv_single() : nullptr;
		if (tpGame == nullptr) {
			break;
		}

		CActor* actor = Level().CurrentEntity() ? Level().CurrentEntity()->cast_actor() : nullptr;
		if (actor == nullptr) {
			break;
		}

		extern CSE_Abstract* CALifeSimulator__spawn_item2(CALifeSimulator* self_, const char* section, const Fvector& position, u32 level_vertex_id, GameGraph::_GRAPH_ID game_vertex_id, ALife::_OBJECT_ID id_parent);

		int Count = item->ItemDesc().m_parse_params.m_items.size();
		int Count2 = item->ItemDesc().m_parse_params.m_chances.size();

		for (int i = 0; i < Count; ++i)
		{
			float chance = 0.0f;

			if (i >= Count2)
			{
				chance = item->ItemDesc().m_parse_params.m_chances.back();
			}
			else
			{
				chance = item->ItemDesc().m_parse_params.m_chances[i];
			}

			if (chance >= ::Random.randF(0.0f, 1.0f))
			{
				CALifeSimulator__spawn_item2(&tpGame->alife(), *item->ItemDesc().m_parse_params.m_items[i], actor->Position(), actor->ai_location().level_vertex_id(), actor->ai_location().game_vertex_id(), actor->ID());
			}
		}
		item->object().DestroyObject();
	}break;
	case INVENTORY_SHOP_OFFER_ITEM_ACTION:
	{
		void* d = m_UIPropertiesBox->GetClickedItem()->GetData();
		if (d == (void*)INVENTORY_ALL_CODE)
		{
			ToActorTradeAll(cell_item->ChildsCount() + 1);
		}
		else if (d == (void*)INVENTORY_AMOUNT_CODE)
		{
			if (m_pItemDropAmountWnd && m_pItemDropAmountWnd->HasInitializedLayout())
			{
				m_pItemDropAmountWnd->ShowDropAmount(cell_item->ChildsCount(), CUIItemDropAmountWnd::eModeToOffer, item, cell_item);
			}
		}
		else
		{
			ToActorTrade(cell_item, false);
		}
	}
	break;
	case INVENTORY_SHOP_CHOOSE_ITEM_ACTION:
	{
		void* d = m_UIPropertiesBox->GetClickedItem()->GetData();
		if (d == (void*)INVENTORY_ALL_CODE)
		{
			ToPartnerTradeAll(cell_item->ChildsCount() + 1);
		}
		else if (d == (void*)INVENTORY_AMOUNT_CODE)
		{
			if (m_pItemDropAmountWnd && m_pItemDropAmountWnd->HasInitializedLayout())
			{
				m_pItemDropAmountWnd->ShowDropAmount(cell_item->ChildsCount(), CUIItemDropAmountWnd::eModeToCart, item, cell_item);
			}
		}
		else
		{
			ToPartnerTrade(cell_item, false);
		}
	}
	break;
	case INVENTORY_SHOP_UNCHOOSE_ITEM_ACTION:
	{
		void* d = m_UIPropertiesBox->GetClickedItem()->GetData();
		if (d == (void*)INVENTORY_ALL_CODE)
		{
			ToPartnerTradeBagAll(cell_item->ChildsCount() + 1);
		}
		else if (d == (void*)INVENTORY_AMOUNT_CODE)
		{
			if (m_pItemDropAmountWnd && m_pItemDropAmountWnd->HasInitializedLayout())
			{
				m_pItemDropAmountWnd->ShowDropAmount(cell_item->ChildsCount(), CUIItemDropAmountWnd::eModeFromCart, item, cell_item);
			}
		}
		else
		{
			ToPartnerTradeBag(cell_item, false);
		}
	}
	break;

	case INVENTORY_TO_QUICK_SLOT_1:
		ToQuickSlotAt(cell_item, 0);
		break;
	case INVENTORY_TO_QUICK_SLOT_2:
		ToQuickSlotAt(cell_item, 1);
		break;
	case INVENTORY_TO_QUICK_SLOT_3:
		ToQuickSlotAt(cell_item, 2);
		break;
	case INVENTORY_TO_QUICK_SLOT_4:
		ToQuickSlotAt(cell_item, 3);
		break;

	}

	UpdateItemsPlace();
	UpdateConditionProgressBars();
}
