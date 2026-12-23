#include "StdAfx.h"
#include "UIActorMenuBase.h"

#include "UICellCustomItems.h"
#include "UICellItem.h"

#include "../xrUI/Widgets/UIPropertiesBox.h"
#include "../trade.h"
#include "../Inventory.h"
#include "../InventoryWeaponSlotLayout.h"
#include "../inventory_item.h"
#include "../medkit.h"
#include "../Weapon.h"
#include "../trade_parameters.h"
#include "UICellItemFactory.h"
#include "UIDragDropReferenceList.h"
#include "../../xrUI/Widgets/UIProgressBar.h"
#include "../../xrUI/Widgets/UIItemStateDisplay.h"
#include "UIInventoryUtilities.h"
#include "UIHelperGame.h"
#include "../MPPlayersBag.h"
#include "UIOutfitSlot.h"
#include "../../xrEngine/xr_input.h"
#include "../../xrUI/Widgets/UITabControl.h"
#include "../../xrUI/Widgets/UITabButton.h"
#include "../../xrEngine/string_table.h"
#include "../../xrUI/Widgets/UIGamepadLegend.h"
#include "UIGameCustom.h"
#include "UITalkWnd.h"
#include "UITalkDialogWnd.h"
#include "../../xrUI/Widgets/UIBtnHint.h"
#include "UIInventoryUpgradeWnd.h"
#include "UIInventoryInvalidation.h"
#include "../../xrUI/UICursor.h"
#include "UIInvUpgradeInfo.h"
#include "UIMessageBoxEx.h"
#include "../Level.h"
#include "../inventory_upgrade_manager.h"
#include <algorithm>
#include <initializer_list>
#include <utility>

static bool IsInventorySortKey(EGameActions action, int dik, std::initializer_list<int> defaultKeys)
{
	const bool hasBinding = get_action_dik(action, 0) != 0 || get_action_dik(action, 1) != 0;
	return is_binded(action, dik) || (!hasBinding && std::ranges::find(defaultKeys, dik) != defaultKeys.end());
}

void move_item_from_to (u16 from_id, u16 to_id, u16 what_id)
{
	NET_Packet P;
	CGameObject::u_EventGen					(P, GE_TRADE_SELL, from_id);
	P.w_u16									(what_id);
	CGameObject::u_EventSend				(P);

	//другому инвентарю - взять вещь 
	CGameObject::u_EventGen					(P, GE_TRADE_BUY, to_id);
	P.w_u16									(what_id);
	CGameObject::u_EventSend				(P);
}

bool is_item_in_list(CUIDragDropListEx* pList, PIItem item)
{
	for(u16 i=0;i<pList->ItemsCount();i++)
	{
		CUICellItem* cell_item = pList->GetItemIdx(i);
		for(u16 k=0;k<cell_item->ChildsCount();k++)
		{
			CUICellItem* inv_cell_item = cell_item->Child(k);
			if((PIItem)inv_cell_item->m_pData==item)
				return true;
		}
		if((PIItem)cell_item->m_pData==item)
			return true;
	}
	return false;
}

CUIActorMenuBase::CUIActorMenuBase()
{
	for (auto& highlight : m_QuickSlotsHighlight)
	{
		highlight = nullptr;
	}
	m_ArtefactSlotsHighlight.clear();
	LoadCallbackGlobals(m_isCanMoveToPartner, m_onCanMoveToPartner, "OnCanMoveToPartner");
	LoadCallbackGlobals(m_isDonateCurrentItem, m_onDonateCurrentItem, "OnDonateCurrentItem");
	LoadCallbackGlobals(m_isPropBoxAddItems, m_onPropBoxAddItems, "OnActorMenuPropBoxAddItems");
	LoadCallbackGlobals(m_isPropBoxClicked, m_onPropBoxClicked, "OnActorMenuPropBoxClicked");
	LoadCallbackGlobals(m_isInvBoxCanTakeItem, m_onInvBoxCanTakeItem, "OnInvBoxCanTakeItem");		// FFx0001
	LoadCallbackGlobals(m_isInvBoxCanPlaceItem, m_onInvBoxCanPlaceItem, "OnInvBoxCanPlaceItem");	// FFx0001
	LoadCallbackGlobals(m_isCanTake, m_onCanTake, "OnCanTake");
	LoadCallbackGlobals(m_isItemDropped, m_onItemDropped, "OnItemDropped");
	LoadCallbackGlobals(m_isItemFocusLost, m_onItemFocusLost, "OnItemFocusLost");
	LoadCallbackGlobals(m_isItemFocusReceive, m_onItemFocusReceive, "OnItemFocusReceive");

	EGameActions repeatActions[] = {
		kUI_LEFT, kUI_RIGHT, kUI_UP, kUI_DOWN,
		kUI_SECONDARY_LEFT, kUI_SECONDARY_RIGHT, kUI_SECONDARY_UP, kUI_SECONDARY_DOWN,
		kUI_TAB_SECONDARY_LEFT, kUI_TAB_SECONDARY_RIGHT
	};

	for (int i = 0; i < sizeof(repeatActions) / sizeof(repeatActions[0]); ++i)
		ActionRepeaters()->Register(this, repeatActions[i]);
}

CUIActorMenuBase::~CUIActorMenuBase()
{
	ActionRepeaters()->UnregisterOwner(this);

	xr_delete(m_pInventorySorter);

	xr_delete(m_ui_navigation_selector);
	xr_delete(m_ui_aux_selector);
	xr_delete(m_message_box_yes_no);
	xr_delete(m_message_box_ok);
	xr_delete(m_pItemDropAmountWnd);

	ClearAllLists();

	for (size_t i = 0; i < m_ArtefactSlotsHighlight.size(); i++)
	{
		m_ArtefactSlotsHighlight[i] = nullptr;
		m_belt_list_over[i] = nullptr;
	}
}


void CUIActorMenuBase::InitSlots(CUIXml& uiXml)
{
	for (u8 i = 0; i <= LAST_SLOT; ++i)
	{
		m_pInvList[i] = nullptr;
		m_pInvSlotHighlight[i] = nullptr;
		m_pInvSlotProgressLegacy[i] = nullptr;
		m_pInvSlotProgressPercent[i] = nullptr;
	}

	XML_NODE* stored_root = uiXml.GetLocalRoot();
	XML_NODE* node = uiXml.NavigateToNode("inventory_slot_wnd", 0);
	if (!node)
	{
		return;
	}

	const int SlotCount = std::min(uiXml.GetNodesNum(node, "slot"), static_cast<int>(LAST_SLOT));
	for (int i = 1; i <= SlotCount; ++i)
	{
		uiXml.SetLocalRoot(node);
		XML_NODE* slot_node = uiXml.NavigateToNode("slot", i - 1);
		uiXml.SetLocalRoot(slot_node);

		if (uiXml.GetNodesNum(slot_node, "slot_dragdrop") == 0)
			continue;

		if (i == OUTFIT_SLOT && uiXml.ReadAttribBool("slot_dragdrop", 0, "use_full_scale_icon", false))
		{
			m_pInvList[i] = new CUIOutfitDragDropList();
			if (CUIOutfitDragDropList* outfitSlot = m_pInvList[OUTFIT_SLOT]->ui_cast_outfit_dragdrop_list())
			{
				outfitSlot->SetVisualAnimation(uiXml.ReadAttrib("slot_dragdrop", 0, "full_scale_animation", "$editor"));
			}
		}
		else
		{
			m_pInvList[i] = new CUIDragDropListEx();
		}
		AttachChild(m_pInvList[i]);
		CUIXmlInitGame::InitDragDropListEx(uiXml, "slot_dragdrop", 0, m_pInvList[i]);
		m_pInvList[i]->SetAutoDelete(true);

		BindDragDropListEvents(m_pInvList[i]);

		if (uiXml.NavigateToNode("slot_highlight"))
		{
			m_pInvSlotHighlight[i] = new CUIStatic();
			AttachChild(m_pInvSlotHighlight[i]);
			CUIXmlInit::InitStatic(uiXml, "slot_highlight", 0, m_pInvSlotHighlight[i]);
			m_pInvSlotHighlight[i]->SetAutoDelete(true);
			m_pInvSlotHighlight[i]->Show(false);
		}

		const bool hasSlotProgress = uiXml.GetNodesNum(slot_node, "slot_progress") > 0;
		const bool hasSlotProgressPercent = uiXml.GetNodesNum(slot_node, "slot_progress_percent") > 0;

		if (hasSlotProgress)
		{
			m_pInvSlotProgressLegacy[i] = new CUIProgressBar();
			AttachChild(m_pInvSlotProgressLegacy[i]);
			CUIXmlInit::InitProgressBar(uiXml, "slot_progress", 0, m_pInvSlotProgressLegacy[i]);
			m_pInvSlotProgressLegacy[i]->SetAutoDelete(true);
		}

		if (hasSlotProgressPercent)
		{
			m_pInvSlotProgressPercent[i] = new CUIItemStateDisplay();
			AttachChild(m_pInvSlotProgressPercent[i]);
			CUIXmlInit::InitItemStateDisplay(uiXml, "slot_progress_percent", 0, m_pInvSlotProgressPercent[i]);
			m_pInvSlotProgressPercent[i]->SetAutoDelete(true);
		}
	}
	uiXml.SetLocalRoot(stored_root);
}

void CUIActorMenuBase::InitGamepadSelectors()
{
	m_ui_navigation_selector = new CUIFrameWindow();
	if (m_ui_navigation_selector->InitTexture("ui_inv_item_selector", false))
	{
		m_ui_navigation_selector->SetWidth(0);
		m_ui_navigation_selector->SetHeight(0);
		m_ui_navigation_selector->SetVisible(false);
		AttachChild(m_ui_navigation_selector);
	}
	else
	{
		xr_delete(m_ui_navigation_selector);
	}

	m_ui_aux_selector = new CUIFrameWindow();
	if (m_ui_aux_selector->InitTexture("ui_inv_item_selector_tri", false))
	{
		m_ui_aux_selector->SetWidth(0);
		m_ui_aux_selector->SetHeight(0);
		m_ui_aux_selector->SetVisible(false);
		AttachChild(m_ui_aux_selector);
	}
	else
	{
		xr_delete(m_ui_aux_selector);
	}
}

void CUIActorMenuBase::InitBase(CUIXml& uiXml)
{
	m_allowed_drops[iTrashSlot].push_back(iActorBag);
	m_allowed_drops[iTrashSlot].push_back(iActorSlot);
	m_allowed_drops[iTrashSlot].push_back(iActorBelt);
	m_allowed_drops[iTrashSlot].push_back(iQuickSlot);

	m_allowed_drops[iActorSlot].push_back(iActorBag);
	m_allowed_drops[iActorSlot].push_back(iActorSlot);
	m_allowed_drops[iActorSlot].push_back(iActorTrade);
	m_allowed_drops[iActorSlot].push_back(iDeadBodyBag);

	m_allowed_drops[iActorBag].push_back(iActorSlot);
	m_allowed_drops[iActorBag].push_back(iActorBelt);
	m_allowed_drops[iActorBag].push_back(iActorTrade);
	m_allowed_drops[iActorBag].push_back(iDeadBodyBag);
	m_allowed_drops[iActorBag].push_back(iActorBag);
	m_allowed_drops[iActorBag].push_back(iQuickSlot);
	
	m_allowed_drops[iActorBelt].push_back(iActorBag);
	m_allowed_drops[iActorBelt].push_back(iActorTrade);
	m_allowed_drops[iActorBelt].push_back(iDeadBodyBag);
	m_allowed_drops[iActorBelt].push_back(iActorBelt);

	m_allowed_drops[iActorTrade].push_back(iActorSlot);
	m_allowed_drops[iActorTrade].push_back(iActorBag);
	m_allowed_drops[iActorTrade].push_back(iActorBelt);
	m_allowed_drops[iActorTrade].push_back(iActorTrade);
	m_allowed_drops[iActorTrade].push_back(iQuickSlot);

	m_allowed_drops[iPartnerTradeBag].push_back(iPartnerTrade);
	m_allowed_drops[iPartnerTradeBag].push_back(iPartnerTradeBag);
	m_allowed_drops[iPartnerTrade].push_back(iPartnerTradeBag);
	m_allowed_drops[iPartnerTrade].push_back(iPartnerTrade);

	m_allowed_drops[iDeadBodyBag].push_back(iActorSlot);
	m_allowed_drops[iDeadBodyBag].push_back(iActorBag);
	m_allowed_drops[iDeadBodyBag].push_back(iActorBelt);
	m_allowed_drops[iDeadBodyBag].push_back(iDeadBodyBag);

	m_allowed_drops[iQuickSlot].push_back(iActorBag);
	m_allowed_drops[iQuickSlot].push_back(iActorTrade);

	m_cell_item_color_default = CUIXmlInit::GetColor(uiXml, "item_colors:default", 0, 0xFFFFFFFF);
	m_cell_item_color_slot = CUIXmlInit::GetColor(uiXml, "item_colors:slot", 0, m_cell_item_color_default);
	m_cell_item_color_unavaliable = CUIXmlInit::GetColor(uiXml, "item_colors:unavaliable", 0, 0xFFFF6464);

	XML_NODE* stored_root							= uiXml.GetLocalRoot	();
	uiXml.SetLocalRoot					(uiXml.NavigateToNode	("action_sounds",0));
	::Sound->create						(sounds[eSndOpen],		uiXml.Read("snd_open",			0,	"interface\\inv_open"), st_Effect, sg_SourceType);
	::Sound->create						(sounds[eSndClose],		uiXml.Read("snd_close",			0,	"interface\\inv_close"), st_Effect, sg_SourceType);
	::Sound->create						(sounds[eItemToSlot],	uiXml.Read("snd_item_to_slot",	0,	"interface\\inv_slot"), st_Effect, sg_SourceType);
	::Sound->create						(sounds[eItemToBelt],	uiXml.Read("snd_item_to_belt",	0,	"interface\\inv_belt"), st_Effect, sg_SourceType);
	::Sound->create						(sounds[eItemToRuck],	uiXml.Read("snd_item_to_ruck",	0,	"interface\\inv_ruck"), st_Effect, sg_SourceType);
	::Sound->create						(sounds[eProperties],	uiXml.Read("snd_properties",	0,	"interface\\inv_properties"), st_Effect, sg_SourceType);
	::Sound->create						(sounds[eDropItem],		uiXml.Read("snd_drop_item",		0,	"interface\\inv_drop"), st_Effect, sg_SourceType);
	::Sound->create						(sounds[eAttachAddon],	uiXml.Read("snd_attach_addon",	0,	"interface\\inv_attach_addon"), st_Effect, sg_SourceType);
	::Sound->create						(sounds[eDetachAddon],	uiXml.Read("snd_detach_addon",	0,	"interface\\inv_detach_addon"), st_Effect, sg_SourceType);
	::Sound->create						(sounds[eItemUse],		uiXml.Read("snd_item_use",		0,	"interface\\inv_slot"), st_Effect, sg_SourceType);
	if (uiXml.NavigateToNode("snd_unload_magazine", 0))
	{
		LPCSTR snd_unload = uiXml.Read("snd_unload_magazine", 0, "");
		if (snd_unload && snd_unload[0])
		{
			::Sound->create(sounds[eUnloadMagazine], snd_unload, st_Effect, sg_SourceType);
		}
	}
	uiXml.SetLocalRoot					(stored_root);

	InitDropAmountWnd();
}

CUICellItem* CUIActorMenuBase::CurrentItem()
{
	return m_pCurrentCellItem;
}

PIItem CUIActorMenuBase::CurrentIItem()
{
	if (m_pCurrentCellItem == nullptr || !m_pCurrentCellItem->HasValidInventoryBinding())
	{
		return nullptr;
	}

	return (PIItem)m_pCurrentCellItem->m_pData;
}

float CUIActorMenuBase::CalcItemsWeight(CUIDragDropListEx* pList)
{
	float res = 0.0f;

	for( u32 i = 0; i < pList->ItemsCount(); ++i )
	{
		CUICellItem* itm	= pList->GetItemIdx(i);
		PIItem	iitem		= (PIItem)itm->m_pData;
		res					+= iitem->m_pInventory ? iitem->m_pInventory->CalcItemWeight(iitem) : iitem->Weight();
		for( u32 j = 0; j < itm->ChildsCount(); ++j )
		{
			PIItem	jitem	= (PIItem)itm->Child(j)->m_pData;
			res += jitem->m_pInventory ? jitem->m_pInventory->CalcItemWeight(jitem) : jitem->Weight();
		}
	}
	return res;
}

bool CUIActorMenuBase::CanMoveToPartner(PIItem pItem)
{
	if(!pItem->CanTrade())
		return false;

	if ( !GetPartner()->trade_parameters().enabled(
		CTradeParameters::action_buy(0), pItem->object().cNameSect() ) )
	{
		return false;
	}

	if(pItem->GetCondition()<GetPartner()->trade_parameters().buy_item_condition_factor)
		return false;

	float r1				= CalcItemsWeight( GetTradeActorList() );		// actor
	float r2				= CalcItemsWeight( GetTradePartnerList() );	// partner
	float itmWeight = pItem->m_pInventory ? pItem->m_pInventory->CalcItemWeight(pItem) : pItem->Weight();
	float partner_inv_weight = GetPartner()->inventory().CalcTotalWeight();
	float partner_max_weight = GetPartner()->MaxCarryWeight();

	if ( partner_inv_weight - r2 + r1 + itmWeight > partner_max_weight )
	{
		return false;
	}

	if (m_isCanMoveToPartner)
	{
		luabind::functor<bool> funct;
		R_ASSERT2(ai().script_engine().functor(m_onCanMoveToPartner, funct), "failed to get OnCanMoveToPartner functor");
		
		if (funct(GetPartner()->cast_game_object()->lua_game_object(), pItem->object().lua_game_object(), r1, r2, itmWeight, partner_inv_weight, partner_max_weight) == false)
			return false;
	}

	return true;
}

bool CUIActorMenuBase::CanUpgradeItem( PIItem item )
{
	VERIFY( item );

	if (g_pGameLevel && Level().m_upgrade_manager && Level().m_upgrade_manager->IsSelfMechanicItem(*item))
	{
		return true;
	}

	const char* item_name = item->m_section_id.c_str();
	const char* partner = GetPartner() ? GetPartner()->CharacterInfo().Profile().c_str() : Actor()->CharacterInfo().Profile().c_str();
	const char* section = GetPartner() ? GetPartner()->cast_game_object()->cNameSect_str() : Actor()->cast_game_object()->cNameSect_str();
		
	luabind::functor<bool> funct; 
	R_ASSERT2(
		ai().script_engine().functor( "inventory_upgrades.can_upgrade_item", funct ),
		make_string<const char*>( "Failed to get functor <inventory_upgrades.can_upgrade_item>, item = %s, mechanic = %s", item_name, partner )
		);

	return funct( item_name, partner, section);
}

void CUIActorMenuBase::PlaySnd(eActorMenuSndAction a)
{
	if (sounds[a].handle())
		sounds[a].play(nullptr, sm_2D);
}

CUIDragDropListEx* CUIActorMenuBase::GetListByType(EDDListType t)
{
	switch(t)
	{
		case iActorBag:
			{
				if(m_currMenuMode==mmTrade)
					return GetTradeActorBagList();
				else
					return GetActorList();
			}break;
		case iDeadBodyBag:
			{
				return GetPartnerList();
			}break;
		case iActorBelt:
			{
				return GetBeltList();
			}break;
		default:
			{
				R_ASSERT("invalid call");
			}break;
	}
	return nullptr;
}

void CUIActorMenuBase::ColorizeItem(CUICellItem* itm, bool colorize)
{
	PIItem iitm = (PIItem)itm->m_pData;
	if( colorize )
	{
		itm->SetTextureColor( m_cell_item_color_unavaliable );
	}
	else if (iitm && !m_pInvList[iitm->CurrSlot()] && iitm->m_pInventory && iitm->m_pInventory->ItemFromSlot(iitm->BaseSlot()) == iitm)
	{
		itm->SetTextureColor( m_cell_item_color_slot );
	}
	else
	{
		itm->SetTextureColor( m_cell_item_color_default );
	}
}

bool  CUIActorMenuBase::AllowItemDrops(EDDListType from, EDDListType to)
{
	xr_vector<EDDListType>& v = m_allowed_drops[to];
	xr_vector<EDDListType>::iterator it = std::find(v.begin(), v.end(), from);

	return(it!=v.end());
}

u32 CUIActorMenuBase::CalcItemsPrice(CUIDragDropListEx* pList, CTrade* pTrade, bool bBuying)
{
	u32 iPrice				= 0;
	
	for (u32 i = 0; i < pList->ItemsCount(); ++i)
	{
		CUICellItem* itm	= pList->GetItemIdx(i);
		PIItem iitem		= (PIItem)itm->m_pData;
		iPrice				+= pTrade->GetItemPrice(iitem, bBuying);

		for (u32 j = 0; j < itm->ChildsCount(); ++j)
		{
			PIItem jitem	= (PIItem)itm->Child(j)->m_pData;
			iPrice			+= pTrade->GetItemPrice(jitem, bBuying);
		}
	}

	return					iPrice;
}

bool CUIActorMenuBase::CanSetItemToList(PIItem item, CUIDragDropListEx* l, u16& ret_slot)
{
	u16 item_slot = item->BaseSlot();
	if (GetSlotList(item_slot) == l)
	{
		ret_slot	= item_slot;
		return		true;
	}

	// Sidearm items keep BaseSlot INV_SLOT_2; map drops onto the dedicated holster list to PISTOL_SLOT_NEW.
	if (m_pInvList[PISTOL_SLOT_NEW] && l == m_pInvList[PISTOL_SLOT_NEW] && item_slot == INV_SLOT_2)
	{
		if (GetInventoryOwner()->inventory().CanPutInSlot(item, PISTOL_SLOT_NEW, true))
		{
			ret_slot	= PISTOL_SLOT_NEW;
			return		true;
		}
		return false;
	}

	if (InventoryHolsterPistolSlotActiveInSettings() &&
		m_pInvList[PISTOL_SLOT_NEW] &&
		l == m_pInvList[INV_SLOT_2] &&
		InventoryHolsterExclusivePistolFootprint(item))
	{
		if (GetInventoryOwner()->inventory().CanPutInSlot(item, PISTOL_SLOT_NEW, true))
		{
			ret_slot	= PISTOL_SLOT_NEW;
			return		true;
		}
	}

	if (item_slot == INV_SLOT_3 && l == m_pInvList[INV_SLOT_2] && !InventorySecondarySlotPairingStrict())
	{
		ret_slot	= INV_SLOT_2;
		return		true;
	}

	if (item_slot == INV_SLOT_2 && l == m_pInvList[INV_SLOT_3] && !InventorySecondarySlotPairingStrict())
	{
		ret_slot	= INV_SLOT_3;
		return		true;
	}

	return false;
}

void CUIActorMenuBase::UpdateConditionProgressBars()
{
	for (u8 i = 1; i <= LAST_SLOT; ++i)
	{
		PIItem itm = GetInventoryOwner()->inventory().ItemFromSlot(i);
		const bool hasLegacy = m_pInvSlotProgressLegacy[i] != nullptr;
		const bool hasPercent = m_pInvSlotProgressPercent[i] != nullptr;

		if (!hasLegacy && !hasPercent)
		{
			continue;
		}

		if (!itm)
		{
			if (hasLegacy)
			{
				m_pInvSlotProgressLegacy[i]->Show(false);
			}
			if (hasPercent)
			{
				m_pInvSlotProgressPercent[i]->Show(false);
			}
			continue;
		}

		const InventoryUtilities::ConditionDisplayParams display =
			InventoryUtilities::GetConditionDisplayParams(itm);

		if (hasLegacy)
		{
			m_pInvSlotProgressLegacy[i]->SetGradientPosition(display.GradientPosition);
			m_pInvSlotProgressLegacy[i]->SetProgressPos(display.state);
			m_pInvSlotProgressLegacy[i]->ShowBackground(!display.hideBackground);
			m_pInvSlotProgressLegacy[i]->Show(true);
		}

		if (hasPercent)
		{
			CUIItemStateDisplay* stateDisplay = m_pInvSlotProgressPercent[i];
			stateDisplay->SetGradientPosition(display.GradientPosition);
			stateDisplay->Show(true);

			CEatableItem* eatableItem = itm->cast_eatable_item();
			if (stateDisplay->GetPercentFormat() == CUIItemStateDisplay::EPercentFormat::Portion &&
				eatableItem != nullptr &&
				display.usePortion &&
				display.portionMax > 1)
			{
				stateDisplay->SetPortion(display.portionCurrent, display.portionMax);
			}
			else
			{
				stateDisplay->SetState(display.state);
			}
		}
	}

	//Highlight 'equipped' items in actor bag
	CUIDragDropListEx* slot_list = GetActorList();
	if (slot_list)
	{
		u32 const cnt = slot_list->ItemsCount();
		for (u32 i = 0; i < cnt; ++i)
		{
			CUICellItem* ci = slot_list->GetItemIdx(i);
			PIItem item = (PIItem)ci->m_pData;
			if (!item)
				continue;

			if (item->m_highlight_equipped && item->m_pInventory && item->m_pInventory->ItemFromSlot(item->BaseSlot()) == item)
				ci->m_select_equipped = true;
			else
				ci->m_select_equipped = false;
		}
	}
}

EDDListType CUIActorMenuBase::GetListType(CUIDragDropListEx* l)
{
	if(l==GetActorList() && GetActorList())			return iActorBag;
	if(l==GetBeltList() && GetBeltList())			return iActorBelt;

	for (u8 i = 1; i <= LAST_SLOT; ++i)
	{
		if (m_pInvList[i] && m_pInvList[i] == l)
			return iActorSlot;
	}

	if(l==GetTradeActorBagList() && GetTradeActorBagList())			return iActorBag;
	if(l==GetTradeActorList() && GetTradeActorList())			return iActorTrade;
	if(l==GetTradePartnerBagList() && GetTradePartnerBagList())		return iPartnerTradeBag;
	if(l==GetTradePartnerList() && GetTradePartnerList())			return iPartnerTrade;
	if(l==GetPartnerList() && GetPartnerList())			return iDeadBodyBag;

	if(l==m_pQuickSlot && m_pQuickSlot)					return iQuickSlot;
	if(l==m_pTrashList && m_pTrashList)					return iTrashSlot;

	R_ASSERT(false, "Invalid call in function", __FUNCTION__);
	
	return iInvalid;
}

CUIDragDropListEx* CUIActorMenuBase::GetSlotList(u16 slot_idx)
{
	if (slot_idx == NO_ACTIVE_SLOT)
	{
		return nullptr;
	}

	if (m_pInvList[slot_idx])
		return m_pInvList[slot_idx];

	if (m_currMenuMode == mmTrade)
		return GetTradeActorBagList();

	return GetActorList();
}

CUIDragDropListEx* CUIActorMenuBase::GetDisplayListForItem(PIItem item, const SInvItemPlace& place)
{
	if (item == nullptr)
	{
		return nullptr;
	}

	if (place.type == eItemPlaceSlot)
	{
		const u16 slotId = place.slot_id;
		if (IsSlotHiddenInUi(slotId))
		{
			if (slotId == GRENADE_SLOT)
			{
				if (!ShouldDisplayGrenadeInBag())
				{
					return nullptr;
				}
			}

			if (m_currMenuMode == mmTrade)
			{
				return GetTradeActorBagList();
			}
			return GetActorList();
		}

		return GetSlotList(slotId);
	}

	if (place.type == eItemPlaceBelt)
	{
		return GetListByType(iActorBelt);
	}

	if (item->parent_id() == GetInventoryOwner()->object_id())
	{
		return GetListByType(iActorBag);
	}

	return GetListByType(iDeadBodyBag);
}

bool CUIActorMenuBase::IsSlotHiddenInUi(u16 slot_idx) const
{
	if (slot_idx == NO_ACTIVE_SLOT || slot_idx > LAST_SLOT)
	{
		return false;
	}

	return m_pInvList[slot_idx] == nullptr;
}

bool CUIActorMenuBase::ShouldDisplayGrenadeInBag() const
{
	if (m_currMenuMode != mmInventory || !m_pInventorySorter ||
		m_pInventorySorter->GetSystem() != EInventorySortSystem::Categories)
	{
		return true;
	}

	const EInventorySortCategory category = SortSlots[GetActiveBagListSlot()].Category;
	return category == EInventorySortCategory::All || category == EInventorySortCategory::Ammo;
}

CUIActorMenuBase::ESortTabsLayoutSlot CUIActorMenuBase::GetActiveBagListSlot() const
{
	if (m_currMenuMode == mmUpgrade)
	{
		return eSortTabsUpgrade;
	}

	if (m_currMenuMode == mmTrade)
	{
		return eSortTabsTradeActor;
	}

	return eSortTabsInventory;
}

void CUIActorMenuBase::PrepareBagItemList(TIItemContainer& items, ESortTabsLayoutSlot slot) const
{
	if (m_pInventorySorter && m_pInventorySorter->GetSystem() == EInventorySortSystem::Ordering)
	{
		const SSortSlot& state = SortSlots[slot];
		m_pInventorySorter->ApplyOrder(items, state.OrderMode, state.Options);
		return;
	}

	std::sort(items.begin(), items.end(), InventoryUtilities::GreaterRoomInRuck);
	if (m_pInventorySorter)
	{
		m_pInventorySorter->FilterByCategory(items, SortSlots[slot].Category);
	}
}

void CUIActorMenuBase::ApplyListPlacement(CUIDragDropListEx& list, ESortTabsLayoutSlot slot) const
{
	list.SetStrictOrder(m_pInventorySorter && m_pInventorySorter->GetSystem() == EInventorySortSystem::Ordering &&
		SortSlots[slot].OrderMode != EInventoryOrderMode::General);
}

TIItemContainer CUIActorMenuBase::CollectActorBagItems()
{
	CInventory& inventory = GetInventoryOwner()->inventory();
	TIItemContainer items = inventory.m_ruck;
	if (IsSlotHiddenInUi(GRENADE_SLOT) && ShouldDisplayGrenadeInBag())
	{
		if (PIItem grenade = inventory.ItemFromSlot(GRENADE_SLOT))
		{
			items.push_back(grenade);
		}
	}

	std::erase_if(items, [](PIItem item) { return !item || smart_cast<CMPPlayersBag*>(&item->object()); });
	PrepareBagItemList(items, GetActiveBagListSlot());
	return items;
}

CUIDragDropListEx* CUIActorMenuBase::GetSidearmDragDropList() const
{
	if (m_pInvList[PISTOL_SLOT_NEW] != nullptr)
	{
		return m_pInvList[PISTOL_SLOT_NEW];
	}
	return m_pInvList[INV_SLOT_2];
}

CUIDragDropListEx* CUIActorMenuBase::GetPrimaryDragDropList() const
{
	return m_pInvList[INV_SLOT_3];
}

#define CLEAR_LIST(list) if (list) list->ClearAll(true);
void CUIActorMenuBase::ClearAllLists()
{
	LastTransferItem = u16(-1);
	InvalidateAllTransientCellRefs();

	CLEAR_LIST(GetActorList())
	CLEAR_LIST(GetBeltList())

	for (u8 i = 1; i <= LAST_SLOT; ++i)
	{
		if (m_pInvSlotHighlight[i])
		{
			m_pInvSlotHighlight[i]->Show(false);
		}
		CLEAR_LIST(m_pInvList[i])
	}

	CLEAR_LIST(m_pQuickSlot)

	CLEAR_LIST(GetTradeActorBagList())
	CLEAR_LIST(GetTradeActorList())
	CLEAR_LIST(GetTradePartnerBagList())
	CLEAR_LIST(GetTradePartnerList())
	CLEAR_LIST(GetPartnerList())
}

void CUIActorMenuBase::InvalidateAllTransientCellRefs()
{
	m_pCurrentCellItem = nullptr;
	m_cell_lastFocusRecivedItem = nullptr;
	m_lastFocusRecivedItem = nullptr;
	m_lastFocusLostItem_id = u16(-1);
	CUICellItem::m_mouse_selected_item = nullptr;
	InvalidateDerivedCellRefsForList(nullptr);
	InfoCurItem(nullptr);
	UIInventoryInvalidation::EndDragSession();
}

void CUIActorMenuBase::InvalidateTransientCellRefsForList(CUIDragDropListEx* list)
{
	if (list == nullptr)
	{
		InvalidateAllTransientCellRefs();
		return;
	}

	auto belongsToList = [list](CUICellItem* cell) -> bool
	{
		return cell != nullptr && cell->OwnerList() == list;
	};

	if (belongsToList(m_pCurrentCellItem))
	{
		m_pCurrentCellItem = nullptr;
		InfoCurItem(nullptr);
	}

	if (belongsToList(m_cell_lastFocusRecivedItem))
	{
		m_cell_lastFocusRecivedItem = nullptr;
	}

	if (belongsToList(CUICellItem::m_mouse_selected_item))
	{
		CUICellItem::m_mouse_selected_item = nullptr;
	}

	InvalidateDerivedCellRefsForList(list);
}

void CUIActorMenuBase::InvalidateTransientCellRefsForCell(CUICellItem* cell)
{
	if (cell == nullptr)
	{
		return;
	}

	if (m_pCurrentCellItem == cell)
	{
		m_pCurrentCellItem = nullptr;
		InfoCurItem(nullptr);
	}

	if (m_cell_lastFocusRecivedItem == cell)
	{
		m_cell_lastFocusRecivedItem = nullptr;
	}

	if (CUICellItem::m_mouse_selected_item == cell)
	{
		CUICellItem::m_mouse_selected_item = nullptr;
	}

	InvalidateDerivedCellRefsForCell(cell);
}

void CUIActorMenuBase::OnDragDropListContentReset(CUIDragDropListEx* list)
{
	InvalidateTransientCellRefsForList(list);
}

void CUIActorMenuBase::InitInventoryContents(CUIDragDropListEx* pBagList)
{
	ClearAllLists				();
	m_pMouseCapturer			= nullptr;
	m_UIPropertiesBox->Hide		();
	SetCurrentItem				(nullptr);

	if (GetInventoryOwner())
	{
		GetInventoryOwner()->inventory().RepairItemPlacements();
	}

	for (u8 i = 1; i <= LAST_SLOT; ++i)
	{
		if (m_pInvList[i])
			InitCellForSlot(i);
		else
		{
			if (i != BOLT_SLOT && i != PDA_SLOT && !GetInventoryOwner()->inventory().SlotIsPersistent(i))
				InitCellForSlot(i);
		}
	}


	CUIDragDropListEx* curr_list = GetBeltList();
	TIItemContainer::iterator itb = GetInventoryOwner()->inventory().m_belt.begin();
	TIItemContainer::iterator ite = GetInventoryOwner()->inventory().m_belt.end();
	if (curr_list)
	{
		for (; itb != ite; ++itb)
		{
			CUICellItem* itm = create_cell_item(*itb);
			curr_list->SetItem(itm);
			if (GetPartner() || GetInvBox())
			{
				ColorizeItem(itm, m_currMenuMode == mmTrade ? !CanMoveToPartner(*itb) : false);
			}
		}
	}

	ApplyListPlacement(*pBagList, GetActiveBagListSlot());
	for (PIItem item : CollectActorBagItems())
	{
		CUICellItem* itm = create_cell_item(item);
		pBagList->SetItem(itm);
		if (GetPartner() || GetInvBox())
		{
			ColorizeItem(itm, m_currMenuMode == mmTrade ? !CanMoveToPartner(item) : false);
		}
	}

	if (m_pQuickSlot)
		m_pQuickSlot->ReloadReferences(GetInventoryOwner());
}

void CUIActorMenuBase::InitCellForSlot( u16 slot_idx )
{
	VERIFY( KNIFE_SLOT <= slot_idx && slot_idx <= LAST_SLOT );
	PIItem item	= GetInventoryOwner()->inventory().ItemFromSlot(slot_idx);
	if ( !item )
	{
		return;
	}

	if (slot_idx == GRENADE_SLOT && IsSlotHiddenInUi(slot_idx))
	{
		return;
	}

	CUIDragDropListEx* curr_list	= GetSlotList( slot_idx );
	CUICellItem* cell_item			= create_cell_item( item );
	curr_list->SetItem( cell_item );
	if (GetPartner() || GetInvBox())
	{
		ColorizeItem(cell_item, m_currMenuMode == mmTrade ? !CanMoveToPartner(item) : false);
	}
}

void CUIActorMenuBase::UpdateDeadBodyBagList()
{
	if (!GetPartnerList())
	{
		return;
	}

	GetPartnerList()->ClearAll(true);
	ApplyListPlacement(*GetPartnerList(), eSortTabsDeadBody);

	TIItemContainer items_list;
	if (GetPartner())
	{
		GetPartner()->inventory().AddAvailableItems(items_list, false);
	}
	else
	{
		VERIFY(GetInvBox());
		GetInvBox()->set_in_use(true);
		GetInvBox()->AddAvailableItems(items_list);
	}

	PrepareBagItemList(items_list, eSortTabsDeadBody);

	for (PIItem item : items_list)
	{
		CUICellItem* itm = create_cell_item(item);
		GetPartnerList()->SetItem(itm);
	}

	UpdateDeadBodyBag();
}

void CUIActorMenuBase::UpdateItemsPlace()
{
	switch ( m_currMenuMode )
	{
	case mmUndefined:
		break;
	case mmInventory:
		break;
	case mmTrade:
		UpdatePrices();
		break;
	case mmUpgrade:
		SetupUpgradeItem();
		break;
	case mmDeadBodySearch:
		UpdateDeadBodyBag();
		break;
	default:
		R_ASSERT(0);
		break;
	}

	if ( GetInventoryOwner() )
	{
		UpdateOutfit();
		UpdateActor();
	}
}

void CUIActorMenuBase::InitPartnerInventoryContents()
{
	GetTradePartnerBagList()->ClearAll(true);
	ApplyListPlacement(*GetTradePartnerBagList(), eSortTabsTradePartner);

	TIItemContainer					items_list;
	GetPartner()->inventory().AddAvailableItems(items_list, true);
	PrepareBagItemList(items_list, eSortTabsTradePartner);

	TIItemContainer::iterator itb = items_list.begin();
	TIItemContainer::iterator ite = items_list.end();
	for( ; itb != ite; ++itb ) 
	{
		if(!is_item_in_list(GetTradePartnerList(), *itb))
		{
			CUICellItem* itm			= create_cell_item( *itb );
			GetTradePartnerBagList()->SetItem(itm);
		}
	}
	m_trade_partner_inventory_state = GetPartner()->inventory().ModifyFrame();
}


// Controller UI

bool CUIActorMenuBase::MoveAreaSelector(eUIDirection4 dir)
{
	xr_vector<WND_SELECTOR_INFO>& uiNaviList = m_ui_navigation_lists[m_currMenuMode];
	for (xr_vector<WND_SELECTOR_INFO>::iterator it = uiNaviList.begin(); it != uiNaviList.end(); ++it)
	{
		const WND_SELECTOR_INFO& wsinfo = *it;
		if (wsinfo.pWnd == m_ui_navigation_selection)
		{
			switch (dir)
			{
				case eUIDirection4_Left:
				{
					if (wsinfo.pWndLeft)
					{
						SetAreaSelectionTo(wsinfo.pWndLeft);
						return true;
					}
					break;
				}
				case eUIDirection4_Right:
				{
					if (wsinfo.pWndRight)
					{
						SetAreaSelectionTo(wsinfo.pWndRight);
						return true;
					}
					break;
				}
				case eUIDirection4_Up:
				{
					if (wsinfo.pWndTop)
					{
						SetAreaSelectionTo(wsinfo.pWndTop);
						return true;
					}
					break;
				}
				case eUIDirection4_Down:
				{
					if (wsinfo.pWndBottom)
					{
						SetAreaSelectionTo(wsinfo.pWndBottom);
						return true;
					}
					break;
				}
			}
			return false;
		}
	}
	return false;
}

eUIDirection4 CUIActorMenuBase::GetNaviDirection(CUIWindow* pWndFrom, CUIWindow* pWndTo)
{
	xr_vector<WND_SELECTOR_INFO>& naviList = m_ui_navigation_lists[m_currMenuMode];
	for (xr_vector<WND_SELECTOR_INFO>::iterator it = naviList.begin(); it != naviList.end(); ++it)
	{
		if (it->pWnd == pWndFrom)
		{
			if (it->pWndLeft == pWndTo) return eUIDirection4::eUIDirection4_Left;
			else if (it->pWndRight == pWndTo) return eUIDirection4::eUIDirection4_Right;
			else if (it->pWndTop == pWndTo) return eUIDirection4::eUIDirection4_Up;
			else if (it->pWndBottom == pWndTo) return eUIDirection4::eUIDirection4_Down;
		}
	}

	return eUIDirection4::eUIDirection4_None;
}


void CUIActorMenuBase::SetAreaSelectionTo(CUIWindow* pSelection)
{
	if (pSelection == m_ui_navigation_selection || !m_ui_navigation_selector)
		return;

	InfoCurItem(nullptr);

	// Deselect old wnd
	CUIWindow* pOldNavSelection = m_ui_navigation_selection;
	if (m_ui_navigation_selection)
	{
		CUIDragDropListEx* pDragDropList = dynamic_cast<CUIDragDropListEx*>(m_ui_navigation_selection);
		if (pDragDropList)
			pDragDropList->SetControllerFocusOut();
	}

	m_ui_navigation_selection = pSelection;

	// Update selector frame
	if (m_ui_navigation_selection != nullptr)
	{
		Fvector2 frmSize = { 0, 0 };
		Fvector2 frmPos = { 0, 0 };

		CUIDragDropListEx* pDragDropList = dynamic_cast<CUIDragDropListEx*>(m_ui_navigation_selection);
		if (pDragDropList)
		{
			frmSize = pSelection->GetWndSize();
			frmSize.add(m_selectorPadding * 2);

			pSelection->GetAbsolutePos(frmPos);
			frmPos.sub(m_selectorPadding);
			frmPos.x -= m_wndPos.x;
			frmPos.y -= m_wndPos.y;

			// If previous selection was a CUIDragDropListEx too
			// try placing an internal selector close to the internal selector of the old list
			// for slots move selector to the only 1 item that is in the list
			bool bSetDefaultSelectorPos = true;
			if (GetListType(pDragDropList) == EDDListType::iActorSlot)
			{
				if (pDragDropList->ItemsCount() > 0)
				{
					CUICellItem* pItem = pDragDropList->GetItemIdx(0);
					R_ASSERT(pItem);
					if (pItem && pDragDropList->MoveSelectorToItem(pItem))
					{
						bSetDefaultSelectorPos = false;
					}
				}
			}
			else
			{
				CUIDragDropListEx* pOldList = dynamic_cast<CUIDragDropListEx*>(pOldNavSelection);
				if (pOldList && pOldList->HasCells() && pDragDropList->HasCells())
				{
					CUICellContainer* pOldContainer = pOldList->GetContainer();
					CUICellContainer* pNewContainer = pDragDropList->GetContainer();

					Irect oldSelectorArea = pOldContainer->GetSelectorArea();
					Ivector2 selectorPos = { 0,0 };

					// direction they moved to reach us
					eUIDirection4 dir = GetNaviDirection(pOldList, pDragDropList);
					switch (dir)
					{
						case eUIDirection4::eUIDirection4_Left:
						{
							selectorPos.y = oldSelectorArea.y1;
							selectorPos.x = pNewContainer->CellsCapacity().x - 1;
							bSetDefaultSelectorPos = false;
							break;
						}
						case eUIDirection4::eUIDirection4_Right:
						{
							selectorPos.y = oldSelectorArea.y1;
							selectorPos.x = 0;
							bSetDefaultSelectorPos = false;
							break;
						}
						case eUIDirection4::eUIDirection4_Down:
						{
							selectorPos.x = oldSelectorArea.x1;
							selectorPos.y = 0;
							bSetDefaultSelectorPos = false;
							break;
						}
						case eUIDirection4::eUIDirection4_Up:
						{
							selectorPos.x = oldSelectorArea.x1;
							selectorPos.y = pNewContainer->CellsCapacity().y - 1;
							bSetDefaultSelectorPos = false;
							break;
						}
					}

					if (!bSetDefaultSelectorPos)
					{
						Irect selector;
						selector.lt = selectorPos;
						selector.x2 = selector.x1 + 1;
						selector.y2 = selector.y1 + 1;
						pDragDropList->SetControllerFocusIn(selector);
					}
				}
			}
			
			if (bSetDefaultSelectorPos)
			{
				pDragDropList->SetControllerFocusIn({ 0,0,1,1 });
			}
		}

		if (frmSize.x > 0 && frmSize.y > 0)
		{
			m_ui_navigation_selector->SetWndSize(frmSize);
			m_ui_navigation_selector->SetWndPos(frmPos);
			m_ui_navigation_selector_shown = true;
		}
		else
		{
			m_ui_navigation_selector_shown = false;
		}
	}
	else
	{
		m_ui_navigation_selector_shown = false;
	}

	ShowSortTabsForCurrentMode();
}

void CUIActorMenuBase::UpdateSortTabCaptions(CUITabControl& tabs, EInventorySortSystem system, const SSortSlot& slot) const
{
	if (!m_pInventorySorter)
	{
		return;
	}

	for (CUITabButton* button : *tabs.GetButtonsVector())
	{
		const SInventorySortInfo* info = nullptr;
		std::optional<EInventoryOrderMode> mode;

		if (system == EInventorySortSystem::Ordering)
		{
			mode = m_pInventorySorter->FindOrderMode(button->m_btn_id);
			if (mode)
			{
				info = &m_pInventorySorter->GetOrderModeInfo(*mode);
			}
		}
		else if (const auto category = m_pInventorySorter->FindCategory(button->m_btn_id))
		{
			info = m_pInventorySorter->GetCategoryInfo(*category);
		}

		if (!info)
		{
			continue;
		}

		if (info->Hint.size())
		{
			button->m_hint_text = g_pStringTable->translate(info->Hint);
		}
		if (!info->ShowText || !info->Name.size())
		{
			continue;
		}

		if (mode == EInventoryOrderMode::ByType && slot.Options.TypeCycle)
		{
			const EInventorySortCategory pivot = m_pInventorySorter->GetTypeCycleCategory(slot.Options.TypeCycle);
			if (const SInventorySortCategoryInfo* typeInfo = m_pInventorySorter->GetCategoryInfo(pivot))
			{
				button->SetTextST(typeInfo->Name.c_str());
				continue;
			}
		}

		SInventoryOrderOptions options = slot.Options;
		if (const bool* isDescending = mode ? options.FindDirection(*mode) : nullptr)
		{
			string256 caption;
			xr_sprintf(caption, "%s %s", g_pStringTable->translate(info->Name).c_str(), *isDescending ? "v" : "^");
			button->SetText(caption);
			continue;
		}

		button->SetTextST(info->Name.c_str());
	}
}

bool CUIActorMenuBase::IsSortSlotVisible(ESortTabsLayoutSlot slot) const
{
	switch (m_currMenuMode)
	{
	case mmInventory:
		return slot == eSortTabsInventory;
	case mmUpgrade:
		return slot == eSortTabsUpgrade;
	case mmTrade:
		return slot == eSortTabsTradeActor || slot == eSortTabsTradePartner;
	case mmDeadBodySearch:
		return slot == eSortTabsInventory || slot == eSortTabsDeadBody;
	default:
		return false;
	}
}

void CUIActorMenuBase::RefreshSortedList(ESortTabsLayoutSlot slot)
{
	switch (slot)
	{
	case eSortTabsInventory:
	case eSortTabsUpgrade:
		UpdateActorBagList();
		break;
	case eSortTabsTradeActor:
		if (m_currMenuMode == mmTrade)
		{
			UpdateTradeActorBagList();
		}
		else
		{
			UpdateActorBagList();
		}
		break;
	case eSortTabsTradePartner:
		UpdateTradePartnerBagList();
		break;
	case eSortTabsDeadBody:
		UpdateDeadBodyBagList();
		break;
	default:
		break;
	}
}

bool CUIActorMenuBase::IsSortApplied(ESortTabsLayoutSlot slot) const
{
	if (!m_pInventorySorter)
	{
		return false;
	}

	const SSortSlot& state = SortSlots[slot];
	return m_pInventorySorter->GetSystem() == EInventorySortSystem::Ordering
		? state.OrderMode != EInventoryOrderMode::General
		: state.Category != EInventorySortCategory::All;
}

void CUIActorMenuBase::FlushSortRefresh()
{
	if (!SortRefreshPending || CUIDragDropListEx::m_drag_item || m_currMenuMode == mmUndefined)
	{
		return;
	}

	SortRefreshPending = false;
	for (u8 i = 0; i < eSortTabsLayoutCount; ++i)
	{
		const auto slot = static_cast<ESortTabsLayoutSlot>(i);
		if (IsSortSlotVisible(slot) && IsSortApplied(slot))
		{
			RefreshSortedList(slot);
		}
	}
}

bool CUIActorMenuBase::CycleSortOrder(ESortTabsLayoutSlot slot)
{
	if (!m_pInventorySorter || m_pInventorySorter->GetSystem() != EInventorySortSystem::Ordering)
	{
		return false;
	}

	SSortSlot& state = SortSlots[slot];
	if (bool* isDescending = state.Options.FindDirection(state.OrderMode))
	{
		*isDescending = !*isDescending;
		return true;
	}

	if (state.OrderMode != EInventoryOrderMode::ByType)
	{
		return false;
	}

	state.Options.TypeCycle = static_cast<u8>((state.Options.TypeCycle + 1) % m_pInventorySorter->GetTypeCycleCount());
	return true;
}

void CUIActorMenuBase::SelectSortTab(ESortTabsLayoutSlot slot, const shared_str& id)
{
	if (!m_pInventorySorter)
	{
		return;
	}

	SSortSlot& state = SortSlots[slot];
	const bool isReselected = state.ActiveId.size() && state.ActiveId == id;
	state.ActiveId = id;

	if (m_pInventorySorter->GetSystem() == EInventorySortSystem::Categories)
	{
		state.Category = m_pInventorySorter->FindCategory(id).value_or(EInventorySortCategory::All);
	}
	else
	{
		state.OrderMode = m_pInventorySorter->FindOrderMode(id).value_or(EInventoryOrderMode::General);
		if (isReselected)
		{
			CycleSortOrder(slot);
		}
		if (CUITabControl* tabs = GetSortTabControl(slot))
		{
			UpdateSortTabCaptions(*tabs, EInventorySortSystem::Ordering, state);
		}
	}

	RefreshSortedList(slot);
}

void CUIActorMenuBase::ResetSortState()
{
	if (!m_pInventorySorter)
	{
		return;
	}

	const EInventorySortSystem system = m_pInventorySorter->GetSystem();
	const shared_str defaultId = system == EInventorySortSystem::Ordering ? "general" : "all";
	SortRefreshPending = false;

	for (u8 i = 0; i < eSortTabsLayoutCount; ++i)
	{
		SSortSlot& state = SortSlots[i];
		state.ActiveId = "";
		state.Category = EInventorySortCategory::All;
		state.OrderMode = EInventoryOrderMode::General;
		state.Options = m_pInventorySorter->GetDefaultOptions();

		CUITabControl* tabs = GetSortTabControl(static_cast<ESortTabsLayoutSlot>(i));
		if (!tabs)
		{
			continue;
		}

		if (tabs->SelectTabSilently(defaultId))
		{
			state.ActiveId = defaultId;
		}
		UpdateSortTabCaptions(*tabs, system, state);
	}
}

void CUIActorMenuBase::ShowSortTabsForCurrentMode()
{
	HideAllSortTabs();

	for (u8 i = 0; i < eSortTabsLayoutCount; ++i)
	{
		const auto slot = static_cast<ESortTabsLayoutSlot>(i);
		CUITabControl* tabs = GetSortTabControl(slot);
		if (tabs && IsSortSlotVisible(slot))
		{
			tabs->Show(true);
			tabs->Enable(true);
		}
	}
}

CUITabControl* CUIActorMenuBase::GetActiveSortTabControl() const
{
	const ESortTabsLayoutSlot sortSlot = GetActiveBagListSlot();
	CUITabControl* sortTabControl = GetSortTabControl(sortSlot);
	if (!sortTabControl || !sortTabControl->IsShown() || !sortTabControl->IsEnabled())
	{
		return nullptr;
	}

	return sortTabControl;
}

bool CUIActorMenuBase::ProcessSortTabKeyboardSwitch(int dik, EUIMessages keyboard_action)
{
	if (keyboard_action != WINDOW_KEY_PRESSED)
	{
		return false;
	}

	CUITabControl* tabs = GetActiveSortTabControl();
	if (!tabs)
	{
		return false;
	}

	if (IsInventorySortKey(kINV_SORT_PREV, dik, {SDL_SCANCODE_Q}))
	{
		tabs->PrevTab(true);
		return true;
	}
	if (IsInventorySortKey(kINV_SORT_NEXT, dik, {SDL_SCANCODE_E}))
	{
		tabs->NextTab(true);
		return true;
	}
	if (!IsInventorySortKey(kINV_SORT_CYCLE, dik, {SDL_SCANCODE_LALT, SDL_SCANCODE_RALT}))
	{
		return false;
	}

	const ESortTabsLayoutSlot slot = GetActiveBagListSlot();
	if (!CycleSortOrder(slot))
	{
		return false;
	}

	UpdateSortTabCaptions(*tabs, EInventorySortSystem::Ordering, SortSlots[slot]);
	RefreshSortedList(slot);
	return true;
}

void CUIActorMenuBase::Update()
{
	if (pInput->GetControllerMode())
	{
		CheckSelectors();
	}

	inherited::Update();
	FlushSortRefresh();
	if (m_ui_navigation_selector)
	{
		m_ui_navigation_selector->SetVisible(m_ui_navigation_selection && m_ui_navigation_selector_shown && pInput->GetControllerMode());
	}
	if (m_ui_aux_selector)
	{
		m_ui_aux_selector->SetVisible(m_ui_aux_selector_shown && pInput->GetControllerMode());
	}
	UpdateGamepadLegend();
}

void CUIActorMenuBase::CheckSelectors()
{
	CUIDragDropListEx* pDragDrop = dynamic_cast<CUIDragDropListEx*>(m_ui_navigation_selection);
	if (pDragDrop && pDragDrop->HasCells())
	{
		pDragDrop->UpdateSelector();

		CUICellItem* pDDSelected = pDragDrop->GetSelectedItem();
		if (pDDSelected != m_pCurrentCellItem)
		{
			SetCurrentItem(pDDSelected);
		}
	}
	else
	{
		SetCurrentItem(nullptr);
	}
}

void CUIActorMenuBase::UpdateGamepadLegend()
{
	if (!m_gamepad_legend)
		return;

	m_gamepad_legend->Show(!(m_pItemDropAmountWnd && m_pItemDropAmountWnd->IsShown()) && m_should_show_gamepad_legend);
	CUIWindow* amAction = m_gamepad_legend->FindChild("am_action");
	if (amAction)
	{
		amAction->Show(!m_UIPropertiesBox->IsShown() && m_currMenuMode != mmInventory);
		CUIStatic* amActionS = amAction->ui_cast_static();
		if (amActionS)
		{
			switch (m_currMenuMode)
			{
			case mmDeadBodySearch:
			{
				CUIDragDropListEx* pDragDropList = dynamic_cast<CUIDragDropListEx*>(m_ui_navigation_selection);
				if (pDragDropList && pDragDropList == GetActorList())
				{
					amActionS->SetTextST("ui_am_put_all");
				}
				else
				{
					amActionS->SetTextST("ui_am_take_all");
				}
				break;
			}
			case mmUpgrade:
			{
				amActionS->SetTextST("ui_am_repair");
				break;
			}
			case mmTrade:
			{
				amActionS->SetTextST("ui_am_trade");
				break;
			}
			}
		}
	}

	CUIWindow* amInfo = m_gamepad_legend->FindChild("am_info");
	if (amInfo)
	{
		amInfo->Show(!m_UIPropertiesBox->IsShown());
	}

	CUIWindow* amActions = m_gamepad_legend->FindChild("am_actions");
	if (amActions)
	{
		amActions->Show(!m_UIPropertiesBox->IsShown());
	}

	CUIWindow* amUse = m_gamepad_legend->FindChild("am_use");
	if (amUse)
	{
		CUIStatic* amUseS = amUse->ui_cast_static();
		if (amUseS)
		{
			if (m_UIPropertiesBox->IsShown())
			{
				amUseS->SetTextST("ui_am_propbox_select");
			}
			else if (m_currMenuMode == mmUpgrade)
			{
				amUseS->SetTextST("ui_am_upgrade");
			}
			else
			{
				amUseS->SetTextST("ui_am_use");
			}
		}
	}
}

bool CUIActorMenuBase::TransferStackAtCursor()
{
	const Fvector2 Position = GetUICursor().GetCursorPosition();
	for (CUIDragDropListEx* List : {GetActorList(), GetPartnerList()})
	{
		if (!List || !List->IsShown() || !List->IsEnabled() || !List->HasCells())
		{
			continue;
		}
		Frect Area;
		List->GetClientArea(Area);
		if (!Area.in(Position.x, Position.y))
		{
			continue;
		}
		CUICellItem* Cell = List->GetItemAtPos(Position);
		if (!Cell || !Cell->HasValidInventoryBinding())
		{
			break;
		}
		PIItem Item = static_cast<PIItem>(Cell->m_pData);
		const bool FromActor = List == GetActorList();
		if (FromActor != (Item->parent_id() == GetInventoryOwner()->object_id()))
		{
			return true;
		}
		if (LastTransferItem == Item->object_id() && LastTransferFromActor == FromActor)
		{
			return true;
		}
		LastTransferItem = Item->object_id();
		LastTransferFromActor = FromActor;
		const u32 Count = Cell->ChildsCount() + 1;
		if (!FromActor)
		{
			SetCurrentItem(Cell);
			TakeAllCurrentItem(Count);
		}
		else
		{
			for (u32 Index = 0; Index < Count; ++Index)
			{
				if (static_cast<PIItem>(Cell->m_pData)->parent_id() != GetInventoryOwner()->object_id() || !ToDeadBodyBag(Cell, false))
				{
					break;
				}
			}
		}
		return true;
	}
	LastTransferItem = u16(-1);
	return false;
}

bool CUIActorMenuBase::OnMouseAction( float x, float y, EUIMessages mouse_action )
{
	const bool TransferGesture = mouse_action == WINDOW_MOUSE_MOVE || mouse_action == WINDOW_LBUTTON_DOWN || mouse_action == WINDOW_LBUTTON_DB_CLICK;
	if (TransferGesture && m_currMenuMode == mmDeadBodySearch && (GetPartner() || GetInvBox()) &&
		(pInput->iGetAsyncKeyState(SDL_SCANCODE_LCTRL) || pInput->iGetAsyncKeyState(SDL_SCANCODE_RCTRL)) &&
		!GetMouseCapturer() && !CUIDragDropListEx::m_drag_item &&
		!(m_UIPropertiesBox && m_UIPropertiesBox->IsShown()) && !(m_pItemDropAmountWnd && m_pItemDropAmountWnd->IsShown()))
	{
		if (TransferStackAtCursor() && mouse_action != WINDOW_MOUSE_MOVE)
		{
			return true;
		}
	}
	else if (TransferGesture)
	{
		LastTransferItem = u16(-1);
	}
	inherited::OnMouseAction( x, y, mouse_action );
	CUIDragDropListEx::FlushPendingDragItemDestroy();
	return true; // no click`s
}

bool CUIActorMenuBase::OnKeyboardAction(int dik, EUIMessages keyboard_action)
{
	if (keyboard_action == WINDOW_KEY_PRESSED && (dik == SDL_SCANCODE_LCTRL || dik == SDL_SCANCODE_RCTRL))
	{
		LastTransferItem = u16(-1);
	}
	InfoCurItem( nullptr );
	if ( is_binded(kDROP, dik) )
	{
		if ( WINDOW_KEY_PRESSED == keyboard_action && CurrentIItem() && !CurrentIItem()->IsQuestItem()
			&& CurrentIItem()->parent_id()==GetInventoryOwner()->object_id())
		{

			SendEvent_Item_Drop		(CurrentIItem(), GetInventoryOwner()->object_id());
			SetCurrentItem			(nullptr);
		}
		return true;
	}

	if ( is_binded(kINV_UNLOAD_RUCK, dik) )
	{
		if ( WINDOW_KEY_PRESSED == keyboard_action )
		{
			UnloadAllWeaponsFromRuck();
		}
		return true;
	}

	if ( m_currMenuMode == mmInventory && is_binded(kWPN_RELOAD, dik) )
	{
		return true;
	}

	if ( is_binded(kSPRINT_TOGGLE, dik) )
	{
		if ( WINDOW_KEY_PRESSED == keyboard_action )
		{
			OnPressUserKey();
		}
		return true;
	}	

	if (ProcessSortTabKeyboardSwitch(dik, keyboard_action))
	{
		return true;
	}

	if ( is_binded(kUSE, dik) || is_binded(kINVENTORY, dik) )
	{
		if ( WINDOW_KEY_PRESSED == keyboard_action )
		{
			g_btnHint->Discard();
			for (u8 i = 1; i <= LAST_SLOT; ++i)
			{
				if (m_pInvSlotHighlight[i])
				{
					m_pInvSlotHighlight[i]->Show(false);
				}
			}
			HideDialog();

			if (GetInventoryOwner()->IsTalking())
			{
				CurrentGameUI()->TalkMenu->UITalkDialogWnd->Show();
			}
		}
		return true;
	}	

	if ( is_binded(kQUIT, dik) )
	{
		if ( WINDOW_KEY_PRESSED == keyboard_action )
		{
			g_btnHint->Discard();
			for (u8 i = 1; i <= LAST_SLOT; ++i)
			{
				if (m_pInvSlotHighlight[i])
				{
					m_pInvSlotHighlight[i]->Show(false);
				}
			}
			HideDialog();

			if (GetInventoryOwner()->IsTalking())
			{
				CurrentGameUI()->TalkMenu->UITalkDialogWnd->Show();
			}
		}
		return true;
	}

#ifdef DEBUG
	if (WINDOW_KEY_PRESSED == keyboard_action)
	{
		{
			if (SDL_SCANCODE_KP_7 == dik && CurrentIItem() && CurrentIItem()->IsUsingCondition())
			{
				CurrentIItem()->ChangeCondition(-0.05f);
				UpdateConditionProgressBars();
				m_pCurrentCellItem->UpdateConditionProgressBar();
			}
			else if (SDL_SCANCODE_KP_8 == dik && CurrentIItem() && CurrentIItem()->IsUsingCondition())
			{
				CurrentIItem()->ChangeCondition(0.05f);
				UpdateConditionProgressBars();
				m_pCurrentCellItem->UpdateConditionProgressBar();
			}
		}
	}
#endif
	if( inherited::OnKeyboardAction(dik,keyboard_action) )return true;

	return false;
}

bool CUIActorMenuBase::OnKeyboardHold(int dik)
{
	return GetActiveSortTabControl() &&
		(IsInventorySortKey(kINV_SORT_PREV, dik, {SDL_SCANCODE_Q}) || IsInventorySortKey(kINV_SORT_NEXT, dik, {SDL_SCANCODE_E}));
}

bool CUIActorMenuBase::OnGamepadKeyAction(int id, EUIMessages gamepad_action)
{
	// PropertyBox processes input here for example
	if (inherited::OnGamepadKeyAction(id, gamepad_action))
		return true;

	if (WINDOW_KEY_PRESSED == gamepad_action)
	{
		if (m_ui_navigation_selection)
		{
			if (is_binded(kUI_BACK, id) || is_binded(kQUIT, id))
			{
				if (m_bShowInfoWnds)
				{
					m_bShowInfoWnds = false;
					if (AnyInfoWindowOpen())
						return true;
					// Else let others process it
				}

				if (m_AuxMode != eAuxMode_None)
				{
					SetAuxMode(eAuxMode_None);
					return true;
				}
			}

			if (m_AuxMode == eAuxMode_None)
			{
				// Move UI primary(group) selector
				if (is_binded(kUI_SECONDARY_LEFT, id))
				{
					if (!any_binded_key_for_action_pressed_c(kUI_SECONDARY_RIGHT))
						MoveAreaSelector(eUIDirection4_Left);
					ActionRepeaters()->SetActionStarted(this, kUI_SECONDARY_LEFT);
					return true;
				}
				else if (is_binded(kUI_SECONDARY_RIGHT, id))
				{
					if (!any_binded_key_for_action_pressed_c(kUI_SECONDARY_LEFT))
						MoveAreaSelector(eUIDirection4_Right);
					ActionRepeaters()->SetActionStarted(this, kUI_SECONDARY_RIGHT);
					return true;
				}
				else if (is_binded(kUI_SECONDARY_UP, id))
				{
					if (!any_binded_key_for_action_pressed_c(kUI_SECONDARY_DOWN))
						MoveAreaSelector(eUIDirection4_Up);
					ActionRepeaters()->SetActionStarted(this, kUI_SECONDARY_UP);
					return true;
				}
				else if (is_binded(kUI_SECONDARY_DOWN, id))
				{
					if (!any_binded_key_for_action_pressed_c(kUI_SECONDARY_UP))
						MoveAreaSelector(eUIDirection4_Down);
					ActionRepeaters()->SetActionStarted(this, kUI_SECONDARY_DOWN);
					return true;
				}
			}

			if (is_binded(kUI_HINT, id))
			{
				VERIFY(m_ItemInfo);
				m_bShowInfoWnds = !m_bShowInfoWnds;
				return true;
			}
			else if (is_binded(kUI_ACCEPT, id))
			{
				if (m_AuxMode == eAuxMode_Upgrade && m_pUpgradeWnd->CanApplySelectedUpgrade())
				{
					m_bShowInfoWnds = false;
					m_pUpgradeWnd->ApplySelectedUpgrade();
				}
				else if (m_AuxMode == eAuxMode_None)
				{
					if (m_pCurrentCellItem)
					{
						OnItemDbClick(m_pCurrentCellItem);
					}
				}
				return true;
			}
			else if (is_binded(kUI_LEFT, id))
			{
				ActionRepeaters()->SetActionStarted(this, kUI_LEFT);
				if (!any_binded_key_for_action_pressed_c(kUI_RIGHT))
					MoveSelector(eUIDirection4_Left, true);
				return true;
			}
			else if (is_binded(kUI_RIGHT, id))
			{
				ActionRepeaters()->SetActionStarted(this, kUI_RIGHT);
				if (!any_binded_key_for_action_pressed_c(kUI_LEFT))
					MoveSelector(eUIDirection4_Right, true);
				return true;
			}
			else if (is_binded(kUI_UP, id))
			{
				ActionRepeaters()->SetActionStarted(this, kUI_UP);
				if (!any_binded_key_for_action_pressed_c(kUI_DOWN))
					MoveSelector(eUIDirection4_Up, true);
				return true;
			}
			else if (is_binded(kUI_DOWN, id))
			{
				ActionRepeaters()->SetActionStarted(this, kUI_DOWN);
				if (!any_binded_key_for_action_pressed_c(kUI_UP))
					MoveSelector(eUIDirection4_Down, true);
				return true;
			}


			CUIDragDropListEx* pDragDropList = nullptr;
			pDragDropList = dynamic_cast<CUIDragDropListEx*>(m_ui_navigation_selection);
			if (pDragDropList && m_AuxMode == eAuxMode_None)
			{
				if (is_binded(kUI_ACTION_1, id))
				{
					CUICellItem* pItem = CurrentItem();
					if (pItem)
					{
						m_bShowInfoWnds = false;
						InfoCurItem(nullptr);
						ActivatePropertiesBox();
					}
					return true;
				}
			}
		}

		if (is_binded(kACTORMENU_ACTION, id))
		{
			OnPressUserKey();
			return true;
		}
		else if (is_binded(kUI_BACK, id) || is_binded(kQUIT, id))
		{
			g_btnHint->Discard();
			for (u8 i = 1; i <= LAST_SLOT; ++i)
			{
				if (m_pInvSlotHighlight[i])
				{
					m_pInvSlotHighlight[i]->Show(false);
				}
			}
			HideDialog();

			if (GetInventoryOwner()->IsTalking())
			{
				CurrentGameUI()->TalkMenu->UITalkDialogWnd->Show();
			}
			return true;
		}
		else if (is_binded(kUI_TAB_SECONDARY_LEFT, id))
		{
			ActionRepeaters()->SetActionStarted(this, kUI_TAB_SECONDARY_LEFT);
			if (!any_binded_key_for_action_pressed_c(kUI_TAB_SECONDARY_RIGHT))
			{
				m_ItemInfo->ScrollUp();
			}
			return true;
		}
		else if (is_binded(kUI_TAB_SECONDARY_RIGHT, id))
		{
			ActionRepeaters()->SetActionStarted(this, kUI_TAB_SECONDARY_RIGHT);
			if (!any_binded_key_for_action_pressed_c(kUI_TAB_SECONDARY_LEFT))
			{
				m_ItemInfo->ScrollDown();
			}
			return true;
		}
	}
	return false;
}

bool CUIActorMenuBase::OnGamepadKeyHold(int id)
{
	if (inherited::OnGamepadKeyHold(id))
		return true;

	if (m_AuxMode == eAuxMode_None)
	{
		// Move UI primary(group) selector
		switch (get_binded_action(id, agUIGeneral))
		{
			case kUI_SECONDARY_LEFT:
			{
				if (ActionRepeaters()->CanRepeatActionNow(this, kUI_SECONDARY_LEFT) && !any_binded_key_for_action_pressed_c(kUI_SECONDARY_RIGHT))
					MoveAreaSelector(eUIDirection4_Left);
				return true;
			}
			case kUI_SECONDARY_RIGHT:
			{
				if (ActionRepeaters()->CanRepeatActionNow(this, kUI_SECONDARY_RIGHT) && !any_binded_key_for_action_pressed_c(kUI_SECONDARY_LEFT))
					MoveAreaSelector(eUIDirection4_Right);
				return true;
			}
			case kUI_SECONDARY_UP:
			{
				if (ActionRepeaters()->CanRepeatActionNow(this, kUI_SECONDARY_UP) && !any_binded_key_for_action_pressed_c(kUI_SECONDARY_DOWN))
					MoveAreaSelector(eUIDirection4_Up);
				return true;
			}
			case kUI_SECONDARY_DOWN:
			{
				if (ActionRepeaters()->CanRepeatActionNow(this, kUI_SECONDARY_DOWN) && !any_binded_key_for_action_pressed_c(kUI_SECONDARY_UP))
					MoveAreaSelector(eUIDirection4_Down);
				return true;
			}
		}
	}

	if (m_ui_navigation_selection)
	{
		switch (get_binded_action(id, agUIGeneral))
		{
			case kUI_LEFT:
			{
				if (ActionRepeaters()->CanRepeatActionNow(this, kUI_LEFT) && !any_binded_key_for_action_pressed_c(kUI_RIGHT))
					MoveSelector(eUIDirection4_Left, false);
				return true;
			}
			case kUI_RIGHT:
			{
				if (ActionRepeaters()->CanRepeatActionNow(this, kUI_RIGHT) && !any_binded_key_for_action_pressed_c(kUI_LEFT))
					MoveSelector(eUIDirection4_Right, false);
				return true;
			}
			case kUI_UP:
			{
				if (ActionRepeaters()->CanRepeatActionNow(this, kUI_UP) && !any_binded_key_for_action_pressed_c(kUI_DOWN))
					MoveSelector(eUIDirection4_Up, false);
				return true;
			}
			case kUI_DOWN:
			{
				if (ActionRepeaters()->CanRepeatActionNow(this, kUI_DOWN) && !any_binded_key_for_action_pressed_c(kUI_UP))
					MoveSelector(eUIDirection4_Down, false);
				return true;
			}
			case kUI_TAB_SECONDARY_LEFT:
			{
				if (ActionRepeaters()->CanRepeatActionNow(this, kUI_TAB_SECONDARY_LEFT) && !any_binded_key_for_action_pressed_c(kUI_TAB_SECONDARY_RIGHT))
				{
					m_ItemInfo->ScrollUp();
				}
				return true;
			}
			case kUI_TAB_SECONDARY_RIGHT:
			{
				if (ActionRepeaters()->CanRepeatActionNow(this, kUI_TAB_SECONDARY_RIGHT) && !any_binded_key_for_action_pressed_c(kUI_TAB_SECONDARY_LEFT))
				{
					m_ItemInfo->ScrollDown();
				}
				return true;
			}
		}
	}

	return false;
}

void CUIActorMenuBase::MoveSelector(eUIDirection4 dir, bool bAllowAreaExit)
{
	if (m_AuxMode == eAuxMode_None)
	{
		CUIDragDropListEx* pDragDropList = dynamic_cast<CUIDragDropListEx*>(m_ui_navigation_selection);
		if (pDragDropList)
		{
			if (GetListType(pDragDropList) == iActorSlot)
			{
				if (MoveAreaSelector(dir))
				{
//					PlaySnd(eItemSwitch);
				}
			}
			else
			{
				if (pDragDropList->HasCells() && pDragDropList->MoveSelector(dir))
				{
//					PlaySnd(eItemSwitch);
				}
				else if (bAllowAreaExit)
				{
					if (MoveAreaSelector(dir))
					{
//						PlaySnd(eItemSwitch);
					}
				}
			}
		}
	}
	else if (m_AuxMode == eAuxMode_Upgrade)
	{
		if (m_pUpgradeWnd->SelectorMove(dir))
		{
//			PlaySnd(eItemSwitch);
		}
	}

	CheckSelectors();
}

void CUIActorMenuBase::OnPressUserKey()
{
	switch ( m_currMenuMode )
	{
	case mmUndefined:		break;
	case mmInventory:		break;
	case mmTrade:
		OnBtnPerformTrade(this, nullptr);
		break;
	case mmUpgrade:		
		if (pInput->GetControllerMode())
		{
			TryRepairItem(this, nullptr);
		}
		else
			TrySetCurUpgrade();
		break;
	case mmDeadBodySearch:
	{
		CUIDragDropListEx* pDragDropList = dynamic_cast<CUIDragDropListEx*>(m_ui_navigation_selection);
		if (pDragDropList && pDragDropList == GetActorList() && pInput->GetControllerMode())
		{
			PutAllToPartner(this, nullptr);
		}
		else
		{
			TakeAllFromPartner(this, nullptr);
		}
		if (pInput->GetControllerMode())
			InfoCurItem(nullptr);
		break;
	}
	default:
		R_ASSERT(0);
		break;
	}
}

void CUIActorMenuBase::OnBtnPerformTrade(CUIWindow* w, void* d)
{
	if (GetTradeActorList()->ItemsCount() == 0 && GetTradePartnerList()->ItemsCount() == 0)
	{
		return;
	}

	s64 actor_money = (s64)GetInventoryOwner()->get_money();
	s64 partner_money = (s64)GetPartner()->get_money();
	s64 actor_price = (s64)CalcItemsPrice(GetTradeActorList(), GetPartnerTrade(), true);
	s64 partner_price = (s64)CalcItemsPrice(GetTradePartnerList(), GetPartnerTrade(), false);

	s64 delta_price = actor_price - partner_price;
	actor_money += delta_price;
	partner_money -= delta_price;

	if ((actor_money >= 0) && (partner_money >= 0) && (actor_price >= 0 || partner_price > 0))
	{
		GetPartnerTrade()->OnPerformTrade(partner_price, actor_price);

		TransferItems(GetTradeActorList(), GetTradePartnerBagList(), GetPartnerTrade(), true);
		TransferItems(GetTradePartnerList(), GetTradeActorBagList(), GetPartnerTrade(), false);

		if (pInput->GetControllerMode())
			SetCurrentItem(nullptr);
	}
	else
	{
		TradeShowMessage(actor_money, partner_money);
	}
	if (!pInput->GetControllerMode())
		SetCurrentItem(nullptr);

	UpdateItemsPlace();
}

bool CUIActorMenuBase::StopAnyMove()  // true = актёр не идёт при открытом меню
{
	switch ( m_currMenuMode )
	{
	case mmInventory:
		return pInput->GetControllerMode();
	case mmUndefined:
	case mmTrade:
	case mmUpgrade:
	case mmDeadBodySearch:
		return true;
	}
	return true;
}

void CUIActorMenuBase::ReloadGamepadLegend() 
{
	if (m_gamepad_legend)
	{
		m_gamepad_legend->ReloadLegend();
	}
	if (m_pItemDropAmountWnd)
	{
		if (CUIGamepadLegend* l = m_pItemDropAmountWnd->GetGamepadLegend())
		{
			l->ReloadLegend();
		}
	}
}

void CUIActorMenuBase::InitDropAmountWnd()
{
	if (m_pItemDropAmountWnd != nullptr)
	{
		return;
	}

	CUIXml DropAmountXml;
	if (!DropAmountXml.Load(CONFIG_PATH, UI_PATH, "custom_drop_amount.xml"))
	{
		return;
	}

	m_pItemDropAmountWnd = new CUIItemDropAmountWnd();
	m_pItemDropAmountWnd->InitDropAmount(DropAmountXml);
}

bool CUIActorMenuBase::CanOpenDropAmountWnd() const
{
	return m_pItemDropAmountWnd != nullptr && m_pItemDropAmountWnd->HasInitializedLayout();
}

void CUIActorMenuBase::OpenDropAmountWnd(CUICellItem* CellItem, const char* TitleId, StackAction Action)
{
	if (!CanOpenDropAmountWnd() || CellItem == nullptr || CellItem->m_pData == nullptr || Action == nullptr)
	{
		return;
	}

	const u16 ItemId = static_cast<PIItem>(CellItem->m_pData)->object_id();
	const u32 TotalCount = CellItem->ChildsCount() + 1;

	m_pItemDropAmountWnd->Open(CellItem, TitleId, this, [this, Action, ItemId, TotalCount](u32 Amount)
	{
		CUICellItem* Current = CurrentItem();
		PIItem CurrentInvItem = CurrentIItem();
		if (Current == nullptr || CurrentInvItem == nullptr || CurrentInvItem->object_id() != ItemId || Current->ChildsCount() + 1 != TotalCount)
		{
			return;
		}

		(this->*Action)(Amount);
	});
}

CUITabControl* CUIActorMenuBase::GetSortTabControl(ESortTabsLayoutSlot slot) const
{
	return GetSortTabControl(
		m_pInventorySorter ? m_pInventorySorter->GetSystem() : EInventorySortSystem::Categories,
		slot);
}

CUITabControl* CUIActorMenuBase::GetSortTabControl(EInventorySortSystem system, ESortTabsLayoutSlot slot) const
{
	return slot < eSortTabsLayoutCount ? SortSlots[slot].Tabs[std::to_underlying(system)] : nullptr;
}

CUIActorMenuBase::ESortTabsLayoutSlot CUIActorMenuBase::FindSortSlot(const CUIWindow* window) const
{
	const auto found = std::ranges::find_if(SortSlots, [window](const SSortSlot& slot)
	{
		return std::ranges::find(slot.Tabs, window) != slot.Tabs.end();
	});
	return static_cast<ESortTabsLayoutSlot>(std::distance(SortSlots.begin(), found));
}

void CUIActorMenuBase::HideAllSortTabs()
{
	for (const SSortSlot& slot : SortSlots)
	{
		for (CUITabControl* tabs : slot.Tabs)
		{
			if (tabs)
			{
				tabs->Show(false);
				tabs->Enable(false);
			}
		}
	}
}

void CUIActorMenuBase::SetInventorySortSystem(EInventorySortSystem system)
{
	if (!m_pInventorySorter || m_pInventorySorter->GetSystem() == system ||
		!GetSortTabControl(system, eSortTabsInventory))
	{
		return;
	}

	m_pInventorySorter->SetSystem(system);
	ResetSortState();
	ShowSortTabsForCurrentMode();

	for (u8 i = 0; i < eSortTabsLayoutCount; ++i)
	{
		const auto slot = static_cast<ESortTabsLayoutSlot>(i);
		if (IsSortSlotVisible(slot))
		{
			RefreshSortedList(slot);
		}
	}
}

void CUIActorMenuBase::SetInventorySortSystemScript(LPCSTR system)
{
	if (!system || !xr_strlen(system))
	{
		return;
	}

	if (xr_strcmp(system, "ordering") == 0)
	{
		SetInventorySortSystem(EInventorySortSystem::Ordering);
		return;
	}

	SetInventorySortSystem(EInventorySortSystem::Categories);
}

LPCSTR CUIActorMenuBase::GetInventorySortSystemScript() const
{
	if (m_pInventorySorter && m_pInventorySorter->GetSystem() == EInventorySortSystem::Ordering)
	{
		return "ordering";
	}

	return "categories";
}

void CUIActorMenuBase::UpdateTradeActorBagList()
{
	if (!GetTradeActorBagList() || !GetInventoryOwner())
	{
		return;
	}

	GetTradeActorBagList()->ClearAll(true);
	ApplyListPlacement(*GetTradeActorBagList(), GetActiveBagListSlot());

	for (PIItem item : CollectActorBagItems())
	{
		if (is_item_in_list(GetTradeActorList(), item))
		{
			continue;
		}

		CUICellItem* itm = create_cell_item(item);
		GetTradeActorBagList()->SetItem(itm);
		ColorizeItem(itm, !CanMoveToPartner(item));
	}
}

void CUIActorMenuBase::UpdateTradePartnerBagList()
{
	if (!GetTradePartnerBagList() || !GetPartner())
	{
		return;
	}

	InitPartnerInventoryContents();
	UpdatePrices();
}


void CUIActorMenuBase::UpdateActorBagList()
{
	if (!GetActorList() || !GetInventoryOwner())
	{
		return;
	}

	GetActorList()->ClearAll(true);
	ApplyListPlacement(*GetActorList(), GetActiveBagListSlot());

	for (PIItem item : CollectActorBagItems())
	{
		CUICellItem* itm = create_cell_item(item);
		GetActorList()->SetItem(itm);
		if (m_currMenuMode == mmTrade && GetPartner())
		{
			ColorizeItem(itm, !CanMoveToPartner(item));
		}
	}
}

void CUIActorMenuBase::RefreshCurrentItemCell()
{
	CUICellItem* ci = CurrentItem();
	if (!ci)
	{
		return;
	}

	if (ci->ChildsCount() > 0)
	{
		CUIDragDropListEx* invlist = GetListByType(iActorBag);

		if (invlist->IsOwner(ci))
		{
			CUICellItem* parent = invlist->RemoveItem(ci, true);

			while (parent->ChildsCount())
			{
				CUICellItem* child = parent->PopChild(nullptr);
				invlist->SetItem(child);
			}

			invlist->SetItem(parent, GetUICursor().GetCursorPosition());
		}
	}
}

void CUIActorMenuBase::SetupUpgradeItem()
{
	if (m_upgrade_selected)
	{
		m_upgrade_selected->Mark(false);
	}

	bool can_upgrade = false;
	PIItem item = CurrentIItem();
	if (g_pGameLevel && Level().m_upgrade_manager)
	{
		Level().m_upgrade_manager->SetSelfMechanicItem(item);
	}
	if (item)
	{
		m_upgrade_selected = CurrentItem();
		m_upgrade_selected->Mark(true);
		can_upgrade = CanUpgradeItem(item);
	}
	else
	{
		m_upgrade_selected = nullptr;
	}

	m_pUpgradeWnd->InitInventory(CurrentItem(), can_upgrade);
	if (m_upgrade_info)
	{
		m_upgrade_info->Show(false);
	}
}

void CUIActorMenuBase::TrySetCurUpgrade()
{
	if (!m_upgrade_info)
	{
		return;
	}
	Upgrade_type const* upgr = m_upgrade_info->get_upgrade();
	if (!upgr)
	{
		return;
	}
	m_pUpgradeWnd->DBClickOnUIUpgrade(upgr);
}

void CUIActorMenuBase::SetAuxMode(eActorMenuControllerAuxMode mode)
{
	m_AuxMode = mode;

	switch (mode)
	{
	case eActorMenuControllerAuxMode::eAuxMode_Upgrade:
		{
			if (m_ui_aux_selector)
			{
				Fvector2 frmSize = m_pUpgradeWnd->GetWndSize();
				Fvector2 frmPos = m_pUpgradeWnd->GetWndPos();

				if (frmSize.x > 0 && frmSize.y > 0)
				{
					m_ui_aux_selector->SetWndSize(frmSize);
					m_ui_aux_selector->SetWndPos(frmPos);
					m_ui_aux_selector_shown = true;
				}
				else
					m_ui_aux_selector_shown = false;
			}
			m_pUpgradeWnd->SetActiveForController(true);
			m_upgrade_info->init_upgrade(nullptr, nullptr);
		}
		break;
	default:
		m_ui_aux_selector_shown = false;
		if (m_pUpgradeWnd)
		{
			m_pUpgradeWnd->SetActiveForController(false);
		}
	}
}

bool CUIActorMenuBase::AnyInfoWindowOpen() const
{
	if (m_ItemInfo && m_ItemInfo->CurrentItem())
	{
		return true;
	}
	if (m_upgrade_info && m_upgrade_info->get_upgrade())
	{
		return true;
	}

	return false;
}

void CUIActorMenuBase::InvalidateDerivedCellRefsForList(CUIDragDropListEx* list)
{
	if (m_upgrade_selected == nullptr)
	{
		return;
	}

	if (list == nullptr || m_upgrade_selected->OwnerList() == list)
	{
		m_upgrade_selected->Mark(false);
		m_upgrade_selected = nullptr;
	}
}

void CUIActorMenuBase::InvalidateDerivedCellRefsForCell(CUICellItem* cell)
{
	if (m_upgrade_selected == nullptr || m_upgrade_selected != cell)
	{
		return;
	}

	m_upgrade_selected->Mark(false);
	m_upgrade_selected = nullptr;
}

PIItem CUIActorMenuBase::get_upgrade_item()
{
	if (m_upgrade_selected == nullptr || !m_upgrade_selected->HasValidInventoryBinding())
	{
		return nullptr;
	}

	return (PIItem)m_upgrade_selected->m_pData;
}

void CUIActorMenuBase::TryRepairItem(CUIWindow* w, void* d)
{
	PIItem item = get_upgrade_item();
	if (!item)
	{
		return;
	}
	if (item->GetCondition() > 0.99f)
	{
		return;
	}

	if (!IsGameTypeSingle())
	{
		const char* item_name = item->m_section_id.c_str();
		luabind::functor<int> funct;
		R_ASSERT2(ai().script_engine().functor("inventory_upgrades.how_much_repair", funct), make_string<const char*>("Failed to get functor <inventory_upgrades.how_much_repair>, item = %s", item_name));
		int cost = funct(item_name, item->GetCondition());
		NET_Packet P;
		CGameObject::u_EventGen(P, GE_GAME_EVENT, item->object().ID());
		P.w_u16(GAME_EVENT_MP_REPAIR);
		P.w_u16(item->object().ID());
		P.w_s32(cost);
		CGameObject::u_EventSend(P);
		return;
	}

	const char* item_name = item->m_section_id.c_str();

	CEatableItem* EItm = item->cast_eatable_item();
	if (EItm)
	{
		bool allow_repair = !!READ_IF_EXISTS(pSettings, r_bool, item_name, "allow_repair", false);
		if (!allow_repair)
		{
			return;
		}
	}
	if (g_pGameLevel && Level().m_upgrade_manager && Level().m_upgrade_manager->IsSelfMechanicItem(*item))
	{
		m_repair_mode = 1;
		CallMessageBoxYesNo(g_pStringTable->translate("ui_inv_repair").c_str());
		return;
	}

	const char* partner = GetPartner() ? GetPartner()->CharacterInfo().Profile().c_str() : Actor()->CharacterInfo().Profile().c_str();

	luabind::functor<bool> funct;
	R_ASSERT2(
		ai().script_engine().functor("inventory_upgrades.can_repair_item", funct),
		make_string<const char*>("Failed to get functor <inventory_upgrades.can_repair_item>, item = %s", item_name)
	);
	bool can_repair = funct(item_name, item->GetCondition(), partner);

	luabind::functor<const char*> funct2;
	R_ASSERT2(
		ai().script_engine().functor("inventory_upgrades.question_repair_item", funct2),
		make_string<const char*>("Failed to get functor <inventory_upgrades.question_repair_item>, item = %s", item_name)
	);
	const char* question = funct2(item_name, item->GetCondition(), can_repair, partner);

	if (can_repair)
	{
		m_repair_mode = 1;
		CallMessageBoxYesNo(question);
	}
	else
	{
		CallMessageBoxOK(question);
	}
}

void CUIActorMenuBase::CallMessageBoxYesNo( const char* text )
{
	m_bShowInfoWnds = false;
	m_message_box_yes_no->SetText(text);
	m_message_box_yes_no->func_on_ok = CUIWndCallback::void_function( this, &CUIActorMenuBase::OnMesBoxYes );
	m_message_box_yes_no->func_on_no = CUIWndCallback::void_function( this, &CUIActorMenuBase::OnMesBoxNo );
	m_message_box_yes_no->ShowDialog(false);
}

void CUIActorMenuBase::CallMessageBoxOK( const char* text )
{
	m_bShowInfoWnds = false;
	m_message_box_ok->SetText(text);
	m_message_box_ok->ShowDialog(false);
}

void CUIActorMenuBase::OnMesBoxYes( CUIWindow*, void* )
{
	switch( m_currMenuMode )
	{
	case mmUndefined:
		break;
	case mmInventory:
		break;
	case mmTrade:
		break;
	case mmUpgrade:
		if (m_repair_mode == 1)
		{
			RepairEffect_CurItem();
			m_repair_mode = 0;
		}
		else if (m_repair_mode == 2)
		{
			PerformDisassemble();
			m_repair_mode = 0;
		}
		else
		{
			m_pUpgradeWnd->OnMesBoxYes();
		}
		break;
	case mmDeadBodySearch:
		break;
	default:
		R_ASSERT(0);
		break;
	}
	UpdateItemsPlace();
}

void CUIActorMenuBase::OnMesBoxNo(CUIWindow*, void*)
{
	switch(m_currMenuMode)
	{
	case mmUndefined:
		break;
	case mmInventory:
		break;
	case mmTrade:
		break;
	case mmUpgrade:
		m_repair_mode = 0;
		break;
	case mmDeadBodySearch:
		break;
	default:
		R_ASSERT(0);
		break;
	}
	UpdateItemsPlace();
}

void CUIActorMenuBase::RepairEffect_CurItem()
{
	PIItem item = CurrentIItem();
	if (!item)
	{
		return;
	}

	const char* item_name = item->m_section_id.c_str();

	if (!(g_pGameLevel && Level().m_upgrade_manager && Level().m_upgrade_manager->IsSelfMechanicItem(*item)))
	{
		luabind::functor<void> funct;
		R_ASSERT(ai().script_engine().functor("inventory_upgrades.effect_repair_item", funct));
		funct(item_name, item->GetCondition());
	}

	item->SetCondition(1.0f);
	UpdateConditionProgressBars();
	SeparateUpgradeItem();
	CUICellItem* itm = CurrentItem();

	if (itm)
	{
		itm->UpdateConditionProgressBar();
	}

	if (CWeapon* wpn = item->cast_weapon())
	{
		wpn->SetMisfireStatus(false);
		if (wpn->GetState() == CWeapon::eIdle)
		{
			wpn->SwitchState(CWeapon::eIdle);
		}
	}
}

void CUIActorMenuBase::SeparateUpgradeItem()
{
	VERIFY( m_upgrade_selected );
	if ( !m_upgrade_selected || !m_upgrade_selected->HasValidInventoryBinding() )
	{
		return;
	}
	CUIDragDropListEx* list_owner = m_upgrade_selected->OwnerList();
	if ( list_owner && (GetListType( list_owner ) != iActorBag) )
	{
		return;
	}

	if (!pInput->GetControllerMode())
	{
		m_upgrade_selected->Mark(false);
		CUICellItem* ci = list_owner->RemoveItem(m_upgrade_selected, false);
		list_owner->SetItem(ci);
	}
}

bool CUIActorMenuBase::SetInfoCurUpgrade(Upgrade_type* upgrade_type, CInventoryItem* inv_item)
{
	if (!m_upgrade_info)
	{
		return false;
	}
	bool res = m_upgrade_info->init_upgrade(upgrade_type, inv_item);

	if (!upgrade_type)
	{
		return false;
	}

	if (!pInput->GetControllerMode())
	{
		fit_in_rect(m_upgrade_info, Frect().set(0.0f, 0.0f, UI_BASE_WIDTH, UI_BASE_HEIGHT), 0.0f, GetWndRect().left);
	}
	else
	{
		UIUpgrade* uiu = m_pUpgradeWnd->FindUIUpgrade(upgrade_type);
		if (uiu)
		{
			Frect stickToRect;
			uiu->GetAbsoluteRect(stickToRect);
			fit_infownd_in_rect(m_upgrade_info, stickToRect, Frect().set(0.0f, 0.0f, UI_BASE_WIDTH, UI_BASE_HEIGHT), 10.0f);
		}
	}
	return res;
}
