#include "StdAfx.h"
#include "UIInventoryWnd.h"
#include "../Level.h"
#include "../Actor.h"
#include "../ActorCondition.h"
#include "../HUDManager.h"
#include "../Inventory.h"
#include "UIInventoryUtilities.h"

#include "UICellItem.h"
#include "UICellItemFactory.h"
#include "UIDragDropListEx.h"
#include "../../xrUI/Widgets/UI3tButton.h"
#include "../../xrUI/UICursor.h"

#include "../WeaponBinoculars.h"
#include "../WeaponKnife.h"
#include "../WeaponMagazinedWGrenade.h"

void CUIInventoryWnd::SetCurrentItem(CUICellItem* itm)
{
	m_pCurrentCellItem				= itm;
	m_ItemInfo->InitItem			(CurrentItem(), nullptr, CurrentIItem() ? CurrentIItem()->Cost() : u32(-1));
	TryHidePropertiesBox();
}

void CUIInventoryWnd::SendMessage(CUIWindow *pWnd, s16 msg, void *pData)
{
	if (pWnd == m_UIPropertiesBox && msg == PROPERTY_CLICKED)
	{
		ProcessPropertiesBoxClicked(this, nullptr);
	}
	else if (UIExitButton == pWnd && BUTTON_CLICKED == msg)
	{
		HideDialog();
	}

	inherited::SendMessage(pWnd, msg, pData);
}

CInventoryOwner* CUIInventoryWnd::GetInventoryOwner()
{
	CObject* CurrentEntity = Level().CurrentEntity();
	if (CurrentEntity == nullptr)
	{
		CurrentEntity = Level().CurrentViewEntity();
	}
	return CurrentEntity != nullptr ? CurrentEntity->cast_inventory_owner() : nullptr;
}

void CUIInventoryWnd::InitInventory()
{
	CInventoryOwner* pInvOwner = GetInventoryOwner();
	InventoryOwnerId = pInvOwner != nullptr ? pInvOwner->object_id() : ALife::INVALID_OBJECT_ID;
	if (pInvOwner == nullptr)
	{
		ClearAllLists();
		return;
	}

	InitInventoryContents		(GetActorList());

	InventoryUtilities::UpdateWeight					(UIBagWnd, true);
	if (m_pInvList[OUTFIT_SLOT])
	{
		if (CUIOutfitDragDropList* outfitSlot = m_pInvList[OUTFIT_SLOT]->ui_cast_outfit_dragdrop_list())
		{
			outfitSlot->SetOutfit(outfitSlot->ItemsCount() != 0 ? outfitSlot->GetItemIdx(0) : nullptr);
		}
	}

	SetAreaSelectionTo				(m_pUIBagList);
}  
