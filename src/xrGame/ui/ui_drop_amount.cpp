////////////////////////////////////////////////////////////////////////////
//	Module 		: ui_drop_amount.h
//	Created 	: 25.07.2025
//	Author		: St4lker0k765, Desert_Cliff (21.02.2026)
//	Description : Implementation for custom amount of items for drop
////////////////////////////////////////////////////////////////////////////
#include "StdAfx.h"
#include "ui_drop_amount.h"
#include "UICellItem.h"
#include "inventory_item.h"
#include "../Inventory.h"
#include "WeaponAmmo.h"
#include "../../xrUI/UIHelper.h"
#include "../../xrUI/Widgets/UI3tButton.h"
#include "../../xrUI/Widgets/UIActionRepeaters.h"
#include "../../xrUI/Widgets/UIEditBox.h"
#include "../../xrUI/Widgets/UIStatic.h"
#include "../../xrUI/Widgets/UITrackBar.h"
#include "../../xrUI/xrUIXmlParser.h"
#include "../../xrEngine/string_table.h"
#include "../../xrEngine/xr_input.h"
#include "../../xrEngine/xr_level_controller.h"

namespace UIItemStack
{
	xr_vector<CInventoryItem*> CollectItems(CUICellItem* Root, u32 Amount)
	{
		xr_vector<CInventoryItem*> Items;
		if (Root == nullptr)
		{
			return Items;
		}

		const u32 ChildCount = Root->ChildsCount();
		const u32 ChildrenToTake = Amount < ChildCount ? Amount : ChildCount;
		Items.reserve(ChildrenToTake + 1);

		for (u32 Index = 0; Index < ChildrenToTake; ++Index)
		{
			if (CInventoryItem* Item = static_cast<CInventoryItem*>(Root->Child(Index)->m_pData))
			{
				Items.push_back(Item);
			}
		}

		if (Amount > ChildCount && Root->m_pData != nullptr)
		{
			Items.push_back(static_cast<CInventoryItem*>(Root->m_pData));
		}

		return Items;
	}

	CUICellItem* FindCell(CUICellItem* Root, const CInventoryItem* Item)
	{
		if (Root == nullptr || Item == nullptr)
		{
			return nullptr;
		}

		if (Root->m_pData == Item)
		{
			return Root;
		}

		const u32 ChildCount = Root->ChildsCount();
		for (u32 Index = 0; Index < ChildCount; ++Index)
		{
			CUICellItem* Child = Root->Child(Index);
			if (Child->m_pData == Item)
			{
				return Child;
			}
		}

		return nullptr;
	}
}

namespace UIDropAmount
{
	float ItemWeight(const CInventoryItem* Item)
	{
		return Item->m_pInventory ? Item->m_pInventory->CalcItemWeight(Item) : Item->Weight();
	}

	s64 ParseAmount(const char* Text)
	{
		if (Text == nullptr || Text[0] == 0)
		{
			return -1;
		}

		return atoll(Text);
	}
}

CUIItemDropAmountWnd::CUIItemDropAmountWnd()
{
	m_bWorkInPause = true;
}

CUIItemDropAmountWnd::~CUIItemDropAmountWnd()
{
	ActionRepeaters()->UnregisterOwner(this);
}

void CUIItemDropAmountWnd::InitDropAmount(CUIXml& UiXml)
{
	SetWndPos(Fvector2().set(0, 0));
	SetWndSize(Fvector2().set(UI_BASE_WIDTH, UI_BASE_HEIGHT));

	const char* BaseNodeName = "split_item";
	XML_NODE* StoredRoot = UiXml.GetLocalRoot();
	XML_NODE* BaseNode = UiXml.NavigateToNode(BaseNodeName, 0);
	if (BaseNode == nullptr)
	{
		Msg("! CUIItemDropAmountWnd::InitDropAmount: <%s> node missing in [%s]", BaseNodeName, UiXml.m_xml_file_name);
		return;
	}

	Background = UIHelper::CreateStatic(UiXml, BaseNodeName, this);
	UiXml.SetLocalRoot(BaseNode);

	TitleText = UIHelper::CreateStatic(UiXml, "item_title", Background);
	ItemNameText = UIHelper::CreateStatic(UiXml, "item_name", Background);
	WeightText = UIHelper::CreateStatic(UiXml, "weight_text", Background);
	ValueMinText = UIHelper::CreateStatic(UiXml, "value_min", Background);
	ValueMaxText = UIHelper::CreateStatic(UiXml, "value_max", Background);

	EditAmount = UIHelper::CreateEditBox(UiXml, "edit_amount", Background);
	Register(EditAmount);
	AddCallback(EditAmount, EDIT_TEXT_COMMIT, CUIWndCallback::void_function(this, &CUIItemDropAmountWnd::OnEditCommit));

	BtnDec = UIHelper::Create3tButton(UiXml, "button_decrement", Background);
	Register(BtnDec);
	AddCallback(BtnDec, BUTTON_CLICKED, CUIWndCallback::void_function(this, &CUIItemDropAmountWnd::OnBtnDecClicked));

	BtnInc = UIHelper::Create3tButton(UiXml, "button_increment", Background);
	Register(BtnInc);
	AddCallback(BtnInc, BUTTON_CLICKED, CUIWndCallback::void_function(this, &CUIItemDropAmountWnd::OnBtnIncClicked));

	BtnHalf = UIHelper::Create3tButton(UiXml, "button_half", Background);
	Register(BtnHalf);
	AddCallback(BtnHalf, BUTTON_CLICKED, CUIWndCallback::void_function(this, &CUIItemDropAmountWnd::OnBtnHalfClicked));

	BtnAll = UIHelper::Create3tButton(UiXml, "button_all", Background);
	Register(BtnAll);
	AddCallback(BtnAll, BUTTON_CLICKED, CUIWndCallback::void_function(this, &CUIItemDropAmountWnd::OnBtnAllClicked));

	BtnCancel = UIHelper::Create3tButton(UiXml, "button_cancel", Background);
	Register(BtnCancel);
	AddCallback(BtnCancel, BUTTON_CLICKED, CUIWndCallback::void_function(this, &CUIItemDropAmountWnd::OnBtnCancelClicked));

	BtnAccept = UIHelper::Create3tButton(UiXml, "button_accept", Background);
	Register(BtnAccept);
	AddCallback(BtnAccept, BUTTON_CLICKED, CUIWndCallback::void_function(this, &CUIItemDropAmountWnd::OnBtnAcceptClicked));

	GamepadLegend = UIHelper::CreateGamepadLegend(UiXml, "gamepad_legend", this, false);

	TrackBar = UIHelper::CreateTrackBar(UiXml, "trackbar", Background);
	TrackBar->SetTrackBarMode(eTrackBarModeFloat);
	TrackBar->SetNumOfSigns(0);
	TrackBar->SetStep(0.01f);
	Register(TrackBar);
	AddCallback(TrackBar, TRACK_VALUE_CHANGED, CUIWndCallback::void_function(this, &CUIItemDropAmountWnd::OnTrackChanged));
	AddCallback(TrackBar, BUTTON_CLICKED, CUIWndCallback::void_function(this, &CUIItemDropAmountWnd::OnTrackChanged));

	UiXml.SetLocalRoot(StoredRoot);
	ActionRepeaters()->Register(this, kUI_LEFT);
	ActionRepeaters()->Register(this, kUI_RIGHT);
}

bool CUIItemDropAmountWnd::Open(CUICellItem* CellItem, const char* TitleId, CUIWindow* OwnerWnd, AcceptCallback Callback)
{
	if (!HasInitializedLayout() || IsShown() || CellItem == nullptr || CellItem->m_pData == nullptr || !Callback)
	{
		return false;
	}

	TotalCount = CellItem->ChildsCount() + 1;
	if (TotalCount < 2)
	{
		return false;
	}

	BuildPreview(CellItem);
	if (TotalCount < 2)
	{
		return false;
	}

	Owner = OwnerWnd;
	OnAccept = std::move(Callback);

	TitleText->SetTextST(TitleId);
	if (ItemNameText->IsColorAnimationPresent())
	{
		ItemNameText->ResetColorAnimation();
	}

	Enable(true);
	ShowDialog(false);

	ApplyingAmount = true;
	TrackBar->SetOptFBounds(1.0f, static_cast<float>(TotalCount));
	ApplyingAmount = false;

	EditAmount->ClearText();
	SetHalfAmount();
	TrackBar->SaveBackUpOptValue();

	string32 Buffer;
	ValueMinText->SetText("1");
	xr_sprintf(Buffer, "%u", TotalCount);
	ValueMaxText->SetText(Buffer);

	UpdateControllerMode(true);
	return true;
}

void CUIItemDropAmountWnd::BuildPreview(CUICellItem* CellItem)
{
	CInventoryItem* RootItem = static_cast<CInventoryItem*>(CellItem->m_pData);
	ItemName = RootItem->NameItem();

	const xr_vector<CInventoryItem*> Items = UIItemStack::CollectItems(CellItem, TotalCount);
	const bool IsAmmo = RootItem->cast_weapon_ammo() != nullptr;

	WeightPrefix.assign(1, 0.0f);
	AmmoPrefix.clear();
	if (IsAmmo)
	{
		AmmoPrefix.assign(1, 0);
	}

	for (CInventoryItem* Item : Items)
	{
		WeightPrefix.push_back(WeightPrefix.back() + UIDropAmount::ItemWeight(Item));

		if (IsAmmo)
		{
			const CWeaponAmmo* Ammo = Item->cast_weapon_ammo();
			AmmoPrefix.push_back(AmmoPrefix.back() + (Ammo ? Ammo->m_boxCurr : 0));
		}
	}

	TotalCount = static_cast<u32>(Items.size());
}

void CUIItemDropAmountWnd::SetThumbValue(float Value)
{
	clamp(Value, 1.0f, static_cast<float>(TotalCount));
	ThumbValue = Value;

	ApplyingAmount = true;
	TrackBar->SetFValue(Value);
	ApplyingAmount = false;

	UpdateThumbText();
}

void CUIItemDropAmountWnd::SetAmountFromThumb(float Value)
{
	SetThumbValue(Value);
	SetAmount(iCeil(ThumbValue - 0.5f), true, false);
}

void CUIItemDropAmountWnd::SetHalfAmount()
{
	SetAmountFromThumb(0.5f * (1.0f + static_cast<float>(TotalCount)));
}

void CUIItemDropAmountWnd::UpdateThumbText()
{
	CUI3tButton* Slider = TrackBar->GetSlider();
	CUIStatic* SliderText = Slider ? Slider->GetBtnStatic() : nullptr;
	if (SliderText == nullptr)
	{
		return;
	}

	string32 Buffer;
	xr_sprintf(Buffer, "%u", Amount);
	SliderText->SetText(Buffer);
}

void CUIItemDropAmountWnd::SetAmount(s64 Value, bool UpdateEdit, bool MoveThumb)
{
	clamp(Value, s64(1), s64(TotalCount));
	Amount = static_cast<u32>(Value);

	if (MoveThumb)
	{
		SetThumbValue(static_cast<float>(Amount));
	}

	if (UpdateEdit)
	{
		string32 Buffer;
		xr_sprintf(Buffer, "%u", Amount);
		EditAmount->SetText(Buffer);
		LastEditText = Buffer;
	}

	UpdateThumbText();
	UpdateTexts();
}

void CUIItemDropAmountWnd::ApplyEditText()
{
	const char* Text = EditAmount->GetText();
	LastEditText = Text ? Text : "";

	const s64 Value = UIDropAmount::ParseAmount(Text);
	if (Value >= 0)
	{
		SetAmount(Value, false);
	}
}

void CUIItemDropAmountWnd::UpdateTexts()
{
	string256 Buffer;

	if (!AmmoPrefix.empty())
	{
		xr_sprintf(Buffer, "%s (%u)", ItemName.c_str(), AmmoPrefix[Amount]);
		ItemNameText->SetText(Buffer);
	}
	else
	{
		ItemNameText->SetText(ItemName.c_str());
	}

	xr_sprintf(Buffer, "%s: %.2f %s", g_pStringTable->translate("st_weight").c_str(), WeightPrefix[Amount], g_pStringTable->translate("st_kg").c_str());
	WeightText->SetText(Buffer);
}

void CUIItemDropAmountWnd::UpdateControllerMode(bool Force)
{
	const bool Mode = pInput->GetControllerMode();
	if (!Force && Mode == ControllerMode)
	{
		return;
	}

	ControllerMode = Mode;
	BtnAccept->Show(!Mode);
	BtnCancel->Show(!Mode);
	BtnHalf->Show(!Mode);
	BtnAll->Show(!Mode);
}

void CUIItemDropAmountWnd::Accept()
{
	const s64 Value = UIDropAmount::ParseAmount(EditAmount->GetText());
	if (Value >= 0)
	{
		SetAmount(Value, true);
	}

	AcceptCallback Callback = std::move(OnAccept);
	OnAccept = nullptr;
	Owner = nullptr;
	const u32 AcceptedAmount = Amount;

	if (IsShown())
	{
		HideDialog();
	}

	if (Callback)
	{
		Callback(AcceptedAmount);
	}
}

void CUIItemDropAmountWnd::Cancel()
{
	OnAccept = nullptr;
	Owner = nullptr;

	if (IsShown())
	{
		HideDialog();
	}
}

void CUIItemDropAmountWnd::SendMessage(CUIWindow* Wnd, s16 Msg, void* Data)
{
	CUIWndCallback::OnEvent(Wnd, Msg, Data);
}

void CUIItemDropAmountWnd::OnBtnAcceptClicked(CUIWindow* Wnd, void* Data)
{
	Accept();
}

void CUIItemDropAmountWnd::OnBtnCancelClicked(CUIWindow* Wnd, void* Data)
{
	Cancel();
}

void CUIItemDropAmountWnd::OnBtnDecClicked(CUIWindow* Wnd, void* Data)
{
	SetAmount(s64(Amount) - 1, true);
}

void CUIItemDropAmountWnd::OnBtnIncClicked(CUIWindow* Wnd, void* Data)
{
	SetAmount(s64(Amount) + 1, true);
}

void CUIItemDropAmountWnd::OnBtnHalfClicked(CUIWindow* Wnd, void* Data)
{
	SetHalfAmount();
}

void CUIItemDropAmountWnd::OnBtnAllClicked(CUIWindow* Wnd, void* Data)
{
	SetAmount(TotalCount, true);
}

void CUIItemDropAmountWnd::OnEditCommit(CUIWindow* Wnd, void* Data)
{
	ApplyEditText();
	SetAmount(Amount, true);
}

void CUIItemDropAmountWnd::OnTrackChanged(CUIWindow* Wnd, void* Data)
{
	if (ApplyingAmount)
	{
		return;
	}

	const float Value = TrackBar->GetFValue();
	if (TrackBar->IsMouseCapturing())
	{
		SetAmountFromThumb(Value);
		return;
	}

	const float Delta = Value - ThumbValue;
	const s64 Step = Delta > 0.0f ? 1 : (Delta < 0.0f ? -1 : 0);
	SetAmount(s64(Amount) + Step, true);
}

bool CUIItemDropAmountWnd::OnKeyboardAction(int Dik, EUIMessages KeyboardAction)
{
	if (is_binded(kINVENTORY, Dik) || is_binded(kQUIT, Dik))
	{
		if (KeyboardAction == WINDOW_KEY_PRESSED)
		{
			Cancel();
		}
		return true;
	}

	if (KeyboardAction == WINDOW_KEY_PRESSED)
	{
		switch (Dik)
		{
		case SDL_SCANCODE_RETURN:
		case SDL_SCANCODE_KP_ENTER:
			Accept();
			return true;
		case SDL_SCANCODE_ESCAPE:
			Cancel();
			return true;
		case SDL_SCANCODE_UP:
			SetAmount(s64(Amount) + 1, true);
			return true;
		case SDL_SCANCODE_DOWN:
			SetAmount(s64(Amount) - 1, true);
			return true;
		case SDL_SCANCODE_PAGEUP:
			SetAmount(s64(Amount) + 10, true);
			return true;
		case SDL_SCANCODE_PAGEDOWN:
			SetAmount(s64(Amount) - 10, true);
			return true;
		default:
			break;
		}
	}

	return CUIDialogWnd::OnKeyboardAction(Dik, KeyboardAction);
}

bool CUIItemDropAmountWnd::OnGamepadKeyAction(int Id, EUIMessages GamepadAction)
{
	if (!HasInitializedLayout() || GamepadAction != WINDOW_KEY_PRESSED)
	{
		return CUIDialogWnd::OnGamepadKeyAction(Id, GamepadAction);
	}

	switch (get_binded_action(Id, agUIGeneral))
	{
	case kUI_ACCEPT:
		Accept();
		return true;
	case kUI_BACK:
		Cancel();
		return true;
	case kUI_ACTION_1:
		SetHalfAmount();
		return true;
	case kUI_ACTION_2:
		SetAmount(TotalCount, true);
		return true;
	case kUI_LEFT:
		ActionRepeaters()->SetActionStarted(this, kUI_LEFT);
		if (!any_binded_key_for_action_pressed_c(kUI_RIGHT))
		{
			SetAmount(s64(Amount) - 1, true);
		}
		return true;
	case kUI_RIGHT:
		ActionRepeaters()->SetActionStarted(this, kUI_RIGHT);
		if (!any_binded_key_for_action_pressed_c(kUI_LEFT))
		{
			SetAmount(s64(Amount) + 1, true);
		}
		return true;
	default:
		break;
	}

	return CUIDialogWnd::OnGamepadKeyAction(Id, GamepadAction);
}

bool CUIItemDropAmountWnd::OnGamepadKeyHold(int Id)
{
	if (!HasInitializedLayout())
	{
		return CUIDialogWnd::OnGamepadKeyHold(Id);
	}

	switch (get_binded_action(Id, agUIGeneral))
	{
	case kUI_LEFT:
		if (ActionRepeaters()->CanRepeatActionNow(this, kUI_LEFT) && !any_binded_key_for_action_pressed_c(kUI_RIGHT))
		{
			SetAmount(s64(Amount) - 1, true);
		}
		return true;
	case kUI_RIGHT:
		if (ActionRepeaters()->CanRepeatActionNow(this, kUI_RIGHT) && !any_binded_key_for_action_pressed_c(kUI_LEFT))
		{
			SetAmount(s64(Amount) + 1, true);
		}
		return true;
	default:
		break;
	}

	return CUIDialogWnd::OnGamepadKeyHold(Id);
}

void CUIItemDropAmountWnd::Update()
{
	CUIDialogWnd::Update();

	if (!HasInitializedLayout() || !IsShown())
	{
		return;
	}

	if (Owner != nullptr && !Owner->IsShown())
	{
		Cancel();
		return;
	}

	UpdateControllerMode(false);

	UpdateThumbText();

	const char* Text = EditAmount->GetText();
	if (LastEditText != (Text ? Text : ""))
	{
		ApplyEditText();
	}
}
