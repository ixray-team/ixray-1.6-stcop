////////////////////////////////////////////////////////////////////////////
//	Module 		: ui_drop_amount.h
//	Created 	: 25.07.2025
//	Author		: St4lker0k765, Desert_Cliff (21.02.2026)
//	Description : Implementation for custom amount of items for drop
////////////////////////////////////////////////////////////////////////////
#pragma once

#include "../../xrUI/Widgets/UIDialogWnd.h"
#include "../../xrUI/Widgets/UIWndCallback.h"
#include <functional>

class CUIStatic;
class CUIWindow;
class CUITrackBar;
class CUI3tButton;
class CUIEditBox;
class CInventoryItem;
class CUIGamepadLegend;
class CUICellItem;

namespace UIItemStack
{
	xr_vector<CInventoryItem*> CollectItems(CUICellItem* Root, u32 Amount);
	CUICellItem* FindCell(CUICellItem* Root, const CInventoryItem* Item);
}

class CUIItemDropAmountWnd final :
	public CUIDialogWnd,
	public CUIWndCallback
{
public:
	using AcceptCallback = std::function<void(u32)>;

	CUIItemDropAmountWnd();
	~CUIItemDropAmountWnd() override;

	void InitDropAmount(CUIXml& UiXml);
	bool HasInitializedLayout() const { return TrackBar != nullptr; }
	bool Open(CUICellItem* CellItem, const char* TitleId, CUIWindow* OwnerWnd, AcceptCallback Callback);
	CUIGamepadLegend* GetGamepadLegend() const { return GamepadLegend; }

	void SendMessage(CUIWindow* Wnd, s16 Msg, void* Data = nullptr) override;
	bool OnKeyboardAction(int Dik, EUIMessages KeyboardAction) override;
	bool OnGamepadKeyAction(int Id, EUIMessages GamepadAction) override;
	bool OnGamepadKeyHold(int Id) override;
	void Update() override;
	CUIWindow* ui_cast_window() override { return this; }

private:
	CUIStatic* Background = nullptr;
	CUIStatic* TitleText = nullptr;
	CUIStatic* ItemNameText = nullptr;
	CUIStatic* WeightText = nullptr;
	CUIStatic* ValueMinText = nullptr;
	CUIStatic* ValueMaxText = nullptr;
	CUIEditBox* EditAmount = nullptr;
	CUITrackBar* TrackBar = nullptr;
	CUI3tButton* BtnDec = nullptr;
	CUI3tButton* BtnInc = nullptr;
	CUI3tButton* BtnHalf = nullptr;
	CUI3tButton* BtnAll = nullptr;
	CUI3tButton* BtnCancel = nullptr;
	CUI3tButton* BtnAccept = nullptr;
	CUIGamepadLegend* GamepadLegend = nullptr;

	CUIWindow* Owner = nullptr;
	AcceptCallback OnAccept;
	shared_str ItemName;
	xr_vector<float> WeightPrefix;
	xr_vector<u32> AmmoPrefix;
	xr_string LastEditText;
	u32 TotalCount = 1;
	u32 Amount = 1;
	bool ControllerMode = false;
	bool ApplyingAmount = false;
	float ThumbValue = 1.0f;

	void BuildPreview(CUICellItem* CellItem);
	void SetAmount(s64 Value, bool UpdateEdit, bool MoveThumb = true);
	void SetThumbValue(float Value);
	void SetAmountFromThumb(float Value);
	void SetHalfAmount();
	void UpdateThumbText();
	void ApplyEditText();
	void UpdateTexts();
	void UpdateControllerMode(bool Force);
	void Accept();
	void Cancel();

	void OnBtnAcceptClicked(CUIWindow* Wnd, void* Data);
	void OnBtnCancelClicked(CUIWindow* Wnd, void* Data);
	void OnBtnDecClicked(CUIWindow* Wnd, void* Data);
	void OnBtnIncClicked(CUIWindow* Wnd, void* Data);
	void OnBtnHalfClicked(CUIWindow* Wnd, void* Data);
	void OnBtnAllClicked(CUIWindow* Wnd, void* Data);
	void OnEditCommit(CUIWindow* Wnd, void* Data);
	void OnTrackChanged(CUIWindow* Wnd, void* Data);
};
