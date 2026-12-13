#include "stdafx.h"
#include "UIWindow.h"
#include "UIFrameWindow.h"
#include "UIFrameLineWnd.h"
#include "UIDialogWnd.h"
#include "UIDialogHolder.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "UITextureMaster.h"
#include "UIScrollView.h"
#include "../UICursor.h"
#include <luabind/luabind.hpp>
#include <luabind/adopt_policy.hpp>
#include "UIHint.h"
#include "UIStackPanel.h"
#include "UIGamepadLegend.h"
#include "../../xrScripts/script_engine.h"

bool CUIWindow::VerifyScriptAccess(const CUIWindow* Window, const char* Method)
{
	if (IsAliveWindow(Window))
	{
		return true;
	}

	Msg("! [UI] Script called %s on destroyed window %p", Method, Window);

	if (g_pScriptEngine != nullptr)
	{
		lua_State* L = g_pScriptEngine->lua();
		lua_Debug DebugInfo;
		for (int Level = 0; L != nullptr && lua_getstack(L, Level, &DebugInfo); ++Level)
		{
			lua_getinfo(L, "nSl", &DebugInfo);
			Msg("! [UI] %2d: %s(%d) : %s", Level, DebugInfo.short_src, DebugInfo.currentline, DebugInfo.name ? DebugInfo.name : "?");
		}
	}

	return false;
}

void CUIWindow::SetWndRect_script(Frect rect)
{
	if (VerifyScriptAccess(this, "SetWndRect"))
	{
		CUISimpleWindow::SetWndRect(rect);
	}
}

void CUIWindow::SetWndPos_script(Fvector2 pos)
{
	if (VerifyScriptAccess(this, "SetWndPos"))
	{
		CUISimpleWindow::SetWndPos(pos);
	}
}

void CUIWindow::SetWndSize_script(Fvector2 size)
{
	if (VerifyScriptAccess(this, "SetWndSize"))
	{
		CUISimpleWindow::SetWndSize(size);
	}
}

bool CUIWindow::IsAlive_script() const
{
	return IsAliveWindow(this);
}

CFontManager& mngr()
{
	return UI().Font();
}

// hud font
CGameFont* GetFontSmall()
{
	return mngr().pFontStat;
}

CGameFont* GetFontMedium()
{
	return mngr().pFontMedium;
}
CGameFont* GetFontDI()
{
	return mngr().pFontDI;
}

CGameFont* ui_font_letterica16_russian()
{
	return UI().Font().pFontSystem16;
}

CGameFont* ui_font_letterica18_russian()
{
	return UI().Font().pFontSystem;
}

//шрифты для интерфейса
#define DECLARE_UI_FONT(func, str)                \
    inline CGameFont* func()                      \
    {                                             \
        static shared_str FontName = str;         \
        return UI().Font().GetFont(FontName);     \
    }

DECLARE_UI_FONT(ui_font_arial_14, "ui_font_arial_14")
DECLARE_UI_FONT(ui_font_arial_21, "ui_font_arial_21")
DECLARE_UI_FONT(ui_font_graffiti19_russian, "ui_font_graffiti19_russian")
DECLARE_UI_FONT(ui_font_graffiti22_russian, "ui_font_graffiti22_russian")
DECLARE_UI_FONT(ui_font_graffiti32_russian, "ui_font_graffiti32_russian")
DECLARE_UI_FONT(ui_font_graffiti50_russian, "ui_font_graffiti50_russian")
DECLARE_UI_FONT(ui_font_letter_25, "ui_font_letter_25")

int SetARGB(u32 rgba, u32 a)
{
	return subst_alpha(rgba, a);
}

int GetARGB(u16 a, u16 r, u16 g, u16 b)
{
	return color_argb(a,r,g,b);
}

const Fvector2 get_wnd_pos(CUIWindow* w)
{
	return w->GetWndPos();
}

Frect	get_texture_rect(const char* icon_name)
{
	return CUITextureMaster::GetTextureRect(icon_name);
}

const char*	get_texture_name(const char* icon_name)
{
	return CUITextureMaster::GetTextureFileName(icon_name);
}

TEX_INFO	get_texture_info(const char* name, const char* def_name)
{
	if (CUITextureMaster::ItemExist(name))
		return CUITextureMaster::FindItem(name);
	else
		return CUITextureMaster::FindItem(def_name);
}

Fvector2 GetCursorPosition_script()
{
	return GetUICursor().GetCursorPosition();
}

void SetCursorPosition_script(Fvector2& pos)
{
	GetUICursor().SetUICursorPosition(pos);
}


using namespace luabind;
#pragma optimize("s",on)
void CUIWindow::script_register(lua_State *L)
{
	module(L)
	[
		def("GetARGB",					&GetARGB),
		def("GetFontSmall",				&GetFontSmall),
		def("GetFontMedium",			&GetFontMedium),
		def("GetFontDI",				&GetFontDI),
		def("GetFontArial14",				&ui_font_arial_14			),
		def("GetFontArial21",				&ui_font_arial_21			),
		def("GetFontGraffiti19Russian",		&ui_font_graffiti19_russian	),
		def("GetFontGraffiti22Russian",		&ui_font_graffiti22_russian	),
		def("GetFontGraffiti32Russian",		&ui_font_graffiti32_russian	),
		def("GetFontGraffiti50Russian",		&ui_font_graffiti50_russian	),
		def("GetFontLetterica16Russian",	&ui_font_letterica16_russian),
		def("GetFontLetterica18Russian",	&ui_font_letterica18_russian),
		def("GetFontLetterica25",			&ui_font_letter_25),
		def("GetCursorPosition",			&GetCursorPosition_script),
		def("SetCursorPosition",			&SetCursorPosition_script),
		def("FitInRect",					&fit_in_rect),
		def("SetARGB", &SetARGB),

		class_<TEX_INFO>("TEX_INFO")
		.def("get_file_name",	 			&TEX_INFO::get_file_name)
		.def("get_rect",					&TEX_INFO::get_rect),

		def("GetTextureName",			&get_texture_name),
		def("GetTextureRect",			&get_texture_rect),
		def("GetTextureInfo",			&get_texture_info),

		class_<CUIWindow, CUIActionRepeatersOwner>("CUIWindow")
		.def(							constructor<>())
		.def("AttachChild",				&CUIWindow::AttachChild, adopt<2>())
		.def("DetachChild",				&CUIWindow::DetachChild)
		.def("SetAutoDelete",			&CUIWindow::SetAutoDelete)
		.def("IsAutoDelete",			&CUIWindow::IsAutoDelete)
		.def("IsAlive",					&CUIWindow::IsAlive_script)
			
		.def("IsCursorOverWindow",		&CUIWindow::CursorOverWindow)
		.def("FocusReceiveTime",		&CUIWindow::FocusReceiveTime)
		.def("GetAbsoluteRect",			&CUIWindow::GetAbsoluteRect)

		.def("Init", +[](CUIWindow* self, float x, float y, float width, float height)
			{
				CUIWindow::VerifyScriptAccess(self, "Init");
				self->SetWndPos(Fvector2().set(x, y));
				self->SetWndSize(Fvector2().set(width, height));
			})
		.def("Init",					(void (CUIWindow::*)(Frect)) & CUIWindow::SetWndRect_script)

		.def("SetWndRect",				(void (CUIWindow::*)(Frect))	&CUIWindow::SetWndRect_script)
		.def("SetWndRect", +[](CUIWindow* self, float x, float y, float width, float height)
			{
				CUIWindow::VerifyScriptAccess(self, "SetWndRect");
				const Frect rect{ x, y, width, height };
				self->SetWndRect(rect);
			})

		.def("SetWndPos",				(void (CUIWindow::*)(Fvector2)) &CUIWindow::SetWndPos_script)
		.def("SetWndSize",				(void (CUIWindow::*)(Fvector2)) &CUIWindow::SetWndSize_script)

		.def("SetWndPos", +[](CUIWindow* self, float x, float y)
			{
				CUIWindow::VerifyScriptAccess(self, "SetWndPos");
				const Fvector2 pos{ x, y };
				self->SetWndPos(pos);
			})
		.def("SetWndSize", +[](CUIWindow* self, float width, float height)
			{
				CUIWindow::VerifyScriptAccess(self, "SetWndSize");
				const Fvector2 size{ width, height };
				self->SetWndSize(size);
			})
		.def("GetWndPos",				&get_wnd_pos)
		.def("GetWidth",				&CUIWindow::GetWidth)
		.def("SetWidth",				&CUIWindow::SetWidth)
		.def("GetHeight",				&CUIWindow::GetHeight)
		.def("SetHeight",				&CUIWindow::SetHeight)

		.def("Enable",					&CUIWindow::Enable)
		.def("IsEnabled",				&CUIWindow::IsEnabled)
		.def("Show",					&CUIWindow::Show)
		.def("IsShown",					&CUIWindow::IsShown)
		.def("SetFont",					&CUIWindow::SetFont)
		.def("GetFont",					&CUIWindow::GetFont)

		.def("WindowName",				&CUIWindow::WindowName_script)
		.def("SetWindowName",			&CUIWindow::SetWindowName)
		.def("SetPPMode",				&CUIWindow::SetPPMode)
		.def("ResetPPMode",				&CUIWindow::ResetPPMode)
		.def("GetParent",				&CUIWindow::GetParent)
		.def("FindWindow",				&CUIWindow::FindChild_script<CUIWindow>)
		.def("FindStatic",				&CUIWindow::FindChild_script<CUIStatic>)
];

	module(L)
	[
		class_<CDialogHolder>("CDialogHolder")
		.def(constructor<>())
		.def("start_stop_menu",			&CDialogHolder::StartStopMenu)
		.def("TopInputReceiver", 		&CDialogHolder::TopInputReceiver)
		.def("SetMainInputReceiver",	&CDialogHolder::SetMainInputReceiver)
		.def("AddDialogToRender",		&CDialogHolder::AddDialogToRender)
		.def("RemoveDialogToRender",	&CDialogHolder::RemoveDialogToRender),

		class_<CUIDialogWnd, CUIWindow>("CUIDialogWnd")
		.def(constructor<>())
		.def("ShowDialog",				&CUIDialogWnd::ShowDialog)
		.def("HideDialog",				&CUIDialogWnd::HideDialog)
		.def("GetHolder",				&CUIDialogWnd::GetHolder),

		class_<CUIFrameWindow, CUIWindow>("CUIFrameWindow")
		.def(							constructor<>())
		.def("SetWidth",				&CUIFrameWindow::SetWidth)
		.def("SetHeight",				&CUIFrameWindow::SetHeight)
		.def("SetColor",				&CUIFrameWindow::SetTextureColor),

		class_<CUIFrameLineWnd, CUIWindow>("CUIFrameLineWnd")
		.def(							constructor<>())
		.def("SetWidth",				&CUIFrameLineWnd::SetWidth)
		.def("SetHeight",				&CUIFrameLineWnd::SetHeight)
		.def("SetColor",				&CUIFrameLineWnd::SetTextureColor),

		class_<CUIStackPanel, CUIWindow>("CUIStackPanel")
		.def(							constructor<>())
		.def("SetRightAlign",			&CUIStackPanel::SetRightAlign)
		.def("IsAlignRight",			&CUIStackPanel::IsAlignRight),

		class_<CUIGamepadLegend, CUIWindow>("CUIGamepadLegend")
		.def(							constructor<>())
		.def("ReloadLegend",			&CUIGamepadLegend::ReloadLegend),

		class_<UIHint, CUIWindow>("UIHint")
		.def(							constructor<>())
		.def("SetWidth",				&UIHint::SetWidth)
		.def("SetHeight",				&UIHint::SetHeight)
		.def("SetHintText",				&UIHint::set_text)
		.def("GetHintText",				&UIHint::get_text),
		
		class_<CUIScrollView, CUIWindow>("CUIScrollView")
		.def(							constructor<>())
		.def("AddWindow",				&CUIScrollView::AddWindow)
		.def("RemoveWindow",			&CUIScrollView::RemoveWindow)
		.def("Clear",					&CUIScrollView::Clear)
		.def("ScrollToBegin",			&CUIScrollView::ScrollToBegin)
		.def("ScrollToEnd",				&CUIScrollView::ScrollToEnd)
		.def("GetMinScrollPos",			&CUIScrollView::GetMinScrollPos)
		.def("GetMaxScrollPos",			&CUIScrollView::GetMaxScrollPos)
		.def("GetCurrentScrollPos",		&CUIScrollView::GetCurrentScrollPos)
		.def("SetFixedScrollBar", 		&CUIScrollView::SetFixedScrollBar)
		.def("SetScrollBarProfile",		&CUIScrollView::SetScrollBarProfile)
		.def("ScrollBar",				&CUIScrollView::ScrollBar)
		.def("ReinitScrollBar",			&CUIScrollView::ReinitScrollBar)
		.def("SetScrollPos",			&CUIScrollView::SetScrollPos)
		.def("GetPadSize",				&CUIScrollView::GetPadSize)
		.def("HasWindow",				&CUIScrollView::HasWindow)
		.def("ScrollToItem",			&CUIScrollView::ScrollToItem),

		class_<enum_exporter<EUIMessages> >("ui_events")
			.enum_("events")
			[
	// CUIWindow
				value("WINDOW_LBUTTON_DOWN",			int(WINDOW_LBUTTON_DOWN)),
				value("WINDOW_RBUTTON_DOWN",			int(WINDOW_RBUTTON_DOWN)),
				value("WINDOW_LBUTTON_UP",				int(WINDOW_LBUTTON_UP)),
				value("WINDOW_RBUTTON_UP",				int(WINDOW_RBUTTON_UP)),
				value("WINDOW_MOUSE_MOVE",				int(WINDOW_MOUSE_MOVE)),
				value("WINDOW_LBUTTON_DB_CLICK",		int(WINDOW_LBUTTON_DB_CLICK)),
				value("WINDOW_KEY_PRESSED",				int(WINDOW_KEY_PRESSED)),
				value("WINDOW_KEY_RELEASED",			int(WINDOW_KEY_RELEASED)),
				value("WINDOW_KEYBOARD_CAPTURE_LOST",	int(WINDOW_KEYBOARD_CAPTURE_LOST)),


	// CUIButton
				value("BUTTON_CLICKED",					int(BUTTON_CLICKED)),
				value("BUTTON_DOWN",					int(BUTTON_DOWN)),
				
	// CUITabControl
				value("TAB_CHANGED",					int(TAB_CHANGED)),

	// CUICheckButton
				value("CHECK_BUTTON_SET",				int(CHECK_BUTTON_SET)),
				value("CHECK_BUTTON_RESET",				int(CHECK_BUTTON_RESET)),
				
	// CUIRadioButton
				value("RADIOBUTTON_SET",				int(RADIOBUTTON_SET)),

	// CUIScrollBox
				value("SCROLLBOX_MOVE",					int(SCROLLBOX_MOVE)),
				
	// CUIScrollBar
				value("SCROLLBAR_VSCROLL",				int(SCROLLBAR_VSCROLL)),
				value("SCROLLBAR_HSCROLL",				int(SCROLLBAR_HSCROLL)),

	// CUIListWnd
				value("LIST_ITEM_CLICKED",				int(LIST_ITEM_CLICKED)),
				value("LIST_ITEM_SELECT",				int(LIST_ITEM_SELECT)),
				value("LIST_ITEM_UNSELECT",				int(LIST_ITEM_UNSELECT)),

	// UIPropertiesBox
				value("PROPERTY_CLICKED",				int(PROPERTY_CLICKED)),

	// CUIPropertiesBox inventory action tags
				value("INVENTORY_DROP_ACTION",			int(INVENTORY_DROP_ACTION)),
				value("INVENTORY_EAT_ACTION",			int(INVENTORY_EAT_ACTION)),
				value("INVENTORY_EAT2_ACTION",			int(INVENTORY_EAT2_ACTION)),
				value("INVENTORY_EAT3_ACTION",			int(INVENTORY_EAT3_ACTION)),
				value("INVENTORY_EAT4_ACTION",			int(INVENTORY_EAT4_ACTION)),
				value("INVENTORY_EAT5_ACTION",			int(INVENTORY_EAT5_ACTION)),
				value("INVENTORY_DONATE_ACTION",		int(INVENTORY_DONATE_ACTION)),
				value("INVENTORY_PLAY_ACTION",			int(INVENTORY_PLAY_ACTION)),
				value("INVENTORY_TO_BELT_ACTION",		int(INVENTORY_TO_BELT_ACTION)),
				value("INVENTORY_TO_SLOT_ACTION",		int(INVENTORY_TO_SLOT_ACTION)),
				value("INVENTORY_TO_BAG_ACTION",		int(INVENTORY_TO_BAG_ACTION)),
				value("INVENTORY_SHOP_OFFER_ITEM_ACTION",	int(INVENTORY_SHOP_OFFER_ITEM_ACTION)),
				value("INVENTORY_SHOP_UNOFFER_ITEM_ACTION",	int(INVENTORY_SHOP_UNOFFER_ITEM_ACTION)),
				value("INVENTORY_SHOP_CHOOSE_ITEM_ACTION",	int(INVENTORY_SHOP_CHOOSE_ITEM_ACTION)),
				value("INVENTORY_SHOP_UNCHOOSE_ITEM_ACTION",	int(INVENTORY_SHOP_UNCHOOSE_ITEM_ACTION)),
				value("INVENTORY_ATTACH_ADDON",			int(INVENTORY_ATTACH_ADDON)),
				value("INVENTORY_REPAIR",				int(INVENTORY_REPAIR)),
				value("INVENTORY_UPGRADE",				int(INVENTORY_UPGRADE)),
				value("INVENTORY_ATTACH_SCOPE_ADDON",	int(INVENTORY_ATTACH_SCOPE_ADDON)),
				value("INVENTORY_DETACH_SCOPE_ADDON",	int(INVENTORY_DETACH_SCOPE_ADDON)),
				value("INVENTORY_ATTACH_SILENCER_ADDON",	int(INVENTORY_ATTACH_SILENCER_ADDON)),
				value("INVENTORY_DETACH_SILENCER_ADDON",	int(INVENTORY_DETACH_SILENCER_ADDON)),
				value("INVENTORY_ATTACH_GRENADE_LAUNCHER_ADDON",	int(INVENTORY_ATTACH_GRENADE_LAUNCHER_ADDON)),
				value("INVENTORY_DETACH_GRENADE_LAUNCHER_ADDON",	int(INVENTORY_DETACH_GRENADE_LAUNCHER_ADDON)),
				value("INVENTORY_RELOAD_MAGAZINE",		int(INVENTORY_RELOAD_MAGAZINE)),
				value("INVENTORY_UNLOAD_MAGAZINE",		int(INVENTORY_UNLOAD_MAGAZINE)),
				value("INVENTORY_SELL_ITEM",			int(INVENTORY_SELL_ITEM)),
				value("INVENTORY_PARSE_ITEM",			int(INVENTORY_PARSE_ITEM)),
				value("INVENTORY_TO_QUICK_SLOT_1",		int(INVENTORY_TO_QUICK_SLOT_1)),
				value("INVENTORY_TO_QUICK_SLOT_2",		int(INVENTORY_TO_QUICK_SLOT_2)),
				value("INVENTORY_TO_QUICK_SLOT_3",		int(INVENTORY_TO_QUICK_SLOT_3)),
				value("INVENTORY_TO_QUICK_SLOT_4",		int(INVENTORY_TO_QUICK_SLOT_4)),

	// CUIMessageBox
				value("MESSAGE_BOX_OK_CLICKED",			int(MESSAGE_BOX_OK_CLICKED)),
				value("MESSAGE_BOX_YES_CLICKED",		int(MESSAGE_BOX_YES_CLICKED)),
				value("MESSAGE_BOX_NO_CLICKED",			int(MESSAGE_BOX_NO_CLICKED)),
				value("MESSAGE_BOX_CANCEL_CLICKED",		int(MESSAGE_BOX_CANCEL_CLICKED)),
				value("MESSAGE_BOX_COPY_CLICKED",		int(MESSAGE_BOX_COPY_CLICKED)),
				value("MESSAGE_BOX_QUIT_GAME_CLICKED",	int(MESSAGE_BOX_QUIT_GAME_CLICKED)),
				value("MESSAGE_BOX_QUIT_WIN_CLICKED",	int(MESSAGE_BOX_QUIT_WIN_CLICKED)),

				value("EDIT_TEXT_COMMIT",				int(EDIT_TEXT_COMMIT)),
	// CMainMenu
				value("MAIN_MENU_RELOADED",				int(MAIN_MENU_RELOADED)),
	// CUITrackBar
				value("TRACK_VALUE_CHANGED",			int(TRACK_VALUE_CHANGED))
			]
	];
}
