#pragma once
#include "UIFrameWindow.h"
#include "UIListBox.h"

// Script entries get tags from this value up; engine tags (INVENTORY_*_ACTION) stay below it.
constexpr u32 PropertiesBoxScriptTagBegin = 10000;

class UI_API CUIPropertiesBox:
	public CUIFrameWindow,
	public CUIWndCallback
{
private:
	typedef CUIFrameWindow inherited; 
public:
						CUIPropertiesBox					(CUIPropertiesBox* sub_property_box = NULL);
	virtual				~CUIPropertiesBox					();

			void		InitPropertiesBox					(Fvector2 pos, Fvector2 size);

	virtual void		SendMessage							(CUIWindow *pWnd, s16 msg, void *pData);
	virtual bool		OnMouseAction								(float x, float y, EUIMessages mouse_action);
	virtual bool		OnKeyboardAction							(int dik, EUIMessages keyboard_action);
	virtual bool		OnGamepadKeyAction							(int id, EUIMessages gamepad_action);
	virtual bool		OnGamepadKeyHold							(int id);

	bool				AddItem								(const char* str, void* pData = nullptr, u32 tag_value = 0);
	// The only way for a script to add an entry: the engine hands out a unique tag, so two mods can never
	// clash over one. Position is an exact index, or -1 (append, the default), -2 (begin), -3 (center).
	u32					AddScriptItem						(const char* Str) { return AddScriptItem(Str, -1); }
	u32					AddScriptItem						(const char* Str, int Position);
	u32					GetItemTagByIdx						(int Index);
	u32					GetItemsCount						() {return m_UIListWnd.GetSize();};
	void				RemoveItemByTAG						(u32 tag_value);
	void				RemoveAll							();

	virtual void		Show								(const Frect& parent_rect, const Fvector2& point);
	virtual void		Hide								();

	virtual void		Update								();
	virtual void		Draw								();

	CUIListBoxItem*		GetClickedItem						();

	void				AutoUpdateSize						();
	
	void				ShowSubMenu							();
	void				OnItemReceivedFocus					(CUIWindow* w, void* d);
protected:
	bool				MoveSelectionDown					(bool bLoop);
	bool				MoveSelectionUp						(bool bLoop);
	CUIListBoxItem*		AddItemInternal						(const char* Str, void* Data, u32 TagValue);

	CUIListBox			m_UIListWnd;
	u32					m_script_tag_counter = PropertiesBoxScriptTagBegin;
private:
	//I must not hide this menu, and my child sub menu must hide me...
	CUIPropertiesBox*	m_sub_property_box;
	void				SetParentSubMenu					(CUIPropertiesBox* parent_menu) { m_parent_sub_menu = parent_menu; };
	Frect				m_last_show_rect;
	CUIPropertiesBox*	m_parent_sub_menu;					//warning !!! dubling pointers to the same object !!!
	CUIWindow*			m_item_sub_menu_initiator;			//fills in ShowSubMenu

	DECLARE_SCRIPT_REGISTER_FUNCTION
};
