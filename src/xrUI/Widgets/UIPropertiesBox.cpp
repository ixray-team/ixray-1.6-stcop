#include "stdafx.h"
#include "UIPropertiesBox.h"
#include "../../xrEngine/xr_input.h"
#include "UIListBoxItem.h"
#include "../UIXmlInit.h"
#include "../UIFontDefines.h"

#define OFFSET_X (5.0f)
#define OFFSET_Y (5.0f)
#define ITEM_HEIGHT (GetFont()->CurrentHeight()+2.0f)

CUIPropertiesBox::CUIPropertiesBox(CUIPropertiesBox* sub_property_box)
{
	m_UIListWnd.SetFont					(UI().Font().GetFont(ARIAL14_FONT_NAME));
	m_UIListWnd.SetImmediateSelection	(true);
	
	m_sub_property_box			= sub_property_box;
	m_parent_sub_menu			= nullptr;
	m_item_sub_menu_initiator	= nullptr;
	if (m_sub_property_box)
		m_sub_property_box->SetParentSubMenu(this);

	ActionRepeaters()->Register(this, kUI_UP);
	ActionRepeaters()->Register(this, kUI_DOWN);
}

CUIPropertiesBox::~CUIPropertiesBox()
{
	R_ASSERT2(!m_sub_property_box || (!m_sub_property_box->IsShown()),
		"child sub menu is in shown mode - he'll tries to hide this menu");

	ActionRepeaters()->UnregisterOwner(this);
}


void CUIPropertiesBox::InitPropertiesBox(Fvector2 pos, Fvector2 size)
{
	inherited::SetWndPos		(pos);
	inherited::SetWndSize		(size);

	AttachChild				(&m_UIListWnd);

	CUIXml					xml_doc;
    const bool loaded = xml_doc.Load(CONFIG_PATH, UI_PATH, "actor_menu.xml");

    if (!loaded || !xml_doc.NavigateToNode("properties_box"))
    {
        xml_doc.ClearInternal();
        xml_doc.Load(CONFIG_PATH, UI_PATH, "inventory_new.xml");
        R_ASSERT2(xml_doc.NavigateToNode("properties_box"), "Can't find properties_box in [inventory_new.xml]");
    }

    const char* t = xml_doc.Read("properties_box:texture", 0, nullptr);
    R_ASSERT2(t, "Please, specify texture for properties_box");
	InitTexture				(t);

	CUIXmlInit::InitListBox	(xml_doc, "properties_box:list", 0, &m_UIListWnd);

	m_UIListWnd.SetWndPos	(Fvector2().set(OFFSET_X, OFFSET_Y));
	m_UIListWnd.SetWndSize	(Fvector2().set(size.x-OFFSET_X*2, size.y-OFFSET_Y*2) );
}

void CUIPropertiesBox::SendMessage(CUIWindow *pWnd, s16 msg, void *pData)
{
	if(pWnd == &m_UIListWnd)
	{
		if(msg == LIST_ITEM_CLICKED)
		{
			GetMessageTarget()->SendMessage	(this, PROPERTY_CLICKED);
			if (!m_sub_property_box)	//i'm the last sub menu 
			{
				Hide							();
				if (m_parent_sub_menu)	//if i have a parent sub menu, close it 
					m_parent_sub_menu->Hide();
			}
		}
	}
	CUIWndCallback::OnEvent	(pWnd, msg, pData);
	inherited::SendMessage	(pWnd, msg, pData);
}

void CUIPropertiesBox::ShowSubMenu()
{
	R_ASSERT(m_sub_property_box);
	R_ASSERT(!m_sub_property_box->IsShown());
	m_item_sub_menu_initiator = GetClickedItem();
	
	Frect		tmp_pbox_rect = m_last_show_rect;
	
	Fvector2	tmp_pbox_pos = GetWndPos();
	tmp_pbox_pos.y +=
		m_item_sub_menu_initiator->GetWndPos().y +
		(m_item_sub_menu_initiator->GetHeight() / 2);

	float right_limit = tmp_pbox_pos.x +
		GetWidth() +
		m_sub_property_box->GetWidth();
	//show sub menu on left or right site 
	if (right_limit < tmp_pbox_rect.x2)
	{
		//on right
		tmp_pbox_rect.x1 = tmp_pbox_pos.x;
		tmp_pbox_pos.x += GetWidth();
	} else
	{
		//on left
		tmp_pbox_rect.x2 = tmp_pbox_pos.x;
	}
	m_sub_property_box->Show(tmp_pbox_rect, tmp_pbox_pos);
}

void CUIPropertiesBox::OnItemReceivedFocus(CUIWindow* w, void* d)
{
	VERIFY(m_sub_property_box);
	if (m_sub_property_box->IsShown() && (w != m_item_sub_menu_initiator))
	{
		m_sub_property_box->Hide();
	}
}

bool CUIPropertiesBox::AddItem(const char* str, void* pData, u32 tag_value)
{
	return AddItemInternal(str, pData, tag_value) != nullptr;
}

u32 CUIPropertiesBox::AddScriptItem(const char* Str, int Position)
{
	if (Str == nullptr)
	{
		return 0;
	}

	// Resolve the semantic positions before the entry is added, so "center" counts the existing ones.
	int Index = Position;
	if (Index == -2)
	{
		Index = 0;
	}
	else if (Index == -3)
	{
		Index = static_cast<int>(m_UIListWnd.GetSize()) / 2;
	}
	else if (Index < 0)
	{
		Index = -1;
	}

	const u32 Tag = m_script_tag_counter++;
	CUIListBoxItem* Item = AddItemInternal(Str, nullptr, Tag);
	if (Item == nullptr)
	{
		return 0;
	}

	// A negative index appends the entry, so "end" needs no special case here.
	m_UIListWnd.MoveItemToIndex(Item, Index);
	return Tag;
}

u32 CUIPropertiesBox::GetItemTagByIdx(int Index)
{
	CUIListBoxItem* Item = m_UIListWnd.GetItemByIDX(Index);
	if (Item == nullptr)
	{
		return u32(-1);
	}

	return Item->GetTAG();
}

CUIListBoxItem* CUIPropertiesBox::AddItemInternal(const char* Str, void* Data, u32 TagValue)
{
	if (Str == nullptr)
	{
		return nullptr;
	}

	CUIListBoxItem* Item = m_UIListWnd.AddTextItem(Str);
	Item->SetTAG(TagValue);
	Item->SetData(Data);

	if (m_sub_property_box)
	{
		AddCallback(
			Item,
			WINDOW_FOCUS_RECEIVED,
			CUIWndCallback::void_function(this, &CUIPropertiesBox::OnItemReceivedFocus));
		Register(Item);
	}

	return Item;
}

void CUIPropertiesBox::RemoveItemByTAG(u32 tag)
{
	// Scripts remove tags that may be absent in the current menu, so a missing tag is a no-op:
	// RemoveWindow(nullptr) would assert in CUIWindow::DetachChild.
	CUIListBoxItem* Item = m_UIListWnd.GetItemByTAG(tag);
	if (Item == nullptr)
	{
		return;
	}

	m_UIListWnd.RemoveWindow(Item);
}

void CUIPropertiesBox::RemoveAll()
{
	m_UIListWnd.Clear();
}

void CUIPropertiesBox::Show(const Frect& parent_rect, const Fvector2& point)
{
	Fvector2						prop_pos;
	Fvector2 prop_size				= GetWndSize();
	m_last_show_rect				= parent_rect;

	if(point.x-prop_size.x > parent_rect.x1 && point.y+prop_size.y < parent_rect.y2)
	{
		prop_pos.set				(point.x-prop_size.x, point.y);
	}else
	if(point.x-prop_size.x > parent_rect.x1 && point.y-prop_size.y > parent_rect.y1)
	{
		prop_pos.set				(point.x-prop_size.x, point.y-prop_size.y);
	}else
	if(point.x+prop_size.x < parent_rect.x2 && point.y-prop_size.y > parent_rect.y1)
	{
		prop_pos.set				(point.x, point.y-prop_size.y);
	}else
		prop_pos.set				(point.x, point.y);

	SetWndPos						(prop_pos);

	inherited::Show					(true);
	inherited::Enable				(true);

	ResetAll						();

	GetParent()->SetCapture			(this, true);
	ActionRepeaters()->ResetAll(nullptr);
	m_UIListWnd.Reset();
	
	if (pInput->GetControllerMode())
	{
		// Auto select first item
		if (m_UIListWnd.Items().size() > 0)
			m_UIListWnd.SetSelectedIDX(0);
	}
}

void CUIPropertiesBox::Hide()
{
	CUIWindow::Show(false);
	CUIWindow::Enable(false);

	ActionRepeaters()->ResetAll(nullptr);
	m_pMouseCapturer = nullptr;
	
	if(GetParent()->GetMouseCapturer() == this)
		GetParent()->SetCapture(this, false);
	
	if (m_sub_property_box)
		m_sub_property_box->Hide();
}

bool CUIPropertiesBox::OnMouseAction(float x, float y, EUIMessages mouse_action)
{
	bool cursor_on_box;


	if(x>=0 && x<GetWidth() && y>=0 && y<GetHeight())
		cursor_on_box = true;
	else
		cursor_on_box = false;


	if ( mouse_action == WINDOW_LBUTTON_DOWN && !cursor_on_box )
	{
		Hide();
		return true;
	}
	if ( mouse_action == WINDOW_RBUTTON_DOWN && !cursor_on_box )
	{
		Hide();
	}
	if ( mouse_action == WINDOW_MOUSE_WHEEL_DOWN || mouse_action == WINDOW_MOUSE_WHEEL_UP )
		return true;

	return inherited::OnMouseAction(x, y, mouse_action);
}

void CUIPropertiesBox::AutoUpdateSize()
{
	Fvector2 sz				= GetWndSize();
	sz.y					= m_UIListWnd.GetItemHeight()*m_UIListWnd.GetSize()+ m_UIListWnd.GetVertIndent();
	sz.x					= float(m_UIListWnd.GetLongestLength()+m_UIListWnd.GetHorizIndent()) + 2;
	SetWndSize				(sz);
	m_UIListWnd.SetWndSize	(GetWndSize());
	m_UIListWnd.UpdateChildrenLenght();
}

CUIListBoxItem* CUIPropertiesBox::GetClickedItem()
{
	return m_UIListWnd.GetSelectedItem();
}
void CUIPropertiesBox::Update()
{
	inherited::Update();
}
void CUIPropertiesBox::Draw()
{
	inherited::Draw();
}

bool CUIPropertiesBox::OnKeyboardAction(int dik, EUIMessages keyboard_action)
{
	return true;
}

bool CUIPropertiesBox::OnGamepadKeyAction(int id, EUIMessages gamepad_action)
{
	if (gamepad_action == WINDOW_KEY_PRESSED)
	{
		switch (get_binded_action(id, agUIGeneral))
		{
			case kUI_DOWN:
			{
				if (!any_binded_key_for_action_pressed_c(kUI_UP))
					MoveSelectionDown(false);
				ActionRepeaters()->SetActionStarted(this, kUI_DOWN);
				return true;
			}
			case kUI_UP:
			{
				if (!any_binded_key_for_action_pressed_c(kUI_DOWN))
					MoveSelectionUp(false);
				ActionRepeaters()->SetActionStarted(this, kUI_UP);
				return true;
			}
			case kUI_ACCEPT:
			{
				CUIListBoxItem* pItem = m_UIListWnd.GetSelectedItem();
				if (pItem)
				{
					u32 tag = pItem->GetTAG();
					m_UIListWnd.SendMessage(pItem, LIST_ITEM_CLICKED, (void*)&tag);
				}
				return true;
			}
			case kUI_BACK:
			{
				Hide();
				return true;
			}
		}
	}
	return true;
}

bool CUIPropertiesBox::OnGamepadKeyHold(int id)
{
	switch (get_binded_action(id, agUIGeneral))
	{
		case kUI_DOWN:
		{
			if (ActionRepeaters()->CanRepeatActionNow(this, kUI_DOWN) && !any_binded_key_for_action_pressed_c(kUI_UP))
				MoveSelectionDown(false);
			return true;
		}
		case kUI_UP:
		{
			if (ActionRepeaters()->CanRepeatActionNow(this, kUI_UP) && !any_binded_key_for_action_pressed_c(kUI_DOWN))
				MoveSelectionUp(false);
			return true;
		}
	}

	return true;
}

bool CUIPropertiesBox::MoveSelectionDown(bool bLoop)
{
	int itemCount = m_UIListWnd.Items().size();
	if (itemCount == 0)
		return false;
	u32 currentIdx = m_UIListWnd.GetSelectedIDX();
	if (currentIdx == u32(-1))
		currentIdx = 0;
	else
	{
		currentIdx++;
		if (currentIdx >= itemCount)
		{
			if (bLoop)
				currentIdx = 0;
			else
				return false;
		}
	}
	m_UIListWnd.SetSelectedIDX(currentIdx);
	return true;
}

bool CUIPropertiesBox::MoveSelectionUp(bool bLoop)
{
	int itemCount = m_UIListWnd.Items().size();
	if (itemCount == 0)
		return false;
	int currentIdx = m_UIListWnd.GetSelectedIDX();
	if (currentIdx == u32(-1))
		currentIdx = 0;
	else
	{
		if (currentIdx == 0 && bLoop)
			currentIdx = itemCount - 1;
		else
		{
			currentIdx--;
			if (currentIdx < 0)
				return false;
		}
	}
	m_UIListWnd.SetSelectedIDX(currentIdx);
	return true;
}