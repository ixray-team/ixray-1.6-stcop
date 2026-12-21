#include "stdafx.h"

#include <luabind/luabind.hpp>
#include <luabind/adopt_policy.hpp>

#include "UIListBox.h"
#include "UIListBoxItem.h"
#include "UIListBoxItemMsgChain.h"
#include "UIListBoxItemEx.h"
#include "UISpinText.h"
#include "UIComboBox.h"

using namespace luabind;


struct CUIListBoxItemWrapper : public CUIListBoxItem, public luabind::wrap_base 
{
	CUIListBoxItemWrapper(float h):CUIListBoxItem(h){}
};

struct CUIListBoxItemExWrapper : public CUIListBoxItemEx, public luabind::wrap_base
{
	CUIListBoxItemExWrapper() : CUIListBoxItemEx() {}
};

struct CUIListBoxItemMsgChainWrapper : public CUIListBoxItemMsgChain, public luabind::wrap_base
{
	CUIListBoxItemMsgChainWrapper(float h) : CUIListBoxItemMsgChain(h) {}
};


#pragma optimize("s",on)
void CUIListBox::script_register(lua_State *L)
{

	module(L)
	[

		class_<CUIListBox, CUIScrollView>("CUIListBox")
		.def(							constructor<>())
		.def("ShowSelectedItem",		&CUIListBox::Show)
		.def("RemoveAll",				&CUIListBox::Clear)
		.def("GetSize",					&CUIListBox::GetSize)
		.def("GetSelectedItem",			&CUIListBox::GetSelectedItem)
		.def("GetSelectedIndex",		&CUIListBox::GetSelectedIDX)		
		.def("SetSelectedIndex",		&CUIListBox::SetSelectedIDX)
		.def("SetItemHeight", 			&CUIListBox::SetItemHeight)
		.def("GetItemHeight", 			&CUIListBox::GetItemHeight)
		.def("GetItemByIndex",			&CUIListBox::GetItemByIDX)		
		.def("GetItem",					&CUIListBox::GetItem)		
		.def("RemoveItem",				&CUIListBox::RemoveWindow)
		.def("AddTextItem",				&CUIListBox::AddTextItem)
		.def("AddExistingItem",         &CUIListBox::AddExistingItem, adopt<2>())
		.def("PrevItem",				&CUIListBox::PrevItem)
		.def("NextItem",				&CUIListBox::NextItem)
		.def("AddItem",				&CUIListBox::AddExistingItem, adopt<2>())
		.def("Remove",				&CUIListBox::RemoveWindow)
		.def("SetSelected",			&CUIListBox::SetSelectedIDX)
		.def("SetSelectedTag",		&CUIListBox::SetSelectedTAG)
		.def("SetSelectedText",		&CUIListBox::SetSelectedText)
		.def("SetImmediateSelection",	&CUIListBox::SetImmediateSelection)
		.def("GetItemByTag",			&CUIListBox::GetItemByTAG)
		.def("GetItemByText",			&CUIListBox::GetItemByText)
		.def("GetLongestLength",		&CUIListBox::GetLongestLength)
		.def("SetSelectionTexture",	&CUIListBox::SetSelectionTexture)
		.def("SetTextColor",			&CUIListBox::SetTextColor)
		.def("GetTextColor",			&CUIListBox::GetTextColor),

		class_<CUIListBoxItem, CUIFrameLineWnd, CUIListBoxItemWrapper>("CUIListBoxItem")
		.def(							constructor<float>())
		.def("GetTextItem",             &CUIListBoxItem::GetTextItem)
		.def("AddTextField",            &CUIListBoxItem::AddTextField)
		.def("AddIconField",            &CUIListBoxItem::AddIconField)
		.def("SetTextColor",			&CUIListBoxItem::SetTextColor),

		class_<CUIListBoxItemMsgChain, CUIListBoxItem, CUIListBoxItemMsgChainWrapper>("CUIListBoxItemMsgChain")
		.def(							constructor<float>()),

		class_<CUIListBoxItemEx, CUIListBoxItem, CUIListBoxItemExWrapper>("CUIListBoxItemEx")
		.def(							constructor<>())
		.def("SetSelectionColor",		&CUIListBoxItemEx::SetSelectionColor)
	];
}