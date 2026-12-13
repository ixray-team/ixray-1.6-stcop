#include "stdafx.h"
#include "UIPropertiesBox.h"
#include "UIListBoxItem.h"

#include <luabind/luabind.hpp>

using namespace luabind;

#pragma optimize("s",on)
void CUIPropertiesBox::script_register(lua_State *L)
{
	module(L)
	[
		class_<CUIPropertiesBox,CUIFrameWindow>("CUIPropertiesBox")
		.def(					constructor<>())
//		.def("AddItem",					&CUIPropertiesBox::AddItem)
		.def("RemoveItem",			&CUIPropertiesBox::RemoveItemByTAG)
		.def("RemoveAll",			&CUIPropertiesBox::RemoveAll)
		.def("Show",				(void(CUIPropertiesBox::*)(int,int))&CUIPropertiesBox::Show)
		.def("Hide",				&CUIPropertiesBox::Hide)
		.def("GetSelectedItem",		&CUIPropertiesBox::GetClickedItem)
		.def("GetItemsCount",		&CUIPropertiesBox::GetItemsCount)
		.def("GetItemTagByIdx",		&CUIPropertiesBox::GetItemTagByIdx)
		.def("AutoUpdateSize",		&CUIPropertiesBox::AutoUpdateSize)
		// The single way to add an entry: an optional position, the engine returns the assigned tag.
		.def("AddItem",				(u32(CUIPropertiesBox::*)(const char*))&CUIPropertiesBox::AddScriptItem)
		.def("AddItem",				(u32(CUIPropertiesBox::*)(const char*, int))&CUIPropertiesBox::AddScriptItem)
		.def("InitPropertiesBox", 	&CUIPropertiesBox::InitPropertiesBox)
//		.def("",					&CUIPropertiesBox::)
	];
}
