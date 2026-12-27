#include "stdafx.h"

#include "UIEditKeyBind.h"
#include "../../xrServerEntities/object_broker.h"
#include "../../xrEngine/XR_IOConsole.h"
#include "../../xrEngine/xr_level_controller.h"
#include "../../xrEngine/xr_input.h"
#include "../UIFontDefines.h"
#include "../UITextureMaster.h"
#include "../../xrEngine/string_table.h"

namespace EditKeyBindLayers
{
xr_string ActionCaption(EGameActions Id)
{
	const SHotkeyInfo* Info = Hotkeys::Info(Id);
	if (Info && Info->Label.size())
	{
		return g_pStringTable->translate(Info->Label).c_str();
	}
	const char* Name = id_to_action_name(Id);
	return Name ? Name : "";
}
}

CUIEditKeyBind::CUIEditKeyBind(bool bPrim)
{
	m_bPrimary					= bPrim;
    m_bIsEditMode				= false;
	TextItemControl()->SetTextComplexMode(false);
	m_keyboard					= nullptr;
	m_opt_backup_value			= nullptr;
	m_action					= nullptr;
}

UI_API u32 cut_string_by_length(CGameFont* pFont, const char* src, LPSTR dst, u32 dst_size, float length)
{
	if ( pFont->IsMultibyte() ) {
		u16 nPos = pFont->GetCutLengthPos( length, src );
		VERIFY( nPos < dst_size );
		strncpy_s( dst, dst_size, src , nPos );
		dst[ nPos ] = '\0';
		return nPos;
	} else {

		float	text_len					= pFont->SizeOf_(src);
		UI().ClientToScreenScaledWidth		(text_len);
		VERIFY								(xr_strlen(src)<=dst_size);
		xr_strcpy							(dst, dst_size, src);

		while(text_len > length)
		{
			dst[xr_strlen(dst)-1]			= 0;
			VERIFY							(xr_strlen(dst));
			text_len						= pFont->SizeOf_(dst);
			UI().ClientToScreenScaledWidth	(text_len);
		}

		return xr_strlen(dst);
	}
}

void CUIEditKeyBind::SetText(const char* text)
{
	if (!text || 0 == xr_strlen(text))
		TextItemControl()->SetText("---");
	else{
		string256 buff;

		cut_string_by_length(TextItemControl()->GetFont(), text, buff, sizeof(buff), GetWidth());

		TextItemControl()->SetText	(buff);
	}
}

void CUIEditKeyBind::InitKeyBind(Fvector2 pos, Fvector2 size)
{
	CUIStatic::SetWndPos	(pos);
	CUIStatic::SetWndSize	(size);

	if (CUITextureMaster::ItemExist("ui_listline2"))
	{
		InitTexture("ui_listline2");
	}
	else if (CUITextureMaster::ItemExist("ui_options_string"))
	{
		InitTexture("ui_options_string");
	}
	else
	{
		InitTexture("ui_options_string_back");
	}

	TextItemControl()->SetFont	(UI().Font().GetFont(LETTERICA16_FONT_NAME));
	SetStretchTexture		(true);
	SetEditMode				(false);
}


void CUIEditKeyBind::OnFocusLost()
{
	CUIStatic::OnFocusLost		();
	m_confirmDik				= 0;
	SetEditMode					(false);
	SetValue					();
	TextItemControl()->SetTextColor	((subst_alpha(TextItemControl()->GetTextColor(), color_get_A(0xffffffff))));
}

bool CUIEditKeyBind::OnMouseDown(int mouse_btn)
{
	if (m_bIsEditMode)
		return true;

	if (mouse_btn == MOUSE_1)
	{
		SetEditMode(m_bCursorOverWindow);
	}
	else if (mouse_btn == MOUSE_2 && m_bCursorOverWindow)
	{
		SetText(nullptr);
		m_keyboard = nullptr;
	}

	return CUIStatic::OnMouseDown(mouse_btn);
}

bool CUIEditKeyBind::OnKeyboardAction(int dik, EUIMessages keyboard_action)
{
	
	if (dik == MOUSE_1 || dik == MOUSE_2 || dik == MOUSE_3)
		return false;

	if (CUIStatic::OnKeyboardAction(dik, keyboard_action))
		return true;

	return m_bIsEditMode;
}

xr_string CUIEditKeyBind::ChordName(bool Local, bool Hold) const
{
	xr_string Name;
	for (int Dik : m_pressed)
	{
		const _keyboard* Key = dik_to_ptr(Dik, true);
		if (!Name.empty())
			Name += Local ? " + " : "+";
		Name += Local ? Key->key_local_name : xr_string(Key->key_name);
	}
	if (Hold)
		Name += Local ? " (hold)" : ":hold";
	return Name;
}

void CUIEditKeyBind::Commit(const xr_string& Name)
{
	// For a single key, Name refers to m_pending.
	_keyboard* Key = keyname_to_ptr(Name.c_str());
	m_pending.clear();
	m_pressed.clear();

	if (!Key)
	{
		OnFocusLost();
		return;
	}

	if (Hotkeys::LayersEnabled() && m_action)
	{
		const EGameActions Conflict = Hotkeys::FindKeyboardConflict(m_action->id, Key->dik);
		if (Conflict != kNOTBINDED && m_confirmDik != Key->dik)
		{
			m_confirmDik = Key->dik;
			string256 Text;
			xr_sprintf(Text, "%s? - %s", Key->key_local_name.c_str(), EditKeyBindLayers::ActionCaption(Conflict).c_str());
			SetText(Text);
			return;
		}
	}
	m_confirmDik = 0;

	m_keyboard = Key;
	SetValue();

	string256 message;
	xr_strcpy(message, m_action->action_name);
	xr_strcat(message, "=");
	xr_strcat(message, m_keyboard->key_name);
	OnFocusLost();
	SendMessage2Group("key_binding", message);
}

void CUIEditKeyBind::CaptureUpdate()
{
	xr_vector<int> Held;
	for (int Dik = 0; Dik < CInput::COUNT_KB_BUTTONS; ++Dik)
	{
		if (pInput->iGetAsyncKeyState(Dik) && dik_to_ptr(Dik, true))
			Held.push_back(Dik);
	}
	for (int Dik = MOUSE_1; Dik <= MOUSE_8; ++Dik)
	{
		if (pInput->iGetAsyncKeyState(Dik) && dik_to_ptr(Dik, true))
			Held.push_back(Dik);
	}

	auto IsHeld = [&Held](int Dik) { return std::ranges::find(Held, Dik) != Held.end(); };
	std::erase_if(m_ignored, [&](int Dik) { return !IsHeld(Dik); });

	if (IsHeld(SDL_SCANCODE_ESCAPE) && std::ranges::find(m_ignored, SDL_SCANCODE_ESCAPE) == m_ignored.end())
	{
		OnFocusLost();
		return;
	}

	const u32 Now = pInput->dwCurTime;
	const bool Hold = m_pressed.size() == 1 && Now - m_pressTime >= u32(psKeyHoldTime);

	if (std::ranges::any_of(m_pressed, [&](int Dik) { return !IsHeld(Dik); }))
	{
		const xr_string Name = ChordName(false, Hold);
		if (Hold || m_pressed.size() > 1)
		{
			Commit(Name);
		}
		else if (!m_pending.empty() && m_pressed.back() == m_pendingMain && m_pressTime - m_pendingTime <= u32(psKeyDoubleTime))
		{
			Commit(m_pending + ":double");
		}
		else
		{
			m_pending = Name;
			m_pendingMain = m_pressed.back();
			m_pendingTime = Now;
			for (int Dik : m_pressed)
			{
				if (IsHeld(Dik))
					m_ignored.push_back(Dik);
			}
			m_pressed.clear();
		}
		return;
	}

	if (!m_pending.empty() && (m_pressed.empty() ? Now : m_pressTime) - m_pendingTime > u32(psKeyDoubleTime))
	{
		Commit(m_pending);
		return;
	}

	for (int Dik : Held)
	{
		if (std::ranges::find(m_ignored, Dik) == m_ignored.end() && std::ranges::find(m_pressed, Dik) == m_pressed.end())
		{
			m_pressed.push_back(Dik);
			m_pressTime = Now;
		}
	}

	if (!m_pressed.empty())
		SetText(ChordName(true, Hold).c_str());
}

void CUIEditKeyBind::Update()
{
	CUIStatic::Update();
	if (m_bIsEditMode)
	{
		CaptureUpdate();
		return;
	}
	if (!Hotkeys::LayersEnabled())
	{
		return;
	}
	const u32 Revision = Hotkeys::Revision();
	if (Revision != m_seenRevision)
	{
		m_seenRevision = Revision;
		SetValue();
	}
}

void CUIEditKeyBind::SetEditMode(bool b)
{
	m_bIsEditMode = b;
	m_ignored.clear();
	m_pressed.clear();
	m_pending.clear();

	if (b)
	{
		for (int Dik = 0; Dik < CInput::COUNT_KB_BUTTONS; ++Dik)
		{
			if (pInput->iGetAsyncKeyState(Dik))
				m_ignored.push_back(Dik);
		}
		for (int Dik = MOUSE_1; Dik <= MOUSE_8; ++Dik)
		{
			if (pInput->iGetAsyncKeyState(Dik))
				m_ignored.push_back(Dik);
		}
	}

	if(b)
	{
		SetColorAnimation	("ui_map_area_anim", LA_CYCLIC|LA_ONLYALPHA|LA_TEXTCOLOR);
		TextureOn			();
	}else
	{
		SetColorAnimation	(nullptr, 0);
		TextureOff			();
	}
}

void CUIEditKeyBind::AssignProps(const shared_str& entry, const shared_str& group)
{
	CUIOptionsItem::AssignProps				(entry, group);
	m_action		= action_name_to_ptr	(entry.c_str());
}

void CUIEditKeyBind::SetValue()
{
	if (!m_keyboard)
	{
		SetText				(nullptr);
		return;
	}
	if (Hotkeys::LayersEnabled() && m_action && Hotkeys::FindKeyboardOverlap(m_action->id, m_keyboard->dik) != kNOTBINDED)
	{
		xr_string Text		= m_keyboard->key_local_name.c_str();
		Text				+= " *";
		SetText				(Text.c_str());
		return;
	}
	SetText					(m_keyboard->key_local_name.c_str());
}

void CUIEditKeyBind::SetCurrentOptValue()
{
	string64				buff;
	ZeroMemory				(buff, sizeof(buff));

	if (m_action == nullptr)
		return;

	_binding*	pbinding	= &g_key_bindings[m_action->id];


	int idx					= (m_bPrimary)?0:1;
	m_keyboard				= pbinding->m_keyboard[idx];

	SetValue				();
}

void CUIEditKeyBind::SaveOptValue()
{
	CUIOptionsItem::SaveOptValue();
    BindAction2Key		();
}

void CUIEditKeyBind::SaveBackUpOptValue()
{
	CUIOptionsItem::SaveBackUpOptValue();
	m_opt_backup_value	= m_keyboard;
}

void CUIEditKeyBind::UndoOptValue()
{
	m_keyboard = m_opt_backup_value;
	CUIOptionsItem::UndoOptValue();
}

bool CUIEditKeyBind::IsChangedOptValue() const
{
	return m_keyboard != m_opt_backup_value;
}

void CUIEditKeyBind::BindAction2Key()
{
	xr_string comm_unbind	= (m_bPrimary)?"unbind ":"unbind_sec ";
	comm_unbind				+= m_action->action_name;
	Console->Execute		(comm_unbind.c_str());

	if (m_keyboard)
	{
		xr_string comm_bind = (m_bPrimary)?"bind ":"bind_sec ";
		comm_bind			+= m_action->action_name;
		comm_bind			+= " ";
		comm_bind			+= m_keyboard->key_name;
		Console->Execute	(comm_bind.c_str());
	}	
}

void CUIEditKeyBind::OnMessage(const char* message)
{
	// message = "command=key"
	int eq	= (int)strcspn(message,"=");
	
	if(!m_keyboard)
		return;

	if( 0 != xr_strcmp(m_keyboard->key_name, message + eq + 1)  )
		return;

	string256			command;
	xr_strcpy			(command, message);
	command[eq]			= 0;

    if (0 == xr_strcmp(m_action->action_name, command))
		return;// fuck

	_action* other_action	= action_name_to_ptr(command);
	if(is_group_not_conflicted(m_action->key_group,other_action->key_group))
		return;
	if(!is_action_group_matching(m_action->action_group,other_action->action_group))
		return;

	if (xr_strcmp(Hotkeys::Context(m_action->id), Hotkeys::Context(other_action->id)) != 0)
		return;

	SetText				("---");
	m_keyboard			= nullptr;
}
