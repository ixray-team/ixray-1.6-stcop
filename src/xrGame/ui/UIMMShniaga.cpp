#include "StdAfx.h"

#include "UIMMShniaga.h"
#include "../../xrUI/UICursor.h"
#include "../../xrUI/Widgets/UIStatic.h"
#include "../../xrUI/Widgets/UIScrollView.h"
#include "../../xrUI/UIXmlInit.h"
#include "MMSound.h"
#include "game_base_space.h"
#include "../Level.h"
#include "../game_cl_single.h"
#include "object_broker.h"
#include "../Actor.h"
#include "../saved_game_wrapper.h"
#include "MainMenu.h"
#include "../gamespy/GameSpy_Full.h"
#include "../../xrUI/UIHelper.h"

CUIMMShniaga::CUIMMShniaga()
{
	m_sound			= new CMMSound();

	m_view			= new CUIScrollView();	AttachChild(m_view);
	m_shniaga		= new CUIStatic();	AttachChild(m_shniaga);
	m_magnifier		= new CUIStatic();	m_shniaga->AttachChild(m_magnifier);	m_magnifier->SetPPMode();
	m_mag_pos		= 0;
	m_anims[0]		= nullptr;
	m_anims[1]		= nullptr;

	m_selected		= nullptr;

	m_start_time	= 0;
	m_origin		= 0;
	m_destination	= 0;
	m_run_time		= 0;

	m_flags.zero	();	

	m_selected_btn	= -1;
	m_page			= epi_none;

	ActionRepeaters()->Register(this, kUI_UP);
	ActionRepeaters()->Register(this, kUI_DOWN);
}

CUIMMShniaga::~CUIMMShniaga()
{
	xr_delete(m_magnifier);
	xr_delete(m_shniaga);
	xr_delete(m_view);
	xr_delete(m_sound);

	delete_data(m_buttons);
	delete_data(m_buttons_new);

	ActionRepeaters()->UnregisterOwner(this);
}

void CUIMMShniaga::InitShniaga(CUIXml& xml_doc, const char* path)
{
	string256 _path;

	CUIXmlInit::InitWindow(xml_doc, path, 0, this);
	xr_strconcat(_path,path,":shniaga:magnifire");
	CUIXmlInit::InitStatic(xml_doc, _path,0,m_magnifier); 
	m_mag_pos				= m_magnifier->GetWndPos().x;
	xr_strconcat(_path,path,":shniaga");
	CUIXmlInit::InitStatic(xml_doc, _path,0,m_shniaga);

	xr_strconcat(_path, path, ":shniaga:left_anim");
	if (xml_doc.NavigateToNode(_path))
		m_anims[0] = UIHelper::CreateStatic(xml_doc, _path, m_shniaga);
	xr_strconcat(_path, path, ":shniaga:right_anim");
	if (xml_doc.NavigateToNode(_path))
		m_anims[1] = UIHelper::CreateStatic(xml_doc, _path, m_shniaga);

	xr_strconcat(_path, path, ":shniaga:left_grating");
	if (xml_doc.NavigateToNode(_path))
		m_gratings[0] = UIHelper::CreateStatic(xml_doc, _path, m_shniaga);
	xr_strconcat(_path, path, ":shniaga:right_grating");
	if (xml_doc.NavigateToNode(_path))
		m_gratings[1] = UIHelper::CreateStatic(xml_doc, _path, m_shniaga);

	xr_strconcat(_path,path,":buttons_region");
	CUIXmlInit::InitScrollView(xml_doc, _path,0,m_view);

	xr_strconcat(_path,path,":shniaga:magnifire:y_offset");
	m_offset = xml_doc.ReadFlt(_path,0,0);

	int def_speed = EngineExternal().ShadowOfChernobylMode() ? 1000 : 300;
	xr_strconcat(_path, path, ":shniaga:speed");
	m_run_speed = xml_doc.ReadInt(_path, 0, def_speed);

	if (!g_pGameLevel || !g_pGameLevel->bReady) 
	{
		if (CSavedGameWrapper::FindLatest().empty())
			CreateList		(m_buttons, xml_doc, "menu_main");
		else
			CreateList		(m_buttons, xml_doc, "menu_main_last_save");

		CreateList			(m_buttons_new,			xml_doc, "menu_new_game");
	}
	else {
		if (IsGameTypeSingle()) {
			VERIFY			(Actor());
			if (g_actor && !Actor()->g_Alive())
				CreateList	(m_buttons, xml_doc, "menu_main_single_dead");
			else
				CreateList	(m_buttons, xml_doc, "menu_main_single");
		}
		else
			CreateList		(m_buttons, xml_doc, "menu_main_mm");
	}

    ShowMain				();

	m_sound->Init(xml_doc, "menu_sound");
	m_sound->music_Play();
}

void CUIMMShniaga::OnDeviceReset()
{
}

namespace
{
	constexpr const char* DifficultyButtons[egdCount] = { "btn_novice", "btn_stalker", "btn_veteran", "btn_master" };

	xr_vector<int> DifficultyButtonOrder(CUIXml& Xml, int Size)
	{
		int Nodes[egdCount];
		std::fill(std::begin(Nodes), std::end(Nodes), -1);
		xr_vector<int> Order;
		for (int Index = 0; Index < Size; ++Index)
		{
			const char* Name = Xml.ReadAttrib("btn", Index, "name");
			const auto Button = std::find_if(std::begin(DifficultyButtons), std::end(DifficultyButtons),
				[Name](const char* Value) { return xr_strcmp(Name, Value) == 0; });
			if (Button == std::end(DifficultyButtons))
			{
				Order.push_back(Index);
			}
			else
			{
				Nodes[Button - DifficultyButtons] = Index;
			}
		}
		for (u32 Index = g_GameDifficultySettings.Count; Index > 0; --Index)
		{
			const int Node = Nodes[g_GameDifficultySettings.Available[Index - 1].id];
			if (Node >= 0)
			{
				Order.insert(Order.begin(), Node);
			}
		}
		return Order;
	}
}

void CUIMMShniaga::CreateList(xr_vector<CUIStatic*>& lst, CUIXml& xml_doc, const char* path)
{
	CGameFont* pF;
	u32	color;
	float button_height_legacy = xml_doc.ReadAttribFlt(path, 0, "btn_height", 30.f);
	float button_height				= xml_doc.ReadAttribFlt("button", 0, "h", button_height_legacy);

	CUIXmlInit::InitFont			(xml_doc, path, 0, color, pF);
	R_ASSERT						(pF);

	int nodes_num					= xml_doc.GetNodesNum(path, 0, "btn");

	XML_NODE* tab_node				= xml_doc.NavigateToNode(path,0);
	xml_doc.SetLocalRoot			(tab_node);

	CUIStatic* st;

	const bool NewGame = &lst == &m_buttons_new && g_GameDifficultySettings.HasCustomList();
	const auto Order = NewGame ? DifficultyButtonOrder(xml_doc, nodes_num) : xr_vector<int>{};
	const int Count = NewGame ? static_cast<int>(Order.size()) : nodes_num;
	for (int Index = 0; Index < Count; ++Index)
	{
		const int i = NewGame ? Order[Index] : Index;
		st							= new CUIStatic();
		st->SetWndPos				(Fvector2().set(0,0));
		st->SetWndSize				(Fvector2().set(m_view->GetDesiredChildWidth(), button_height));
		st->SetTextComplexMode		(false);
		st->SetTextST				(xml_doc.ReadAttrib	("btn", i, "caption"));
		st->SetFont					(pF);

//		float font_height			= st->GetFont()->GetHeight();
//		UI().ClientToScreenScaledHeight(font_height);

//.		st->SetTextOffset			(0, (button_height-font_height)/2.0f);
		st->SetTextColor			(color);
		st->SetTextAlignment		(CGameFont::alCenter);
		st->SetVTextAlignment		(valCenter);
		st->SetWindowName			(xml_doc.ReadAttrib("btn", i, "name"));
		st->SetMessageTarget		(this);


		lst.push_back(st);
	}
	xml_doc.SetLocalRoot(xml_doc.GetRoot());

}

void CUIMMShniaga::SetPage		(enum_page_id page_id, const char* xml_file, const char* xml_path)
{
	VERIFY(m_page != page_id);
	xr_vector<CUIStatic*>*		lst = nullptr;
	switch (page_id)
	{
	case epi_main:
		{
			lst = &m_buttons;
		}break;
	case epi_new_game:
		{
			lst = &m_buttons_new;
		}break;
	};//switch (page_id)
	delete_data		(*lst);
	
	CUIXml tmp_xml;
	tmp_xml.Load	(CONFIG_PATH, UI_PATH, xml_file);
	CreateList		(*lst, tmp_xml, xml_path);
}

void CUIMMShniaga::ShowPage		(enum_page_id page_id)
{
	switch (page_id)
	{
	case epi_main:
		{
			ShowMain();
		}break;
	case epi_new_game:
		{
			ShowNewGame();
		}break;
	};//switch (page_id)
}


void CUIMMShniaga::ShowMain()
{
	m_page = epi_main;
	m_view->Clear();
	for (u32 i = 0; i<m_buttons.size(); i++)
		m_view->AddWindow(m_buttons[i], false);

	SelectBtn(m_buttons[0]);
}

void CUIMMShniaga::ShowNewGame()
{
	if (m_buttons_new.empty())
	{
		return;
	}
	m_page = epi_new_game;
    m_view->Clear();
	for (u32 i = 0; i<m_buttons_new.size(); i++)
		m_view->AddWindow(m_buttons_new[i], false);

	SelectBtn(m_buttons_new[0]);
}

bool CUIMMShniaga::IsButton(CUIWindow* st)
{
	for (u32 i = 0; i<m_buttons.size(); ++i)
		if (m_buttons[i] == st)
			return true;

	for (u32 i = 0; i<m_buttons_new.size(); ++i)
		if (m_buttons_new[i] == st)
			return true;

	return false;
}

void CUIMMShniaga::SendMessage(CUIWindow* pWnd, s16 msg, void* pData){
	CUIWindow::SendMessage(pWnd, msg, pData);
	if (IsButton(pWnd))
	{
		switch (msg)
		{
			case WINDOW_FOCUS_RECEIVED:
				SelectBtn(pWnd);
				break;
		}

	}
}

void CUIMMShniaga::SelectBtn(int btn)
{
	m_view->Update		();

	R_ASSERT(btn >= 0);
	if (epi_main == m_page)
        m_selected = m_buttons[btn];
	else if (epi_new_game == m_page)
		m_selected = m_buttons_new[btn];

	m_selected_btn = btn;
	ProcessEvent(E_Begin);
}

void CUIMMShniaga::SelectBtn(CUIWindow* btn)
{
	R_ASSERT(m_page >= 0);
	for (int i = 0; i<(int)m_buttons.size(); ++i)
	{
		if (0 == m_page)
		{
			if (m_buttons[i] == btn)
			{
				SelectBtn(i);
				return;
			}
		}
		else if (1 == m_page)
		{
			if (m_buttons_new[i] == btn)
			{
				SelectBtn(i);
				return;
			}
		}
	}	
}

void CUIMMShniaga::Draw()
{
	CUIWindow::Draw();
}

void CUIMMShniaga::Update()
{
	if (m_start_time > Device.dwTimeContinual - m_run_time)
	{
		Fvector2 pos = m_shniaga->GetWndPos();
		if (m_anims[0])
		{
			float l = 2 * PI * m_anims[0]->GetHeight() / 2;
			int n = iFloor(pos.y / l);
			float a = 2 * PI * (pos.y - l * n) / l;
			m_anims[0]->SetHeading(-a);
			m_anims[1]->SetHeading(a);
		}

		pos.y = this->pos(m_origin, m_destination, Device.dwTimeContinual - m_start_time);
		m_shniaga->SetWndPos(pos);		
	}else
		ProcessEvent(E_Stop);

	ProcessEvent(E_Update);
		
	CUIWindow::Update();

	
}


bool CUIMMShniaga::OnMouseAction(float x, float y, EUIMessages mouse_action)
{
	
	Fvector2 pos = UI().GetUICursor().GetCursorPosition();
    Frect r;
	m_magnifier->GetAbsoluteRect(r);
	if (WINDOW_LBUTTON_DOWN == mouse_action && r.in(pos.x, pos.y))
	{
		OnBtnClick();
	}

	return CUIWindow::OnMouseAction(x,y,mouse_action);
}

void CUIMMShniaga::OnBtnClick(){
	if (0 == xr_strcmp("btn_new_game", m_selected->WindowName()))
	{
		if (g_GameDifficultySettings.Count == 1)
		{
			const char* Name = DifficultyButtons[g_GameDifficultySettings.Default];
			for (auto* Button : m_buttons_new)
			{
				if (xr_strcmp(Name, Button->WindowName()) == 0)
				{
					GetMessageTarget()->SendMessage(Button, BUTTON_CLICKED);
					ProcessEvent(E_Finalize);
					return;
				}
			}
		}
		ShowNewGame();
	}
	else if (0 == xr_strcmp("btn_new_back", m_selected->WindowName()))
		ShowMain();
	else
	{
		GetMessageTarget()->SendMessage(m_selected, BUTTON_CLICKED);
		ProcessEvent(E_Finalize);
	}
}

bool CUIMMShniaga::OnKeyboardAction(int dik, EUIMessages keyboard_action)
{

	if (WINDOW_KEY_PRESSED == keyboard_action)
	{
		switch (dik)
		{
			case SDL_SCANCODE_UP:
				if (m_selected_btn > 0)
					SelectBtn(m_selected_btn - 1);
				return true;
			case SDL_SCANCODE_DOWN:
				if (m_selected_btn < BtnCount() - 1)
					SelectBtn(m_selected_btn + 1);
				return true;
			case SDL_SCANCODE_RETURN:
				OnBtnClick();
				return true;
			case SDL_SCANCODE_ESCAPE:
				if (m_page != epi_main)
					ShowMain();
				return true;
		}
	}


	return CUIWindow::OnKeyboardAction(dik, keyboard_action);
}

bool CUIMMShniaga::OnGamepadKeyAction(int id, EUIMessages gamepad_action)
{
	if (WINDOW_KEY_PRESSED == gamepad_action)
	{
		switch (get_binded_action(id, agUIGeneral))
		{
			case kUI_UP:
				if (!any_binded_key_for_action_pressed_c(kUI_DOWN) && m_selected_btn > 0)
					SelectBtn(m_selected_btn - 1);
				ActionRepeaters()->SetActionStarted(this, kUI_UP);
				return true;
			case kUI_DOWN:
				if (!any_binded_key_for_action_pressed_c(kUI_UP) && m_selected_btn < BtnCount() - 1)
					SelectBtn(m_selected_btn + 1);
				ActionRepeaters()->SetActionStarted(this, kUI_DOWN);
				return true;
			case kUI_ACCEPT:
				ActionRepeaters()->ResetAll();
				OnBtnClick();
				return true;
			case kUI_BACK:
				ActionRepeaters()->ResetAll();
				if (m_page != epi_main)
					ShowMain();
				return true;
		}
	}


	return CUIWindow::OnGamepadKeyAction(id, gamepad_action);
}

bool CUIMMShniaga::OnGamepadKeyHold(int id)
{
	switch (get_binded_action(id, agUIGeneral))
	{
		case kUI_UP:
		{
			if (ActionRepeaters()->CanRepeatActionNow(this, kUI_UP) && !any_binded_key_for_action_pressed_c(kUI_DOWN) && m_selected_btn > 0)
				SelectBtn(m_selected_btn - 1);
			return true;
		}
		case kUI_DOWN:
		{
			if (ActionRepeaters()->CanRepeatActionNow(this, kUI_DOWN) && !any_binded_key_for_action_pressed_c(kUI_UP) && m_selected_btn < BtnCount() - 1)
				SelectBtn(m_selected_btn + 1);
			return true;
		}
	}
	return false;
}

int CUIMMShniaga::BtnCount()
{
	R_ASSERT(-1);
	if (m_page == 0)
        return (int)m_buttons.size();
	else if (m_page == 1)
		return (int)m_buttons_new.size();
	else 
		return -1;
}

float CUIMMShniaga::pos(float x1, float x2, u32 t)
{
	float x = 0;

    if (t>=0 && t<=m_run_time)
        x = log(1 + (t*10.0f)/m_run_time)/log(11.0f);
	else if (t<=0)
		x = 0;
	else if (t>m_run_time)
		x = 1;

	x*=abs(x2 - x1);

	if (x2 - x1 < 0)
		return x1 - x;
	else
        return x1 + x;
}

#include "pch_script.h"
using namespace luabind;

void CUIMMShniaga::script_register(lua_State* L)
{
	module(L)
		[
		class_<CUIMMShniaga, CUIWindow>("CUIMMShniaga")
		.enum_("enum_page_id")
		[
			value("epi_main",				CUIMMShniaga::epi_main),
			value("epi_new_game",			CUIMMShniaga::epi_new_game),
			value("epi_new_network_game",	CUIMMShniaga::epi_main)
		]
		.def("SetVisibleMagnifier",			&CUIMMShniaga::SetVisibleMagnifier)
		.def("SetPage",						&CUIMMShniaga::SetPage)
		.def("ShowPage",					&CUIMMShniaga::ShowPage)
		.def("GetPage",						&CUIMMShniaga::GetPage)
	];
}

bool b_shniaganeed_pp = true;
void CUIMMShniaga::SetVisibleMagnifier(bool f)
{
	b_shniaganeed_pp = f;
	Fvector2 pos = m_magnifier->GetWndPos();
	if (f)
		pos.x = m_mag_pos;
	else
		pos.x = 1025;
	m_magnifier->SetWndPos(pos);
}

void CUIMMShniaga::ProcessEvent(EVENT ev)
{
	switch (ev){
		case E_Begin:
			{
				// init whell sound
				m_sound->whell_Play();

                // calculate moving params
				m_start_time = Device.dwTimeContinual;
				m_origin = m_shniaga->GetWndPos().y;
				m_destination = m_selected->GetWndPos().y - m_magnifier->GetWndPos().y;
				m_destination += m_offset;
				m_run_time = u32((log(1 + abs(m_origin - m_destination))/log(GetHeight()))*m_run_speed);
				if (m_run_time < 100)
					m_run_time = 100;

                // reset flags
				m_flags.set(fl_SoundFinalized,	false);
				m_flags.set(fl_MovingStoped,	false);
			}	break;
		case E_Finalize:
			if (!m_flags.test(fl_SoundFinalized))
			{
				m_sound->whell_Click();
				
				m_flags.set(fl_SoundFinalized, true);
			}	break;
		case E_Stop:		
			if (!m_flags.test(fl_MovingStoped))
			{
				m_sound->whell_Stop();	


				Fvector2 pos = m_shniaga->GetWndPos();
				pos.y = m_destination;
				m_shniaga->SetWndPos(pos);		

                m_flags.set(fl_MovingStoped, true);
			}	break;
		case E_Update:		m_sound->music_Update();
			break;
									
	}
}
