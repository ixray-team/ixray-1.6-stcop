#pragma once
#include "../../xrUI/Widgets/UIWindow.h"
#include "../../xrUI/Widgets/UIHint.h"

class CUIFrameWindow;
class CUIFrameLineWnd;
class CUIAnimatedStatic;
class CUIStatic;
class CUICharacterInfo;
class CUIScrollView;
class CUIXml;
class CSE_ALifeTraderAbstract;
class UIHint;
class CUIGamepadLegend;

namespace StalkersRanking
{
struct Entry
{
	ALife::_OBJECT_ID Id;
	s32 Rank;
	xr_string Name;
};

xr_vector<Entry> Snapshot();
}

void add_human_to_top_list(ALife::_OBJECT_ID id);
void remove_human_from_top_list(ALife::_OBJECT_ID id);

class CUIStalkersRankingWnd: public CUIWindow
{
	typedef CUIWindow inherited;
public:
	CUIStalkersRankingWnd();
	virtual ~CUIStalkersRankingWnd() override;
	
			void			Init				();
	virtual void			Show				(bool status) override;
			void			ShowHumanDetails	();
	virtual void			DrawHint			();
	CUIFrameWindow*			UIInfoFrame;
protected:
	CUIFrameWindow*			m_background = nullptr;
	CUIFrameWindow*			UICharIconFrame;
	CUIFrameLineWnd*		UIInfoHeader;
	CUIFrameLineWnd*		UICharIconHeader;
	CUIAnimatedStatic*		UIAnimatedIcon;
	// информация о персонаже
	CUIWindow*				UICharacterWindow;
	CUICharacterInfo*		UICharacterInfo;
	void					FillList			();
	CUIScrollView*			UIList;
	void AddStalkerItem(CUIXml* xml, int num, const StalkersRanking::Entry& Item);
	void AddActorItem(CUIXml* xml, int num, const StalkersRanking::Entry& Item);
	s32						m_items_count;

public:
	CUIScrollView&			GetTopList			()			{return *UIList;}
	void					ShowHumanInfo		(ALife::_OBJECT_ID id);
	virtual void			Reset				() override;

	virtual bool			OnGamepadKeyAction	(int id, EUIMessages gamepad_action) override;
	virtual bool			OnGamepadKeyHold	(int id) override;
	virtual CUIWindow* ui_cast_window() override { return this; }
	UIHint*						m_hint_wnd = nullptr;
	CUIGamepadLegend*		m_gamepad_legend = nullptr;
};

class CUIStalkerRankingInfoItem :public UIHintWindow, public CUISelectable
{
	typedef UIHintWindow inherited;
	CUIStalkersRankingWnd* m_StalkersRankingWnd;
	u32						m_stored_alpha;
public:
	ALife::_OBJECT_ID						m_humanID;
	CUIStatic*				m_text1;
	CUIStatic*				m_text2;
	CUIStatic*				m_text3;
public:
							CUIStalkerRankingInfoItem(CUIStalkersRankingWnd*);
	
	void					Init			(CUIXml* xml, const char* path, int idx);
	virtual void			SetSelected		(bool b) override;
	virtual bool			OnMouseDown		(int mouse_btn) override;
	virtual CUIWindow* ui_cast_window() override { return this; }
	virtual CUISelectable* ui_cast_selectable() override { return this; }
	virtual void				OnFocusReceive			() override;
			void				SetHintText				();
};

class CUIStalkerRankingElipsisItem :public CUIStalkerRankingInfoItem
{
	typedef CUIStalkerRankingInfoItem inherited;
public:
					CUIStalkerRankingElipsisItem(CUIStalkersRankingWnd*);
	virtual void			SetSelected		(bool b) override;
	virtual bool			OnMouseDown		(int mouse_btn) override;
	virtual CUIWindow* ui_cast_window() override { return this; }
	virtual CUISelectable* ui_cast_selectable() override { return this; }
};
