#pragma once
#include "../../xrUI/Widgets/UIWindow.h"
//#include "UIListWnd.h"
#include "../../xrUI/Widgets/UIFrameWindow.h"
#include "../../xrUI/Widgets/UIFrameLineWnd.h"
#include "../../xrUI/Widgets/UIEditBox.h"

class CUIXml;
class CUIScrollView;

class CUIKeyBinding final : public CUIWindow
{
public:
					CUIKeyBinding			();
	void			InitFromXml				(CUIXml& xml_doc, const char* path);
#ifdef DEBUG
	void			CheckStructure			(CUIXml& xml_doc);
	bool			IsActionExist			(const char* action, CUIXml& xml_doc);
#endif

	virtual CUIWindow* ui_cast_window() { return this; }

protected:
	void			FillUpList				(CUIXml& xml_doc, const char* path);

	CUIFrameLineWnd	m_header[3];
	CUIFrameWindow	m_frame;
	CUIScrollView*	m_scroll_wnd;
};
