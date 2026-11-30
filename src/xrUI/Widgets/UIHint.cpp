////////////////////////////////////////////////////////////////////////////
//	Module 		: UIHint.cpp
//	Created 	: 16.04.2008
//	Author		: Evgeniy Sokolov
//	Description : UI Hint (for UIHintWindow) window class implementation
////////////////////////////////////////////////////////////////////////////

#include "stdafx.h"
#include "UIHint.h"
#include "../../xrEngine/xr_input.h"
#include "UIStatic.h"
#include "UIFrameWindow.h"
#include "UIXmlInit.h"
#include "../UIHelper.h"
#include "../ui_base.h"
#include "../../xrEngine/GameFont.h"
#include "../../xrEngine/string_table.h"

UIHint::UIHint()
{
	m_visible = false;
	m_rect.set( 0.0f, 0.0f, UI_BASE_WIDTH, UI_BASE_HEIGHT );
}

void UIHint::init_from_xml( CUIXml& xml, const char* path )
{
	CUIXmlInit::InitWindow		( xml, path, 0, this);

	XML_NODE* stored_root		= xml.GetLocalRoot();
	XML_NODE* new_root			= xml.NavigateToNode( path, 0 );
	xml.SetLocalRoot			( new_root );

	m_background = UIHelper::CreateFrameWindow	( xml, "background", this );
	m_text       = UIHelper::CreateStatic		( xml, "text", this );
	m_border     = xml.ReadAttribFlt			( "background", 0, "border", 0.0f );

	xml.SetLocalRoot( stored_root );
	m_visible = false;
}

void UIHint::set_text( const char* text )
{
	if ( !text || !xr_strlen(text) )
	{
		m_visible = false;
		return;
	}
	m_visible = true;
	if (xr_strcmp(m_text->GetText(), text) == 0 &&
		fsimilar(GetWidth(), m_background->GetWidth()) && fsimilar(GetHeight(), m_background->GetHeight()))
	{
		return;
	}

	m_text->SetText(text);
	UpdateLayout(true);
}

void UIHint::UpdateLayout(bool ResizeFrame)
{
	float ViewportWidthScale = 1.f;
	UI().ClientToScreenScaledWidth(ViewportWidthScale);
	const float FontScale = g_current_font_scale.x;
	if (!fsimilar(LayoutFontScale, FontScale) || !fsimilar(LayoutViewportWidthScale, ViewportWidthScale))
	{
		LayoutFontScale = FontScale;
		LayoutViewportWidthScale = ViewportWidthScale;
		m_text->TextItemControl()->InvalidateLayout();
	}

	const float PreviousTextHeight = m_text->GetHeight();
	m_text->AdjustHeightToText();
	if (ResizeFrame || !fsimilar(PreviousTextHeight, m_text->GetHeight()))
	{
		const float Height = 2.f * m_text->GetWndPos().y + m_text->GetHeight();
		m_background->SetWndSize(Fvector2().set(GetWidth(), Height));
		SetWndSize(m_background->GetWndSize());
	}
}

const char* UIHint::get_text() const
{
	return m_text->GetText();
}

void UIHint::Draw()
{
	if ( m_visible )
	{
		if (m_text->GetText()[0])
		{
			// Measure wrapping in the same font context that draws the tooltip.
			UpdateLayout(false);
		}
		fit_in_rect		(this, m_rect, m_border );
		inherited::Draw	();
	}
}

// =================================================================================================

UIHintWindow::UIHintWindow()
:m_hint_wnd(nullptr),m_hint_delay(1000),m_enable(false)
{}

void UIHintWindow::disable_hint()
{
	if ( !m_hint_wnd )
	{
//		Msg( "! class <UIHintWindow> has not <hint_wnd>!" );
		return;
	}		
	m_hint_wnd->set_text( nullptr );
	m_enable = false;
}

void UIHintWindow::set_hint_text( shared_str const& text )
{
	if ( text.size() == 0 )
	{
		disable_hint();
	}
	else
	{
		m_hint_text		= text;
	}
	if ( m_hint_wnd )
	{
		update_hint_text();
	}
}

void UIHintWindow::set_hint_text_ST( shared_str const& text )
{
	set_hint_text(g_pStringTable->translate( text ) );
}

void UIHintWindow::update_hint_text()
{
	if ( !m_bCursorOverWindow || !m_hint_text.size() || !m_enable )
	{
		return;	
	}
	if ( Device.dwTimeContinual < ( m_dwFocusReceiveTime + m_hint_delay ) )
	{
		return;
	}
	
	if ( !m_hint_wnd )
	{
		Msg( "! class <UIHintWindow> has not <hint_wnd> (%s)!", m_hint_text.c_str() );
		return;
	}		

	m_hint_wnd->set_text( m_hint_text.c_str() );
}

void UIHintWindow::Update()
{
	inherited::Update(); 

	if (m_expression.IsCompiled())
	{
		ExpressionVarVariadic Var = m_expression.ExecuteExpression();

		xr_string NewText;
		switch (Var.VarType)
		{
			case ExpressionVarVariadic::EVariadicType::eFloat:	NewText = xr_string::ToString(Var.Flt); break;
			case ExpressionVarVariadic::EVariadicType::eStr:	NewText = Var.Str.c_str() ? Var.Str.c_str() : ""; break;
			case ExpressionVarVariadic::EVariadicType::eInt:	NewText = xr_string::ToString(Var.Int); break;
		case ExpressionVarVariadic::EVariadicType::eUint:	NewText = xr_string::ToString(Var.UInt); break;
			case ExpressionVarVariadic::EVariadicType::eBool:	NewText = Var.Boolean ? "true" : "false"; break;
		}
		m_hint_text = NewText.data();
	}
	update_hint_text();
}

void UIHintWindow::OnFocusReceive()
{
	inherited::OnFocusReceive();
	disable_hint();
	m_enable = true;
}

void UIHintWindow::OnFocusLost()
{
	inherited::OnFocusLost();
	disable_hint();
}

void UIHintWindow::Show( bool status )
{
	inherited::Show( status );
	disable_hint();
}
