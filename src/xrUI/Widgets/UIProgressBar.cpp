#include "stdafx.h"
#include "UIProgressBar.h"

CUIProgressBar::CUIProgressBar(void)
{
	m_MinPos				= 1.0f;
	m_MaxPos				= 1.0f+EPS;

	Enable					(false);

	m_bBackgroundPresent	= false;
	m_bUseColor				= false;
	m_bUseMidColor			= false;
	m_bUseGradient			= true;

	AttachChild				(&m_UIBackgroundItem);
	AttachChild				(&m_UIProgressItem);
	m_ProgressPos.x			= 0.0f;
	m_ProgressPos.y			= 0.0f;
	m_inertion				= 0.0f;
	m_last_render_frame		= u32(-1);
	m_orient_mode			= om_horz;
}

CUIProgressBar::~CUIProgressBar(void)
{
}

void CUIProgressBar::InitProgressBar(Fvector2 pos, Fvector2 size, EOrientMode mode)
{
	m_orient_mode			= mode;
	SetWndPos				(pos);
	SetWndSize				(size);
	UpdateProgressBar		();
}

void CUIProgressBar::UpdateProgressBar()
{
	if( fsimilar(m_MaxPos,m_MinPos) ) m_MaxPos	+= EPS;

	float progressbar_unit = 1/(m_MaxPos-m_MinPos);

	float fCurrentLength = m_ProgressPos.x*progressbar_unit;

	if ( m_orient_mode == om_horz || m_orient_mode == om_back )
	{
		m_CurrentLength = GetWidth()*fCurrentLength;
	}
	else if ( m_orient_mode == om_vert || m_orient_mode == om_down )
	{
		m_CurrentLength = GetHeight()*fCurrentLength;
	}
	else
	{
		m_CurrentLength = 0.0f;
	}

	if(m_bUseColor)
	{
		m_UIProgressItem.SetTextureColor(GetFillColor());
	}
}

u32 CUIProgressBar::GetFillColor() const
{
	if (!m_bUseGradient)
	{
		return m_maxColor.get();
	}

	const float FillLength = m_ProgressPos.x / (m_MaxPos - m_MinPos);
	const float ColorPosition = GradientPosition >= 0.0f ? GradientPosition : FillLength;
	Fcolor Current;
	if (m_bUseMidColor)
	{
		Current.lerp(m_minColor, m_middleColor, m_maxColor, ColorPosition);
	}
	else
	{
		Current.lerp(m_minColor, m_maxColor, ColorPosition);
	}
	return Current.get();
}

void CUIProgressBar::SetProgressPos(float _Pos)				
{ 
	if (m_ProgressPos.y == _Pos)
		return;

	m_ProgressPos.y		= _Pos; 
	clamp(m_ProgressPos.y,m_MinPos,m_MaxPos);
	UpdateProgressBar	();
}

void CUIProgressBar::SetGradientPosition(float Position)
{
	Position = std::min(Position, 1.0f);
	if (GradientPosition != Position)
	{
		GradientPosition = Position;
		UpdateProgressBar();
	}
}

float _sign(const float& v)
{
	return (v>0.0f)?+1.0f:-1.0f;
}

void CUIProgressBar::Update()
{
	inherited::Update();

	if (m_expression.IsCompiled())
	{
		ExpressionVarVariadic Result = m_expression.ExecuteExpression();

		if (Result.VarType == ExpressionVarVariadic::EVariadicType::eStr)
		{
			Msg("! Error: Using string expression in progressbar!");
		}
		else
		{
			using Type = ExpressionVarVariadic::EVariadicType;
			switch (Result.VarType)
			{
			case Type::eFloat: SetProgressPos(Result.Flt); break;
			case Type::eInt: SetProgressPos(static_cast<float>(Result.Int)); break;
			case Type::eUint: SetProgressPos(static_cast<float>(Result.UInt)); break;
			case Type::eBool: SetProgressPos(Result.Boolean ? 1.f : 0.f); break;
			default: break;
			}
		}
	}

	if(!fsimilar(m_ProgressPos.x, m_ProgressPos.y))
	{
		if( fsimilar(m_MaxPos,m_MinPos) ) m_MaxPos	+= EPS;	//hack ^(
		float _diff				= m_ProgressPos.y - m_ProgressPos.x;
		
		float _length			= (m_MaxPos-m_MinPos);
		float _val				= _length*(1.0f-m_inertion)*Device.fTimeDelta;

		_val					= std::min(std::abs(_val), std::abs(_diff) );
		_val					*= _sign(_diff);
		m_ProgressPos.x			+= _val;
		UpdateProgressBar		();
	}
}

void CUIProgressBar::Draw()
{
	Frect					rect;
	GetAbsoluteRect			(rect);

	if(m_bBackgroundPresent){
		UI().PushScissor	(rect);		
		m_UIBackgroundItem.Draw();
		UI().PopScissor	();
	}

	Frect progress_rect;

	switch ( m_orient_mode )
	{
	case om_horz:
		progress_rect.set	( 0, 0, m_CurrentLength, GetHeight() );
		break;
	case om_vert:
		progress_rect.set	( 0, GetHeight() - m_CurrentLength, GetWidth(), GetHeight() );
		break;
	case om_back:
		progress_rect.set	( GetWidth() - m_CurrentLength * 1.01f, 0, GetWidth(), GetHeight() );
	    break;
	case om_down:
		progress_rect.set	( 0, 0, GetWidth(), m_CurrentLength );
	    break;
	default:
		NODEFAULT;
		break;
	}

	if(m_CurrentLength>0){
		Fvector2 pos		= m_UIProgressItem.GetWndPos();	
		progress_rect.add	(rect.left + pos.x,rect.top + pos.y);

		UI().PushScissor	(progress_rect);
		m_UIProgressItem.Draw();
		UI().PopScissor	();
	}
	m_last_render_frame	= Device.dwFrame;
}
