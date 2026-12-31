#pragma once
#include "ui_base.h"

class UI_API CUIStatic;
class UI_API CUI3dStatic;

struct SUICursorState
{
	Fvector2 Position = {};
	Fvector2 PreviousPosition = {};
	bool Visible = false;
	Frect ViewportBounds = {};
	bool ViewportMapped = false;
};

class UI_API CUICursor :
	public pureRender,
	public pureScreenResolutionChanged
{
	bool			bVisible;
	Fvector2		vPos;
	Fvector2		vPrevPos;
	Frect			ViewportBounds = {};
	bool			ViewportMapped = false;
    CUI3dStatic*    m_3dstatic;
	void			InitInternal				();
public:
					CUICursor					();
	virtual			~CUICursor					();
	virtual void	OnRender					();
	
	Fvector2		GetCursorPositionDelta		();

	Fvector2		GetCursorPosition			();
	void			SetUICursorPosition			(Fvector2 pos);
	void			UpdateCursorPosition		(int _dx, int _dy);
	SUICursorState	CaptureState				() const;
	void			RestoreState				(const SUICursorState& state);
	void			SetViewportMapping			(const Frect& bounds);
	virtual void	OnScreenResolutionChanged	();

	bool			IsVisible					() {return bVisible;}
	void			Show();
	void			Hide						();
	CUIStatic*		m_static_text;
	CUIStatic*		m_static;
	float			m_width_initial = 0.0f;
};
