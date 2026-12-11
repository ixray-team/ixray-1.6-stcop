#pragma once
#include "../../xrUI/Widgets/UIFrameWindow.h"
#include "../../xrCore/Containers/associative_vector.h"

class CUIStatic;
class CUIXml;
class CGameTask;
class CMapSpot;

class CUIMapLocationHint final : public CUIFrameWindow
{
	typedef CUIFrameWindow inherited;

	CUIWindow*			m_owner;
	associative_vector<shared_str, CUIStatic*>		m_info;
	void				SetInfoMode					(u8 mode);
public:
					CUIMapLocationHint	():m_owner(NULL){};
	virtual 		~CUIMapLocationHint	(){};

	void			Init		(CUIXml& uiXml, const char* path);

	void			SetInfoStr	(const char* text);
	void			SetInfoMSpot(CMapSpot* spot);
	void			SetInfoTask	(CGameTask* task);

	void			UpdateLayout(const Frect& Bounds);

	virtual void	Draw		(){return;};
			void	Draw_		();
	void			SetOwner	(CUIWindow* w)	{m_owner = w;}
	CUIWindow*		GetOwner	()				{return m_owner;}

private:
	Fvector2 SimpleTextMetrics = {};
	Fvector2 TaskTextMetrics = {};
	Fvector2 SimpleTextBoundsSize = {};
	float SimpleTextWidth = 0.f;
	float			m_posx_icon;
	float			m_posx_caption;
};

