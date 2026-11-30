#pragma once

#include "UILine.h"
#include "../uiabstract.h"
#include "../ui_defs.h"

class UI_API CUILines :
	public CDeviceResetNotifier 
{
	 friend class CUICustomEdit;
	 friend class CUICDkey;
public:
							CUILines		();
	virtual					~CUILines		();

			void			SetText			(const char* text);
			void			SetTextST		(const char* text);
			const char*			GetText();
	//--
			void			SetTextColor(u32 color);
			u32				GetTextColor()								{return m_dwTextColor;}
			void			SetTextGradientColor(u32 color);
			u32				GetTextGradientColor()						{return m_dwTextGradientColor;}
			void			SetFont(CGameFont* pFont);
			void			SetTextGradient(bool val);
			CGameFont*		GetFont()									{return m_pFont;}
			void			SetTextAlignment(ETextAlignment al)			{m_eTextAlign = al;}
			ETextAlignment	GetTextAlignment()							{return m_eTextAlign;}
			void			SetVTextAlignment(EVTextAlignment al)		{m_eVTextAlign = al;}
			EVTextAlignment GetVTextAlignment()							{return m_eVTextAlign;}

			void			SetTextGradientMode(CGameFont::EGradientMode gm)			{m_eTextGradientMode = gm;}
CGameFont::EGradientMode	GetTextGradientMode()						{return m_eTextGradientMode;}

			void			SetTextComplexMode							(bool mode = true);
			void			SetPasswordMode								(bool mode = true);
			bool			IsPasswordMode								() {return !!uFlags.test(flPasswordMode);};

			void			SetColoringMode								(bool mode);
			void			SetCutWordsMode								(bool mode);
			void			SetUseNewLineMode							(bool mode);
			void			SetEllipsis									(bool mode);

			void			SetTextShadow								(bool enabled, float thickness, u32 color);
			void			SetTextShadow								(const SUIOutlineParams& params);
			bool			GetTextShadowEnabled						() const { return m_textShadow.enabled; }
			const SUIOutlineParams& GetTextShadow						() const { return m_textShadow; }

			void			Draw										(float x, float y);
			void			DrawWS										(float x, float y); // TODO Emmis: временое решение для рендера текста субтитров


    // CDeviceResetNotifier methods
	virtual void			OnDeviceReset								();

	// own methods
			void			InvalidateLayout							() { uFlags.set(flNeedReparse, true); }
			void			Reset										();
			void			ParseText									(bool force=false);
			float			GetVisibleHeight							();
			void			ReloadText									();

		Fvector2			m_TextOffset;
		Fvector2			m_wndSize;
		Fvector2			m_wndPos;
		shared_str			m_text_src;
protected:
				// %c[255,255,255,255]
		u32					GetColorFromText							(const xr_string& str)							const;
		float				GetIndentByAlign							()												const;
		float				GetVIndentByAlign							();
		void				CutFirstColoredTextEntry					(xr_string& entry, u32& color,xr_string& text)	const;
	CUILine*				ParseTextToColoredLine						(const xr_string& str);
			void			DrawInternal								(float x, float y, bool worldSpace);

	typedef xr_vector<CUILine>				LinesVector;
	typedef LinesVector::iterator			LinesVector_it;
	LinesVector				m_lines;	// parsed text

	shared_str				m_text;

	CGameFont::EGradientMode m_eTextGradientMode;
	ETextAlignment			m_eTextAlign;
	EVTextAlignment			m_eVTextAlign;
	u32						m_dwTextColor;
	u32						m_dwTextGradientColor;
	SUIOutlineParams		m_textShadow;

	CGameFont*				m_pFont;

	enum {
		flNeedReparse		= (1<<0),
		flComplexMode		= (1<<1),
		flPasswordMode		= (1<<2),
		flColoringMode		= (1<<3),
		flCutWordsMode		= (1<<4),
		flRecognizeNewLine	= (1<<5),
		flEllipsis			= (1<<6)
	};	
private:
	Flags8					uFlags;
};

