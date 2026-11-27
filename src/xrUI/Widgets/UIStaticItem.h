#pragma once
#include "../ui_defs.h"


class UI_API CUIStaticItem
{
protected:
public:
	enum {
		flValidSize				=(1<<0),
		flValidTextureRect		=(1<<1),
		flValidHeadingPivot		=(1<<2),
		flFixedLTWhileHeading	=(1<<3),
	};

	Frect			TextureRect;
	Fvector2		vHeadingPivot;
	Fvector2		vHeadingOffset;
	Flags8			uFlags;

	ui_shader		hShader;
	Fvector2		vPos;
	Fvector2		vSize;
	u32				dwColor;
	Fvector			GradientFactor = {1.f, 1.f, 1.f};
	bool			HasGradient = false;
	bool			GradientVertical = false;
#ifdef DEBUG
	shared_str		dbg_tex_name;
#endif

			void	CreateShader			(const char* tex, const char* sh = "hud\\default");
			void	SetShader(const ui_shader& sh);
	void			Init					(const char* tex, const char* sh, float left, float top);
	void			Render					();
	void			Render					(float angle);
	void ResetOriginalRect() { uFlags.set(flValidTextureRect, false); }

	IC void			SetPos					(float left, float top)			{vPos.set(left,top);}
	IC float		GetPosX					()								{return vPos.x;}
	IC float		GetPosY					()								{return vPos.y;}

	IC void			SetTextureColor			(u32 clr)					{dwColor= clr;}
	IC u32			GetTextureColor			() const					{return dwColor;}
	void			SetGradient				(bool Enabled, const Fvector& Factor, bool Vertical) {HasGradient = Enabled; GradientFactor = Factor; GradientVertical = Vertical;}
	ui_shader&		GetShader				()							{return hShader;}

public:
					CUIStaticItem			();
	IC void			SetSize					(const Fvector2& sz)								{vSize.set(sz); uFlags.set(flValidSize, true); }
	void			SetTextureRect			(const Frect& r)									{TextureRect = r; uFlags.set(flValidTextureRect,true);}
	const Frect&	GetTextureRect			() const											{return TextureRect;};

	IC Fvector2		GetSize					() {return vSize;}
	
	   void			SetHeadingPivot			(const Fvector2& p, const Fvector2& offset, bool fixedLT);
	   void			ResetHeadingPivot		();
	   IC bool		GetFixedLTWhileHeading	() const								{return !!uFlags.test(flFixedLTWhileHeading);}
	   Fvector2		GetHeadingPivot			()										{return vHeadingPivot;}

private:
	   u32			ColorAt					(float X, float Y, const Fvector2& LT, const Fvector2& RB) const;
	   void			RenderInternal			(const Fvector2& pos);
	   void			RenderInternal			(float angle);
};
