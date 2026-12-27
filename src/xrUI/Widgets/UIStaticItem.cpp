#include "stdafx.h"
#include "UIStaticItem.h"
#include "ui_base.h"

UI_API void CreateUIGeom()
{
	UIRender->CreateUIGeom();
}

UI_API void DestroyUIGeom()
{
	UIRender->DestroyUIGeom();
}

CUIStaticItem::CUIStaticItem()
{    
	uFlags.zero			();
	vSize.set			(0,0);
	TextureRect.set	(0,0,0,0);
	vHeadingPivot.set	(0,0); 
	vHeadingOffset.set	(0,0);
	dwColor				= 0xffffffff;
}

void CUIStaticItem::ResetHeadingPivot()
{
	uFlags.set(flValidHeadingPivot, false); 
	uFlags.set(flFixedLTWhileHeading,false);
}

void CUIStaticItem::SetHeadingPivot(const Fvector2& p, const Fvector2& offset, bool fixedLT)		
{
	vHeadingPivot=p; 
	vHeadingOffset=offset; 
	uFlags.set(flValidHeadingPivot, true); 
	if(fixedLT)
		uFlags.set(flFixedLTWhileHeading,true);
	else
		uFlags.set(flFixedLTWhileHeading,false);
}

u32 CUIStaticItem::ColorAt(float X, float Y, const Fvector2& LT, const Fvector2& RB) const
{
	if (!HasGradient)
	{
		return dwColor;
	}
	const float Span = GradientVertical ? RB.y - LT.y : RB.x - LT.x;
	const float T = fis_zero(Span) ? 0.f : clampr((GradientVertical ? Y - LT.y : X - LT.x) / Span, 0.f, 1.f);
	const auto Channel = [T](u32 Value, float Factor)
	{
		return u32(clampr(float(Value) * (1.f + (Factor - 1.f) * T), 0.f, 255.f));
	};
	return color_rgba(Channel(color_get_R(dwColor), GradientFactor.x), Channel(color_get_G(dwColor), GradientFactor.y), Channel(color_get_B(dwColor), GradientFactor.z), color_get_A(dwColor));
}

void CUIStaticItem::RenderInternal(const Fvector2& in_pos)
{
	Fvector2					pos;
	UI().ClientToScreenScaled	(pos, in_pos.x, in_pos.y);
	UI().AlignPixel				(pos.x);
	UI().AlignPixel				(pos.y);

	Fvector2		ts;
	UIRender->GetActiveTextureResolution(ts);

	if(!uFlags.test(flValidSize))
		SetSize(ts);

	// Only explicit rectangles stay fixed when texture LOD changes.
	if (!uFlags.test(flValidTextureRect))
	{
		TextureRect.set(0.f, 0.f, ts.x, ts.y);
	}

	Fvector2 LTp,RBp;
	Fvector2 LTt,RBt;
	//координаты на экране в пикселях
	LTp.set						(pos);

	UI().ClientToScreenScaled	(RBp, vSize.x, vSize.y);
	RBp.add						(pos);

	//текстурные координаты
	LTt.set			( TextureRect.x1/ts.x, TextureRect.y1/ts.y);
	RBt.set			( TextureRect.x2/ts.x, TextureRect.y2/ts.y);

	float offset	= -0.5f;
	if(UI().m_currentPointType==IUIRender::pttLIT)
		offset		= 0.0f;
	
	// clip poly
	sPoly2D			S; 
	S.resize		(4);

	LTp.x			+=offset;
	LTp.y			+=offset;
	RBp.x			+=offset;
	RBp.y			+=offset;

	S[0].set		(LTp.x,	LTp.y,	LTt.x,	LTt.y);	// LT
	S[1].set		(RBp.x,	LTp.y,	RBt.x,	LTt.y);	// RT
	S[2].set		(RBp.x,	RBp.y,	RBt.x,	RBt.y);	// RB
	S[3].set		(LTp.x,	RBp.y,	LTt.x,	RBt.y);	// LB
	
	sPoly2D D;
	sPoly2D* R		= nullptr;

	if(UI().m_currentPointType!=IUIRender::pttLIT)
		R			= UI().ScreenFrustum().ClipPoly(S,D);
	else
	{
		R			= UI().ScreenFrustumLIT().ClipPoly(S,D);
	}

	if (R && R->size())
	{
		const auto PushVertex = [&](const auto& Vertex)
		{
			UIRender->PushPoint(Vertex.pt.x, Vertex.pt.y, 0, ColorAt(Vertex.pt.x, Vertex.pt.y, LTp, RBp), Vertex.uv.x, Vertex.uv.y);
		};
		for (u32 k=0; k<R->size()-2; ++k)
		{
			PushVertex((*R)[0]);
			PushVertex((*R)[k+1]);
			PushVertex((*R)[k+2]);
		}
	}
}

void CUIStaticItem::RenderInternal(float angle)
{
	Fvector2		ts;
	Fvector2		hp;

	UIRender->GetActiveTextureResolution(ts);
	hp.set			(0.5f/ts.x,0.5f/ts.y);

	if(!uFlags.test(flValidSize))
		SetSize(ts);

	if (!uFlags.test(flValidTextureRect))
	{
		TextureRect.set(0.f, 0.f, ts.x, ts.y);
	}

	Fvector2 pivot,offset,SZ;
	SZ.set(vSize);


	float cosA = std::cos(angle);
	float sinA = std::sin(angle);

	// Rotation
	if( !uFlags.test(flValidHeadingPivot) )	
		pivot.set(vSize.x/2.f, vSize.y/2.f);
	else								
		pivot.set(vHeadingPivot.x, vHeadingPivot.y);

	offset.set(vPos);
	offset.add(vHeadingOffset);

	Fvector2 LTt,RBt;
	LTt.set(TextureRect.x1/ts.x+hp.x, TextureRect.y1/ts.y+hp.y);
	RBt.set(TextureRect.x2/ts.x+hp.x, TextureRect.y2/ts.y+hp.y);

	float kx =	UI().get_current_kx();

	// clip poly
	sPoly2D								S; 
	S.resize							(4);
	// LT
	S[0].set		(0.f,0.f,LTt.x,LTt.y);
	S[0].rotate_pt	(pivot,cosA,sinA,kx);
	S[0].pt.add		(offset);

	// RT
	S[1].set		(SZ.x,0.f,RBt.x,LTt.y);
	S[1].rotate_pt	(pivot,cosA,sinA,kx);
	S[1].pt.add		(offset);
	// RB
	S[2].set		(SZ.x,SZ.y,RBt.x,RBt.y);
	S[2].rotate_pt	(pivot,cosA,sinA,kx);
	S[2].pt.add		(offset);
	// LB
	S[3].set		(0.f,SZ.y,LTt.x,RBt.y);
	S[3].rotate_pt	(pivot,cosA,sinA,kx);
	S[3].pt.add		(offset);

	for(int i=0; i<4;++i)
		UI().ClientToScreenScaled		(S[i].pt);

	sPoly2D D;
	sPoly2D* R		= UI().ScreenFrustum().ClipPoly(S,D);
	if (R&&R->size()){
		for (u32 k=0; k<R->size()-2; k++)
		{
			UIRender->PushPoint((*R)[0+0].pt.x, (*R)[0+0].pt.y,	0, dwColor, (*R)[0+0].uv.x, (*R)[0+0].uv.y);
			UIRender->PushPoint((*R)[k+1].pt.x, (*R)[k+1].pt.y,	0, dwColor, (*R)[k+1].uv.x, (*R)[k+1].uv.y);
			UIRender->PushPoint((*R)[k+2].pt.x, (*R)[k+2].pt.y,	0, dwColor, (*R)[k+2].uv.x, (*R)[k+2].uv.y);
		}
	}
}

//---from static-item

void CUIStaticItem::Render()
{
	VERIFY						(g_bRendering);
	UIRender->SetShader			(*hShader);
	UIRender->StartPrimitive	(8, IUIRender::ptTriList, UI().m_currentPointType);
	RenderInternal				(vPos);
	UIRender->FlushPrimitive	();
}

void CUIStaticItem::Render(float angle)
{
	VERIFY						(g_bRendering);

	UIRender->SetShader			(*hShader);
	UIRender->StartPrimitive	(32, IUIRender::ptTriList, UI().m_currentPointType);
	RenderInternal				(angle);
	UIRender->FlushPrimitive	();
}


void CUIStaticItem::CreateShader(const char* tex, const char* sh)
{
	hShader->create(sh,tex);

#ifdef DEBUG
	dbg_tex_name = tex;
#endif
	uFlags.set(flValidSize, false);
	uFlags.set(flValidTextureRect, false);
}


void CUIStaticItem::SetShader(const ui_shader& sh)
{
	hShader = sh;
}

void CUIStaticItem::Init(const char* tex, const char* sh, float left, float top)
{
	uFlags.set		(flValidSize, false);
	CreateShader	(tex,sh);
	SetPos			(left,top);
}
