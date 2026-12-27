// FProgressive.h: interface for the FProgressive class.
//
//////////////////////////////////////////////////////////////////////

#ifndef FProgressiveH
#define FProgressiveH
#pragma once

#include "FVisual.h"
struct	FSlideWindowItem;

class	FProgressive	: public Fvisual
{
protected:
	FSlideWindowItem	nSWI		;
	FSlideWindowItem*	xSWI		;
	u32					last_lod	;
public:
	const FSlideWindow* GetFullDetailWindow() const { return nSWI.count ? nSWI.sw : nullptr; }
	const FSlideWindow* GetWindowForLod(float Lod) const
	{
		return nSWI.count ? &nSWI.sw[iFloor((1.f - clampr(Lod, 0.f, 1.f)) * float(nSWI.count - 1) + 0.5f)] : nullptr;
	}
    					FProgressive();
	virtual 			~FProgressive();
	virtual void 		Render		(float LOD);		// LOD - Level Of Detail  [0.0f - min, 1.0f - max], -1 = Ignored
	virtual void 		Load		(const char* N, IReader *data,u32 dwFlags);
	virtual void 		Copy		(dxRender_Visual *pFrom);
	virtual void 		Release		();
#if RENDER == R_R4
	bool GetShadowDraw(float Lod, SGeometry*& Geometry, u32& BaseVertex, u32& VertexCount, u32& FirstIndex, u32& PrimitiveCount) const;
#endif
private:
	FProgressive				(const FProgressive& other);
	void	operator=			( const FProgressive& other);
};

#endif
