#pragma once

namespace sun
{

struct ray
{
	ray( ) { }
	ray( Fvector3 const& _P, Fvector3 const& _D ):	P(_P), D(_D) { }

	Fvector3 D;
	Fvector3 P;
};

struct cascade 
{
	cascade() : reset_chain(false)
	{
		xform.identity();
	}

	Fmatrix			xform;
	xr_vector<ray>	rays;
	float			size;
	float			bias;
	bool			reset_chain;

#ifdef USE_DX11
	// Capture data stays paired with the contents of the depth slice.
	Fvector CaptureDirection = {0, -1, 0};
	float CaptureDepthRange = 0.f;
	float CaptureBias = 0.f;
	float CaptureSize = 0.f;
	u32 CaptureMapSize = 0;
	u32 CapturePlacement = 0;
	u32 CaptureFrame = 0;
	bool IsValid = false;
#endif
};

struct CascadePreparation
{
	Fmatrix Transform = Fidentity;
	Fvector CullPosition;
	float DepthRange = 0.f;
	float PrepareMilliseconds = 0.f;
	float RenderMilliseconds = 0.f;
};

} //namespace sun
