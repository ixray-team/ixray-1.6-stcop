#ifndef CAMERA_DEFS_H_INCLUDED
#define CAMERA_DEFS_H_INCLUDED

#pragma once

struct ENGINE_API SBaseEffector
{
	typedef xr_delegate<void()> CB_ON_B_REMOVE;
	CB_ON_B_REMOVE m_on_b_remove_callback;

	virtual ~SBaseEffector(){}
};

struct ENGINE_API SCamEffectorInfo
{
	Fvector		p = { 0.f,0.f,0.f };
	Fvector		d = { 0.f,0.f,1.f };
	Fvector		n = { 0.f,1.f,0.f };
	Fvector		r = { 1.f,0.f,0.f };
	float		fFov = 90.0f;
	float		fFar = 100.0f;
	float		fAspect = 1.f;
	bool		dont_apply = false;
	bool		affected_on_hud = true;
	bool		first_init = true;
	SCamEffectorInfo& operator	= (const SCamEffectorInfo& other)
	{
		p					= other.p; 
		d					= other.d; 
		n					= other.n;
		r					= other.r;
		fFov				= other.fFov; 
		fFar				= other.fFar; 
		fAspect				= other.fAspect; 
		dont_apply			= other.dont_apply;
		affected_on_hud		= other.affected_on_hud;
		return				*this;
	}
};

#ifndef _EDITOR
enum ECameraStyle       
{
	csCamDebug,
	csFirstEye,
	csLookAt,
    csMax,
	csFixed,
	cs_forcedword = u32(-1)
};
#endif

enum ECamEffectorType : u32
{
	cefDemo		=0,
	cefNext
};

enum EEffectorPPType	{
	ppeNext		=0,
};

// refs
class ENGINE_API CCameraBase;
class ENGINE_API CEffectorCam;
class ENGINE_API CEffectorPP;

#endif
