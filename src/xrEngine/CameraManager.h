#pragma once

#include "CameraDefs.h"
#include "../xrCore/Kernel/xrSyncronize.h"

struct ENGINE_API SPPInfo {
	struct SColor{
		float r=0, g=0, b=0;
		SColor() = default;
		SColor					(float _r, float _g, float _b):r(_r),g(_g),b(_b){}
		IC operator u32()										{
			int		_r	= clampr	(iFloor(r*255.f+.5f),0,255);
			int		_g	= clampr	(iFloor(g*255.f+.5f),0,255);
			int		_b	= clampr	(iFloor(b*255.f+.5f),0,255);
			return color_rgba		(_r,_g,_b,0);
		}

		IC operator const Fvector&()										{
			return *((Fvector*)this);
		}

		IC SColor& operator +=	(const SColor &ppi)				{
			r += ppi.r; g += ppi.g; b += ppi.b; 
			return *this;
		}
		IC SColor& operator -=	(const SColor &ppi)				{
			r -= ppi.r; g -= ppi.g; b -= ppi.b; 
			return *this;
		}
		IC SColor& set			(float _r, float _g, float _b)	{
			r=_r;g=_g;b=_b;
			return *this;
		}
	};
	float		blur = 0, gray = 0;
	struct SDuality { 
		float h = 0, v = 0; 
		SDuality() = default;
		SDuality				(float _h, float _v):h(_h),v(_v){}
		IC SDuality& set		(float _h, float _v)			{
			h=_h;v=_v;
			return *this;
		}
	} duality;
	struct SNoise	{
		float		intensity=0, grain=0;
		float		fps=0;
		SNoise() = default;
		SNoise					(float _i, float _g, float _f):intensity(_i),grain(_g),fps(_f){}
		IC SNoise& set			(float _i, float _g, float _f){
			intensity=_i;grain=_g;fps=_f;
			return *this;
		}
	} noise;

	SColor color_base = {};
	SColor color_gray = {};
	SColor color_add = {};
	float				cm_influence;
	float				cm_interpolate;
	shared_str			cm_tex1;
	shared_str			cm_tex2;
	
	SPPInfo& add		(const SPPInfo &ppi);
	SPPInfo& sub		(const SPPInfo &ppi);
	void normalize		();
	SPPInfo				();
	SPPInfo&	lerp	(const SPPInfo& def, const SPPInfo& to, float factor);
	void		validate(const char* str);
};

using EffectorCamVec = xr_list<CEffectorCam*>;
using EffectorCamIt = EffectorCamVec::iterator;

using EffectorPPVec = xr_vector<CEffectorPP*>;
using EffectorPPIt = EffectorPPVec::iterator;

#define			effCustomEffectorStartID	10000

struct SCamEffectorInfo;
class ENGINE_API CCameraManager
{
protected:
	SCamEffectorInfo		m_cam_info;

	EffectorCamVec			m_EffectorsCam;
	EffectorCamVec			m_EffectorsCam_added_deffered;
	EffectorPPVec			m_EffectorsPP;
	mutable xrCriticalSection EffectorsMutex;

	bool					m_bAutoApply;
	bool					m_bAbsolutePositioning;
	SPPInfo					pp_affected;
	void					UpdateDeffered();

	virtual void			UpdateCamEffectors		();
	virtual void			UpdatePPEffectors		();
	virtual bool			ProcessCameraEffector	(CEffectorCam* eff);
			void			OnEffectorReleased		(SBaseEffector* e);
public:
#ifdef DEBUG	
	u32						dbg_upd_frame;
#endif

	void					Dump					();
	u32						Count					()	{return u32(m_EffectorsCam.size()+m_EffectorsCam_added_deffered.size());}
	CEffectorCam*			AddCamEffector			(CEffectorCam*		ef);
	CEffectorCam*			GetCamEffector			(ECamEffectorType	type);
	void					RemoveCamEffector		(ECamEffectorType	type);

	ECamEffectorType		RequestCamEffectorId	();
	EEffectorPPType			RequestPPEffectorId		();
	CEffectorPP*			GetPPEffector			(EEffectorPPType	type);
	CEffectorPP*			AddPPEffector			(CEffectorPP*		ef);
	void					SetPost					(const SPPInfo& Info);
	SPPInfo					PostInfo;
	u32						PostFrame = u32(-8);
	void					RemovePPEffector		(EEffectorPPType	type);

	IC Fvector				Position				()	const { return m_cam_info.p;	}
	IC Fvector				Direction				()	const { return m_cam_info.d;}
	IC Fvector				Up						()	const { return m_cam_info.n;	}
	IC Fvector				Right					()	const { return m_cam_info.r;	}
	IC float				Fov						()	const { return m_cam_info.fFov; }
	IC float				Aspect					()	const { return m_cam_info.fAspect; }

	IC void					camera_Matrix			(Fmatrix& M){M.set(m_cam_info.r,m_cam_info.n,m_cam_info.d,m_cam_info.p);}
	void					Update					(const Fvector& P, const Fvector& D, const Fvector& N, float fFOV_Dest, float fASPECT_Dest, float fFAR_Dest, u32 flags);
	void					UpdateFromCamera		(const CCameraBase* C);
	
	void					ApplyDevice				(float _viewport_near);
	static void				ResetPP					();

			void			SetCameraFov			(float value) { m_cam_info.fFov = value; }

	bool					AbsolutePositioning();

							CCameraManager			(bool bApplyOnUpdate);
	virtual					~CCameraManager			();
};
ENGINE_API extern SPPInfo					pp_identity;
ENGINE_API extern SPPInfo					pp_zero;

ENGINE_API extern float psCamInert;
ENGINE_API extern float psCamFovInert;
ENGINE_API extern float psCamFarInert;
ENGINE_API extern float psCamAspectInert;
