#pragma once

#include "CameraEffector.h"
#include "CameraRig.h"

class CObjectAnimator;
class CEffectorController;
class CActor;

class CActorCameraManager	:public CCameraManager
{
	typedef CCameraManager	inherited;

	SCamEffectorInfo		m_cam_info_hud;
	CCameraRig				m_rig;

protected:
	virtual void			UpdateCamEffectors		() override;
	virtual bool			ProcessCameraEffector	(CEffectorCam* eff) override;

public:
							CActorCameraManager():inherited(false){}
	virtual ~CActorCameraManager() override {}

	IC void					hud_camera_Matrix		(Fmatrix& M){M.set(m_cam_info_hud.r, m_cam_info_hud.n, m_cam_info_hud.d, m_cam_info_hud.p);}
	IC CCameraRig&			Rig						(){return m_rig;}

	Fvector2				FreeLook				= {};
};

using GET_KOEFF_FUNC = xr_delegate<float()>;

void AddEffector		(CActor* A, int type, const shared_str& sect_name);
void AddEffector		(CActor* A, int type, const shared_str& sect_name, float factor);
void AddEffector		(CActor* A, int type, const shared_str& sect_name, GET_KOEFF_FUNC);
void AddEffector		(CActor* A, int type, const shared_str& sect_name, CEffectorController*);
void RemoveEffector		(CActor* A, int type);

class CEffectorController
{
protected:
	CEffectorCam*				m_ce;
	CEffectorPP*				m_pe;
public:
								CEffectorController():m_ce(NULL),m_pe(NULL)	{}
	virtual						~CEffectorController();

				void			SetPP		(CEffectorPP* p)				{m_pe=p;}
				void			SetCam		(CEffectorCam* p)				{m_ce=p;}
	virtual		bool			Valid		()								{return m_ce||m_pe;};
	virtual	float 	GetFactor	()								=0;
};

class CAnimatorCamEffector :public CEffectorCam
{
	typedef				CEffectorCam			inherited;
	bool				m_bCyclic;
protected:
	virtual bool		Cyclic					() const		{return m_bCyclic;}
	CObjectAnimator*							m_objectAnimator;
public:
	bool				m_bAbsolutePositioning;
	float				m_fov;

						CAnimatorCamEffector	();
	virtual ~CAnimatorCamEffector	() override;
			void		Start					(const char* fn);
	virtual bool		ProcessCam				(SCamEffectorInfo& info) override;
			void		SetCyclic				(bool b)				{m_bCyclic=b;}
	virtual bool		Valid					() override;
			float		GetAnimatorLength		()						{return fLifeTime;};

	virtual bool		AbsolutePositioning		() override {return m_bAbsolutePositioning;}
};

class CAnimatorCamEffectorScriptCB :public CAnimatorCamEffector 
{
	typedef 	CAnimatorCamEffector			inherited;

	shared_str			cb_name;
public:
	CAnimatorCamEffectorScriptCB	(const char* _cb){cb_name =_cb;};
	virtual bool		Valid					() override;
	virtual bool		AllowProcessingIfInvalid() override {return m_bAbsolutePositioning;}
	virtual void		ProcessIfInvalid		(SCamEffectorInfo& info) override;
};

class CAnimatorCamLerpEffector :public CAnimatorCamEffector
{
protected:
	typedef				CAnimatorCamEffector		inherited;
	GET_KOEFF_FUNC									m_func;
public:
			void		SetFactorFunc				(GET_KOEFF_FUNC f)	{m_func=f;}
	virtual bool		ProcessCam					(SCamEffectorInfo& info) override;
};

class CAnimatorCamLerpEffectorConst :public CAnimatorCamLerpEffector
{
protected:
	float				m_factor;
public:
						CAnimatorCamLerpEffectorConst	();
	void				SetFactor						(float v)		{m_factor=v; clamp(m_factor,0.0f,1.0f);}
	float		GetFactor						()				{return m_factor;}
};

class CCameraEffectorControlled :public CAnimatorCamLerpEffector
{
	CEffectorController*		m_controller;
public:
						CCameraEffectorControlled		(CEffectorController* c);
	virtual ~CCameraEffectorControlled		() override;
	virtual bool		Valid							() override;
};

XREFLECT(Component)
struct TSndShockEffector:
	public CEffectorController
{
	typedef CEffectorController inherited;

	XPROPERTY(Debug, Name="Sound Length")
	float m_snd_length = 0.f;
	XPROPERTY(Debug, Name="Current Length")
	float m_cur_length = 0.f;
	XPROPERTY(Debug, Name="Stored Volume")
	float m_stored_volume = -1.f;

	float m_end_time;
	float m_life_time;

	CActor* m_actor = nullptr;

	TSndShockEffector();
	virtual ~TSndShockEffector() override;
	void Start(float snd_length, float power);
	void Update();

	virtual bool Valid() override;
			bool InWork();

	virtual float GetFactor() override;

private:
	XCOMPONENT_BODY(TSndShockEffector)
};


//////////////////////////////////////////////////////////////////////////
class CControllerPsyHitCamEffector :public CEffectorCam {
	typedef CEffectorCam inherited;
	
	float				m_time_total;
	float				m_time_current;
	Fvector				m_dangle_target;
	Fvector				m_dangle_current;
	Fvector				m_position_source;
	Fvector				m_direction;
	float				m_distance;
	float				m_base_fov;
	float				m_dest_fov;

public:
						CControllerPsyHitCamEffector	(ECamEffectorType type, const Fvector &src_pos, const Fvector &target_pos, 
														float time, float base_fov, float dest_fov);
	virtual bool		ProcessCam						(SCamEffectorInfo& info) override;
};
//////////////////////////////////////////////////////////////////////////
