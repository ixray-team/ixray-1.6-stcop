#include "StdAfx.h"

#include "../xrCore/Collision/cl_intersect.h"
#include "../xrEngine/CameraBase.h"
#include "../xrEngine/CustomHUD.h"
#include "../xrPhysics/IElevatorState.h"
#include "../xrPhysics/ActorCameraCollision.h"

#include "Actor.h"
#include "GamePersistent.h"
#include "Level.h"
#include "CameraFirstEye.h"
#include "Hit.h"
#include "PHDestroyable.h"
#include "Vehicles/Car/Car.h"
#include "Weapon.h"
#include "Inventory.h"
#include "player_hud.h"
#include "ActorEffector.h"
#include "CharacterPhysicsSupport.h"
#include "EffectorShot.h"
#include "PHMovementControl.h"
#include "ik/IKLimbsController.h"

#ifdef DEBUG
#	include "PHDebug.h"
#endif

ENGINE_API extern float psHUD_FOV;
ENGINE_API extern float psHUD_FOV_def;

float g_base_fov = 67.5f;
float g_fov = g_base_fov;

void CActor::cam_Set	(EActorCameras style)
{
	if (style < 0 || style >= eacMaxCam || cameras[style] == nullptr)
	{
		Msg("! CActor::cam_Set: unsupported camera mode %d; restoring first-person view", int(style));
		style = eacFirstEye;
	}
	if (style != eacFirstEye)
	{
		ResetCameraFocus();
	}
	CCameraBase* old_cam = cam_Active();
	if (old_cam == nullptr)
		old_cam = cameras[eacFirstEye];
	cam_active = style;
	if (old_cam == nullptr)
	{
		Msg("! CActor::cam_Set: no camera is available");
		return;
	}
	old_cam->OnDeactivate();
	cam_Active()->OnActivate(old_cam);
}
float CActor::f_Ladder_cam_limit=1.f;
void CActor::cam_SetLadder()
{
	CCameraBase* C			= cameras[eacFirstEye];
	g_LadderOrient			();
	float yaw				= (-XFORM().k.getH());
	float &cam_yaw			= C->yaw;
	float delta_yaw			= angle_difference_signed(yaw,cam_yaw);

	if(-f_Ladder_cam_limit<delta_yaw&&f_Ladder_cam_limit>delta_yaw)
	{
		yaw					= cam_yaw+delta_yaw;
		float lo			= (yaw-f_Ladder_cam_limit);
		float hi			= (yaw+f_Ladder_cam_limit);
		C->lim_yaw[0]		= lo;
		C->lim_yaw[1]		= hi;
		C->bClampYaw		= true;
	}

	OnLadder = true;
}
void CActor::camUpdateLadder(float dt)
{
	if(!character_physics_support()->movement()->ElevatorState())
															return;
	if(cameras[eacFirstEye]->bClampYaw) return;
	float yaw				= (-XFORM().k.getH());

	float & cam_yaw			= cameras[eacFirstEye]->yaw;
	float delta				= angle_difference_signed(yaw,cam_yaw);

	if(-0.05f<delta&&0.05f>delta)
	{
		yaw									= cam_yaw+delta;
		float lo							= (yaw-f_Ladder_cam_limit);
		float hi							= (yaw+f_Ladder_cam_limit);
		cameras[eacFirstEye]->lim_yaw[0]	= lo;
		cameras[eacFirstEye]->lim_yaw[1]	= hi;
		cameras[eacFirstEye]->bClampYaw		= true;
	}else{
		cam_yaw								+= delta * std::min(dt*10.f,1.f) ;
	}

	IElevatorState* es = character_physics_support()->movement()->ElevatorState();
	if(es && es->State()==clbClimbingDown)
	{
		float &cam_pitch					= cameras[eacFirstEye]->pitch;
		const float ldown_pitch				= cameras[eacFirstEye]->lim_pitch.y;
		float delta_							= angle_difference_signed(ldown_pitch,cam_pitch);
		if(delta_>0.f)
			cam_pitch						+= delta_* std::min(dt*10.f,1.f) ;
	}
}

void CActor::cam_UnsetLadder()
{
	CCameraBase* C			= cameras[eacFirstEye];
	C->lim_yaw[0]			= 0;
	C->lim_yaw[1]			= 0;
	C->bClampYaw			= false;

	OnLadder = false;
}

float cammera_into_collision_shift = 0.05f;

float CActor::CameraHeight()
{
	static bool m_disable_collision_shift = EngineExternal().ShadowOfChernobylMode();

	Fvector						R;
	character_physics_support()->movement()->Box().getsize		(R);
	return						m_fCamHeightFactor*( R.y - (m_disable_collision_shift ? 0.f : cammera_into_collision_shift) );
}

void CActor::CorrectActorCameraHeight(float& h)
{
	if (m_last_camera_height == 0.0f)
	{
		m_last_camera_height = h;
		m_last_cam_update_time = Device.dwTimeGlobal;
		return;
	}

	u32 dt = Device.GetTimeDeltaSafe(m_last_cam_update_time, Device.dwTimeGlobal);
	m_last_cam_update_time = Device.dwTimeGlobal;

	if (mstate_real & mcLanding2)
	{
		m_landing2_effect_time_remains = floor(m_fActorCameraLanding2Time * 1000.0f);
		m_landing_effect_time_remains = 0;
		m_landing_effect_finish_time_remains = 0;
	}
	else if (mstate_real & mcLanding)
	{
		m_landing2_effect_time_remains = 0;
		m_landing_effect_time_remains = floor(m_fActorCameraLandingTime * 1000.0f);
		m_landing_effect_finish_time_remains = 0;
	}

	float dh_pow = m_fActorCameraSpeedPow;
	float speed = m_fDefaultActorCameraSpeed;

	if (attachable_hud_item* HudItem = g_player_hud->attached_item(0))
	{
		speed *= HudItem->m_parent_hud_item->getActorCamSpeedFactor();
	}

	float max_offset = 0.0f;
	if (m_landing_effect_time_remains > 0)
	{
		max_offset = m_fActorCameraLandingOffset;
		speed *= m_fActorCameraLandingSpeedFactor;
		dh_pow *= m_fActorCameraLandingSpeedPowFactor;
	}
	else if (m_landing2_effect_time_remains > 0)
	{
		max_offset = m_fActorCameraLanding2Offset;
		speed *= m_fActorCameraLanding2SpeedFactor;
		dh_pow *= m_fActorCameraLanding2SpeedPowFactor;
	}
	else if (m_landing_effect_finish_time_remains > 0)
	{
		speed *= m_fActorCameraFinishLandingSpeedFactor;
		dh_pow *= m_fActorCameraFinishLandingSpeedPowFactor;
		max_offset = 0.0f;
	}

	float target_h = h + max_offset;
	float dh = target_h - m_last_camera_height;
	float delta = abs(pow(abs(dh), dh_pow) * dt * speed / 1000.0f);

	if (dh < 0.0f)
	{
		delta *= -1.0f;
	}

	if (abs(delta) > abs(dh))
	{
		delta = dh;
		m_landing_effect_finish_time_remains = 0;
	}

	h = m_last_camera_height + delta;
	m_last_camera_height = h;

	if (m_landing_effect_time_remains > dt)
	{
		m_landing_effect_time_remains -= dt;
	}
	else if (m_landing_effect_time_remains > 0)
	{
		m_landing_effect_finish_time_remains = floor(m_fActorCameraFinishLandingTime * 1000.0f);
		m_landing_effect_time_remains = 0;
	}

	if (m_landing_effect_finish_time_remains > dt)
	{
		m_landing_effect_finish_time_remains -= dt;
	}
	else
	{
		m_landing_effect_finish_time_remains = 0;
	}

	if (m_landing2_effect_time_remains > dt)
	{
		m_landing2_effect_time_remains -= dt;
	}
	else
	{
		m_landing2_effect_time_remains = 0;
	}
}

IC float viewport_near(float& w, float& h)
{
	w = 2.f* Device.fViewportNear*tan(deg2rad(Device.fFOV)/2.f);
	h = w*Device.fASPECT;
	float	c	= _sqrt					(w*w + h*h);
	return	std::max(std::max(Device.fViewportNear, std::max(w,h)),c);
}

ICF void calc_point(Fvector& pt, float radius, float depth, float alpha)
{
	pt.x	= radius* std::sin(alpha);
	pt.y	= radius+radius* std::cos(alpha);
	pt.z	= depth;
}
ICF void calc_gl_point(Fvector& pt, const Fmatrix& xform, float radius, float angle )
{
	calc_point			(pt,radius, Device.fViewportNear /2,angle);
	xform.transform_tiny(pt);
}

IC bool test_point( const Fvector	&pt, const Fmatrix33& mat, const Fvector& ext, CActor* actor  )
{
	Fmatrix fmat = Fidentity;
	fmat.i.set( mat.i );
	fmat.j.set( mat.j );
	fmat.k.set( mat.k );
	fmat.c.set( pt );

	VERIFY( actor );
	return test_camera_box( ext, fmat, actor );
}

#ifdef	DEBUG
template<typename T>
void	dbg_draw_viewport( const T &cam_info, float _viewport_near )
{
	
	VERIFY( _viewport_near > 0.f );
	const Fvector near_plane_center = Fvector().mad( cam_info.Position(), cam_info.Direction(), _viewport_near );
	float h_w, h_h;
	viewport_size ( _viewport_near, cam_info, h_w, h_h );
	const Fvector right	= Fvector().mul( cam_info.Right(), h_w );
	const Fvector up	= Fvector().mul( cam_info.Up(), h_h );

	
	const Fvector	top_left = Fvector().sub( near_plane_center,  right ).add( up );
	const Fvector	top_right = Fvector().add( near_plane_center,  right ).add( up );
	const Fvector	bottom_left = Fvector().sub( near_plane_center,  right ).sub( up );
	const Fvector	bottom_right = Fvector().add( near_plane_center,  right ).sub( up );
	
	DBG_DrawLine(cam_info.Position(), top_left, color_xrgb(255, 0, 0));
	DBG_DrawLine(cam_info.Position(), top_right, color_xrgb(255, 0, 0));
	DBG_DrawLine(cam_info.Position(), bottom_left, color_xrgb(255, 0, 0));
	DBG_DrawLine(cam_info.Position(), bottom_right, color_xrgb(255, 0, 0));

	DBG_DrawLine(top_right, top_left, color_xrgb(255, 0, 0));
	DBG_DrawLine(bottom_right, top_right, color_xrgb(255, 0, 0));
	DBG_DrawLine(top_left, bottom_left, color_xrgb(255, 0, 0));
	DBG_DrawLine(bottom_left, bottom_right, color_xrgb(255, 0, 0));

}
#endif
IC void get_box_mat( Fmatrix33	&mat, float alpha, const SRotation	&r_torso  )
{
	float dZ			= ((PI_DIV_2-((PI+alpha)/2)));
	Fmatrix				xformR;
	xformR.setXYZ		(-r_torso.pitch,r_torso.yaw,-dZ);
	mat.i				= xformR.i;
	mat.j				= xformR.j;
	mat.k				= xformR.k;
}
IC void get_q_box( Fbox &xf,  float c, float alpha, float radius )
{
	Fvector src_pt,		tgt_pt;
	calc_point			(tgt_pt,radius,0,alpha);
	src_pt.set			(0,tgt_pt.y,0);
	xf.invalidate		();
	xf.modify			(src_pt);
	xf.modify			(tgt_pt);
	xf.grow				(c);

}

IC void get_cam_oob( Fvector	&bc, Fvector &bd, Fmatrix33	&mat, const Fmatrix &xform, const SRotation &r_torso, float alpha, float radius, float c )
{
	get_box_mat ( mat, alpha, r_torso );
	Fbox				xf;
	get_q_box( xf, c, alpha, radius );
	xf.xform			( Fbox().set(xf), xform )	;
	// query
	xf.get_CD			(bc,bd)		;
}
IC void get_cam_oob(  Fvector &bd, Fmatrix	&mat, const Fmatrix &xform, const SRotation &r_torso, float alpha, float radius, float c )
{
	
	Fmatrix33	mat3;
	Fvector		bc;
	get_cam_oob( bc, bd, mat3, xform, r_torso, alpha, radius, c );
	mat.set( Fidentity );
	mat.i.set( mat3.i );
	mat.j.set( mat3.j );
	mat.k.set( mat3.k );
	mat.c.set( bc );

}
void	CActor::cam_Lookout	( const Fmatrix &xform, float camera_height )
{
		if (!fis_zero(r_torso_tgt_roll))
		{
		
			float w,h;
			float c				= viewport_near(w,h); w/=2.f;h/=2.f;
			float alpha			= r_torso_tgt_roll/2.f;
			float radius		= camera_height*0.5f;
			// init valid angle
			float valid_angle	= alpha;
			Fvector				bc,bd;
			Fmatrix33			mat;
			get_cam_oob( bc, bd, mat, xform, r_torso, alpha, radius, c );

			/*
			CDB::COLLIDER		xrc			;
			xrc.box_options		(0)			;
			xrc.box_query		(Level().ObjectSpace.GetStaticModel(), bc, bd)		;
			u32 tri_count		= xrc.r_count();

			*/
			//if (tri_count)		
			{
				float da		= 0.f;
				bool bIntersect	= false;
				Fvector	ext		= {w,h,Device.fViewportNear /2};
				Fvector				pt;
				calc_gl_point	( pt, xform, radius, alpha );
				if ( test_point( pt, mat, ext, this  ) )
				{
					da			= PI/1000.f;
					if (!fis_zero(r_torso.roll))
						da		*= r_torso.roll/ std::abs(r_torso.roll);
					float angle = 0.f;
					for (; std::abs(angle)< std::abs(alpha); angle+=da)
					{
						Fvector				pt_;
						calc_gl_point( pt_, xform, radius, angle );
						if (test_point( pt_, mat,ext, this )) 
							{ bIntersect=true; break; } 
					}
					valid_angle	= bIntersect?angle:alpha;
				} 
			}
			r_torso.roll		= valid_angle*2.f;
			r_torso_tgt_roll	= r_torso.roll;
		}
		else
		{	
			r_torso_tgt_roll = 0.f;
			r_torso.roll = 0.f;
		}
}
#ifdef	DEBUG
bool ik_cam_shift = true;
float ik_cam_shift_tolerance = 0.2f;
float ik_cam_shift_speed = 0.01f;
#else
static const bool	ik_cam_shift = true;
static const float	ik_cam_shift_tolerance = 0.2f;
static const float	ik_cam_shift_speed = 0.01f;
#endif

void CActor::BeforeCamUpdate()
{
	if (IsTalking())
	{
		m_CurrentFov = g_fov;
		return;
	}

	g_fov = g_base_fov + m_SprintFovFactor * fSprintFactor;
	m_CurrentFov = g_fov;

	CWeapon* Weapon = inventory().ActiveItem() ? inventory().ActiveItem()->cast_weapon() : nullptr;
	if (!Weapon || eacFreeLook == cam_active || !psHUD_Flags.is(HUD_WEAPON | HUD_WEAPON_RT | HUD_WEAPON_RT2) || (Weapon->ZoomTexture() && Weapon->IsRotatingToZoom()))
	{
		return;
	}

	const float Aim = Weapon->GetAimFactor();
	if (!Weapon->IsZoomed() && Aim <= 0.0f)
	{
		return;
	}

	const float ZoomFactor = Weapon->IsZoomed() ? Weapon->GetZoomFactor() : Weapon->GetRTZoomFactor();
	static const bool AltFovCalc = EngineExternal()[EEngineExternalGame::EnableAlternateZoomFovCalc];
	m_CurrentFov = lerp(g_fov, AltFovCalc ? 2.0f * atan(tan(g_fov * 0.5f * PI / 180.0f) / ZoomFactor) * 180.f / PI : ZoomFactor * 0.75f + g_fov - g_base_fov,
		Aim * Aim * (3.0f - 2.0f * Aim) * (1.0f - Weapon->AimReloadFovOut)) + Weapon->AimReloadFovAdd;
}

void CActor::AfterCamUpdate()
{
	if (m_holder || Level().CurrentEntity() != this)
	{
		return;
	}

	UpdateLensFOV(inventory().ActiveItem() ? inventory().ActiveItem()->cast_weapon() : nullptr);

	if (Level().Cameras().GetCamEffector(cefDemo) || cam_active > eacLookAt)
	{
		Level().Cameras().UpdateFromCamera(cam_Active());
	}
	else
	{
		Cameras().ApplyDevice(Device.fViewportNear);
	}
}

void CActor::UpdateLensFOV(CWeapon* wpn)
{
	if (!wpn || !wpn->IsLensedScopeInstalled() || wpn->IsGrenadeMode() || wpn->IsAltZoomed() || IsCameraFocusActive() || IsTalking() || (cam_active != eacFirstEye && cam_active != eacLookAt))
	{
		return;
	}

	const float ReloadOut = std::clamp(wpn->AimReloadLensOut, 0.0f, 1.0f);
	if (!wpn->Allow3DScopes())
	{
		if (wpn->GetAimFactor() > 0.999f && wpn->GetAltAimFactor() == 0.0f)
		{
			Cameras().SetCameraFov(_lerp(wpn->GetLensFOV(), g_fov, ReloadOut));
		}

		return;
	}

	const float Weight = wpn->GetAimFactor() * (1.0f - wpn->GetAltAimFactor()) * wpn->GetLensFactor();
	const bool PiP = cam_active == eacFirstEye && wpn->UseScopePictureInPicture() && !Level().Cameras().GetCamEffector(cefDemo) &&
					 wpn->HudItemData() != nullptr && psHUD_Flags.is(HUD_WEAPON | HUD_WEAPON_RT | HUD_WEAPON_RT2 | HUD_DRAW_RT2);
	if (!PiP)
	{
		Cameras().SetCameraFov(_lerp(Cameras().Rig().GetNaturalFov(), wpn->GetLensFOV(), Weight * (1.0f - ReloadOut)));
	}
	else if (Weight > EPS_S)
	{
		Device.ScopeView.RequestView(wpn->GetLensFOV(), Weight, wpn->GetLensHudClip(), Device.dwFrame);
	}
}

void CActor::UpdateHudFov(bool FirstPersonView)
{
	if (this != Level().CurrentControlEntity())
	{
		return;
	}

	if (!FirstPersonView)
	{
		BareHudFovWeight = 0.0f;
		psHUD_FOV = psHUD_FOV_def;
		return;
	}

	// A dashboard detector has HUD data but does not own the hand HUD FOV.
	CCustomDevice* pDevice = GetDevice();
	attachable_hud_item* HudItem = g_player_hud != nullptr ? g_player_hud->attached_item(0) : nullptr;
	const bool AnimatorVisible = HudAnimator() && HudAnimator()->HasVisibleAnimator();

	if (HudItem && pDevice && pDevice->HudItemData())
	{
		psHUD_FOV = fminf(HudItem->m_parent_hud_item->GetHudFov(), pDevice->GetHudFov());
	}
	else if (HudItem)
	{
		psHUD_FOV = HudItem->m_parent_hud_item->GetHudFov();
	}
	else if (pDevice && pDevice->HudItemData())
	{
		psHUD_FOV = pDevice->GetHudFov();
	}
	else if (g_player_hud != nullptr && g_player_hud->GetBareHudFov() > 0.0f)
	{
		psHUD_FOV = g_player_hud->GetBareHudFov();
		LastBareHudFov = psHUD_FOV;
		BareHudFovWeight = 1.0f;
		return;
	}
	else if (AnimatorVisible)
	{
		psHUD_FOV = HudAnimator()->GetHudFov();
	}

	const bool HudVisible = HudItem || pDevice && pDevice->HudItemData() || AnimatorVisible;
	const float BlendTime = g_player_hud != nullptr ? g_player_hud->GetBareBlend() : 0.0f;
	if (!HudVisible || BlendTime <= 0.0f)
	{
		BareHudFovWeight = 0.0f;
		return;
	}

	BareHudFovWeight = std::max(BareHudFovWeight - Device.fTimeDelta / BlendTime, 0.0f);
	psHUD_FOV = _lerp(psHUD_FOV, LastBareHudFov, BareHudFovWeight * BareHudFovWeight * (3.0f - 2.0f * BareHudFovWeight));
}

void CActor::cam_Update(float dt, float fFOV)
{
	if (!FreeLookActive)
	{
		Cameras().FreeLook.mul(std::clamp(1.0f - 12.0f * dt, 0.0f, 1.0f));
	}

	if(m_holder)
	{
		// The vehicle owns the camera, but a personal-weapon HUD still renders
		// with the standard HUD FOV. Refresh it here so entering a car right
		// after aiming does not leave the weapon zoomed.
		UpdateHudFov(m_holder->HUDView());
		ResetCameraFocus();
		return;
	}

	// HUD FOV Update
	UpdateHudFov(eacFirstEye == cam_active);


	if((mstate_real & mcClimb) && (cam_active!=eacFreeLook))
	{
		camUpdateLadder(dt);
	}

	on_weapon_shot_update();

	float y_shift =0;

	TIKLimbsController* IKController = GetComponent<TIKLimbsController>();
	if (GamePersistent().GameType() != eGameIDSingle && ik_cam_shift && IKController)
	{
		y_shift = IKController->Shift();
		float cam_smooth_k = 1.f;

		if (std::abs(y_shift - current_ik_cam_shift) > ik_cam_shift_tolerance)
		{
			cam_smooth_k = 1.f - ik_cam_shift_speed * dt/0.01f;
		}

		if (std::abs(y_shift) < ik_cam_shift_tolerance / 2.f)
		{
			cam_smooth_k = 1.f - ik_cam_shift_speed * 1.f / 0.01f * dt;
		}

		clamp(cam_smooth_k, 0.f, 1.f);
		current_ik_cam_shift = cam_smooth_k * current_ik_cam_shift + y_shift * (1.f - cam_smooth_k);
	}
	else
	{
		current_ik_cam_shift = 0;
	}

	float camera_h = CameraHeight();
	CorrectActorCameraHeight(camera_h);

	// Alex ADD: smooth crouch
	static const float HeightInterpolationSpeed = 8.0f;

	if (CurrentHeight < 0.0f)
	{
		CurrentHeight = CameraHeight();
	}

	if (CurrentHeight != CameraHeight())
	{
		CurrentHeight = (CurrentHeight * (1.0f - HeightInterpolationSpeed * dt)) + (CameraHeight() * HeightInterpolationSpeed * dt);
	}

	camera_h = CurrentHeight;

	CamPivot = {0, camera_h + current_ik_cam_shift, 0};
	Fvector dangle = { 0,0,0 };
	Fmatrix xform;
	xform.setXYZ(0, r_torso.yaw, 0);
	xform.translate_over(XFORM().c);

	if (this == Level().CurrentControlEntity())
	{
		cam_Lookout(xform, CamPivot.y);
	}

	if (!fis_zero(r_torso.roll))
	{
		float radius = CamPivot.y * 0.5f;
		float valid_angle = r_torso.roll / 2.f;
		calc_point(CamPivot, radius, 0, valid_angle);
		dangle.z = (PI_DIV_2 - ((PI + valid_angle) / 2));
	}

	float flCurrentPlayerY	= xform.c.y;

	// Smooth out stair step ups
	if ((character_physics_support()->movement()->Environment() == CPHMovementControl::peOnGround) && (flCurrentPlayerY - fPrevCamPos > 0))
	{
		fPrevCamPos += dt * 1.5f;

		if (fPrevCamPos > flCurrentPlayerY)
		{
			fPrevCamPos = flCurrentPlayerY;
		}

		if (flCurrentPlayerY - fPrevCamPos > 0.2f)
		{
			fPrevCamPos = flCurrentPlayerY - 0.2f;
		}

		CamPivot.y += fPrevCamPos - flCurrentPlayerY;
	}
	else 
	{
		fPrevCamPos = flCurrentPlayerY;
	}

	xform.transform_tiny(CamPivot);
	fFOV = UpdateCameraFocus(CamPivot, fFOV, dt);

	if (Level().CurrentEntity() == this)
	{
		cam_Active()->f_fov = fFOV;
		cam_Active()->Update(CamPivot, dangle);
		
		if (cam_active == eacFirstEye)
		{
			Cameras().Rig().Update(this, fFOV);
		}

		const static bool fp_die = EngineExternal()[EEngineExternalGame::EnableFirstPersonDie];

		if (!g_Alive() && cam_active == eacFirstEye && fp_die)
		{
			Fmatrix world_head;
			Visual()->dcast_PKinematics()->LL_GetBoneWorldTransform(m_head, XFORM(), world_head);

			cam_Active()->vDirection = world_head.k;
			cam_Active()->vNormal = world_head.i;
			cam_Active()->vPosition = world_head.c;
		}
		
		if (!psActorFlags.test(AF_NO_CLIP))
		{
			collide_camera(*cam_Active(), Device.fViewportNear, this);
		}
	}

	fCurAVelocity = vPrevCamDir.sub(cam_FirstEye()->vDirection).magnitude() / Device.fTimeDelta;
	vPrevCamDir = cam_FirstEye()->vDirection;

	// Высчитываем разницу между предыдущим и текущим Yaw \ Pitch от 1-го лица //--#SM+ Begin#--
	float& cam_yaw_cur = cam_FirstEye()->yaw;
	static float cam_yaw_prev = cam_yaw_cur;

	float& cam_pitch_cur = cam_FirstEye()->pitch;
	static float cam_pitch_prev = cam_pitch_cur;

	fFPCamYawMagnitude = angle_difference_signed(cam_yaw_prev, cam_yaw_cur) / Device.fTimeDelta; // L+ / R-
	fFPCamPitchMagnitude = angle_difference_signed(cam_pitch_prev, cam_pitch_cur) / Device.fTimeDelta; //U+ / D-

	cam_yaw_prev = cam_yaw_cur;
	cam_pitch_prev = cam_pitch_cur;
	//--#SM+ End#--

#ifdef DEBUG
	if (dbg_draw_camera_collision)
	{
		dbg_draw_viewport(*cam_FirstEye(), Device.fViewportNear);
		dbg_draw_viewport(Cameras(), Device.fViewportNear);
	}
#endif

	Cameras().UpdateFromCamera(cameras[cam_active == eacLookAt ? eacLookAt : eacFirstEye]);

	if (Level().CurrentEntity() == this)
	{
		if (eacFirstEye == cam_active)
		{
			// Stop auto-aiming after a period of time
			const u32 autoAimStopPeriod = 600;
			if (Device.dwTimeContinual > (lastTimeAutoAimStarted + autoAimStopPeriod) && lastTimeAutoAimStarted > 0)
			{
				CCameraFirstEye* pCam = smart_cast<CCameraFirstEye*>(cameras[cam_active]);

				if (pCam && pCam->IsLookingAtPoint())
				{
					pCam->StopLookingAtPoint();
				}

				lastTimeAutoAimStarted = 0;
			}
		}
	}
}

// shot effector stuff
void CActor::update_camera (CCameraShotEffector* effector)
{
	if (!effector) return;

	CCameraBase* pACam = nullptr;
	if (eacLookAt == cam_active)
		pACam = cam_Active();
	else
		pACam = cam_FirstEye();

	if (!pACam) return;

	if (pACam->bClampPitch)
	{
		while (pACam->pitch < pACam->lim_pitch[0])
			pACam->pitch += PI_MUL_2;
		while (pACam->pitch > pACam->lim_pitch[1])
			pACam->pitch -= PI_MUL_2;
	}

	effector->ChangeHP( &(pACam->pitch), &(pACam->yaw) );

	if (pACam->bClampYaw)	clamp(pACam->yaw,pACam->lim_yaw[0],pACam->lim_yaw[1]);
	if (pACam->bClampPitch)	clamp(pACam->pitch,pACam->lim_pitch[0],pACam->lim_pitch[1]);

	if (effector && !effector->IsActive())
	{
		Cameras().RemoveCamEffector(eCEShot);
	}
}


#ifdef DEBUG_DRAW
void dbg_draw_frustum (float FOV, float _FAR, float A, Fvector &P, Fvector &D, Fvector &U);
extern	Flags32	dbg_net_Draw_Flags;

void CActor::OnRender	()
{
#ifdef DEBUG_DRAW
	if (inventory().ActiveItem())
		inventory().ActiveItem()->OnRender();
#endif
	if (!bDebug)				return;

	if ((dbg_net_Draw_Flags.is_any(dbg_draw_actor_phys)))
		character_physics_support()->movement()->dbg_Draw	();

	
#ifdef DEBUG
	OnRender_Network();
#endif
	inherited::OnRender();
}
#endif
