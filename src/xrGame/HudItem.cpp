#include "StdAfx.h"
#include "script_game_object.h"
#include "HudItem.h"
#include "physic_item.h"
#include "Actor.h"
#include "ActorEffector.h"
#include "Missile.h"
#include "xrMessages.h"
#include "Level.h"
#include "Inventory.h"
#include "../xrEngine/CameraBase.h"
#include "../xrEngine/SkeletonMotions.h"
#include <algorithm>
#include "../../xrUI/ui_base.h"
#include "HUDManager.h"
#include "../xrScripts/script_callback_ex.h"
#include "Weapon.h"
#include "../Include/xrRender/UIRender.h"
#include "ui/UIScriptWnd.h"

namespace
{
	CWeapon* GetTriStateShotgun(CGameObject& Object)
	{
		CWeapon* Weapon = Object.cast_weapon();
		if (Weapon && Weapon->IsTriStateReload() && (Weapon->cast_weapon_shotgun() || Weapon->cast_weapon_auto_shotgun()) && !Weapon->cast_weapon_rg6())
		{
			return Weapon;
		}
		return nullptr;
	}
}

CHudItem::CHudItem()
{
	m_eDevicesFlags.zero();
}

DLL_Pure *CHudItem::_construct()
{
	m_object = smart_cast<CPhysicItem*>(this);
	VERIFY(m_object);

	m_item = smart_cast<CInventoryItem*>(this);
	VERIFY(m_item);

	return m_object;
}

void CHudItem::Load(const char* section)
{
	hud_sect				= READ_IF_EXISTS(pSettings, r_string, section,"hud", nullptr);
	hud_sect_cache = hud_sect;

	if (m_animation_slot != u32(-1)) // if it has default hardcoded slot, then don't crash
		pSettings->read_if_exists(m_animation_slot, section, "animation_slot");
	else // if it doesn't, then crash if line is missing from config
		m_animation_slot		= pSettings->r_u32			(section,"animation_slot");

	m_fHudFov = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_fov", 0.0f);
	m_fHudFovFactor = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_fov_factor", 1.0f);

	m_fLookOutSpeedKoef = READ_IF_EXISTS(pSettings, r_float, hud_sect, "lookout_speed_koef", 1.0f);
	m_fLookOutAmplK = READ_IF_EXISTS(pSettings, r_float, hud_sect, "lookout_ampl_k", 1.0f);

	BaseYPRParams.m_fHudYawInertiaK = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_yaw_inertia_k", 0.0f);
	BaseYPRParams.m_fHudPitchInertiaK = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_pitch_inertia_k", 0.0f);
	BaseYPRParams.m_fHudRollInertiaK = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_roll_inertia_k", 0.0f);
	BaseYPRParams.m_fHudInertiaSpeed = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_inertia_speed", 10.0f);

	ZoomYPRParams.m_fHudYawInertiaK = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_zoom_yaw_inertia_k", 0.0f);
	ZoomYPRParams.m_fHudPitchInertiaK = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_zoom_pitch_inertia_k", 0.0f);
	ZoomYPRParams.m_fHudRollInertiaK = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_zoom_roll_inertia_k", 0.0f);
	ZoomYPRParams.m_fHudInertiaSpeed = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_zoom_inertia_speed", 10.0f);

	m_fActorCamSpeedFactor = READ_IF_EXISTS(pSettings, r_float, section, "actor_camera_speed_factor", 1.0f);

	m_current_inertion.PitchOffsetR = READ_IF_EXISTS(pSettings, r_float, hud_sect, "inertion_pitch_offset_r", PITCH_OFFSET_R);
	m_current_inertion.PitchOffsetD = READ_IF_EXISTS(pSettings, r_float, hud_sect, "inertion_pitch_offset_d", PITCH_OFFSET_D);
	m_current_inertion.PitchOffsetN = READ_IF_EXISTS(pSettings, r_float, hud_sect, "inertion_pitch_offset_n", PITCH_OFFSET_N);

	m_current_inertion.OriginOffset = READ_IF_EXISTS(pSettings, r_float, hud_sect, "inertion_origin_offset", ORIGIN_OFFSET);
	m_current_inertion.TendtoSpeed = READ_IF_EXISTS(pSettings, r_float, hud_sect, "inertion_tendto_speed", TENDTO_SPEED);

	m_jitter_params.pos_amplitude = READ_IF_EXISTS(pSettings, r_float, "gunslinger_base", "base_jitter_pos_amplitude", 0.001f);
	m_jitter_params.rot_amplitude = READ_IF_EXISTS(pSettings, r_float, "gunslinger_base", "base_jitter_rot_amplitude", 0.1f);

	m_jitter_params.pos_amplitude = READ_IF_EXISTS(pSettings, r_float, hud_sect, "jitter_pos_amplitude", m_jitter_params.pos_amplitude);
	m_jitter_params.rot_amplitude = READ_IF_EXISTS(pSettings, r_float, hud_sect, "jitter_rot_amplitude", m_jitter_params.rot_amplitude);

	m_jitter_params.stop_time = floor(READ_IF_EXISTS(pSettings, r_float, hud_sect, "jitter_stop_time", 3.0f) * 1000.f);

	ScriptUIFunctor = READ_IF_EXISTS(pSettings, r_string, section, "script_ui_functor", "");

	if (ScriptUIFunctor.size())
	{
		ScriptUIBone = pSettings->r_string(section, "script_ui_bone");

		Fvector ScriptUIPos = pSettings->r_fvector3(section, "script_ui_position");
		Fvector ScriptUIRot = pSettings->r_fvector3(section, "script_ui_rotation");

		ScriptUIRot.mul(PI / 180.0f);
		ScriptUIMatrix.setHPB(ScriptUIRot.x, ScriptUIRot.y, ScriptUIRot.z).translate_over(ScriptUIPos);
	}

	m_bDisableBore = READ_IF_EXISTS(pSettings, r_bool, hud_sect, "disable_bore", false);

	if (READ_IF_EXISTS(pSettings, r_bool, section, "torch_installed", false))
	{
		THudLightTorch& LightTorch = m_object->CreateComponent<THudLightTorch>();
		LightTorch.NewTorchlight(section);
	}

	pSettings->read_if_exists<bool>(m_bBlendMovement, hud_sect, "use_blending_movement");

	pSettings->read_if_exists<float>(ControllerTime, hud_sect, "controller_time");
	pSettings->read_if_exists<bool>(ProhibitSuicide, hud_sect, "prohibit_suicide");

	if (m_bBlendMovement)
	{
		m_sMovementBlendParams[EMovementLayers::eWalk].Load(hud_sect, "anim_blend_walk");
		m_sMovementBlendParams[EMovementLayers::eWalkSlow].Load(hud_sect, "anim_blend_walk_slow");
		m_sMovementBlendParams[EMovementLayers::eCrouch].Load(hud_sect, "anim_blend_crouch");
		m_sMovementBlendParams[EMovementLayers::eCrouchSlow].Load(hud_sect, "anim_blend_crouch_slow");
		m_sMovementBlendParams[EMovementLayers::eSprint].Load(hud_sect, "anim_blend_sprint");
		m_sMovementBlendParams[EMovementLayers::eIdle].Load(hud_sect, "anim_blend_idle");
		m_sMovementBlendParams[EMovementLayers::eIdleAim].Load(hud_sect, "anim_blend_idle_aim");
		m_sMovementBlendParams[EMovementLayers::eAimWalk].Load(hud_sect, "anim_blend_aim_walk");
	}

	LoadSounds(section);
}

void CHudItem::LoadSounds(const char* section)
{
	m_eSoundsFlags.zero();
	m_eSoundsFlags2.zero();

	if (!m_bDisableBore && SoundExist(section, "snd_bore"))
	{
		m_sounds.LoadSound(section, "snd_bore", "sndBore", true);
	}

	if (SoundExist(section, "snd_switch_device"))
	{
		m_sounds.LoadSound(section, "snd_switch_device", "sndSwitchDevice", false);
	}

	if (SoundExist(section, "snd_headlamp_on") && SoundExist(section, "snd_headlamp_off"))
	{
		m_eSoundsFlags.set(ESoundsFlags::sf_headlamp, true);
		m_sounds.LoadSound(section, "snd_headlamp_on", "sndHeadlampOn", false);
		m_sounds.LoadSound(section, "snd_headlamp_off", "sndHeadlampOff", false);
	}

	if (SoundExist(section, "snd_nv_on") && SoundExist(section, "snd_nv_off"))
	{
		m_eSoundsFlags.set(ESoundsFlags::sf_nv, true);
		m_sounds.LoadSound(section, "snd_nv_on", "sndNVOn", false);
		m_sounds.LoadSound(section, "snd_nv_off", "sndNVOff", false);
	}

	if (SoundExist(section, "snd_gasmask"))
	{
		m_sounds.LoadSound(section, "snd_gasmask", "sndGasmask", false);
	}

	if (SoundExist(section, "snd_prepare_detector"))
	{
		m_eSoundsFlags.set(ESoundsFlags::sf_prepare_detector, true);
		m_sounds.LoadSound(section, "snd_prepare_detector", "sndPrepareDet", false);
	}

	if (SoundExist(section, "snd_finish_detector"))
	{
		m_eSoundsFlags.set(ESoundsFlags::sf_finish_detector, true);
		m_sounds.LoadSound(section, "snd_finish_detector", "sndFinishDet", false);
	}

	if (SoundExist(section, "snd_sprint_start"))
	{
		m_eSoundsFlags2.set(ESoundsFlags2::sf_sprint_start, true);
		m_sounds.LoadSound(section, "snd_sprint_start", "sndSprintStart", false);
	}

	if (SoundExist(section, "snd_sprint_end"))
	{
		m_eSoundsFlags2.set(ESoundsFlags2::sf_sprint_end, true);
		m_sounds.LoadSound(section, "snd_sprint_end", "sndSprintEnd", false);
	}
}

void CHudItem::PlaySound(const char* alias, const Fvector& position, bool allowOverlap)
{
	m_sounds.PlaySound(alias, position, object().H_Root(), GetHUDSoundMode(), false, allowOverlap, m_started_rnd_anim_idx);
}

void CHudItem::renderable_Render()
{
	UpdateXForm					();
	bool _hud_render			= ::Render->get_HUD() && GetHUDSoundMode();
	
	if (!_hud_render || IsHidden())
	{
		if (!object().H_Parent() || (!_hud_render && !IsHidden()))
		{
			on_renderable_Render		();
			debug_draw_firedeps			();
		}
		else if (m_object&&object().H_Parent())
		{
			if ((m_object->H_Parent()->cast_inventory_owner() && 
				m_object->H_Parent()->cast_inventory_owner()->attached(m_object->cast_inventory_item())) 
				||
				(item().BaseSlot() == INV_SLOT_3 /*|| item().BaseSlot() == INV_SLOT_2*/))
				on_renderable_Render();
		}
	}
	if (!_hud_render)
	{
		if (THudLightTorch* LightTorch = m_object->GetComponent<THudLightTorch>())
		{
			LightTorch->UpdateTorchFromObject(this);
		}
		if (THudLightLaser* LightLaser = m_object->GetComponent<THudLightLaser>())
		{
			LightLaser->UpdateTorchFromObject(this);
		}
	}
}

void CHudItem::SwitchState(u8 S)
{
	if (OnClient()) 
		return;

	SetNextState( S );

	if (object().Local() && !object().getDestroy() && !object().GetTmpPreDestroy())
	{
		// !!! Just single entry for given state !!!
		NET_Packet				P;
		object().u_EventGen		(P,GE_WPN_STATE_CHANGE,object().ID());
		P.w_u8					(S);
		if (S == CWeapon::eReload && !IsGameTypeSingle())
		{
			if (const CWeapon* Shotgun = GetTriStateShotgun(object()))
			{
				P.w_u8(Shotgun->GetReloadState());
			}
		}
		object().u_EventSend	(P);
	}
}

void CHudItem::OnEvent(NET_Packet& P, u16 type)
{
	switch (type)
	{
	case GE_WPN_STATE_CHANGE:
		{
			u8				S;
			P.r_u8			(S);
			if (OnClient() && S == CWeapon::eReload && !P.r_eof())
			{
				if (CWeapon* Shotgun = GetTriStateShotgun(object()))
				{
					const u8 Phase = P.r_u8();
					if (Phase <= CWeapon::eSubstateReloadEnd)
					{
						Shotgun->m_sub_state = Phase;
					}
				}
			}
			OnStateSwitch	(S);
		}
		break;
	}
}

void CHudItem::OnStateSwitch(u8 S)
{
	u8 old_state = GetState();
	SetState			(S);
	
	if(object().Remote()) 
		SetNextState	(S);

	switch (S)
	{
	case eHidden:
	{
		if (HudItemData() != nullptr && object().H_Parent() != nullptr && object().H_Parent() == Level().CurrentEntity())
		{
			g_player_hud->detach_item(this);
		}
		break;
	}
	case eShowing:
	{
		if (object().H_Parent() != nullptr && object().H_Parent() == Level().CurrentControlEntity())
		{
			if (g_player_hud->attached_item(1) != nullptr && g_player_hud->attached_item(1) != HudItemData())
			{
				CCustomDevice* dev = smart_cast<CCustomDevice*>(g_player_hud->attached_item(1)->m_parent_hud_item);
				if (dev != nullptr && dev->CanDrawHand() && old_state != CMissile::EMissileStates::eThrowEnd)
				{
					dev->SwitchState(CCustomDevice::EDeviceStates::eHandDraw);
				}
			}
		}
		break;
	}
	case eHiding:
	{
		if (object().H_Parent() != nullptr && object().H_Parent() == Level().CurrentControlEntity())
		{
			if (g_player_hud->attached_item(1) != nullptr && g_player_hud->attached_item(1) != HudItemData())
			{
				CCustomDevice* dev = smart_cast<CCustomDevice*>(g_player_hud->attached_item(1)->m_parent_hud_item);
				if (dev != nullptr && dev->CanHideHand())
				{
					dev->SwitchState(CCustomDevice::EDeviceStates::eHandHide);
				}
			}
		}
		break;
	}
	case eBore:
	{
		switch2_Bore();
		break;
	}
	case eSprintStart:
	case eSprintEnd:
	{
		PlaySprintTransition(S);
		break;
	}
	case eDeviceSwitch:
	{
		PlayAnimDeviceSwitch();
		break;
	}
	case ePrepareDetector:
	{
		SetPending(true);
		PlayHUDMotion(SetCurrentStateAnimation("anm_prepare_detector"), EHudMixType::eMixAll, ePrepareDetector);

		if (m_eSoundsFlags.test(ESoundsFlags::sf_prepare_detector))
		{
			PlaySound("sndPrepareDet", m_object->Position());
		}
		break;
	}
	case eFinishDetector:
	{
		SetPending(true);
		PlayHUDMotion(SetCurrentStateAnimation("anm_finish_detector"), EHudMixType::eMixAll, eFinishDetector);

		if (m_eSoundsFlags.test(ESoundsFlags::sf_finish_detector))
		{
			PlaySound("sndFinishDet", m_object->Position());
		}
		break;
	}
	};

	if (S != eIdle && S != eSprintStart && S != eSprintEnd)
	{
		if (m_bSwitchSprint && !cast_custom_device() && HudItemData())
		{
			if (attachable_hud_item* PairedDevice = g_player_hud->attached_item(1); PairedDevice && PairedDevice->m_parent_hud_item->m_bSwitchSprint)
			{
				PairedDevice->m_parent_hud_item->m_bSwitchSprint = false;
			}
		}
		m_bSwitchSprint = false;
	}

	if (object().H_Parent() != nullptr && object().H_Parent()->cast_actor() != nullptr)
	{
		g_player_hud->UpdateMovementLayers();
	}
}

bool CHudItem::PlaySprintTransition(u8 State)
{
	const bool Starting = State == eSprintStart;
	const auto Motion = SetCurrentStateAnimation(Starting ? "anm_idle_sprint_start" : "anm_idle_sprint_end");
	const u32 Duration = PlayHUDMotion(Motion, EHudMixType::eMixAll, State);
	if (m_eSoundsFlags2.test(Starting ? ESoundsFlags2::sf_sprint_start : ESoundsFlags2::sf_sprint_end))
	{
		PlaySound(Starting ? "sndSprintStart" : "sndSprintEnd", m_object->Position());
	}
	return Duration != 0;
}

void CHudItem::switch2_Bore()
{
	SetPending(false);
	PlayAnimBore();

	const CObject* root = object().H_Root();
	PlaySound("sndBore", root->Position());
}

void CHudItem::OnAnimationEnd(u8 state)
{
	if (CActor* pActor = m_object&&m_object->H_Parent() ? m_object->H_Parent()->cast_actor() : NULL)
	{
		pActor->callback(GameObject::eActorHudAnimationEnd)(smart_cast<CGameObject*>(this)->lua_game_object(), hud_sect.c_str(), m_current_motion.c_str(), state, animation_slot());
	}

	switch(state)
	{
	case eSprintStart:
	case eSprintEnd:
	case eBore:
	case eDeviceSwitch:
	case eFinishDetector:
	{
		SwitchState(eIdle);
		break;
	}
	case ePrepareDetector:
	{
		SwitchState(eIdle);
		break;
	}
	};
}

void CHudItem::PlayAnimBore()
{
	PlayHUDMotion(SetCurrentStateAnimation("anm_bore"), SetCurrentStateAnimation("anm_playing"), EHudMixType::eMixAll, GetState());
}

bool CHudItem::ActivateItem() 
{
	OnActiveItem	();
	return			true;
}

void CHudItem::DeactivateItem() 
{
	OnHiddenItem();
}

void CHudItem::OnMoveToRuck(const SInvItemPlace& prev)
{
	SwitchState(eHidden);

	if (THudLightTorch* LightTorch = m_object->GetComponent<THudLightTorch>())
	{
		LightTorch->UpdateTorchFromObject(this);
	}

	if (HudItemData() != nullptr && object().H_Parent() != nullptr && object().H_Parent() == Level().CurrentEntity())
	{
		g_player_hud->detach_item(this);
	}
}

bool CHudItem::SendDeactivateItem(bool Force)
{
	if (GetNextState() == eHiding)
		return true;

	SendHiddenItem();

	return true;
}

void CHudItem::SendHiddenItem()
{
	if (!object().getDestroy() && !object().GetTmpPreDestroy())
	{
		NET_Packet				P;
		object().u_EventGen		(P,GE_WPN_STATE_CHANGE,object().ID());
		P.w_u8					(eHiding);
		object().u_EventSend	(P, net_flags(true, true, false, true));
		SetPending(true);
		SetNextState(eHiding);
	}
}

void CHudItem::UpdateHudAdditonal(Fmatrix& trans)
{
	CActor* pActor = Level().CurrentControlEntity() != nullptr ? Level().CurrentControlEntity()->cast_actor() : nullptr;
	if (pActor == nullptr)
		return;

	const float dt = Device.fTimeDelta;

	const float fYawTarget = -pActor->fFPCamYawMagnitude * lerp(BaseYPRParams.m_fHudYawInertiaK, ZoomYPRParams.m_fHudYawInertiaK, GetAimFactor());
	const float fPitchTarget = -pActor->fFPCamPitchMagnitude * lerp(BaseYPRParams.m_fHudPitchInertiaK, ZoomYPRParams.m_fHudPitchInertiaK, GetAimFactor());
	const float fRollTarget = -pActor->fFPCamYawMagnitude * lerp(BaseYPRParams.m_fHudRollInertiaK, ZoomYPRParams.m_fHudRollInertiaK, GetAimFactor());

	const float fLerp = 1.0f - exp(-dt * lerp(BaseYPRParams.m_fHudInertiaSpeed, ZoomYPRParams.m_fHudInertiaSpeed, GetAimFactor()));
	m_fHudYawInertia += (fYawTarget - m_fHudYawInertia) * fLerp;
	m_fHudPitchInertia += (fPitchTarget - m_fHudPitchInertia) * fLerp;
	m_fHudRollInertia += (fRollTarget - m_fHudRollInertia) * fLerp;

	Fmatrix hud_inertia;
	hud_inertia.identity();
	hud_inertia.rotateY(m_fHudYawInertia);

	Fmatrix hud_inertia_p;
	hud_inertia_p.identity();
	hud_inertia_p.rotateX(m_fHudPitchInertia);
	hud_inertia.mulA_43(hud_inertia_p);

	Fmatrix hud_inertia_r;
	hud_inertia_r.identity();
	hud_inertia_r.rotateZ(m_fHudRollInertia);
	hud_inertia.mulA_43(hud_inertia_r);

	trans.mulB_43(hud_inertia);
}

namespace
{
	constexpr bool ReachedMotionMarkStart(float Start, float Previous, float Current)
	{
		return Current > Previous && Start <= Current && (Start > Previous || (Start == 0.f && Previous == 0.f));
	}

	static_assert(ReachedMotionMarkStart(0.25f, 0.2f, 0.3f));
	static_assert(!ReachedMotionMarkStart(0.25f, 0.25f, 0.3f));
	static_assert(ReachedMotionMarkStart(0.f, 0.f, 0.01f));
}

void CHudItem::UpdateCL()
{
	if (!OnClient() && !m_bSwitchSprint && !cast_custom_device() && m_eAnimationsFlags.test(EAnimationsFlags::af_sprint_in_out) && !IsPending() && HudItemData() && MovingAnimAllowedNow())
	{
		if (CActor* Actor = object().H_Parent() ? object().H_Parent()->cast_actor() : nullptr; Actor && (Actor->GetMovementState(eReal) & ACTOR_DEFS::EMoveCommand::mcSprint))
		{
			TryStartSprint();
		}
	}

	if (m_current_motion_def)
	{
		if (m_bStopAtEndAnimIsRunning)
		{
			const xr_vector<motion_marks>& marks = m_current_motion_def->marks;
			if (GetState() != eHidden && !marks.empty())
			{
				float motion_prev_time = ((float)m_dwMotionCurrTm - (float)m_dwMotionStartTm) / 1000.0f;
				float motion_curr_time = ((float)Device.dwTimeGlobal - (float)m_dwMotionStartTm) / 1000.0f;

				for (auto& M : marks)
				{
					if (std::ranges::any_of(M.intervals, [motion_prev_time, motion_curr_time](const motion_marks::interval& Interval)
						{
							return ReachedMotionMarkStart(Interval.first, motion_prev_time, motion_curr_time);
						}))
					{
						OnMotionMark(m_startedMotionState, M);
					}
				}
			}

			m_dwMotionCurrTm = Device.dwTimeGlobal;
			if (m_dwMotionCurrTm > m_dwMotionEndTm)
			{
				m_current_motion_def = nullptr;
				m_dwMotionStartTm = 0;
				m_dwMotionEndTm = 0;
				m_dwMotionCurrTm = 0;
				m_bStopAtEndAnimIsRunning = false;
				if (GetState() != eHidden)
				{
					const u8 FinishedState = m_startedMotionState;
					OnAnimationEnd(FinishedState);
					if ((FinishedState == eSprintStart || FinishedState == eSprintEnd) && OnClient() &&
						GetState() == eIdle && !m_bStopAtEndAnimIsRunning && HudItemData())
					{
						PlayAnimIdle();
					}
				}
			}
		}
	}

	if (GetHUDmode())
	{
		if (THudLightTorch* LightTorch = m_object->GetComponent<THudLightTorch>())
		{
			LightTorch->UpdateTorchFromObject(this);
		}

		if (THudLightLaser* LightLaser = m_object->GetComponent<THudLightLaser>())
		{
			LightLaser->UpdateTorchFromObject(this);
		}
	}

	if (ScriptWindow)
	{
		ScriptWindow->Update();
	}
}

void CHudItem::OnH_A_Chield		()
{}

void CHudItem::OnH_B_Chield		()
{
	StopCurrentAnimWithoutCallback();
}

void CHudItem::OnH_B_Independent	(bool just_before_destroy)
{
	m_sounds.StopAllSounds	();
	UpdateXForm				();

	if (THudLightTorch* LightTorch = m_object->GetComponent<THudLightTorch>())
	{
		LightTorch->UpdateTorchFromObject(this);
	}

	if (HudItemData() != nullptr && object().H_Parent() != nullptr && object().H_Parent() == Level().CurrentEntity())
	{
		g_player_hud->detach_item(this);
	}
}

void CHudItem::OnH_A_Independent()
{
	if (HudItemData() != nullptr && object().H_Parent() != nullptr && object().H_Parent() == Level().CurrentEntity())
	{
		g_player_hud->detach_item(this);
	}

	StopCurrentAnimWithoutCallback();
}

void CHudItem::on_b_hud_detach()
{
	m_sounds.StopAllSounds	();
}

void CHudItem::on_a_hud_attach()
{
	const bool RefreshIdle = OnClient() && cast_weapon() && GetState() == eIdle && !IsPending() && !m_bStopAtEndAnimIsRunning;
	if (m_current_motion_def && !RefreshIdle)
	{
		PlayHUDMotion_noCB(m_current_motion, EHudMixType::eNoMix, false);
	}

	m_eAnimationsFlags.set(EAnimationsFlags::af_torch, HudAnimationExist("anm_switch_device"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_nvg, m_eAnimationsFlags.test(EAnimationsFlags::af_torch));
	m_eAnimationsFlags.set(EAnimationsFlags::af_clear_mask, HudAnimationExist("anm_gasmask"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_prepare_detector, HudAnimationExist("anm_prepare_detector"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_finish_detector, HudAnimationExist("anm_finish_detector"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_det_hand_draw, HudAnimationExist("anm_hand_draw"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_det_hand_hide, HudAnimationExist("anm_hand_hide"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_det_hand_throw_start, HudAnimationExist("anm_hand_throw_start"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_det_hand_throw_idle, HudAnimationExist("anm_hand_throw_idle"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_det_hand_throw_end, HudAnimationExist("anm_hand_throw_end"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_det_hand_kick, HudAnimationExist("anm_kick") && HudAnimationExist("anm_kick2"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_det_hand_lam, HudAnimationExist("anm_lam"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_bore, HudAnimationExist("anm_bore") || HudAnimationExist("anm_playing"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_firemode, (HudAnimationExist("anm_firemode") || HudAnimationExist("anm_changefiremode_from_1_to_a") || HudAnimationExist("anm_changefiremode_from_a_to_1")));
	m_eAnimationsFlags.set(EAnimationsFlags::af_empty_click, HudAnimationExist("anm_empty_click"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_aim_in_out, (HudAnimationExist("anm_idle_aim_start") && HudAnimationExist("anm_idle_aim_end")));
	m_eAnimationsFlags.set(EAnimationsFlags::af_sprint_in_out, (HudAnimationExist("anm_idle_sprint_start") && HudAnimationExist("anm_idle_sprint_end")));
	m_eAnimationsFlags.set(EAnimationsFlags::af_kick, HudAnimationExist("anm_kick"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_mag_check, HudAnimationExist("anm_magazine_inspect"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_firemode_check, HudAnimationExist("anm_firemode_inspect"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_chamber_load, HudAnimationExist("anm_chamber_load"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_chamber_unload, HudAnimationExist("anm_chamber_unload"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_chamber_check, HudAnimationExist("anm_chamber_check"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_sprint, HudAnimationExist("anm_idle_sprint"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_moving, HudAnimationExist("anm_idle_moving"));

	m_eAnimationsFlags.set(EAnimationsFlags::af_det_hand_dry, HudAnimationExist("anm_hand_dry"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_det_hand_shoot, HudAnimationExist("anm_hand_shoot"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_det_hand_jammed, HudAnimationExist("anm_hand_jammed"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_det_hand_lightmis, HudAnimationExist("anm_hand_lightmisfire"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_det_hand_firemode, HudAnimationExist("anm_hand_firemode"));
	m_eAnimationsFlags.set(EAnimationsFlags::af_safemode_in_out, HudAnimationExist("anm_safemode_in") && HudAnimationExist("anm_safemode_out"));

	m_eAnimationsFlags.set(EAnimationsFlags::af_alt_kick, HudAnimationExist("anm_attack_alt") && HudAnimationExist("anm_attack2_alt"));

	m_eBonePartAnimationsFlags.set(EBPAnimsFlags::abpf_idle, HudAnimationExist("anm_bp_idle"));
	m_eBonePartAnimationsFlags.set(EBPAnimsFlags::abpf_idle_empty, HudAnimationExist("anm_bp_idle_empty"));
	m_eBonePartAnimationsFlags.set(EBPAnimsFlags::abpf_idle_jammed, HudAnimationExist("anm_bp_idle_jammed"));
	m_eBonePartAnimationsFlags.set(EBPAnimsFlags::abpf_firemode, (HudAnimationExist("anm_bp_firemode_state_auto") || HudAnimationExist("anm_bp_firemode_state_1")));

	if (RefreshIdle)
	{
		PlayAnimIdle();
	}

	if (ScriptUIFunctor.size() && !ScriptWindow)
	{
		luabind::functor<CUIDialogWndEx*> funct;
		if (ai().script_engine().functor(*ScriptUIFunctor, funct))
		{
			if (CUIDialogWndEx* ScriptWnd = funct())
			{
				ScriptWindow = ScriptWnd;
			}
		}
	}
}

bool CHudItem::HudAnimationExist(const shared_str& anim_name, bool only_for_actor)
{
	if (OnClient())
	{
		if (Level().CurrentControlEntity() != object().H_Parent() && only_for_actor)
		{
			return false;
		}
	}

	if (auto HID = HudItemData())
	{
		return HID->m_hand_motions.has_motion(anim_name);
	}
	else
	{
		// A lookup must not cancel the pending animation end callback.
		const CMotionDef* Motion = nullptr;
		return g_player_hud->motion_length(anim_name, HudSection(), Motion) != u32(-1);
	}
}

u32 CHudItem::PlayHUDMotion(const shared_str& M, const shared_str& M2, EHudMixType bMixIn, u8 state, bool disableRandom)
{
    if (HudAnimationExist(M2.c_str(), false))
    {
        return PlayHUDMotion(M2, bMixIn, state, disableRandom);
    }

    return PlayHUDMotion(M, bMixIn, state, disableRandom);
}

u32 CHudItem::PlayHUDMotion(const shared_str& M, EHudMixType bMixIn, u8 state, bool disableRandom)
{
	if (HudItemData() && !HudAnimationExist(M.c_str()))
	{
		Msg("! model [%s] has no motion alias defined [%s]", hud_sect.c_str(), M.c_str());
		return 0;
	}

	shared_str snd;
	snd.printf("snd_%s", *M);
	if (m_object->H_Parent() != nullptr && pSettings->line_exist(HudSection(), snd))
	{
		m_sounds.LoadSound(*HudSection(), *snd, "sndByMotion", false);
		PlaySound("sndByMotion", m_object->Position());
	}

	u32 anim_time = PlayHUDMotion_noCB(M.c_str(), bMixIn, disableRandom);
	if (anim_time>0)
	{
		m_bStopAtEndAnimIsRunning	= true;
		m_dwMotionStartTm			= Device.dwTimeGlobal;
		m_dwMotionCurrTm			= m_dwMotionStartTm;
		m_dwMotionEndTm				= m_dwMotionStartTm + anim_time;
		m_startedMotionState		= state;
	}else
		m_bStopAtEndAnimIsRunning	= false;

	return anim_time;
}

bool CHudItem::AddSuffixName(shared_str& anim, const char* suffix, const char* test_suffix)
{
	string128 new_name = {};
	xr_strconcat(new_name, anim.c_str(), suffix, test_suffix);

	if (HudAnimationExist(new_name, !m_disable_random_animations))
	{
		anim = new_name;
		return true;
	}

	return false;
}

u32 CHudItem::PlayHUDMotion_noCB(const shared_str& motion_name, EHudMixType bMixIn, bool disableRandom)
{
	m_current_motion					= motion_name;

	if(bDebug && item().m_pInventory)
	{
		Msg("-[%s] as[%d] [%d]anim_play [%s][%d]",
			HudItemData()?"HUD":"Simulating", 
			item().m_pInventory->GetActiveSlot(), 
			item().object_id(),
			motion_name.c_str(), 
			Device.dwFrame);
	}

	if (HudItemData())
	{
		return HudItemData()->anim_play(motion_name, bMixIn, m_current_motion_def, m_started_rnd_anim_idx, disableRandom);
	}
	else
	{
		m_started_rnd_anim_idx = 0;
		return g_player_hud->motion_length(motion_name, HudSection(), m_current_motion_def);
	}
}

void CHudItem::StopCurrentAnimWithoutCallback()
{
	m_dwMotionStartTm			= 0;
	m_dwMotionEndTm				= 0;
	m_dwMotionCurrTm			= 0;
	m_bStopAtEndAnimIsRunning	= false;
	m_current_motion_def		= nullptr;
}

bool CHudItem::GetHUDmode()
{
	if (m_object && m_object->H_Parent()) {
		CActor* A = m_object->H_Parent()->cast_actor();
		return (A && A->HUDview());
	}
		
	return false;
}

bool CHudItem::GetHUDSoundMode()
{
	if (m_object && m_object->H_Parent()) {
		CActor* A = m_object->H_Parent()->cast_actor();
		return (A && A->HUDview()) || HudItemData();
	} 

	return false;
}

void CHudItem::PlayAnimIdle()
{
	if (TryPlayAnimIdle())
	{
		return;
	}

	PlayHUDMotion(SetCurrentIdleAnimation(), EHudMixType::eMixAll, GetState(), m_disable_random_animations);
}

shared_str CHudItem::SetCurrentIdleAnimation()
{
	shared_str new_name = "anm_idle";
	if (Level().CurrentControlEntity() == nullptr)
		return new_name;

	CActor* pActor = Level().CurrentControlEntity()->cast_actor();

	if (pActor && pActor == object().H_Parent())
	{
		u32 state = pActor->GetMovementState(ACTOR_DEFS::EMovementStates::eReal);

		if (state & ACTOR_DEFS::EMoveCommand::mcAccel && state & ACTOR_DEFS::EMoveCommand::mcCrouch)
		{
			AddSuffixName(new_name, "_crouch_slow");
		}
		else if (state & ACTOR_DEFS::EMoveCommand::mcAccel)
		{
			AddSuffixName(new_name, "_slow");
		}
		else if (state & ACTOR_DEFS::EMoveCommand::mcCrouch)
		{
			AddSuffixName(new_name, "_crouch");
		}
	}

	return new_name;
}

bool CHudItem::TryPlayAnimIdle()
{
	if (MovingAnimAllowedNow())
	{
		if (CActor* pActor = object().H_Parent() != nullptr ? object().H_Parent()->cast_actor() : nullptr)
		{
			const u32 state = pActor->GetMovementState(eReal);
			const bool Sprinting = (state & ACTOR_DEFS::EMoveCommand::mcSprint) != 0 && (!OnClient() || pActor->AnyMove());
			if (Sprinting && GetNextState() == eSprintStart)
			{
				return true;
			}

			if (m_bSwitchSprint != Sprinting && m_eAnimationsFlags.test(EAnimationsFlags::af_sprint_in_out))
			{
				if (!OnClient())
				{
					if (Sprinting)
					{
						return TryStartSprint();
					}
					m_bSwitchSprint = false;
					SwitchState(eSprintEnd);
					return true;
				}

				// The client owns the HUD motion, while the server owns the weapon state.
				if (HudItemData())
				{
					m_bSwitchSprint = Sprinting;
					if (PlaySprintTransition(Sprinting ? eSprintStart : eSprintEnd))
					{
						return true;
					}
				}
			}

			if (Sprinting)
			{
				if (m_eAnimationsFlags.test(EAnimationsFlags::af_sprint))
				{
					PlayAnimIdleSprint();
					return true;
				}
				return false;
			}

			if (state & ACTOR_DEFS::EMoveCommand::mcAnyMove)
			{
				if (state & ACTOR_DEFS::EMoveCommand::mcCrouch && (HudAnimationExist("anm_idle_moving_crouch_slow") || HudAnimationExist("anm_idle_moving_crouch")))
				{
					if (state & ACTOR_DEFS::EMoveCommand::mcAccel && HudAnimationExist("anm_idle_moving_crouch_slow"))
					{
						PlayAnimIdleMovingCrouchSlow();
					}
					else
					{
						PlayAnimIdleMovingCrouch();
					}

					return true;
				}
				else
				{
					if (state & ACTOR_DEFS::EMoveCommand::mcAccel && HudAnimationExist("anm_idle_moving_slow"))
					{
						PlayAnimIdleMovingSlow();
					}
					else if (m_eAnimationsFlags.test(EAnimationsFlags::af_moving))
					{
						PlayAnimIdleMoving();
					}
					else
					{
						return false;
					}

					return true;
				}
			}
		}
	}
	return false;
}

void CHudItem::PlayAnimIdleMoving()
{
	PlayHUDMotion(SetCurrentStateAnimation("anm_idle_moving"), EHudMixType::eMixAll, GetState(), m_disable_random_animations);
}

void CHudItem::PlayAnimIdleMovingSlow()
{
	PlayHUDMotion(SetCurrentStateAnimation("anm_idle_moving_slow"), EHudMixType::eMixAll, GetState());
}

void CHudItem::PlayAnimIdleMovingCrouch()
{
	PlayHUDMotion(SetCurrentStateAnimation("anm_idle_moving_crouch"), EHudMixType::eMixAll, GetState());
}

void CHudItem::PlayAnimIdleMovingCrouchSlow()
{
	PlayHUDMotion(SetCurrentStateAnimation("anm_idle_moving_crouch_slow"), EHudMixType::eMixAll, GetState());
}

void CHudItem::PlayAnimIdleSprint()
{
	PlayHUDMotion(SetCurrentStateAnimation("anm_idle_sprint"), EHudMixType::eMixAll, GetState(), m_disable_random_animations);
}

void CHudItem::PlayAnimDeviceSwitch()
{
	SetPending(true);
	shared_str anim_name;
	shared_str sound_name;

	if (m_eDevicesFlags.test(EDevicesFlags::df_torch))
	{
		anim_name = SetCurrentStateAnimation("anm_switch_device");

		if (m_eSoundsFlags.test(ESoundsFlags::sf_headlamp))
		{
			if (CActor* pActor = m_object->H_Parent() ? m_object->H_Parent()->cast_actor() : nullptr)
			{
				if (CTorch* pTorch = smart_cast<CTorch*>(pActor->inventory().ItemFromSlot(TORCH_SLOT)))
				{
					sound_name = pTorch->IsSwitched() ? "sndHeadlampOff" : "sndHeadlampOn";
				}
			}
		}
		else
		{
			sound_name = "sndSwitchDevice";
		}
	}
	else if (m_eDevicesFlags.test(EDevicesFlags::df_nvg))
	{
		anim_name = SetCurrentStateAnimation("anm_switch_device");

		if (m_eSoundsFlags.test(ESoundsFlags::sf_nv))
		{
			if (CActor* pActor = m_object->H_Parent() ? m_object->H_Parent()->cast_actor() : nullptr)
			{
				if (pActor->GetNightVisionEffector() != nullptr)
				{
					sound_name = pActor->GetNightVisionEffector()->GetStatus() ? "sndNVOff" : "sndNVOn";
				}
			}
		}
		else
		{
			sound_name = "sndSwitchDevice";
		}
	}
	else if (m_eDevicesFlags.test(EDevicesFlags::df_clear_mask))
	{
		anim_name = SetCurrentStateAnimation("anm_gasmask");
		sound_name = "sndGasmask";
	}

	if (g_player_hud->attached_item(0) == nullptr && g_player_hud->attached_item(1) != nullptr || g_player_hud->attached_item(0) != nullptr && g_player_hud->attached_item(0) == HudItemData())
	{
		PlaySound(*sound_name, m_object->Position());
	}

	PlayHUDMotion(anim_name, EHudMixType::eMixAll, eDeviceSwitch);
}

void CHudItem::OnMovementChanged(ACTOR_DEFS::EMoveCommand cmd)
{
	const bool Client = OnClient();
	const u8 State = Client ? GetState() : GetNextState();
	if (State == eIdle)
	{
		if (!m_bStopAtEndAnimIsRunning && (!Client || !IsPending()))
		{
			PlayAnimIdle();
			ResetSubStateTime();
		}
	}
	else if (!Client && m_eAnimationsFlags.test(EAnimationsFlags::af_sprint_in_out) && !IsZoomed() && State != eHiding)
	{
		if ((cmd & ACTOR_DEFS::EMoveCommand::mcSprint) != 0)
		{
			TryStartSprint();
		}
		else if (State == eSprintStart)
		{
			m_bSwitchSprint = false;
			SwitchState(eSprintEnd);
		}
	}
}

bool CHudItem::TryStartSprint()
{
	CHudItem* Partner = nullptr;
	if (HudItemData() && GetHUDmode())
	{
		for (u16 Idx = 0; Idx < 2; ++Idx)
		{
			if (attachable_hud_item* Attached = g_player_hud->attached_item(Idx); Attached && Attached->m_parent_hud_item != this)
			{
				Partner = Attached->m_parent_hud_item;
			}
		}
	}

	CHudItem* PairedDevice = cast_custom_device() ? this : (Partner && Partner->cast_custom_device() ? Partner : nullptr);
	CHudItem* Main = PairedDevice == this ? Partner : this;

	if (!Main && IsPending() || Main && Main->cast_weapon() && Main->GetState() == CWeapon::eFire)
	{
		return false;
	}

	const auto Start = [](CHudItem* Item)
	{
		const u8 NextState = Item->GetNextState();
		if (!Item->m_bSwitchSprint && Item->m_eAnimationsFlags.test(EAnimationsFlags::af_sprint_in_out) && !Item->IsZoomed() && NextState != eHiding && NextState != eHidden && Item->GetState() == NextState)
		{
			Item->m_bSwitchSprint = true;
			Item->SwitchState(eSprintStart);
		}
	};

	if (Main && !Main->m_bSwitchSprint && Main->m_eAnimationsFlags.test(EAnimationsFlags::af_sprint_in_out) && !Main->IsZoomed())
	{
		if (Main->IsPending() || (PairedDevice && PairedDevice->GetNextState() == eShowing))
		{
			return false;
		}

		if (PairedDevice)
		{
			PairedDevice->m_bSwitchSprint = false;
		}
		Start(Main);
	}

	if (PairedDevice && (!Main || Main->m_bSwitchSprint || !Main->m_eAnimationsFlags.test(EAnimationsFlags::af_sprint_in_out)))
	{
		Start(PairedDevice);
	}

	return m_bSwitchSprint;
}

attachable_hud_item* CHudItem::HudItemData()
{
	attachable_hud_item* hi = nullptr;
	if(!g_player_hud)		
		return				hi;

	hi = g_player_hud->attached_item(0);
	if (hi && hi->m_parent_hud_item == this)
		return hi;

	hi = g_player_hud->attached_item(1);
	if (hi && hi->m_parent_hud_item == this)
		return hi;

	return nullptr;
}

float CHudItem::GetHudFov()
{
	return (m_fHudFov ? m_fHudFov : psHUD_FOV_def) * m_fHudFovFactor;
}

void CHudItem::PlaySoundIfExist(const char* alias, const Fvector& position, bool allowOverlap)
{
	HUD_SOUND_ITEM* SndIter = m_sounds.FindSoundItem(alias, false);
	if (SndIter != nullptr)
	{
		m_sounds.PlaySound(SndIter, position, object().H_Root(), GetHUDSoundMode(), false, allowOverlap, u8(-1));
	}
}

void CHudItem::OnMotionMark(u8 state, const motion_marks& mark)
{
	if (state == eDeviceSwitch)
	{
		if (g_player_hud->attached_item(1) != nullptr && g_player_hud->attached_item(1) == HudItemData() && g_player_hud->attached_item(0) != nullptr)
		{
			m_eDevicesFlags.zero();
		}

		if (mark.name == "Right")
		{
			if (m_eDevicesFlags.test(EDevicesFlags::df_nvg))
			{
				if (CActor* pActor = m_object->H_Parent() ? m_object->H_Parent()->cast_actor() : nullptr)
				{
					pActor->StartNVPPE();
				}
			}
		}

		if (mark.name == "Left")
		{
			if (m_eDevicesFlags.test(EDevicesFlags::df_torch))
			{
				if (CActor* pActor = m_object->H_Parent() ? m_object->H_Parent()->cast_actor() : nullptr)
				{
					PIItem item_from_slot = pActor->inventory().ItemFromSlot(TORCH_SLOT);
					if (CTorch* pTorch = item_from_slot != nullptr ? item_from_slot->cast_torch() : nullptr)
					{
						pTorch->Switch();
					}
				}
			}
			else if (m_eDevicesFlags.test(EDevicesFlags::df_nvg))
			{
				if (CActor* pActor = m_object->H_Parent() ? m_object->H_Parent()->cast_actor() : nullptr)
				{
					if (pActor->GetNightVisionEffector() != nullptr)
					{
						pActor->GetNightVisionEffector()->SwitchNightVision();
					}
				}
			}
			else if (m_eDevicesFlags.test(EDevicesFlags::df_clear_mask))
			{
				if (CActor* pActor = m_object->H_Parent() ? m_object->H_Parent()->cast_actor() : nullptr)
				{
					pActor->ClearMaskCB();
				}
			}

			m_eDevicesFlags.zero();
		}
	}

	if (state == ePrepareDetector && mark.name == "Left")
	{
		if (CActor* pActor = m_object && m_object->H_Parent() ? m_object->H_Parent()->cast_actor() : nullptr)
		{
			if (CCustomDevice* dev = pActor->GetDevice(true))
			{
				dev->SwitchState(eShowing);
				dev->TurnDetectorInternal(true);
			}
		}
	}

	if (mark.name == "mm_unpend")
	{
		SetPending(false);
	}
}

bool CHudItem::SoundExist(const char* section, const char* sound_name)
{
	if (!pSettings->line_exist(section, sound_name))
	{
		return false;
	}

	const char* str = pSettings->r_string(section, sound_name);
	if (str == nullptr || xr_strlen(str) == 0)
	{
		return false;
	}

	return true;
}

bool CHudItem::CanStartAction(CActor* pActor)
{
	if (pActor == nullptr)
	{
		return true;
	}

	if (CCustomDevice* pDevice = pActor->GetDevice())
	{
		u8 state = pDevice->GetNextState();
		if (state != CCustomDevice::eIdle && state != CCustomDevice::EDeviceStates::eHandAimStart && state != CCustomDevice::EDeviceStates::eHandAimEnd && !pDevice->IsHidden() || pDevice->NeedActivation())
		{
			return false;
		}
	}

	const static bool isDelayedWeaponActions = EngineExternal()[EEngineExternalGame::EnableDelayedWeaponActions];

	if (!isDelayedWeaponActions)
	{
		return true;
	}

	if (pActor->GetMovementState(ACTOR_DEFS::EMovementStates::eReal) & ACTOR_DEFS::EMoveCommand::mcSprint || m_bSwitchSprint)
	{
		return false;
	}

	if (IsPending())
	{
		return false;
	}

	return true;
}

bool CHudItem::SetKeyRepeatFlag(u32 kfACTTYPE)
{
	CActor* pActor = object().H_Parent() != nullptr ? object().H_Parent()->cast_actor() : nullptr;
	if (pActor == nullptr)
	{
		return true;
	}

	bool result = CanStartAction(pActor);
	if (!result)
	{
		CCustomDevice* pDevice = pActor->GetDevice();

		const static bool isDelayedWeaponActions = EngineExternal()[EEngineExternalGame::EnableDelayedWeaponActions];

		if ((isDelayedWeaponActions || m_eAnimationsFlags.test(EAnimationsFlags::af_aim_in_out) && (kfACTTYPE & kfUNZOOM) != 0) && (Actor()->GetMovementState(eReal) & ACTOR_DEFS::EMoveCommand::mcSprint || m_bSwitchSprint)
		|| pDevice != nullptr && (pDevice->GetState() != CCustomDevice::eIdle && pDevice->GetState() != CCustomDevice::EDeviceStates::eHandAimStart && pDevice->GetState() != CCustomDevice::EDeviceStates::eHandAimEnd
		&& !pDevice->IsHidden() || pDevice->NeedActivation()) && ((kfACTTYPE & kfRELOAD) != 0 || (kfACTTYPE & kfNEXTAMMO) != 0))
		{
			Actor()->SetActorKeyRepeatFlag((ACTOR_DEFS::EActorKeyflags)kfACTTYPE, true);
		}
	}

	return result;
}

void CHudItem::PlayBonePartAnim(const shared_str& anim, bool bMixIn)
{
	if (attachable_hud_item* hid = HudItemData())
	{
		hid->anim_play_bonepart(anim, bMixIn);
	}
}

bool CHudItem::NeedMovementBlend() const
{
	if (UseBlendMovement())
	{
		return true;
	}

	const CHUDState::EHudStates state = static_cast<CHUDState::EHudStates>(GetState());

	return state != CHUDState::EHudStates::eIdle && state != CHUDState::EHudStates::eSprintStart && state != CHUDState::EHudStates::eSprintEnd;
}

THudLightTorch* CHudItem::GetHudLight()
{
	return m_object->GetComponent<THudLightTorch>();
}

script_layer* CHudItem::PlayBlendAnm(const shared_str& name, float speed, float power, Fvector2 blend_factors, bool looped, bool mix, bool restart, u8 part, u8 item, u8 state)
{
	return g_player_hud->PlayBlendAnm(name, speed, power, blend_factors, looped, mix, restart, part, item, state);
}

void CHudItem::StopBlendAnm(const shared_str& name, bool Force) { g_player_hud->StopBlendAnm(name, Force); }

void CHudItem::StopAllBlendAnms(bool Force, u8 part) { g_player_hud->StopAllBlendAnms(Force); }

bool CHudItem::IsBlendAnmActive(const shared_str& name) { return g_player_hud->IsBlendAnmActive(name); }

bool CHudItem::render_item_3d_ui_query()
{
	return HudItemData() && GetHUDmode() && ScriptWindow;
}

void CHudItem::render_item_3d_ui()
{
	if (render_item_3d_ui_query() && ScriptWindow)
	{
		Fmatrix LM = Fidentity;

		attachable_hud_item* hid = HudItemData();
		IKinematics* kin = hid->m_model;

		u16 BoneID = kin->LL_BoneID(ScriptUIBone);

		R_ASSERT2(BoneID != BI_NONE, "Invalid Script UI Bone");

		LM.mul(hid->m_item_transform, kin->LL_GetTransform(BoneID)).mulB_43(ScriptUIMatrix);

		IUIRender::ePointType bk = UI().m_currentPointType;

		UI().m_currentPointType = IUIRender::pttLIT;

		UIRender->CacheSetXformWorld(LM);
		UIRender->CacheSetCullMode(ERHI_CULLMODE::NONE);

		ScriptWindow->Draw();

		UI().m_currentPointType = bk;
	}

	UIRender->CacheSetCullMode(ERHI_CULLMODE::BACK);
}