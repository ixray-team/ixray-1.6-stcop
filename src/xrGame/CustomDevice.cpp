#include "StdAfx.h"
#include "CustomDevice.h"
#include "Inventory.h"
#include "InventoryWeaponSlotLayout.h"
#include "Actor.h"
#include "player_hud.h"
#include "Weapon.h"
#include "Missile.h"
#include "Vehicles/Car/Car.h"
#include "Flashlight.h"

CCustomDevice::~CCustomDevice()
{
	if (m_mount_car != nullptr)
	{
		CCar* Car = m_mount_car;
		m_mount_car = nullptr;
		Car->ForgetDetectorMount();
	}

	if (CarHudItem != nullptr)
	{
		// The pooled HUD item may already be gone with the level, so only touch
		// it while the player HUD still exists. Clearing the owner keeps the
		// pooled item from pointing at a destroyed device until it is reused.
		if (g_player_hud != nullptr)
		{
			CarHudItem->m_parent_hud_item = nullptr;
		}

		CarHudItem = nullptr;
	}

	TurnDetectorInternal(false);
}

void CCustomDevice::UpdateXForm()
{
	CInventoryItem::UpdateXForm();
}

void CCustomDevice::LoadSounds(const char* section)
{
	inherited::LoadSounds(section);

	m_sounds.LoadSound(section, "snd_draw", "sndShow");
	m_sounds.LoadSound(section, "snd_holster", "sndHide");
}

bool CCustomDevice::net_Spawn(CSE_Abstract* DC)
{
	TurnDetectorInternal(false);
	return inherited::net_Spawn(DC);
}

bool CCustomDevice::CheckCompatibilityInt(CHudItem* itm, u16* slot_to_activate)
{
	if (itm == nullptr)
	{
		return true;
	}

	CInventoryItem& iitm = itm->item();
	u32 slot = iitm.BaseSlot();
	bool bres = (IsSidearmPhysicalSlot(slot) || slot == KNIFE_SLOT || slot == BOLT_SLOT);

	if (!bres && slot_to_activate)
	{
		*slot_to_activate = NO_ACTIVE_SLOT;

		if (m_pInventory->ItemFromSlot(BOLT_SLOT))
		{
			*slot_to_activate = BOLT_SLOT;
		}
		else if (m_pInventory->ItemFromSlot(INV_SLOT_3) && m_pInventory->ItemFromSlot(INV_SLOT_3)->BaseSlot() != INV_SLOT_3)
		{
			*slot_to_activate = INV_SLOT_3;
		}
		else if (m_pInventory->ItemFromSlot(INV_SLOT_2) && m_pInventory->ItemFromSlot(INV_SLOT_2)->BaseSlot() != INV_SLOT_3)
		{
			*slot_to_activate = INV_SLOT_2;
		}
		else if (m_pInventory->ItemFromSlot(PISTOL_SLOT_NEW))
		{
			*slot_to_activate = PISTOL_SLOT_NEW;
		}
		else if (m_pInventory->ItemFromSlot(KNIFE_SLOT))
		{
			*slot_to_activate = KNIFE_SLOT;
		}

		if (*slot_to_activate != NO_ACTIVE_SLOT)
		{
			bres = true;
		}
	}

	if (!bres && itm->GetState() != CHUDState::eShowing && itm->IsPending())
	{
		bres = false;
	}

	if (bres)
	{
		if (CWeapon* W = itm->cast_weapon())
		{
			const u8 WState = W->GetNextState();
			bres = WState != CHUDState::eBore && WState != CWeapon::eReload && WState != CWeapon::eSwitch && WState != CWeapon::eSwitchMode && !W->IsZoomed();
		}

		if (CMissile* M = itm->cast_missile())
		{
			bres = M->GetNextState() < CMissile::EMissileStates::eThrowStart;
		}
	}
	return bres;
}

bool CCustomDevice::CheckCompatibility(CHudItem* itm)
{
	// A detector mounted in a car is not a hand-held item: drawing a personal
	// weapon or reloading must not hide it.
	if (IsCarMounted())
	{
		return true;
	}

	if (!inherited::CheckCompatibility(itm))
	{
		return false;
	}

	if (!CheckCompatibilityInt(itm, nullptr))
	{
		HideDetector(true, true);
		return false;
	}

	return true;
}

void CCustomDevice::HideAndSetCallback(detector_fn_t fn)
{
	m_bNeedActivation = false;
	m_bFastAnimMode = true;
	SwitchState(eHiding);

	hide_callback = fn;
}

void CCustomDevice::HideDetector(bool bFastMode, bool force)
{
	// A car-mounted detector works without the first-person HUD. Other HUD
	// actions (PDA, animators, weapon switches) must not dismount it; removal
	// uses the detector key or leaving the seat.
	if (IsCarMounted())
	{
		return;
	}

	if (force)
	{
		m_bNeedActivation = false;
		if (GetNextState() != eHiding)
		{
			m_bFastAnimMode = bFastMode;
			SwitchState(eHiding);
		}
		return;
	}

	const CHUDState::EHudStates CurrentState = (CHUDState::EHudStates)GetState();
	const bool bClimb = Actor()->GetMovementState(eReal) & ACTOR_DEFS::EMoveCommand::mcClimb;

	if (bClimb && CurrentState == CHUDState::EHudStates::eShowing)
	{
		StopCurrentAnimWithoutCallback();
		SetState(eIdle);
		ToggleDetector(bFastMode);
	}
	else
	{
		ToggleDetector(bFastMode);
	}
}

void CCustomDevice::ShowDetector(bool bFastMode)
{
	CActor* actor = Actor();
	if (actor != nullptr && actor->Holder() != nullptr && H_Parent() == actor)
	{
		return;
	}

	if (GetState() == eHidden)
	{
		ToggleDetector(bFastMode);
	}
}

void CCustomDevice::ToggleDetector(bool bFastMode, bool switching)
{
	m_bNeedActivation = false;
	m_bFastAnimMode = bFastMode;

	if (GetState() == eHidden)
	{
		if (smart_cast<CFlashlight*>(this) != nullptr)
		{
			CActor* Owner = smart_cast<CActor*>(H_Parent());
			if (Owner != nullptr && smart_cast<CCar*>(Owner->Holder()) != nullptr)
			{
				return;
			}
		}
		PIItem iitem = m_pInventory->ActiveItem();
		CHudItem* itm = (iitem) ? iitem->cast_hud_item() : nullptr;
		u16 slot_to_activate = NO_ACTIVE_SLOT;
		if (!HudSection().size())
		{
			return;
		}

		if (CheckCompatibilityInt(itm, &slot_to_activate))
		{
			if (slot_to_activate != NO_ACTIVE_SLOT)
			{
				if (OnServer())
				{
					// Пытаемся достать допустимый предмет: нож, оружие или тп
					// при этом будет спрятано текущее оружие
					m_pInventory->Activate(slot_to_activate);
				}
				else
				{
					if (H_Parent() && H_Parent() == Level().CurrentViewEntity())
					{
						NET_Packet P;
						CGameObject::u_EventGen(P, GEG_PLAYER_ACTIVATE_SLOT, H_Parent()->ID());
						P.w_u16(slot_to_activate);
						CGameObject::u_EventSend(P);
					}
				}
				m_pInventory->Activate(slot_to_activate);
				m_bNeedActivation = true;

				if (PIItem PItemFromSlot = m_pInventory->ItemFromSlot(slot_to_activate))
				{
					if (PItemFromSlot->cast_hud_item())
					{
						PItemFromSlot->cast_hud_item()->bDisablePrepareAnimation = true;
					}
				}
			}
			else
			{
				if (itm != nullptr && !itm->bDisablePrepareAnimation && itm->m_eAnimationsFlags.test(EAnimationsFlags::af_prepare_detector))
				{
					if (itm->GetState() == CHUDState::eIdle || !itm->IsPending())
					{
						itm->SwitchState(CHUDState::ePrepareDetector);
					}
				}
				else
				{
					SwitchState(eShowing);
					TurnDetectorInternal(true);

					if (itm != nullptr && itm->bDisablePrepareAnimation)
					{
						itm->bDisablePrepareAnimation = false;
					}
				}
			}
		}
	}
	else if (GetState() != eHiding && GetState() != eShowing && !m_bIsZoomed)
	{
		SwitchState(eHiding);
	}
}

void CCustomDevice::SwitchState(u8 S)
{
	if (IsGameTypeSingle() || OnServer())
	{
		inherited::SwitchState(S);
		return;
	}

	if (!IsGameTypeSingle() && OnClient())
	{
		SetNextState(S);
		OnStateSwitch(S);

		switch (S)
		{
		case eHidden:
			if (hide_callback)
			{
				hide_callback();
			}
			ClearCallback();
			break;
		case eShowing:
		case eIdle:
			ClearCallback();
			break;
		default:
			break;
		}
	}
}

void CCustomDevice::ShowingCallback(CBlend* B)
{
	CObject* control_entity = Level().CurrentControlEntity();
	CActor* actor = control_entity != nullptr ? control_entity->cast_actor() : nullptr;

	ToggleDetector(g_player_hud->attached_item(0) != nullptr || actor != nullptr && actor->inventory().GetNextActiveSlot() != NO_ACTIVE_SLOT, true);
	g_player_hud->ResetBlockedPartID();
	g_player_hud->OnMovementChanged(ACTOR_DEFS::EMoveCommand(actor != nullptr ? actor->mstate_real | mcAnyMove : mcAnyMove));
	g_player_hud->RestoreHandBlends("right_hand");
}

void CCustomDevice::switch_device()
{
	CObject* control_entity = Level().CurrentControlEntity();
	CActor* actor = control_entity != nullptr ? control_entity->cast_actor() : nullptr;
	if (actor != nullptr && actor->Holder() != nullptr && H_Parent() == actor)
	{
		return;
	}
	if (actor != nullptr && actor->HudAnimator() != nullptr && actor->HudAnimator()->IsAnyAnimatorActive())
	{
		return;
	}

	// SoC case
	if (!hud_sect.size())
	{
		return;
	}

	const u8 NextState = GetNextState();

	if (NextState >= eHandThrowStart && NextState <= eHandThrowEnd)
	{
		return;
	}

	if (NextState == eShowing || NextState == eSprintStart || NextState == eSprintEnd)
	{
		return;
	}

	PIItem active_item = m_pInventory->ActiveItem();
	CHudItem* hud_item = active_item ? active_item->cast_hud_item() : nullptr;

	bool need_fx = active_item == nullptr || active_item->cast_hud_item() == nullptr || !active_item->cast_hud_item()->m_eAnimationsFlags.test(af_prepare_detector);

	if (GetState() == eHidden && g_player_hud->attached_item(0) && need_fx && active_item && IsSidearmPhysicalSlot(active_item->BaseSlot()))
	{
		if (g_player_hud->animator_play(g_player_hud->check_anim("anm_hide", 0) ? "anm_hide" : "anm_hide_0", 0, 1, true, 1.5f, 0, false, true, [](CBlend* B) {static_cast<CCustomDevice*>(B->CallbackParam)->ShowingCallback(B); }, this, 0))
			g_player_hud->animator_fx_play(g_player_hud->check_anim("anm_hide", 0) ? "anm_hide" : "anm_hide_0", 0, 2, 0, 3.f, 1.f, 1.f, 0.5f);
	}
	else
	{
		ToggleDetector(g_player_hud->attached_item(0) != nullptr || actor != nullptr && actor->inventory().GetNextActiveSlot() != NO_ACTIVE_SLOT, true);
	}
}

bool CCustomDevice::need_renderable()
{
	// The car renders the detector model in the world; the HUD must not draw a
	// second copy.
	if (IsCarMounted())
	{
		return false;
	}

	return m_pInventory && (!m_pInventory->ActiveItem() || (m_pInventory->ActiveItem() && m_pInventory->ActiveItem()->cast_hud_item() && m_pInventory->ActiveItem()->cast_hud_item()->need_renderable()));
}

void CCustomDevice::OnStateSwitch(u8 S)
{
	const bool AfterThrow = GetState() == eHandThrowEnd;
	inherited::OnStateSwitch(S);

	switch (S)
	{
	case eShowing:
	{
		g_player_hud->attach_item(this);
		m_sounds.PlaySound("sndShow", Fvector().set(0, 0, 0), this, true, false);
		PlayHUDMotion(m_bFastAnimMode ? "anm_show_fast" : "anm_show", EHudMixType::eNoMix, S);
		SetPending(true);
	}break;
	case eHiding:
	{
		m_sounds.PlaySound("sndHide", Fvector().set(0, 0, 0), this, true, false);
		PlayHUDMotion(m_bFastAnimMode ? "anm_hide_fast" : "anm_hide", EHudMixType::eMixAll, S);
		SetPending(true);
		PlayWpnFinishDetector();
	}break;
	case eIdle:
	{
		SetPending(AfterThrow);
		PlayAnimIdle();
		SetPending(false);
	}break;
	case eHandDraw:
	{
		SetPending(true);
		PlayHUDMotion("anm_hand_draw", EHudMixType::eMixAll, eHandDraw);
		break;
	}
	case eHandHide:
	{
		SetPending(true);
		PlayHUDMotion("anm_hand_hide", EHudMixType::eMixAll, eHandHide);
		break;
	}
	case eHandThrowStart:
	{
		SetPending(true);
		PlayHUDMotion("anm_hand_throw_start", EHudMixType::eMixAll, eHandThrowStart);
		break;
	}
	case eHandThrowIdle:
	{
		SetPending(true);
		PlayHUDMotion("anm_hand_throw_idle", EHudMixType::eMixAll, eHandThrowIdle);
		break;
	}
	case eHandThrowEnd:
	{
		SetPending(true);
		PlayHUDMotion("anm_hand_throw_end", EHudMixType::eMixAll, eHandThrowEnd);
		break;
	}
	case eHandKick1:
	{
		SetPending(true);
		PlayHUDMotion("anm_kick", EHudMixType::eMixAll, eHandKick1);
		break;
	}
	case eHandKick2:
	{
		SetPending(true);
		PlayHUDMotion("anm_kick2", EHudMixType::eMixAll, eHandKick2);
		break;
	}
	case eHandLam:
	{
		SetPending(true);
		PlayHUDMotion("anm_lam", EHudMixType::eMixAll, eHandLam);
		break;
	}
	case eHandAimStart:
	{
		SetPending(true);
		PlayHUDMotion("anm_idle_aim_start", EHudMixType::eMixAll, eHandAimStart);
		break;
	}
	case eHandAimEnd:
	{
		SetPending(true);
		PlayHUDMotion("anm_idle_aim_end", EHudMixType::eMixAll, eHandAimEnd);
		break;
	}
	case eHandShoot:
	{
		SetPending(true);
		if (m_bIsZoomed)
		{
			PlayHUDMotion("anm_hand_shoot_aim", EHudMixType::eMixAll, eHandShoot);
		}
		else
		{
			PlayHUDMotion("anm_hand_shoot", EHudMixType::eMixAll, eHandShoot);
		}
		break;
	}
	case eHandDry:
	{
		SetPending(true);
		if (m_bIsZoomed)
		{
			PlayHUDMotion("anm_hand_dry_aim", EHudMixType::eMixAll, eHandDry);
		}
		else
		{
			PlayHUDMotion("anm_hand_dry", EHudMixType::eMixAll, eHandDry);
		}
		break;
	}
	case eHandJammed:
	{
		SetPending(true);
		if (m_bIsZoomed)
		{
			PlayHUDMotion(HudAnimationExist("anm_hand_jammed_aim") ? "anm_hand_jammed_aim" : "anm_hand_dry_aim", EHudMixType::eMixAll, eHandJammed);
		}
		else
		{
			PlayHUDMotion(HudAnimationExist("anm_hand_jammed") ? "anm_hand_jammed" : "anm_hand_dry", EHudMixType::eMixAll, eHandJammed);
		}
		break;
	}
	case eHandLightMisfire:
	{
		SetPending(true);
		if (m_bIsZoomed)
		{
			PlayHUDMotion("anm_hand_lightmisfire_aim", EHudMixType::eMixAll, eHandLightMisfire);
		}
		else
		{
			PlayHUDMotion("anm_hand_lightmisfire", EHudMixType::eMixAll, eHandLightMisfire);
		}
		break;
	}
	case eHandFiremode:
	{
		SetPending(true);
		if (m_bIsZoomed)
		{
			PlayHUDMotion("anm_hand_firemode_aim", EHudMixType::eMixAll, eHandFiremode);
		}
		else
		{
			PlayHUDMotion("anm_hand_firemode", EHudMixType::eMixAll, eHandFiremode);
		}
		break;
	}
	}
}

void CCustomDevice::PlayWpnFinishDetector()
{
	if (!m_pInventory)
	{
		return;
	}

	if (m_pInventory->GetNextActiveSlot() == NO_ACTIVE_SLOT)
	{
		return;
	}

	PIItem iitem = m_pInventory->ActiveItem();
	CHudItem* itm = (iitem) ? iitem->cast_hud_item() : nullptr;
	if (itm != nullptr && !itm->IsPending() && itm->m_eAnimationsFlags.test(af_finish_detector))
	{
		itm->SwitchState(CHUDState::eFinishDetector);
	}
}

shared_str CCustomDevice::SetCurrentAimAnimation()
{
	shared_str anim = "anm_idle_aim";

	if (CActor* actor = H_Parent()->cast_actor())
	{
		u32 state = actor->GetMovementState(ACTOR_DEFS::EMovementStates::eReal);
		if (state & ACTOR_DEFS::EMoveCommand::mcAnyMove)
		{
			AddSuffixName(anim, "_moving");

			if (state & ACTOR_DEFS::EMoveCommand::mcFwd)
			{
				AddSuffixName(anim, "_moving", "_forward");
			}
			else if (state & ACTOR_DEFS::EMoveCommand::mcBack)
			{
				AddSuffixName(anim, "_moving", "_back");
			}
			else if (state & ACTOR_DEFS::EMoveCommand::mcLStrafe)
			{
				AddSuffixName(anim, "_moving", "_left");
			}
			else if (state & ACTOR_DEFS::EMoveCommand::mcRStrafe)
			{
				AddSuffixName(anim, "_moving", "_right");
			}
		}
	}

	return anim;
}

void CCustomDevice::PlayAnimIdle()
{
	// A mounted detector has no hand motions and no movement blend. Start it in
	// its open idle pose directly: the draw animation belongs to the hands and
	// would leave the model half-open on the dashboard.
	if (IsCarMounted())
	{
		PlayHUDMotion("anm_idle", EHudMixType::eMixAll, eIdle);
		return;
	}

	if (m_bIsZoomed)
	{
		PlayHUDMotion(SetCurrentAimAnimation(), EHudMixType::eMixAll, eIdle);
	}
	else
	{
		if (TryPlayAnimIdle())
		{
			return;
		}

		PlayHUDMotion("anm_idle", EHudMixType::eMixAll, eIdle);
	}
}

void CCustomDevice::OnAnimationEnd(u8 state)
{
	inherited::OnAnimationEnd(state);
	switch (state)
	{
	case eShowing:
	case eHandDraw:
	case eHandHide:
	case eHandThrowEnd:
	case eHandKick1:
	case eHandKick2:
	case eHandLam:
	case eHandAimStart:
	case eHandAimEnd:
	case eHandDry:
	case eHandShoot:
	case eHandJammed:
	case eHandLightMisfire:
	case eHandFiremode:
	{
		SwitchState(eIdle);
	} break;
	case eHiding:
	{
		SwitchState(eHidden);
		TurnDetectorInternal(false);
		g_player_hud->detach_item(this);
		m_bIsZoomed = false;
	} break;
	case eHandThrowStart:
	{
		SwitchState(eHandThrowIdle);
		break;
	}
	}
}

bool CCustomDevice::NeedBlockSprint() const
{
	return false;//GetState() == eSprintEnd;
}

bool CCustomDevice::CanDrawHand() const
{
	return m_eAnimationsFlags.test(EAnimationsFlags::af_det_hand_draw) && (GetState() == eIdle || GetState() == eHandHide || GetState() == eSprintStart || GetState() == eSprintEnd);
}

bool CCustomDevice::CanHideHand() const
{
	return m_eAnimationsFlags.test(EAnimationsFlags::af_det_hand_hide) && (GetState() == eIdle || GetState() == eHandDraw || GetState() == eSprintStart || GetState() == eSprintEnd);
}

bool CCustomDevice::CanThrowHand() const
{
	bool has_anims = m_eAnimationsFlags.test(EAnimationsFlags::af_det_hand_throw_start) && m_eAnimationsFlags.test(EAnimationsFlags::af_det_hand_throw_idle) && m_eAnimationsFlags.test(EAnimationsFlags::af_det_hand_throw_end);
	return has_anims && GetState() != eHidden && GetState() != eShowing && GetState() != eHiding;
}

bool CCustomDevice::CanKick() const
{
	return m_eAnimationsFlags.test(EAnimationsFlags::af_det_hand_kick) &&
		(GetState() == eIdle || GetState() == eHandKick1 || GetState() == eHandKick2 || GetState() == eShowing || GetState() == eSprintEnd || GetState() == eSprintStart || GetState() == eHandDraw || GetState() == eHandHide);
}

bool CCustomDevice::CanLam() const
{
	return m_eAnimationsFlags.test(EAnimationsFlags::af_det_hand_lam) &&
		(GetState() == eIdle || GetState() == eHandLam || GetState() == eShowing || GetState() == eSprintEnd || GetState() == eSprintStart || GetState() == eHandDraw || GetState() == eHandHide);
}

bool CCustomDevice::CanFiremode() const
{
	return m_eAnimationsFlags.test(EAnimationsFlags::af_det_hand_firemode) &&
		(GetState() == eIdle || GetState() == eHandFiremode || GetState() == eShowing || GetState() == eSprintEnd || GetState() == eSprintStart || GetState() == eHandDraw || GetState() == eHandHide);
}

bool CCustomDevice::CanShooting(bool dry) const
{
	return (dry && m_eAnimationsFlags.test(EAnimationsFlags::af_det_hand_dry) || m_eAnimationsFlags.test(EAnimationsFlags::af_det_hand_shoot)) && GetState() != eHidden && GetState() != eHiding
			&& GetState() != eHandAimStart && GetState() != eHandAimEnd && GetState() != eShowing;
}

bool CCustomDevice::CanJammed() const
{
	return m_eAnimationsFlags.test(EAnimationsFlags::af_det_hand_jammed) && GetState() != eHidden && GetState() != eHiding && GetState() != eHandAimStart && GetState() != eHandAimEnd;
}

bool CCustomDevice::CanLightMisfire() const
{
	return m_eAnimationsFlags.test(EAnimationsFlags::af_det_hand_lightmis) && GetState() != eHidden && GetState() != eHiding && GetState() != eHandAimStart && GetState() != eHandAimEnd;
}

void CCustomDevice::shedule_Update(u32 dt)
{
	PROF_EVENT(__FUNCTION__)

	inherited::shedule_Update(dt);

	if (!IsWorking())
	{
		return;
	}

	Position().set(H_Parent()->Position());

	Fvector P;
	P.set(H_Parent()->Position());
}

bool CCustomDevice::IsWorking()
{
	return m_bWorking && H_Parent() && H_Parent() == Level().CurrentViewEntity();
}

void CCustomDevice::UpdateHudAdditonal(Fmatrix& trans)
{
	// No hand inertia for a device that is bolted to the car.
	if (IsCarMounted())
	{
		return;
	}

	if (m_pInventory)
	{
		PIItem active_item = m_pInventory->ActiveItem();
		if (CWeapon* pWeap = active_item != nullptr ? active_item->cast_weapon() : nullptr)
		{
			if (pWeap->IsZoomed())
			{
				return;
			}
		}
	}

	CHudItem::UpdateHudAdditonal(trans);
}

void CCustomDevice::UpdateVisibility()
{
	//check visibility

	if (!m_pInventory)
	{
		return;
	}

	if (!Actor())
	{
		return;
	}

	if (IsCarMounted())
	{
		return;
	}

	if (m_bNeedActivation)
	{
		CActor* actor = Level().CurrentControlEntity()->cast_actor();
		if (actor && actor->HudAnimator() != nullptr && actor->HudAnimator()->IsAnyAnimatorActive())
		{
			m_bNeedActivation = false;
			return;
		}
	}

	if ((g_player_hud->attached_item(0) == nullptr || g_player_hud->attached_item(0)->m_parent_hud_item->cast_missile() == nullptr) && GetState() >= EDeviceStates::eHandThrowStart && GetState() <= EDeviceStates::eHandThrowEnd)
	{
		SwitchState(eIdle);
	}

	attachable_hud_item* i0 = g_player_hud->attached_item(0);
	CHudItem* parent_hud_item = i0 != nullptr ? i0->m_parent_hud_item : nullptr;

	if (parent_hud_item != nullptr && HudItemData() != nullptr)
	{
		bool bClimborTalking = ((Actor()->GetMovementState(eReal) & mcClimb) != 0 || Actor()->IsTalking());
		if (bClimborTalking)
		{
			HideDetector(true);
			m_bNeedActivation = true;
		}
		else
		{
			if (CWeapon* wpn = parent_hud_item != nullptr ? parent_hud_item->cast_weapon() : nullptr)
			{
				const u8 WState = wpn->GetNextState();
				const bool WpnIsEmpty = wpn->GetAmmoElapsed() + wpn->GetAmmoChamberElapsed() == 0;

				if (wpn->IsZoomed() && !m_eAnimationsFlags.test(EAnimationsFlags::af_aim_in_out) || WState == CWeapon::eReload || WState == CWeapon::eSwitch || WState == CWeapon::eSwitchMode && WpnIsEmpty)
				{
					HideDetector(true);
					m_bNeedActivation = true;
				}
			}
		}
	}
	else if (m_bNeedActivation)
	{
		bool bClimborTalking = ((Actor()->GetMovementState(eReal) & mcClimb) != 0 || Actor()->IsTalking());
		if (!bClimborTalking)
		{
			bool bChecked = parent_hud_item == nullptr || CheckCompatibilityInt(parent_hud_item, 0);

			if (bChecked)
			{
				ShowDetector(true);
			}
		}
	}
}

extern u32 hud_adj_mode;

void CCustomDevice::UpdateCL()
{
	PROF_EVENT(__FUNCTION__)

	inherited::UpdateCL();

	if (H_Parent() != Level().CurrentEntity())
	{
		return;
	}

	enable(!IsHidden());

	/* TODO: Drombeys to Rawlik: Let's redo it in the gunslinger branch
	if (HudAnimationExist("anm_bore") && AllowBore())
	{
		CActor* pActor = smart_cast<CActor*>(H_Parent());
		if (pActor && !pActor->AnyMove())
		{
			if (hud_adj_mode == 0 && GetState() == eIdle && (Device.dwTimeGlobal - m_dw_curr_substate_time > 20000))
			{
				SwitchState(eBore);
				ResetSubStateTime();
			}
		}
	}
	*/

	UpdateVisibility();

	if (!IsWorking())
	{
		return;
	}

	UpdateWork();
}

bool CCustomDevice::can_be_attached() const
{
	// A car-mounted device lives in its own world HUD item. Attaching it to a
	// hand slot would start the draw/idle hand animation over the held weapon.
	if (IsCarMounted())
	{
		return false;
	}

	CObject* h_parent = const_cast<CObject*>(H_Parent());
	if (h_parent != nullptr && h_parent->cast_actor() != nullptr && m_pInventory)
	{
		return m_pInventory->InSlot(this) && !IsHidden();
	}

	return inherited::can_be_attached();
}

void CCustomDevice::OnH_B_Independent(bool just_before_destroy)
{
	if (IsCarMounted())
	{
		UnmountFromCar(true);
	}

	inherited::OnH_B_Independent(just_before_destroy);
	SwitchState(eHidden);
	m_bIsZoomed = false;
}

void CCustomDevice::OnMoveToRuck(const SInvItemPlace& prev)
{
	if (IsCarMounted())
	{
		UnmountFromCar(true);
	}

	inherited::OnMoveToRuck(prev);

	if (prev.type == eItemPlaceSlot)
	{
		SwitchState(eHidden);
		g_player_hud->detach_item(this);
		m_bNeedActivation = false;
		m_bIsZoomed = false;
	}

	TurnDetectorInternal(false);
	StopCurrentAnimWithoutCallback();
}

void CCustomDevice::TurnDetectorInternal(bool b)
{
	m_bWorking = b;
}

void CCustomDevice::SwitchZoom(bool status)
{
	if (!m_eAnimationsFlags.test(EAnimationsFlags::af_aim_in_out))
	{
		return;
	}

	if (!status)
	{
		if (m_bIsZoomed)
		{
			StopCurrentAnimWithoutCallback();
			m_bIsZoomed = false;
			SwitchState(eHandAimEnd);
		}
	}
	else
	{
		if (!m_bIsZoomed)
		{
			StopCurrentAnimWithoutCallback();
			m_bIsZoomed = true;
			SwitchState(eHandAimStart);
		}
	}
}

bool CCustomDevice::MountInCar(CCar* Car)
{
	if (Car == nullptr || m_mount_car != nullptr || !Car->HasDetectorMount() || !HudSection().size() || smart_cast<CFlashlight*>(this) != nullptr)
	{
		return false;
	}

	// The seated actor has no hand animation for this transition, so leave the
	// first-person HUD immediately.
	if (GetState() != eHidden)
	{
		StopCurrentAnimWithoutCallback();

		SetState(eHidden);
		SetNextState(eHidden);
		SetPending(false);
		m_bIsZoomed = false;
	}

	if (g_player_hud != nullptr)
	{
		// Safe when the device is not in a hand slot. It must run before the
		// mount flag is set, otherwise HudItemData() already points at the car.
		g_player_hud->detach_item(this);
	}

	if (g_player_hud != nullptr)
	{
		// Do not attach to the hand slots: that would run the hand draw/idle
		// animation and disable the left-hand weapon IK. A detector bolted to
		// the car only needs a world-space model and its own panel.
		CarHudItem = g_player_hud->create_hud_item(HudSection());
		if (CarHudItem != nullptr)
		{
			CarHudItem->m_parent_hud_item = this;
		}
	}

	if (CarHudItem == nullptr || CarHudItem->m_model == nullptr)
	{
		if (CarHudItem != nullptr)
		{
			CarHudItem->m_parent_hud_item = nullptr;
			CarHudItem = nullptr;
		}

		return false;
	}

	m_mount_car = Car;
	SetCarMountTransform(Car->CalcDetectorWorld());

	on_a_hud_attach();
	SwitchState(eIdle);
	TurnDetectorInternal(true);
	m_sounds.PlaySound("sndShow", Fvector().set(0.f, 0.f, 0.f), this, true, false);
	return true;
}

void CCustomDevice::UnmountFromCar(bool Silent)
{
	CCar* Car = m_mount_car;
	if (Car == nullptr)
	{
		return;
	}

	TurnDetectorInternal(false);
	StopCurrentAnimWithoutCallback();

	// Release the world HUD item before the mount flags go away: the item reads
	// UsesWorldHudModel() while it is being detached.
	if (CarHudItem != nullptr)
	{
		on_b_hud_detach();
		CarHudItem->m_parent_hud_item = nullptr;
		CarHudItem = nullptr;
	}

	m_mount_car = nullptr;
	Car->ForgetDetectorMount();

	if (!Silent)
	{
		m_sounds.PlaySound("sndHide", Fvector().set(0.f, 0.f, 0.f), this, true, false);
	}

	SetState(eHidden);
	SetNextState(eHidden);
	SetPending(false);
	m_bIsZoomed = false;
}

attachable_hud_item* CCustomDevice::HudItemData()
{
	if (IsCarMounted())
	{
		return CarHudItem;
	}

	return inherited::HudItemData();
}

void CCustomDevice::SetCarMountTransform(const Fmatrix& Transform)
{
	m_mount_world.set(Transform);
}

bool CCustomDevice::GetWorldHudTransform(Fmatrix& Transform)
{
	if (!IsCarMounted())
	{
		return false;
	}

	Transform.set(m_mount_world);
	return true;
}

bool CCustomDevice::UsesWorldHudModel() const
{
	return IsCarMounted();
}

bool CCustomDevice::NeedMovementBlend() const
{
	if (IsCarMounted())
	{
		return false;
	}

	const EDeviceStates state = static_cast<EDeviceStates>(GetState());
	if (m_bIsZoomed || state == EDeviceStates::eHandAimEnd || state == EDeviceStates::eHandAimStart)
	{
		return false;
	}

	if (g_player_hud->attached_item(0) != nullptr && (IsShowing() || IsHiding()))
	{
		return false;
	}

	return inherited::NeedMovementBlend();
}
