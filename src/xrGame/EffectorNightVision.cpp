#include "StdAfx.h"
#include "EffectorNightVision.h"
#include "../xrSound/ai_sounds.h"

#include "../xrEngine/EngineAPI.h"
#include "Level.h"

#include "ActorEffector.h"
#include "CustomOutfit.h"
#include "ActorHelmet.h"
#include "Actor.h"
#include "Inventory.h"
#include "nvg.h"
#include "ui/UIGameCustom.h"
#include "../xrEngine/IGame_Persistent.h"
#include "entity_alive.h"

ENGINE_API extern bool turn_nvg;
ENGINE_API extern Fcolor nvg_color;

int g_NightVisionProcedural = 1;

bool CNightVisionEffector::IsProcedural() const
{
	// Only the D3D11 renderer has the procedural shader, others keep the stock effect and mask.
	return g_NightVisionProcedural != 0 && HasProcedural && ShaderNightVision && psDeviceFlags.test(rsR4);
}

void CNightVisionEffector::ApplyPostprocess() const
{
	g_pGamePersistent->ShaderParams.NightVisionPostprocess = IsProcedural() ? ProceduralPostprocess : StockPostprocess;
}

void CNightVisionEffector::SwitchNightVision()
{
	if (OnClient())
	{
		return;
	}

	SwitchNightVision(!m_bNightVisionOn);	
}

void CNightVisionEffector::SwitchNightVision(bool vision_on, bool use_sounds)
{
	PIItem item_nvg_slot = Actor()->inventory().ItemFromSlot(NVG_SLOT);
	CNVG* oCNVG = (item_nvg_slot != nullptr) ? smart_cast<CNVG*>(item_nvg_slot) : nullptr;

	if (!vision_on)
	{
		if (IsActive())
		{
			Stop(100000.0f, use_sounds);
			if (oCNVG)
			{
				oCNVG->StopNvg();
			}
		}

		m_bNightVisionOn = false;

		return;
	}

	CCustomOutfit* outfit = m_pActor->GetOutfit();
	CHelmet* helmet = m_pActor->GetHelmet();

	bool has_nvs = helmet && helmet->GetNV_Sect().size() || outfit && outfit->GetNV_Sect().size() || oCNVG;

	if (!has_nvs)
	{
		return;
	}

	for (auto& map : m_disabled_maps)
	{
		if (map == Level().name())
		{
			if (use_sounds)
			{
				PlaySounds(EPlaySounds::eBrokeSound);
			}

			return;
		}
	}

	if (IsActive())
	{
		return;
	}

	if (helmet && helmet->GetNV_Sect().size())
	{
		Start(helmet->GetNV_Sect(), use_sounds, helmet->GetNV_Color());
		m_bNightVisionOn = true;
	}
	else if (outfit && outfit->GetNV_Sect().size())
	{
		Start(outfit->GetNV_Sect(), use_sounds, outfit->GetNV_Color());
		m_bNightVisionOn = true;
	}
	else if (oCNVG)
	{
		if (oCNVG->StartNvg())
		{
			m_bNightVisionOn = true;
		}
	}

	
}

CNightVisionEffector::CNightVisionEffector(CActor* actor)
{
	m_pActor = actor;

	if (!pGameGlobals->line_exist("night_vision", "night_vision_section"))
	{
		Msg("! Night Vision not registered");
		Msg("! [night_vision] section missing");
		return;
	}

	const char* section = pGameGlobals->r_string("night_vision", "night_vision_section");

	m_sounds.LoadSound(section, "snd_night_vision_on", "NightVisionOnSnd", true, SOUND_TYPE_ITEM_USING);
	m_sounds.LoadSound(section, "snd_night_vision_off", "NightVisionOffSnd", true, SOUND_TYPE_ITEM_USING);
	m_sounds.LoadSound(section, "snd_night_vision_idle", "NightVisionIdleSnd", true, SOUND_TYPE_ITEM_USING);
	m_sounds.LoadSound(section, "snd_night_vision_broken", "NightVisionBrokenSnd", true, SOUND_TYPE_ITEM_USING);

	if (pSettings->line_exist(section, "night_vision_disabled_maps"))
	{
		const char* disabled_maps = pSettings->r_string(section, "night_vision_disabled_maps");
		for (int i = 0, cnt = _GetItemCount(disabled_maps); i < cnt; ++i)
		{
			string512 level_name = {};
			_GetItem(disabled_maps, i, level_name);
			m_disabled_maps.push_back(level_name);
		}
	}
}

CNightVisionEffector::~CNightVisionEffector()
{
	m_sounds.StopAllSounds();
	m_pActor = nullptr;
	m_disabled_maps = {};
	m_bNightVisionOn = false;
	if (ShaderNightVision)
	{
		turn_nvg = false;
	}
}

void CNightVisionEffector::Start(const shared_str& sect, bool play_sound, const Fcolor& color)
{
	nvg_color = color;
	const u32 Generation = std::min(pSettings->read_if_exists<u32>(sect, "shader_effect_range", 1u), 3u);
	ShaderNightVision = LightingModeIsDynamic() && Generation != 0;
	m_bNightVisionOn = true;

	if (ShaderNightVision)
	{
		Fvector4 Postprocess;
		switch (Generation)
		{
			case 2:
				Postprocess.set(0.125f, 0.005f, 0.0125f, 0.9f);
				break;
			case 3:
				Postprocess.set(0.075f, 0.0025f, 0.005f, 1.0f);
				break;
			default:
				Postprocess.set(0.175f, 0.009f, 0.025f, 0.8f);
				break;
		}
		if (pSettings->line_exist(sect, "shader_nvg_postprocessing"))
		{
			Postprocess = pSettings->r_fvector4(sect, "shader_nvg_postprocessing");
		}
		StockPostprocess = Postprocess;
		HasProcedural = pSettings->line_exist(sect, "procedural_nvg_postprocessing");
		if (HasProcedural)
		{
			ProceduralPostprocess = pSettings->r_fvector4(sect, "procedural_nvg_postprocessing");
		}
		ApplyPostprocess();
		if (nvg_color.a <= 1.0f)
		{
			nvg_color.a = Generation == 3 ? 15.0f : Generation == 2 ? 10.0f
																	: 8.0f;
		}
		turn_nvg = true;
	}
	else
	{
		AddEffector(m_pActor, effNightvision, sect);
	}

	if (play_sound)
	{
		PlaySounds(eStartSound);
		PlaySounds(eIdleSound);
	}
}

void CNightVisionEffector::Stop(const float factor, bool play_sound)
{
	m_bNightVisionOn = false;

	if (ShaderNightVision)
	{
		if (turn_nvg)
		{
			turn_nvg = false;
			if (play_sound)
			{
				PlaySounds(eStopSound);
			}

			m_sounds.StopSound("NightVisionIdleSnd");
		}
		ShaderNightVision = false;
	}
	else
	{
		CEffectorPP* pp = m_pActor->Cameras().GetPPEffector((EEffectorPPType)effNightvision);
		if (pp)
		{
			pp->Stop(factor);

			if (play_sound)
			{
				PlaySounds(eStopSound);
			}

			m_sounds.StopSound("NightVisionIdleSnd");
		}
	}
}

bool CNightVisionEffector::IsActive()
{
	CEffectorPP* pp = m_pActor->Cameras().GetPPEffector((EEffectorPPType)effNightvision);
	return pp != nullptr || (ShaderNightVision && turn_nvg);
}

void CNightVisionEffector::UpdateTargets(bool Enabled)
{
	if (TargetsFrame == Device.dwFrame)
	{
		return;
	}
	TargetsFrame = Device.dwFrame;

	auto& Params = g_pGamePersistent->ShaderParams;
	constexpr u32 Count = IGame_Persistent::ShaderParamsData::NightVisionTargetCount;

	CHelmet* Helmet = Enabled ? m_pActor->GetHelmet() : nullptr;
	const float Range = Helmet ? Helmet->m_fShowNearestEnemiesDistance : 0.0f;
	if (Range <= 0.0f)
	{
		for (u32 Slot = 0; Slot < Count; ++Slot)
		{
			Params.NightVisionTargetStrength[Slot] = 0.0f;
		}
		return;
	}

	// A lost target stays at the last seen place and fades out.
	const float Fade = Device.fTimeDelta / 1.5f;
	for (u32 Slot = 0; Slot < Count; ++Slot)
	{
		float& Strength = Params.NightVisionTargetStrength[Slot];
		Strength = std::max(Strength - Fade, 0.0f);

		CObject* Object = Strength > 0.0f ? Level().Objects.net_Find(TargetIds[Slot]) : nullptr;
		CEntityAlive* Entity = Object ? Object->cast_entity_alive() : nullptr;
		if (!Entity || !Entity->g_Alive())
		{
			Strength = 0.0f;
		}
	}

	xr_vector<ISpatialShared> Found;
	g_SpatialSpace->q_sphere(Found, 0, ESPATIAL_TYPE::COLLIDEABLE, m_pActor->Position(), Range);

	xr_vector<CObject*> Nearest;
	for (const ISpatialShared& Spatial : Found)
	{
		CObject* Object = Spatial ? Spatial->dcast_CObject() : nullptr;
		if (Object && Object != m_pActor && !Object->getDestroy())
		{
			Nearest.push_back(Object);
		}
	}
	std::sort(Nearest.begin(), Nearest.end(), [this](const CObject* Left, const CObject* Right)
	{
		return m_pActor->Position().distance_to_sqr(Left->Position()) < m_pActor->Position().distance_to_sqr(Right->Position());
	});

	// Only a direct line of sight marks a target, the module does not see through walls.
	const auto IsOpen = [](const Fvector& Point)
	{
		Fvector Direction;
		Direction.sub(Point, Device.vCameraPosition);
		const float Distance = Direction.magnitude();
		if (Distance < 0.5f)
		{
			return true;
		}
		Direction.div(Distance);
		collide::rq_result Result;
		return !Level().ObjectSpace.RayPick(Device.vCameraPosition, Direction, Distance - 0.3f, collide::rqtStatic, Result, nullptr);
	};

	for (CObject* Object : Nearest)
	{
		CEntityAlive* Entity = Object->cast_entity_alive();
		if (!Entity || !Entity->g_Alive() || m_pActor->Position().distance_to(Entity->Position()) > Range)
		{
			continue;
		}

		const ALife::ERelationType Relation = Entity->tfGetRelationType(m_pActor);
		if (Relation != ALife::eRelationTypeEnemy && Relation != ALife::eRelationTypeWorstEnemy)
		{
			continue;
		}

		const Fvector Feet = Entity->Position();
		const float Height = std::max(Entity->BoundingBox().max.y, 0.4f);
		Fvector Head = Feet;
		Head.y += Height * 0.85f;
		Fvector Body = Feet;
		Body.y += Height * 0.5f;
		if (!IsOpen(Head) && !IsOpen(Body))
		{
			continue;
		}

		u32 Slot = Count;
		for (u32 Index = 0; Index < Count; ++Index)
		{
			if (Params.NightVisionTargetStrength[Index] > 0.0f && TargetIds[Index] == Entity->ID())
			{
				Slot = Index;
				break;
			}
			if (Slot == Count && Params.NightVisionTargetStrength[Index] <= 0.0f)
			{
				Slot = Index;
			}
		}
		if (Slot == Count)
		{
			continue;
		}

		TargetIds[Slot] = Entity->ID();
		Params.NightVisionTargets[Slot].set(Feet.x, Feet.y, Feet.z, Height);
		Params.NightVisionTargetStrength[Slot] = 1.0f;
	}
}

void CNightVisionEffector::UpdateMask(CUIGameCustom& GameUI)
{
	const bool Procedural = IsProcedural();
	UpdateTargets(Procedural && m_bNightVisionOn && IsActive() && m_pActor->g_Alive() && m_pActor->HUDview());
	if (ShaderNightVision && IsActive())
	{
		// The option can be changed while the device is on.
		ApplyPostprocess();
	}

	// Interference suppresses the shader, while the powered device keeps its UI mask.
	if (!Procedural && m_bNightVisionOn && IsActive() && m_pActor->g_Alive() && m_pActor->HUDview())
	{
		GameUI.AddCustomStatic("nv_tunnel", true);
	}
	else
	{
		GameUI.RemoveCustomStatic("nv_tunnel");
	}
}

void CNightVisionEffector::PlaySounds(EPlaySounds which)
{
	bool bPlaySoundFirstPerson = !!m_pActor->HUDview();
	switch(which)
	{
	case eStartSound:
		{
			m_sounds.PlaySound("NightVisionOnSnd", m_pActor->Position(), nullptr, bPlaySoundFirstPerson);
		}break;
	case eStopSound:
		{
			m_sounds.PlaySound("NightVisionOffSnd", m_pActor->Position(), nullptr, bPlaySoundFirstPerson);
		}break;
	case eIdleSound:
		{
			m_sounds.PlaySound("NightVisionIdleSnd", m_pActor->Position(), nullptr, bPlaySoundFirstPerson, true);
		}break;
	case eBrokeSound:
		{
			m_sounds.PlaySound("NightVisionBrokenSnd", m_pActor->Position(), nullptr, bPlaySoundFirstPerson);
		}break;
	default: NODEFAULT;
	}
}

void TWeaponNightVision::Load(const shared_str& sect)
{
	m_section = sect;
	ScopeAnimator.reset();
}

void TWeaponNightVision::UpdateScopePostprocess(float Factor)
{
	if (!pSettings->line_exist(m_section, "pp_eff_name"))
	{
		return;
	}
	if (!ScopeAnimator)
	{
		ScopeAnimator = xr_make_unique<CPostprocessAnimator>(effWeaponNightVision, pSettings->r_bool(m_section, "pp_eff_cyclic"));
		ScopeAnimator->Load(pSettings->r_string(m_section, "pp_eff_name"));
	}
	ScopeAnimator->SetCurrentFactor(Factor);
	// SPPInfo::lerp accumulates several fields, so start from zero like CCameraManager::UpdatePPEffectors
	Device.ScopePostprocess = pp_zero;
	Device.ScopePostprocessActive = ScopeAnimator->Valid() && ScopeAnimator->Process(Device.ScopePostprocess);
}

void TWeaponNightVision::EndComponent()
{
	m_bNightVisionOn = false;
}

bool TWeaponNightVision::IsActive()
{
	CObject* CurrentEntity = Level().CurrentEntity();
	CActor* pActor = CurrentEntity != nullptr ? CurrentEntity->cast_actor() : nullptr;

	if (pActor == nullptr)
	{
		return false;
	}

	CEffectorPP* pp = pActor->Cameras().GetPPEffector((EEffectorPPType)effWeaponNightVision);
	return pp != nullptr;
}

void TWeaponNightVision::SwitchNightVision(bool vision_on)
{
	CObject* CurrentEntity = Level().CurrentEntity();
	CActor* pActor = CurrentEntity != nullptr ? CurrentEntity->cast_actor() : nullptr;

	if (pActor == nullptr)
	{
		return;
	}
	
	if (vision_on)
	{
		AddEffector(pActor, effWeaponNightVision, m_section);
		m_bNightVisionOn = true;
	}
	else
	{
		CEffectorPP* pp = pActor->Cameras().GetPPEffector((EEffectorPPType)effWeaponNightVision);
		if (pp)
		{
			pp->Stop(100000.0f);
			m_bNightVisionOn = false;
		}
	}
}