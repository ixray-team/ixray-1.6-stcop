#include "StdAfx.h"
#include "ArmorBase.h"
#include "object_broker.h"
#include "Actor.h"
#include "ActorHelmet.h"
#include "CustomOutfit.h"
#include "EffectorNightVision.h"
#include "game_cl_base.h"
#include "Level.h"
#include "Inventory.h"
#include "BoneProtections.h"
#include "UIGameCustom.h"

#include "../Include/xrRender/Kinematics.h"

CArmorBase::CArmorBase()
{
	m_HitTypeProtection.resize(ALife::eHitTypeMax);
	for (int i = 0; i < ALife::eHitTypeMax; i++)
	{
		m_HitTypeProtection[i] = 1.0f;
	}

	m_boneProtection = new SBoneProtections();
}

CArmorBase::~CArmorBase()
{
	xr_delete(m_boneProtection);
}

bool CArmorBase::net_Spawn(CSE_Abstract* DC)
{
	if (IsGameTypeSingle())
	{
		ReloadBonesProtection();
	}

	bool res = inherited::net_Spawn(DC);
	return res;
}

void CArmorBase::net_Export(NET_Packet& P)
{
	inherited::net_Export(P);
	P.w_float_q8(GetCondition(), 0.0f, 1.0f);
}

void CArmorBase::net_Import(NET_Packet& P)
{
	inherited::net_Import(P);
	float _cond;
	P.r_float_q8(_cond, 0.0f, 1.0f);
	SetCondition(_cond);
}

void CArmorBase::OnH_A_Chield()
{
	inherited::OnH_A_Chield();
	if (!IsGameTypeSingle())
	{
		ReloadBonesProtection();
	}
}

Fcolor CArmorBase::GetNV_Color() const
{
	// Resolve the current profile when enabling NVG, including a profile changed by upgrades.
	if (!NightVisionColorFromItem && m_NightVisionSect.size() && pSettings->section_exist(m_NightVisionSect) && pSettings->line_exist(m_NightVisionSect, "shader_nvg_color"))
	{
		return pSettings->r_fcolor(m_NightVisionSect, "shader_nvg_color");
	}
	return m_NightVisionColor;
}

void CArmorBase::Load(const char* section)
{
	inherited::Load(section);

	m_HitTypeProtection[ALife::eHitTypeBurn] = pSettings->r_float(section, "burn_protection");
	m_HitTypeProtection[ALife::eHitTypeStrike] = pSettings->r_float(section, "strike_protection");
	m_HitTypeProtection[ALife::eHitTypeShock] = pSettings->r_float(section, "shock_protection");
	m_HitTypeProtection[ALife::eHitTypeWound] = pSettings->r_float(section, "wound_protection");
	m_HitTypeProtection[ALife::eHitTypeRadiation] = pSettings->r_float(section, "radiation_protection");
	m_HitTypeProtection[ALife::eHitTypeTelepatic] = pSettings->r_float(section, "telepatic_protection");
	m_HitTypeProtection[ALife::eHitTypeChemicalBurn] = pSettings->r_float(section, "chemical_burn_protection");
	m_HitTypeProtection[ALife::eHitTypeExplosion] = pSettings->r_float(section, "explosion_protection");
	m_HitTypeProtection[ALife::eHitTypeFireWound] = READ_IF_EXISTS(pSettings, r_float, section, "fire_wound_protection", 0.0f);
	m_HitTypeProtection[ALife::eHitTypePhysicStrike] = READ_IF_EXISTS(pSettings, r_float, section, "physic_strike_protection", m_HitTypeProtection[ALife::eHitTypeStrike]);
	m_HitTypeProtection[ALife::eHitTypeLightBurn] = m_HitTypeProtection[ALife::eHitTypeBurn];
	if (pSettings->line_exist(section, "hit_fraction_actor"))
	{
		m_boneProtection->m_fHitFrac = pSettings->r_float(section, "hit_fraction_actor");

		// In automatic mode, retain the existing configuration-based compatibility.
		if (EngineExternal().GetEffectiveBalanceMode() == EEngineExternalBalance::ClearSky || pSettings->line_exist(section, "fire_wound_protection"))
		{
			m_boneProtection->m_hitFracType = SBoneProtections::HitFractionActorCS;
		}
		else
		{
			m_boneProtection->m_hitFracType = SBoneProtections::HitFractionActorCOP;
		}
	}

	if (pSettings->line_exist(section, "nightvision_sect"))
	{
		m_NightVisionSect = pSettings->r_string(section, "nightvision_sect");
	}

	NightVisionColorFromItem = pSettings->line_exist(section, "nightvision_color");
	if (NightVisionColorFromItem)
	{
		m_NightVisionColor = pSettings->r_fcolor(section, "nightvision_color");
	}
	else
	{
		m_NightVisionColor.set(0.3f, 1.0f, 0.2f, 0.0f);
	}

	pSettings->read_if_exists(m_bTorchAvailable, section, "torch_available");

	IRestoresOwner::Load(section);

	m_fPowerLoss = READ_IF_EXISTS(pSettings, r_float, section, "power_loss", 1.0f);
	clamp(m_fPowerLoss, 0.0f, 1.0f);

	m_BonesProtectionSect = READ_IF_EXISTS(pSettings, r_string, section, "bones_koeff_protection", "");

	bIsHudGasMaskAvailable = !!READ_IF_EXISTS(pSettings, r_bool, section, "hud_gas_mask_avaliable", true);		// FFx0001 ++
	bIsHudRainDropsAvailable = !!READ_IF_EXISTS(pSettings, r_bool, section, "hud_rain_drops_avaliable", true);  // FFx0001 ++
	const char* GasMaskType = READ_IF_EXISTS(pSettings, r_string, section, "hud_gas_mask_type", "flat");
	GlassType = xr_strcmp(GasMaskType, "curved") == 0 ? VisorGlassType::Curved : VisorGlassType::Flat;
	if (GlassType == VisorGlassType::Flat && xr_strcmp(GasMaskType, "flat") != 0)
	{
		Msg("! Unknown hud_gas_mask_type '%s' in [%s], using flat", GasMaskType, section);
	}

	if (pSettings->line_exist(section, "glass_present"))
	{
		GlassPresent = pSettings->r_bool(section, "glass_present");
	}

	// Added by Axel, to enable optional condition use on any item
	m_flags.set(FUsingCondition, READ_IF_EXISTS(pSettings, r_bool, section, "use_condition", true));
	IAntigas::SetOwner(this, m_HitTypeProtection);	// FFx0001 ++
	IAntigas::Load(section);						// FFx0001 ++
}

void CArmorBase::UpdateCL()
{
	inherited::UpdateCL();
	IAntigas::UpdateCL();
}

void CArmorBase::Hit(float hit_power, ALife::EHitType hit_type)
{
	IAntigas::Hit(hit_power, hit_type, GetHitImmunity(hit_type));

	hit_power *= GetHitImmunity(hit_type);
	if (CActor* actor = H_Parent() != nullptr ? H_Parent()->cast_actor() : nullptr)
	{
		hit_power *= actor->GetArtefactEquipmentDurabilityModifier();
	}
	if (!psActorFlags.test(AF_INFINITE_DURABILITY))
	{
		ChangeCondition(-hit_power);
	}
}

void CArmorBase::AddBonesProtection(const char* bones_section)
{
	CObject* parent = H_Parent();
	if (IsGameTypeSingle())
		parent = smart_cast<CObject*>(Level().CurrentViewEntity());

	if (parent && parent->Visual() && m_BonesProtectionSect.size())
		m_boneProtection->add(bones_section, PKinematics(parent->Visual()));
}

void CArmorBase::ReloadBonesProtection()
{
	CObject* parent = H_Parent();
	if (IsGameTypeSingle())
	{
		parent = Level().CurrentViewEntity();
	}

	if (parent && parent->Visual() && m_BonesProtectionSect.size())
	{
		m_boneProtection->reload(m_BonesProtectionSect, PKinematics(parent->Visual()));
	}
}

bool CArmorBase::install_upgrade_impl(const char* section, bool test)
{
	if (!test)
	{
		IAntigas::RestoreDefaultValues();
	}

	bool result = inherited::install_upgrade_impl(section, test);
	bool result2 = false;
	const char* str = {};

	result |= process_if_exists(section, "burn_protection", m_HitTypeProtection[ALife::eHitTypeBurn], test);
	result |= process_if_exists(section, "shock_protection", m_HitTypeProtection[ALife::eHitTypeShock], test);
	result |= process_if_exists(section, "strike_protection", m_HitTypeProtection[ALife::eHitTypeStrike], test);
	result |= process_if_exists(section, "wound_protection", m_HitTypeProtection[ALife::eHitTypeWound], test);
	result |= process_if_exists(section, "radiation_protection", m_HitTypeProtection[ALife::eHitTypeRadiation], test);
	result |= process_if_exists(section, "telepatic_protection", m_HitTypeProtection[ALife::eHitTypeTelepatic], test);
	result |= process_if_exists(section, "chemical_burn_protection", m_HitTypeProtection[ALife::eHitTypeChemicalBurn], test);
	result |= process_if_exists(section, "explosion_protection", m_HitTypeProtection[ALife::eHitTypeExplosion], test);
	result |= process_if_exists(section, "fire_wound_protection", m_HitTypeProtection[ALife::eHitTypeFireWound], test);

	const shared_str PreviousNightVisionSection = m_NightVisionSect;
	const bool HasNightVisionUpgrade = process_if_exists_set(section, "nightvision_sect", m_NightVisionSect, test);
	result |= HasNightVisionUpgrade;
	if (!test && HasNightVisionUpgrade && PreviousNightVisionSection != m_NightVisionSect)
	{
		CActor* Actor = H_Parent() ? H_Parent()->cast_actor() : nullptr;
		if (Actor && Actor->inventory().InSlot(this))
		{
			CHelmet* Helmet = Actor->GetHelmet();
			const bool IsNightVisionSource = Helmet && Helmet->GetNV_Sect().size()
				? static_cast<CArmorBase*>(Helmet) == this
				: static_cast<CInventoryItem*>(Actor->GetOutfit()) == static_cast<CInventoryItem*>(this);
			if (IsNightVisionSource && Actor->GetNightVisionEffector())
			{
				Actor->GetNightVisionEffector()->RefreshNightVision();
			}
		}
	}

	result |= process_if_exists_set(section, "torch_available", m_bTorchAvailable, test);

	result |= process_if_exists(section, "health_restore_speed", m_fHealthRestoreSpeed, test);
	result |= process_if_exists(section, "radiation_restore_speed", m_fRadiationRestoreSpeed, test);
	result |= process_if_exists(section, "satiety_restore_speed", m_fSatietyRestoreSpeed, test);
	result |= process_if_exists(section, "thirst_restore_speed", m_fThirstRestoreSpeed, test);
	result |= process_if_exists(section, "power_restore_speed", m_fPowerRestoreSpeed, test);
	result |= process_if_exists(section, "bleeding_restore_speed", m_fBleedingRestoreSpeed, test);

	result |= process_if_exists(section, "power_loss", m_fPowerLoss, test);
	clamp(m_fPowerLoss, 0.0f, 1.0f);

	result2 = process_if_exists_set(section, "bones_koeff_protection", str, test);
	if (result2 && !test)
	{
		m_BonesProtectionSect = str;
		ReloadBonesProtection();
	}
	result2 = process_if_exists_set(section, "bones_koeff_protection_add", str, test);
	if (result2 && !test)
	{
		AddBonesProtection(str);
	}

	if (!test)
	{
		IAntigas::CloneInitialProtectionParams(m_HitTypeProtection);
		IAntigas::UpdateState();
	}

	return result;
}

void CArmorBase::save(NET_Packet& packet)
{
	inherited::save(packet);
	IAntigas::OnNetSave(packet);
}

void CArmorBase::load(IReader& packet)
{
	inherited::load(packet);
	IAntigas::OnNetLoad(packet);
	IAntigas::CloneInitialProtectionParams(m_HitTypeProtection);
	IAntigas::UpdateState();
}

EEngineExternalBalance CArmorBase::GetArmorBalance(ALife::EHitType HitType) const
{
	const EEngineExternalBalance Balance = EngineBalance::ResolveHybrid(EngineExternal().GetBalanceMode(), HitType == ALife::eHitTypeFireWound);
	if (Balance != EEngineExternalBalance::Auto)
	{
		return Balance;
	}

	switch (m_boneProtection->m_hitFracType)
	{
	case SBoneProtections::HitFraction:
		return EEngineExternalBalance::ShadowOfChernobyl;
	case SBoneProtections::HitFractionActorCS:
		return EEngineExternalBalance::ClearSky;
	default:
		return EEngineExternalBalance::CallOfPripyat;
	}
}

float CArmorBase::HitThroughArmor(float hit_power, u16 element, float ap, bool& add_wound, ALife::EHitType hit_type, bool ApplyCondition)
{
	float NewHitPower = hit_power;

	switch (GetArmorBalance(hit_type))
	{
	default:
	case EEngineExternalBalance::CallOfPripyat:
	{
		if (hit_type == ALife::eHitTypeFireWound)
		{
			const float ba = GetBoneArmor(element);
			if (ba < 0.0f)
				return NewHitPower;

			float BoneArmor = ba * GetCondition();
			if (/*!fis_zero(ba, EPS) &&*/ ap > BoneArmor)
			{
				//пуля пробила бронь
				if (!IsGameTypeSingle())
				{
					float hit_fraction = (ap - BoneArmor) / ap;
					if (hit_fraction < m_boneProtection->m_fHitFrac)
						hit_fraction = m_boneProtection->m_fHitFrac;

					NewHitPower *= hit_fraction;
					NewHitPower *= m_boneProtection->getBoneProtection(element);
				}

				VERIFY(NewHitPower >= 0.0f);
			}
			else
			{
				//пуля НЕ пробила бронь
				NewHitPower *= m_boneProtection->m_fHitFrac;
				add_wound = false; 	//раны нет
			}
		}
		else
		{
			float one = 0.1f;
			if (hit_type == ALife::eHitTypeStrike ||
				hit_type == ALife::eHitTypeWound ||
				hit_type == ALife::eHitTypeWound_2 ||
				hit_type == ALife::eHitTypeExplosion)
			{
				one = 1.0f;
			}
			float protect = GetDefHitTypeProtection(hit_type);
			NewHitPower -= protect * one;

			if (NewHitPower < 0.f)
				NewHitPower = 0.f;
		}

		//увеличить изношенность костюма
		if (ApplyCondition)
		{
			Hit(hit_power, hit_type);
		}
		break;
	}
	case EEngineExternalBalance::ClearSky:
	{
		if (hit_type == ALife::eHitTypeFireWound)
		{
			const float ba = m_boneProtection->getBoneArmor(element);
			// Negative armor means this item does not cover the hit bone.
			if (ba < 0.0f)
				return NewHitPower;

			const float BoneArmor = ba * GetCondition();

			if (ap > EPS && ap > BoneArmor)
			{
				//пуля пробила бронь
				float hit_fraction = (ap - BoneArmor) / ap;
				// Like COP, hit_fraction_actor is a fraction of the incoming hit power.
				if (hit_fraction < m_boneProtection->m_fHitFrac)
					hit_fraction = m_boneProtection->m_fHitFrac;

				NewHitPower *= hit_fraction;

				if (!IsGameTypeSingle())
				{
					NewHitPower *= m_boneProtection->getBoneProtection(element);
				}

				if (NewHitPower < 0.0f)
					NewHitPower = 0.0f;
			}
			else
			{
				//пуля НЕ пробила бронь
				NewHitPower *= m_boneProtection->m_fHitFrac;
				add_wound = false; //раны нет
			}
		}
		else
		{
			float one = 0.1f;
			if (hit_type == ALife::eHitTypeWound ||
				hit_type == ALife::eHitTypeWound_2 ||
				hit_type == ALife::eHitTypeExplosion)
			{
				one = 1.0f;
			}

			const float protect = GetHitTypeProtection(hit_type, element);
			NewHitPower -= protect * one;
			if (NewHitPower < 0.0f)
				NewHitPower = 0.0f;
		}

		//увеличить изношенность костюма
		if (ApplyCondition)
		{
			Hit(NewHitPower, hit_type);
		}
		break;
	}
	case EEngineExternalBalance::ShadowOfChernobyl:
	{
		if (hit_type == ALife::eHitTypeFireWound)
		{
			const float BoneArmor = m_boneProtection->getBoneArmor(element) * GetCondition() * (1 - ap);
			NewHitPower -= BoneArmor;
			if (NewHitPower < hit_power * m_boneProtection->m_fHitFrac)
				NewHitPower = hit_power * m_boneProtection->m_fHitFrac;
		}
		else
		{
			NewHitPower *= GetHitTypeProtection(hit_type, element);
		}

		//увеличить изношенность костюма
		if (ApplyCondition)
		{
			Hit(hit_power, hit_type);
		}
		break;
	}
	}

	return NewHitPower;
}

float CArmorBase::GetDefHitTypeProtection(ALife::EHitType hit_type)
{
	return m_HitTypeProtection[hit_type] * GetCondition();
}

float CArmorBase::GetHitTypeProtection(ALife::EHitType hit_type, u16 element)
{
	float base = m_HitTypeProtection[hit_type] * GetCondition();
	float bone = element == u16(-1) ? 1.0f : m_boneProtection->getBoneProtection(element);

	if (GetArmorBalance(hit_type) == EEngineExternalBalance::ShadowOfChernobyl)
		return 1.0f - base * bone; // SOC

	return base * bone; // CS/COP
}

float CArmorBase::GetBoneArmor(u16 element)
{
	return m_boneProtection->getBoneArmor(element);
}

void CArmorBase::OverrideHitTypeProtection(ALife::EHitType hit_type, float value)
{
	m_HitTypeProtection[hit_type] = value;
	clamp(m_HitTypeProtection[hit_type], 0.0f, 1.0f);
}

bool CArmorBase::InstallAntigasFilter(CInventoryItem* inventory_item)
{
	return IAntigas::InstallFilter(inventory_item);
}

bool CArmorBase::UnInstallAntigasFilter()
{
	return IAntigas::UninstallFilter();
}
