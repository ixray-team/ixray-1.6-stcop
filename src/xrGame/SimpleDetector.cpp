#include "StdAfx.h"
#include "SimpleDetector.h"
#include "ui/ArtefactDetectorUI.h"
#include "../xrEngine/EngineAPI.h"
#include "../Include/xrRender/Kinematics.h"
#include "../xrEngine/LightAnimLibrary.h"
#include "player_hud.h"

CSimpleDetector::CSimpleDetector()
{
	m_artefacts.m_af_rank = 1;
}

void CSimpleDetector::CreateUI()
{
	R_ASSERT(nullptr == m_ui);

	m_ui = new CUIArtefactDetectorSimple();
	ui().construct(this);
}

CUIArtefactDetectorSimple& CSimpleDetector::ui()
{
	return *((CUIArtefactDetectorSimple*)m_ui);
}

void CSimpleDetector::UpdateAf()
{
	if (m_artefacts.m_ItemInfos.empty())
	{
		return;
	}

	CAfList::ItemsMapIt it_b = m_artefacts.m_ItemInfos.begin();
	CAfList::ItemsMapIt it_e = m_artefacts.m_ItemInfos.end();
	CAfList::ItemsMapIt it = it_b;
	float min_dist = flt_max;

	Fvector	detector_pos = Position();

	for (; it_b != it_e; ++it_b)//only nearest
	{
		CArtefact* pAf = it_b->first;
		if (pAf->H_Parent())
		{
			continue;
		}

		float d = detector_pos.distance_to(pAf->Position());
		if (d < min_dist)
		{
			min_dist = d;
			it = it_b;
		}

		if (pAf->CanBeInvisible())
		{
			if (d < AfVisibleRadius())
			{
				pAf->SwitchVisibility(true);
			}
		}
	}

	ITEM_INFO& af_info = it->second;

	ITEM_TYPE* item_type = af_info.curr_ref;

	float dist = min_dist;

	float fRelPow = (dist / AfDetectRadius());
	clamp(fRelPow, 0.f, 1.f);

	//определить текущую частоту срабатывания сигнала
	af_info.cur_period = item_type->freq.x + (item_type->freq.y - item_type->freq.x) * (fRelPow * fRelPow);

	float min_snd_freq = 0.9f;
	float max_snd_freq = 1.4f;

	float snd_freq = min_snd_freq + (max_snd_freq - min_snd_freq) * (1.0f - fRelPow);

	if (af_info.snd_time > af_info.cur_period)
	{
		af_info.snd_time = 0;
		HUD_SOUND_ITEM::PlaySound(item_type->detect_snds, Fvector().set(0, 0, 0), this, true, false, true);
		ui().Flash(true, fRelPow);

		if (item_type->detect_snds.m_activeSnd)
		{
			item_type->detect_snds.m_activeSnd->snd.set_frequency(snd_freq);
		}
	}
	else
	{
		af_info.snd_time += Device.fTimeDelta;
	}
}

void CUIArtefactDetectorSimple::construct(CSimpleDetector* p)
{
	m_parent = p;
	const shared_str& hud_section = p->HudSection();
	m_fFlash_light_range = pSettings->r_float(hud_section, "flash_light_range");
	m_fOnOff_light_range = pSettings->r_float(hud_section, "onoff_light_range");
	Flash(false, 0.0f);
}

CUIArtefactDetectorSimple::~CUIArtefactDetectorSimple()
{
	m_flash_light.destroy();
	m_on_off_light.destroy();
}

void CUIArtefactDetectorSimple::Flash(bool bOn, float fRelPower)
{
	attachable_hud_item* hid = m_parent->HudItemData();

	if (hid == nullptr)
	{
		return;
	}

	if (m_flash_bone == BI_NONE)
	{
		return;
	}

	IKinematics* K = hid->m_model;
	R_ASSERT(K);

	if (bOn)
	{
		K->LL_SetBoneVisible(m_flash_bone, true, true);
		m_turn_off_flash_time = Device.dwTimeGlobal + iFloor(fRelPower * 500.0f);
	}
	else
	{
		K->LL_SetBoneVisible(m_flash_bone, false, true);
		m_turn_off_flash_time = 0;
	}
	K->CalculateBones(true);

	if (bOn != m_flash_light->get_active())
	{
		m_flash_light->set_active(bOn);
	}
}

void CUIArtefactDetectorSimple::setup_internals()
{
	R_ASSERT(!m_flash_light);
	m_flash_light = ::Render->light_create();
		m_flash_light->set_shadow(LightingModeIsDynamic());
	m_flash_light->set_type(IRender_Light::POINT);
	m_flash_light->set_range(m_fFlash_light_range);
	m_flash_light->set_hud_mode(!m_parent->UsesWorldHudModel());
	m_flash_light->set_occq_mode(false);

	R_ASSERT(!m_on_off_light);
	m_on_off_light = ::Render->light_create();
		m_on_off_light->set_shadow(LightingModeIsDynamic());
	m_on_off_light->set_type(IRender_Light::POINT);
	m_on_off_light->set_range(m_fOnOff_light_range);
	m_on_off_light->set_hud_mode(!m_parent->UsesWorldHudModel());
	m_on_off_light->set_occq_mode(false);

	IKinematics* K = m_parent->HudItemData()->m_model;
	R_ASSERT(K);

	R_ASSERT(m_flash_bone == BI_NONE);
	R_ASSERT(m_on_off_bone == BI_NONE);

	m_flash_bone = K->LL_BoneID("light_bone_2");
	m_on_off_bone = K->LL_BoneID("light_bone_1");

	K->LL_SetBoneVisible(m_flash_bone, false, true);
	K->LL_SetBoneVisible(m_on_off_bone, true, true);

	m_pOnOfLAnim = LALib.FindItem("det_on_off");
	m_pFlashLAnim = LALib.FindItem("det_flash");
}

void CUIArtefactDetectorSimple::update()
{
	inherited::update();

	attachable_hud_item* hid = m_parent->HudItemData();

	if (hid == nullptr)
	{
		return;
	}

	if (m_flash_bone == BI_NONE)
	{
		setup_internals();
	}

	// The detector can move between the hands and a car mount, which decides
	// whether its lights belong to the HUD pass or the scene pass.
	const bool HudMode = !m_parent->UsesWorldHudModel();
	if (m_flash_light->get_hud_mode() != HudMode)
	{
		m_flash_light->set_hud_mode(HudMode);
		m_on_off_light->set_hud_mode(HudMode);
	}

	if (m_turn_off_flash_time && m_turn_off_flash_time < Device.dwTimeGlobal)
	{
		Flash(false, 0.0f);
	}

	firedeps fd;
	hid->setup_firedeps(fd);
	if (m_flash_light->get_active())
	{
		m_flash_light->set_position(fd.vLastFP);
	}

	m_on_off_light->set_position(fd.vLastFP2);
	if (!m_on_off_light->get_active())
	{
		m_on_off_light->set_active(true);
	}

	if (m_pOnOfLAnim == nullptr)
	{
		return;
	}

	int frame = 0;
	u32 clr = m_pOnOfLAnim->CalculateRGB(Device.fTimeGlobal, frame);
	Fcolor fclr;
	fclr.set(clr);
	m_on_off_light->set_color(fclr);
}
