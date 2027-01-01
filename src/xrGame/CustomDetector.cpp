#include "StdAfx.h"
#include "CustomDetector.h"
#include "Inventory.h"
#include "Actor.h"
#include "Level.h"

CCustomDetector::~CCustomDetector()
{
	m_artefacts.destroy();
	TurnDetectorInternal(false);
	xr_delete(m_ui);
}

void CCustomDetector::Load(const char* section)
{
    m_animation_slot = 7;
	inherited::Load(section);

	CurrentDetectorDesc = &AcquireDetectorDesc(section);
	m_artefacts.Init(DetectorDesc().Artefacts, section, NeedDetectSounds());

	SpatialComponent->type |= ESPATIAL_TYPE::ANOMALY_DETECTOR;

	IPowerManager::SetSelfObject(cast_inventory_item(), H_Parent());
	IPowerManager::Load(section, cast_inventory_item());
}

void CCustomDetector::shedule_Update(u32 dt)
{
	PROF_EVENT(__FUNCTION__)

	inherited::shedule_Update(dt);

	IPowerManager::SetEnabled(m_bWorking);

	// A detector is equipped when it owns a HUD model: the hand slot is one
	// case, a car mount keeps its own pooled model and is the other. A detector
	// in the ruck has no HUD item, so its battery is not checked here.
	bool IsEquipped = false;
	if (attachable_hud_item* Item = HudItemData())
	{
		if (Item->m_parent_hud_item == this)
		{
			IsEquipped = true;
		}
	}

	if (IsEquipped && IPowerManager::IsAllow())
	{
		if (IPowerManager::GetLeftPowerValue() <= 0)
		{
			m_need_refresh = true;
			m_bWorking = false;
		}
		else
		{
			if (m_need_refresh)
			{
				m_bWorking = true;
				m_need_refresh = false;
			}
		}
	}

	if (!IsWorking())
	{
		return;
	}

	Fvector	P;
	P.set(H_Parent()->Position());
	m_artefacts.feel_touch_update(P, AfDetectRadius());
}


bool CCustomDetector::HasDetectedArtefact() const
{
	if (!m_bWorking || H_Parent() == nullptr || H_Parent() != Level().CurrentViewEntity())
	{
		return false;
	}

	// The scanner already filters this list by radius, section and detector rank.
	for (const auto& Entry : m_artefacts.m_ItemInfos)
	{
		CArtefact* Artefact = Entry.first;
		if (Artefact != nullptr && !Artefact->getDestroy() && Artefact->H_Parent() == nullptr &&
			Artefact->CurrPlace() == eItemPlace::eItemPlaceUndefined)
		{
			return true;
		}
	}
	return false;
}

void CCustomDetector::UpdateWork()
{
	if (!IsWorking() || !m_ui)
	{
		return;
	}

	UpdateAf();

	m_ui->update();
}

void CCustomDetector::OnH_B_Independent(bool just_before_destroy)
{
	inherited::OnH_B_Independent(just_before_destroy);

	m_artefacts.clear();
}

void CCustomDetector::TurnDetectorInternal(bool b)
{
	m_bWorking = b;

	if (IPowerManager::IsAllow() && IPowerManager::GetLeftPowerValue() <= 0)
	{
		m_bWorking = false;
	}

	if (b && m_ui == nullptr)
	{
		CreateUI();
	}
}

void CCustomDetector::save(NET_Packet& output_packet)
{
	inherited::save(output_packet);
	IPowerManager::net_save(output_packet);
}

void CCustomDetector::load(IReader& input_packet)
{
	inherited::load(input_packet);
	IPowerManager::net_load(input_packet);
}

void CCustomDetector::Serialize(ISaveObject& object)
{
	BEGIN_CHUNK(object, "CCustomDetector::Serialize")
	{
		CCustomDevice::Serialize(object);
		IPowerManager::net_serialize(object);
	}
}
