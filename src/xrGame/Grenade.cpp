#include "StdAfx.h"
#include "Grenade.h"
#include "../xrPhysics/PhysicsShell.h"
//.#include "WeaponHUD.h"
#include "Entity.h"
#include "Actor.h"
#include "Inventory.h"
#include "InventoryOwner.h"
#include "InventoryWeaponSlotLayout.h"
#include "Level.h"
#include "xrMessages.h"
#include "../xrEngine/xr_level_controller.h"
#include "game_cl_base.h"
#include "xrServer_Objects_ALife.h"

#define GRENADE_REMOVE_TIME		30000
const float default_grenade_detonation_threshold_hit=100;

CGrenade::CGrenade(void) 
{
	m_destroy_callback.clear();
	m_eSoundCheckout = ESoundTypes(SOUND_TYPE_WEAPON_RECHARGING);
	m_eExplosionHitTypes.clear();
}

void CGrenade::Load(const char* section) 
{
	inherited::Load(section);
	CExplosive::Load(section);

	m_bExplosionOnHit = pSettings->read_if_exists<bool>(section, "explosion_on_hit", false);
	m_bExplosionWhileNotActivated = pSettings->read_if_exists<bool>(section, "explosive_while_not_activated", false);

	if (m_bExplosionOnHit)
	{
		string128 S1;
		const char* S_ = pSettings->r_string(section, "explosion_hit_types");
		int count = _GetItemCount(S_);
		for (int i = 0; i < count; ++i)
		{
			_GetItem(S_, i, S1);
			m_eExplosionHitTypes.push_back(static_cast<u32>(atoi(S1)));
		}
	}

	m_contact_grenade_params.SafeTime = pSettings->read_if_exists<u32>(section, "safe_time", 0);
	m_contact_grenade_params.DelayTime = pSettings->read_if_exists<u32>(section, "delay_time", 0);
	m_contact_grenade_params.ExplosionOnKick = pSettings->read_if_exists<bool>(section, "explosion_on_kick", false);
	m_contact_grenade_params.MinExplosionSpeed = pSettings->read_if_exists<float>(section, "min_explosion_speed", 0.0f);
	m_contact_grenade_params.DeactivateOnLowSpeedContact = pSettings->read_if_exists<bool>(section, "deactivate_on_minimal_speed_contact", false);

	//////////////////////////////////////
	//время убирания оружия с уровня
	if(pSettings->line_exist(section,"grenade_remove_time"))
		m_dwGrenadeRemoveTime = pSettings->r_u32(section,"grenade_remove_time");
	else
		m_dwGrenadeRemoveTime = GRENADE_REMOVE_TIME;
	m_grenade_detonation_threshold_hit=pSettings->read_if_exists<float>(section,"detonation_threshold_hit",default_grenade_detonation_threshold_hit);
}

void CGrenade::LoadSounds(const char* section)
{
	inherited::LoadSounds(section);

	m_sounds.LoadSound(section, "snd_checkout", "sndCheckout", false, m_eSoundCheckout);
}

bool CGrenade::CheckGrenadeExplosionByHit(SHit* SHit)
{
	if (m_bExplosionOnHit)
	{
		if (!Useful() || m_bExplosionWhileNotActivated)
		{
			if (SHit->hit_type == ALife::eHitTypeExplosion)
			{
				return true;
			}

			if (!m_eExplosionHitTypes.empty())
			{
				for (u32 hit_type : m_eExplosionHitTypes)
				{
					if (SHit->hit_type == hit_type)
					{
						return true;
					}
				}
			}
		}
	}

	return false;
}

void CGrenade::Hit(SHit* pHDS)
{
	if (CExplosive::Initiator() == ALife::INVALID_OBJECT_ID || CheckGrenadeExplosionByHit(pHDS))
	{
		CExplosive::SetCurrentParentID(pHDS->who->ID());
		Destroy();
	}
	inherited::Hit(pHDS);
}

bool CGrenade::net_Spawn(CSE_Abstract* DC) 
{
	m_dwGrenadeIndependencyTime			= 0;
	bool ret= inherited::net_Spawn		(DC);
	Fvector box;BoundingBox().getsize	(box);
	float max_size						= std::max(std::max(box.x,box.y),box.z);
	box.set								(max_size,max_size,max_size);
	box.mul								(3.f);
	CExplosive::SetExplosionSize		(box);
	return								ret;
}

void CGrenade::net_Destroy() 
{
	if(m_destroy_callback)
	{
		m_destroy_callback				(this);
		m_destroy_callback				= destroy_callback(nullptr);
	}

	inherited::net_Destroy				();
	CExplosive::net_Destroy				();
}

void CGrenade::OnH_A_Independent() 
{
	m_dwGrenadeIndependencyTime			= Level().timeServer();
	inherited::OnH_A_Independent		();	
}

void CGrenade::OnH_A_Chield()
{
	m_dwGrenadeIndependencyTime			= 0;
	m_dwDestroyTime						= 0xffffffff;
	inherited::OnH_A_Chield				();
}

void CGrenade::State(u8 state) 
{
	switch (state)
	{
	case eThrowStart:
	{
		if (H_Parent())
		{
			Fvector SndPos;

			if (H_Parent()->Local())
				Center(SndPos);
			else
				SndPos.set(H_Parent()->Position());

			PlaySound("sndCheckout", SndPos);
		} 
		else
		{
			PlaySound("sndCheckout", Position());
		}
	}break;
	};
	inherited::State( state );
}

bool CGrenade::DropGrenade()
{
	EMissileStates grenade_state = static_cast<EMissileStates>(GetState());
	if (((grenade_state == eThrowStart) ||
		(grenade_state == eReady) ||
		(grenade_state == eThrow)) &&
		(!m_released)
		)
	{
		Throw();
		return true;
	}
	return false;
}

void CGrenade::DiscardState()
{
	if(IsGameTypeSingle() && (GetState()==eReady || GetState()==eThrow) )
		OnStateSwitch(eIdle);
}

bool CGrenade::SendDeactivateItem(bool Force)
{
	CActor* pActor = m_pInventory->GetOwner() ? m_pInventory->GetOwner()->cast_actor() : nullptr;
	if (pActor && (GetState() == eReady || GetState() == eThrow))
	{
		return false;
	}

	return inherited::SendDeactivateItem(Force);
}

void CGrenade::PrepareThrow()
{
	inherited::PrepareThrow();
	SetInitiator(H_Parent()->ID());
}

void CGrenade::OnThrowFinished(CInventoryOwner& Owner)
{
	CInventory& Inventory = Owner.inventory();
	PIItem SlotItem = Inventory.ItemFromSlot(GRENADE_SLOT);
	if (!SlotItem || xr_strcmp(SlotItem->object().cNameSect(), cNameSect()))
	{
		PIItem Same = Inventory.Get(cNameSect().c_str(), true);
		if (Same && Inventory.InRuck(Same))
		{
			if (SlotItem)
			{
				Inventory.Ruck(SlotItem);
			}
			Inventory.Slot(GRENADE_SLOT, Same, true);
		}
	}

	if (Inventory.EnsureSlotItemFromRuck(GRENADE_SLOT))
	{
		Inventory.Activate(GRENADE_SLOT);
	}
	else if (CActor* pActor = Owner.cast_actor())
	{
		pActor->OnPrevWeaponSlot();
	}
}

void CGrenade::FastThrow()
{
	m_constpower = true;
	m_throw = false;

	setup_throw_params(true);
	Throw();
}

void CGrenade::Destroy()
{
	// Generate Expode event
	Fvector normal;

	if (m_destroy_callback)
	{
		m_destroy_callback(this);
		m_destroy_callback = destroy_callback(nullptr);
	}

	FindNormal(normal);
	CExplosive::GenExplodeEvent(Position(), normal);
}


bool CGrenade::Useful() const
{

	bool res = (/* !m_throw && */ m_dwDestroyTime == 0xffffffff && CExplosive::Useful() && TestServerFlag(CSE_ALifeObject::flCanSave));

	return res;
}

void CGrenade::OnEvent(NET_Packet& P, u16 type) 
{
	inherited::OnEvent			(P,type);
	CExplosive::OnEvent			(P,type);
}

void CGrenade::OnAnimationEnd(u8 state) 
{
	switch(state)
	{
	case eThrowEnd:
	{
		if (m_released)
		{
			inherited::OnAnimationEnd(state);
		}
		else
		{
			SwitchState(eHidden);
		}
		break;
	}
	case eShowing:
	{
		setVisible(true);
		SwitchState(eIdle);
		break;
	}
	default : inherited::OnAnimationEnd(state);
	}
}


void CGrenade::UpdateCL() 
{
	PROF_EVENT("CGrenade::UpdateCL")
	inherited::UpdateCL			();
	CExplosive::UpdateCL		();

	if(!IsGameTypeSingle())	make_Interpolation();
}


bool CGrenade::Action(u16 cmd, u32 flags) 
{
	if(inherited::Action(cmd, flags)) return true;

	switch(cmd) 
	{
	//переключение типа гранаты
	case kWPN_NEXT:
		{
            if (flags & CMD_START) 
			{
				if (m_pInventory)
				{
					for (PIItem item : m_pInventory->m_ruck)
					{
						CGrenade* pGrenade = item->cast_grenade();
						if (pGrenade && xr_strcmp(pGrenade->cNameSect(), cNameSect())) 
						{
							m_pInventory->PutGrenade(pGrenade);
							return true;
						}
					}
					return true;
				}
			}
			return true;
		};
	}
	return false;
}


bool CGrenade::NeedToDestroyObject()	const
{
	if ( IsGameTypeSingle()			) return false;
	if ( Remote()					) return false;
	if ( TimePassedAfterIndependant() > m_dwGrenadeRemoveTime)
		return true;

	return false;
}

ALife::_TIME_ID	 CGrenade::TimePassedAfterIndependant()	const
{
	if(!H_Parent() && m_dwGrenadeIndependencyTime != 0)
		return Level().timeServer() - m_dwGrenadeIndependencyTime;
	else
		return 0;
}

bool CGrenade::UsedAI_Locations		()
{
#pragma todo("Dima to Yura : It crashes, because on net_Spawn object doesn't use AI locations, but on net_Destroy it does use them")
	return inherited::UsedAI_Locations( );//m_dwDestroyTime == 0xffffffff;
}

void CGrenade::net_Relcase(CObject* O )
{
	CExplosive::net_Relcase(O);
	inherited::net_Relcase(O);
}

void CGrenade::DeactivateItem()
{
	//Drop grenade if primed
	StopCurrentAnimWithoutCallback();
	if (!GetTmpPreDestroy() && Local() && (GetState() == eThrowStart || GetState() == eReady || GetState() == eThrow))
	{
		if (m_pInventory->GetOwner())
		{
			if (CActor* pActor = m_pInventory->GetOwner()->cast_actor())
			{
				if (!pActor->g_Alive())
				{
					m_constpower = false;
					m_fThrowForce = 0;
				}
			}
		}
		Throw();
	};

	inherited::DeactivateItem();
}

bool CGrenade::GetBriefInfo( II_BriefInfo& info )
{
	VERIFY( m_pInventory );
	info.clear();

	info.name._set( m_nameShort );
	info.icon._set( cNameSect() );

	u32 ThisGrenadeCount	= m_pInventory->dwfGetSameItemCount( cNameSect().c_str(), true );
	
	string16 stmp;
	xr_sprintf( stmp, "%d", ThisGrenadeCount );
	info.cur_ammo._set( stmp );
	return true;
}
