//////////////////////////////////////////////////////////////////////
// inventory_owner_info.h:	для работы с сюжетной информацией
//
//////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "pch_script.h"
#include "InventoryOwner.h"
#include "GameObject.h"
#include "xrMessages.h"
#include "ai_space.h"
#include "ai_debug.h"
#include "alife_simulator.h"
#include "alife_registry_container.h"
#include "script_game_object.h"
#include "Level.h"
#include "InfoPortion.h"
#include "alife_registry_wrappers.h"
#include "../xrScripts/script_callback_ex.h"
#include "game_object_space.h"
#include "xrServer_Objects_ALife_Monsters.h"

void  CInventoryOwner::OnEvent(NET_Packet& P, u16 type)
{
	switch (type)
	{
	case GE_MONEY:
	{
		u32 amount = P.r_u32();
		if (InfinitiveMoney())
		{
			m_money = std::max(m_money, amount);
		}
		else
		{
			m_money = amount;
		}
	}
	break;
	case GE_INFO_TRANSFER:
	{
		u16 id = 0;
		shared_str info_id;
		u8 add_info = 0;

		P.r_u16(id);				//отправитель
		P.r_stringZ(info_id);		//номер полученной информации
		P.r_u8(add_info);			//добавление или убирание информации

		if (add_info)
		{
			OnReceiveInfo(info_id);
		}
		else
		{
			OnDisableInfo(info_id);
		}
	}
	break;
	}
}

bool CInventoryOwner::OnReceiveInfo(shared_str info_id) const
{
	VERIFY(info_id.size());

	//добавить запись в реестр
	KNOWN_INFO_VECTOR& known_info = m_known_info_registry->registry().objects();
	auto it = std::find_if(known_info.begin(), known_info.end(), CFindByIDPred(info_id));

	if (known_info.end() == it)
	{
		known_info.emplace_back(info_id, Level().GetGameTime());
	}
	else
	{
		return false;
	}

#ifdef DEBUG
	if (psAI_Flags.test(aiInfoPortion))
	{
		Msg("[%s] Received Info [%s]", Name(), *info_id);
}
#endif

	//Запустить скриптовый callback
	const CGameObject* pThisGameObject = smart_cast<const CGameObject*>(this);
	VERIFY(pThisGameObject);

	CInfoPortion info_portion;
	info_portion.Load(info_id);

	//запустить скриптовые функции
	info_portion.RunScriptActions(pThisGameObject);

	//выкинуть те info portions которые стали неактуальными
	for (const shared_str& name : info_portion.DisableInfos())
	{
		TransferInfo(name, false);
	}

	return true;
}
#ifdef DEBUG
void CInventoryOwner::DumpInfo() const
{
	KNOWN_INFO_VECTOR& known_info = m_known_info_registry->registry().objects();

	Msg("------------------------------------------");
	Msg("Start KnownInfo dump for [%s]", Name());
	auto it = known_info.begin();
	for (int i = 0; it != known_info.end(); ++it, ++i) 
	{
		Msg("known info[%d]:%s", i, (*it).info_id.c_str());
	}

	Msg("------------------------------------------");

}
#endif

void CInventoryOwner::OnDisableInfo(shared_str info_id) const
{
	VERIFY(info_id.size());
	//удалить запись из реестра

#ifdef DEBUG
	if (psAI_Flags.test(aiInfoPortion))
		Msg("[%s] Disabled Info [%s]", Name(), info_id.c_str());
#endif

	KNOWN_INFO_VECTOR& known_info = m_known_info_registry->registry().objects();

	auto it = std::find_if(known_info.begin(), known_info.end(), CFindByIDPred(info_id));
	if (known_info.end() == it)
	{
		return;
	}

	known_info.erase(it);
}

void CInventoryOwner::TransferInfo(shared_str info_id, bool add_info) const
{
	VERIFY(info_id.size());

	// Single-player owners apply changes below. Replaying them can trigger XML disables twice.
	if (!IsGameTypeSingle())
	{
		const auto* Owner = smart_cast<const CObject*>(this);
		VERIFY(Owner);

		NET_Packet Packet;
		CGameObject::u_EventGen(Packet, GE_INFO_TRANSFER, Owner->ID());
		Packet.w_u16(Owner->ID());
		Packet.w_stringZ(info_id);
		Packet.w_u8(add_info ? 1 : 0);
		CGameObject::u_EventSend(Packet);
	}

	CInfoPortion info_portion;
	info_portion.Load(info_id);
	{
		if (add_info)
		{
			OnReceiveInfo(info_id);
		}
		else
		{
			OnDisableInfo(info_id);
		}
	}
}

bool CInventoryOwner::HasInfo(shared_str info_id) const
{
	VERIFY(info_id.size());
	const KNOWN_INFO_VECTOR* known_info = m_known_info_registry->registry().objects_ptr();
	if (!known_info)
	{
		return false;
	}

	if (std::find_if(known_info->begin(), known_info->end(), CFindByIDPred(info_id)) == known_info->end())
	{
		return false;
	}

	return true;
}

bool CInventoryOwner::GetInfo(shared_str info_id, INFO_DATA& info_data) const
{
	VERIFY(info_id.size());

	const KNOWN_INFO_VECTOR* known_info = m_known_info_registry->registry().objects_ptr();
	if (!known_info)
	{
		return false;
	}

	auto it = std::find_if(known_info->cbegin(), known_info->cend(), CFindByIDPred(info_id));
	if (known_info->cend() == it)
	{
		return false;
	}

	info_data = *it;
	return true;
}
