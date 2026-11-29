#include "StdAfx.h"
#include "Bolt.h"
#include "../xrPhysics/PhysicsShell.h"
#include "../xrEngine/xr_level_controller.h"
#include "Level.h"
#include "InventoryOwner.h"
#include "ai_object_location.h"

void CBolt::PrepareThrow()
{
	inherited::PrepareThrow();
	set_destroy_time(u32(m_dwDestroyTimeMax / phTimefactor));
	SetInitiator(H_Parent()->ID());
}

void CBolt::OnThrowFinished(CInventoryOwner& Owner)
{
	if (OnServer())
	{
		CGameObject* Object = smart_cast<CGameObject*>(&Owner);
		Level().spawn_item(*cNameSect(), Object->Position(), g_dedicated_server ? u32(-1) : Object->ai_location().level_vertex_id(), Object->ID());
	}
}

bool CBolt::Useful() const
{
	return false;
}

bool CBolt::Action(u16 cmd, u32 flags) 
{
	if (inherited::Action(cmd, flags))
	{
		return true;
	}

	return false;
}

void CBolt::activate_physic_shell()
{
	inherited::activate_physic_shell();
	m_pPhysicsShell->SetAirResistance(.0001f);
}

void CBolt::SetInitiator(ALife::_OBJECT_ID id)
{
	m_thrower_id = id;
}

ALife::_OBJECT_ID	CBolt::Initiator()
{
	return m_thrower_id;
}

void CBolt::FastThrow()
{
	m_constpower = true;
	m_throw = false;

	setup_throw_params(true);
	Throw();
}