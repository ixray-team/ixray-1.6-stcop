#include "StdAfx.h"

#include "Shell.h"
#include "ShellManager.h"

#include "Level.h"
#include "Weapon.h"
#include "HUDManager.h"
#include "PhysicsShellHolder.h"
#include "../xrEngine/xr_ioc_cmd.h"
#include "../xrPhysics/PHShell.h"
#include "../xrPhysics/ExtendedGeom.h"
#include "../xrPhysics/PhysicsExternalCommon.h"
#include "../xrEngine/GameMtlLib.h"

static_assert(CShell::HasExplicitVelocities(ALife::INVALID_OBJECT_ID, 0.f));
static_assert(!CShell::HasExplicitVelocities(ALife::INVALID_OBJECT_ID, 1.f));
static_assert(!CShell::HasExplicitVelocities(1, 0.f));

bool CShell::net_Spawn(CSE_Abstract* e)
{
	auto* ServerShell = smart_cast<CSE_Shell*>(e);
	if (!ServerShell || !inherited::net_Spawn(e))
	{
		return false;
	}

	RefreshPoint = ServerShell->weapon_id != ALife::INVALID_OBJECT_ID;
	const auto Source = RefreshPoint ? ServerShell->weapon_id : Level().ShellManager().TakeSource(ServerShell->s_name, ServerShell->o_Position);
	auto* Object = Source != ALife::INVALID_OBJECT_ID ? Level().Objects.net_Find(Source) : nullptr;
	SourceWeapon = Object ? Object->cast_weapon() : nullptr;

	if (HasExplicitVelocities(ServerShell->weapon_id, ServerShell->eject_speed))
	{
		LinearVelocity = ServerShell->parent_vel;
		AngularVelocity = ServerShell->eject_dir;
	}
	else
	{
		LinearVelocity.random_dir(ServerShell->eject_dir, deg2rad(ServerShell->eject_dispersion_angle));
		LinearVelocity.mul(ServerShell->eject_speed * Random.randF(.8f, 1.2f)).add(ServerShell->parent_vel);
		AngularVelocity.random_dir().mul(Random.randF(10.f, MaxSpin));
	}

	CPhysicsShell* Physics = PPhysicsShell();
	Physics->DisableCharacterCollision();
	Physics->SetAirResistance(0.f, 0.f);
	Physics->set_DynamicLimits(default_l_limit, std::max(MaxSpin, AngularVelocity.magnitude()));
	Physics->SetSmall();
	Physics->set_ObjectContactCallback(ContactCallback);
	NeedEject = true;

	return true;
}

void CShell::UpdateCL()
{
	if (NeedEject)
	{
		Eject();
		NeedEject = false;
	}

	inherited::UpdateCL();
}

void CShell::PH_A_CrPr()
{
}

void CShell::PH_B_CrPr()
{
}

void CShell::net_Relcase(CObject* O)
{
	if (O == SourceWeapon)
	{
		SourceWeapon = nullptr;
	}
	inherited::net_Relcase(O);
}

void CShell::net_Destroy()
{
	Level().ShellManager().Remove(this);
	inherited::net_Destroy();
}

void CShell::ContactCallback(bool& do_collide, bool bo1, dContact& c, SGameMtl* /*material_1*/, SGameMtl* /*material_2*/)
{
	dxGeomUserData* data = retrieveGeomUserData(bo1 ? c.geom.g1 : c.geom.g2);

	if (data == nullptr || data->ph_ref_object == nullptr)
	{
		return;
	}

	CShell* shell = smart_cast<CShell*>(data->ph_ref_object);

	if (shell == nullptr)
	{
		return;
	}

	c.surface.bounce = 0.5f;
	c.surface.bounce_vel = 0.4f;
	c.surface.mode |= dContactBounce;
}

void CShell::Eject()
{
	auto* Physics = PPhysicsShell();
	if (!Physics)
	{
		return;
	}

	if (auto* Weapon = SourceWeapon)
	{
		if (auto* Sync = RefreshPoint ? PHGetSyncItem(0) : nullptr)
		{
			SPHNetState State;
			Sync->get_State(State);
			State.position = Weapon->GetShellEjectionPoint(cNameSect(), true);
			State.previous_position = State.position;
			Sync->set_State(State);
		}

		CObject* Owner = Weapon->H_Root();
		if (!g_dedicated_server && Owner->cast_actor())
		{
			auto* ShellROS = renderable_ROS();
			auto* ActorROS = Owner->renderable_ROS();
			if (ShellROS && ActorROS)
			{
				ShellROS->update_smooth(this);
				std::copy_n(ActorROS->get_luminocity_hemi_cube(), 6, ShellROS->get_luminocity_hemi_cube());
			}
		}
	}

	SourceWeapon = nullptr;
	Physics->Enable();
	Physics->set_LinearVel(LinearVelocity);
	Physics->set_AngularVel(AngularVelocity);
	Level().ShellManager().Push(this);
}
