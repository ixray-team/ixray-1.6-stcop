#include "StdAfx.h"

#include "Shell.h"
#include "ShellManager.h"

#include "Level.h"
#include "Weapon.h"
#include "HUDManager.h"
#include "PhysicsShellHolder.h"
#include "../xrEngine/xr_ioc_cmd.h"
#include "../xrPhysics/PHContact.h"
#include "../xrPhysics/PhysicsExternalCommon.h"
#include "../xrEngine/GameMtlLib.h"

bool CShell::net_Spawn(CSE_Abstract* e)
{
	if (!inherited::net_Spawn(e))
	{
		return false;
	}

	if (CSE_Shell* se = smart_cast<CSE_Shell*>(e))
	{
		params.weapon_id = se->weapon_id;
		params.dir = se->eject_dir;
		params.lin_vel = se->parent_vel;
		params.speed = se->eject_speed;
		params.dispersion = se->eject_dispersion_angle;
	}

	bounce = .5f;
	bounce_vel = 0.4f;

	CPhysicsShell* ph_shell = PPhysicsShell();
	ph_shell->DisableCharacterCollision();
	ph_shell->SetAirResistance(0.f, 0.f);
	ph_shell->set_DynamicLimits(default_l_limit, max_spin);
	ph_shell->SetSmall();
	ph_shell->set_ObjectContactCallback(ContactCallback);
	need_eject = true;

	return true;
}

void CShell::UpdateCL()
{
	if (need_eject)
	{
		Eject();
		need_eject = false;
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
	CPhysicObject::net_Relcase(O);
	Level().ShellManager().net_Relcase(O);
}

void CShell::ContactCallback(bool& do_collide, bool bo1, CPHContact& c, SGameMtl* /*material_1*/, SGameMtl* /*material_2*/)
{
	IPhysicsShellHolder* object = c.GetObject(bo1);

	if (object == nullptr)
	{
		return;
	}

	CShell* shell = smart_cast<CShell*>(object);

	if (shell == nullptr)
	{
		return;
	}

	c.SetBounce(shell->bounce, shell->bounce_vel);
}

void CShell::Eject()
{
	if (CPhysicsShell* physic_shell = PPhysicsShell())
	{
		if (auto p_sync_obj = PHGetSyncItem(0))
		{
			if (auto object = Level().Objects.net_Find(params.weapon_id))
			{
				if (auto weapon = object->cast_weapon())
				{
					SPHNetState state;
					p_sync_obj->get_State(state);

					Fvector shell_point = weapon->GetShellEjectionPoint(cNameSect(), true);
					state.position = shell_point;
					state.previous_position = shell_point;

					p_sync_obj->set_State(state);

					CObject* owner = weapon->H_Root();
					if (!g_dedicated_server && owner->cast_actor())
					{
						auto* shellROS = renderable_ROS();
						auto* actorROS = owner->renderable_ROS();
						if (shellROS && actorROS)
						{
							shellROS->update_smooth(this);
							CopyMemory(shellROS->get_luminocity_hemi_cube(), actorROS->get_luminocity_hemi_cube(), 6 * sizeof(float));
						}
					}
				}
			}
		}

		Fvector velocity = params.lin_vel;
		Fvector spin = zero_vel;
		if (params.weapon_id == ALife::INVALID_OBJECT_ID && params.speed == 0.f)
		{
			// A motion mark supplies the full angular velocity in the direction field.
			spin = params.dir;
			physic_shell->set_DynamicLimits(default_l_limit, std::max(max_spin, spin.magnitude()));
		}
		else if (params.weapon_id != ALife::INVALID_OBJECT_ID || params.speed > 0.f)
		{
			velocity.random_dir(params.dir, deg2rad(params.dispersion));
			velocity.mul(params.speed * Random.randF(.8f, 1.2f)).add(params.lin_vel);
			spin.random_dir().mul(Random.randF(10.f, max_spin));
		}

		physic_shell->Enable();
		physic_shell->set_LinearVel(velocity);
		physic_shell->set_AngularVel(spin);

		Level().ShellManager().Push(this);
	}
}
