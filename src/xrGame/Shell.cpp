#include "StdAfx.h"

#include "Shell.h"
#include "ShellManager.h"
#include "ImUtils/HudShellTuner.h"

#include "Level.h"
#include "Weapon.h"
#include "HUDManager.h"
#include "PhysicsShellHolder.h"
#include "../xrEngine/xr_ioc_cmd.h"
#include "../xrPhysics/PHContact.h"
#include "../xrPhysics/PhysicsExternalCommon.h"
#include "../xrEngine/GameMtlLib.h"
#include "../xrEngine/vis_common.h"
#include "../Include/xrRender/RenderVisual.h"

static_assert(CShell::HasExplicitVelocities(ALife::INVALID_OBJECT_ID, 0.f));
static_assert(!CShell::HasExplicitVelocities(ALife::INVALID_OBJECT_ID, 1.f));
static_assert(!CShell::HasExplicitVelocities(1, 0.f));

bool CShell::net_Spawn(CSE_Abstract* e)
{
	auto* se = smart_cast<CSE_Shell*>(e);
	if (!se || !inherited::net_Spawn(e))
	{
		return false;
	}

	refresh_point = se->weapon_id != ALife::INVALID_OBJECT_ID;
	const auto source = refresh_point ? se->weapon_id : Level().ShellManager().TakeSource(se->s_name, se->o_Position);
	auto* object = source != ALife::INVALID_OBJECT_ID ? Level().Objects.net_Find(source) : nullptr;
	source_weapon = object ? object->cast_weapon() : nullptr;

	if (HasExplicitVelocities(se->weapon_id, se->eject_speed))
	{
		linear_velocity = se->parent_vel;
		angular_velocity = se->eject_dir;
	}
	else
	{
		linear_velocity.random_dir(se->eject_dir, deg2rad(se->eject_dispersion_angle));
		linear_velocity.mul(se->eject_speed * Random.randF(.8f, 1.2f)).add(se->parent_vel);
		angular_velocity.random_dir().mul(Random.randF(10.f, max_spin));
	}

	hud_ejection = !g_dedicated_server && source_weapon && source_weapon->H_Parent() == Level().CurrentViewEntity() &&
		source_weapon->GetHUDmode() && source_weapon->HudItemData();
	if (hud_ejection)
		hud_origin.sub(se->o_Position, Device.vCameraPosition);
#ifdef DEBUG_DRAW
	TrackEjection = false;
#endif

	CPhysicsShell* ph_shell = PPhysicsShell();
	ph_shell->DisableCharacterCollision();
	ph_shell->SetAirResistance(0.f, 0.f);
	ph_shell->set_DynamicLimits(default_l_limit, std::max(max_spin, angular_velocity.magnitude()));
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

	if (hud_ejection)
	{
		// Measure travel relative to the camera so walking doesn't shorten the HUD pass.
		constexpr float hud_distance = 0.25f;
		const Fvector offset = Fvector().sub(Position(), Device.vCameraPosition);
		auto* view = Level().CurrentViewEntity();
		auto* actor = view ? view->cast_actor() : nullptr;
		hud_ejection = actor && actor->HUDview() && actor->g_Alive() &&
			offset.distance_to_sqr(hud_origin) < hud_distance * hud_distance;
	}
#ifdef DEBUG_DRAW
	if (TrackEjection)
	{
		TrackEjection = HudShellTuner::Sample(*this, hud_ejection);
	}
#endif
}

void CShell::renderable_Render()
{
	auto* view = hud_ejection ? Level().CurrentViewEntity() : nullptr;
	if (!view || ::Render->phase != IRender_interface::PHASE_NORMAL || ::Render->get_HUD() ||
		!psHUD_Flags.is(HUD_WEAPON | HUD_WEAPON_RT | HUD_WEAPON_RT2 | HUD_DRAW_RT2))
	{
		inherited::renderable_Render();
		return;
	}

	// Reproject the entire mesh so switching depth ranges preserves its screen footprint.
	Fmatrix pose = XFORM();
	Device.transform_world2hud(pose);
	pose.c.sub(Device.vCameraPosition);

	CObject::renderable_Render();
	::Render->set_HUD(true);
	::Render->set_Object(view->H_Root());
	::Render->set_Transform(pose);
	::Render->add_Visual(Visual());
	::Render->set_Transform(XFORM());
	::Render->set_Object(this);
	::Render->set_HUD(false);
	Visual()->getVisData().hom_frame = Device.dwFrame;
}

void CShell::PH_A_CrPr()
{
}

void CShell::PH_B_CrPr()
{
}

void CShell::net_Relcase(CObject* O)
{
	if (O == source_weapon)
		source_weapon = nullptr;
	inherited::net_Relcase(O);
}

void CShell::net_Destroy()
{
	Level().ShellManager().Remove(this);
	inherited::net_Destroy();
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

	if (do_collide)
	{
		shell->hud_ejection = false;
		if (!shell->IsRemoving() && shell->Local())
		{
			auto* Other = smart_cast<CPhysicsShellHolder*>(c.GetObject(!bo1));
			if (Other && Other->cast_car())
			{
				constexpr u32 CarContactLifetimeMs = 1500;
				shell->SetAutoRemove(CarContactLifetimeMs);
			}
		}
	}

	c.SetBounce(0.5f, 0.4f);
}

void CShell::Eject()
{
	auto* physics = PPhysicsShell();
	if (!physics)
		return;

	if (auto* weapon = source_weapon)
	{
		if (auto* sync = refresh_point ? PHGetSyncItem(0) : nullptr)
		{
			SPHNetState state;
			sync->get_State(state);
			state.position = weapon->GetShellEjectionPoint(cNameSect(), true);
			state.previous_position = state.position;
			sync->set_State(state);
			if (hud_ejection)
				hud_origin.sub(state.position, Device.vCameraPosition);
		}

#ifdef DEBUG_DRAW
		if (hud_ejection)
		{
			const Fvector Origin = refresh_point ? Fvector().add(Device.vCameraPosition, hud_origin) : Position();
			TrackEjection = HudShellTuner::Begin(*weapon, *this, Origin, linear_velocity, angular_velocity);
		}
#endif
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

	source_weapon = nullptr;
	physics->Enable();
	physics->set_LinearVel(linear_velocity);
	physics->set_AngularVel(angular_velocity);
	Level().ShellManager().Push(this);
}
