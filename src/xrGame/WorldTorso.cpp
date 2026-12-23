#include "StdAfx.h"
#include "WorldTorso.h"
#include "Weapon.h"
#include "../xrEngine/SkeletonMotions.h"

bool WorldTorso::IsConfigured()
{
	return pSettings->section_exist("world_torso") && READ_IF_EXISTS(pSettings, r_bool, "world_torso", "enabled", true);
}

void WorldTorso::Load(IKinematicsAnimated* Skeleton)
{
	Profiles.clear();
	WeaponRuns.clear();
	Actions.clear();
	TraceNames.clear();
	if (!IsConfigured())
	{
		return;
	}

	static constexpr xr_string_view Names[] = {
		"0", "1", "2", "3", "4", "5", "6", "7", "8", "9", "10", "11", "mine", "13",
		"abakan", "bullpup", "8_mini", "ar", "machinegun", "p90", "bizon", "ar_mini", "groza", "svd",
		"2_gloff", "2_glon", "bullpup_gloff", "bullpup_glon", "ar_gloff", "ar_glon", "groza_gloff",
		"groza_glon", "sig550", "sig550_gloff", "sig550_glon", "abakan_gloff", "abakan_glon",
		"0+detector", "knife+detector", "pistol+detector", "6+detector", "pda", "item",
		"0+flashlight", "knife+flashlight", "pistol+flashlight", "6+flashlight"
	};
	static_assert(std::size(Names) == Count);
	const bool Trace = READ_IF_EXISTS(pSettings, r_bool, "world_torso", "trace", false);
	Profiles.resize(Count);
	for (u16 Bank = 0; Bank < Skeleton->LL_MotionsSlotCount(); ++Bank)
	{
		shared_motions Motions = Skeleton->LL_MotionsSlot(Bank);
		const auto* Cycles = Motions.cycle();
		if (!Cycles)
		{
			continue;
		}
		// An outfit may replace only the run cycle. Use the complete bank for
		// armed movement so the pelvis and both arms share the same pose.
		if (Bank && Cycles->contains("norm_run_fwd_0") && !Cycles->contains("norm_idle_0"))
		{
			auto Primary = Skeleton->LL_MotionsSlot(0);
			const auto* Base = Primary.cycle();
			if (Base)
			{
				for (const auto& [Name, Index] : *Cycles)
				{
					const xr_string_view Clip(*Name);
					if (Clip.starts_with("norm_run_") || (Clip.starts_with("norm_torso_") && Clip.ends_with("_aim_3")))
					{
						const auto Found = Base->find(Name);
						if (Found != Base->end())
						{
							WeaponRuns.emplace(MotionID(Bank, Index).val, MotionID(0, Found->second));
						}
					}
				}
			}
		}
		for (const auto& [Name, Index] : *Cycles)
		{
			xr_string_view Suffix(*Name);
			constexpr xr_string_view CrouchPrefix = "cr_torso_";
			constexpr xr_string_view StandPrefix = "norm_torso_";
			const bool Crouched = Suffix.starts_with(CrouchPrefix);
			if (!Crouched && !Suffix.starts_with(StandPrefix))
			{
				continue;
			}
			Suffix.remove_prefix(Crouched ? CrouchPrefix.size() : StandPrefix.size());
			// Pick longest prefix, e.g. 2_gloff before 2.
			u32 Slot = Count;
			size_t Length = 0;
			for (u32 I = 0; I < Count; ++I)
			{
				// Crouched detector clips use numeric slot aliases.
				auto Prefix = Names[I];
				if (Crouched && I == KnifeDetector && Suffix.starts_with("5+"))
				{
					Prefix = "5+detector";
				}
				else if (Crouched && I == PistolDetector && Suffix.starts_with("1+"))
				{
					Prefix = "1+detector";
				}
				if (Prefix.size() > Length && Suffix.size() > Prefix.size() && Suffix[Prefix.size()] == '_' && Suffix.starts_with(Prefix))
				{
					Slot = I;
					Length = Prefix.size();
				}
			}
			if (Slot == Count)
			{
				continue;
			}
			const MotionID Id(Bank, Index);
			const auto* Definition = Skeleton->LL_GetMotionDef(Id);
			if (!Definition || Definition->bone_or_part == u16(-1))
			{
				continue;
			}
			const shared_str Action(Suffix.data() + Length + 1);
			if (Trace)
			{
				TraceNames.emplace(Id.val, Name);
			}
			Actions.emplace(Id.val, Action);
			Profiles[Slot].Clips[Crouched][Action] = Id;
		}
	}
}

bool WorldTorso::IsDraw(MotionID Id) const
{
	const auto Found = Actions.find(Id.val);
	return Found != Actions.end() && Found->second == "draw_0";
}

MotionID WorldTorso::WeaponRun(MotionID Id) const
{
	const auto Found = WeaponRuns.find(Id.val);
	return Found == WeaponRuns.end() ? Id : Found->second;
}

void WorldTorso::TraceMotion(const char* Owner, MotionID Id) const
{
	if (!TraceNames.empty())
	{
		const auto Found = TraceNames.find(Id.val);
		if (Found != TraceNames.end())
		{
			Msg("* [world_torso] %s %s", Owner, *Found->second);
		}
	}
}

MotionID WorldTorso::Select(MotionID Base, u32 Slot, bool Crouched, const char* Action) const
{
	if (Slot >= Profiles.size())
	{
		return Base;
	}
	const auto& Clips = Profiles[Slot].Clips[Crouched];
	if (Action)
	{
		const auto Override = Clips.find(Action);
		if (Override != Clips.end())
		{
			return Override->second;
		}
	}
	const auto Source = Actions.find(Base.val);
	if (Source != Actions.end())
	{
		const auto Target = Clips.find(Source->second);
		if (Target != Clips.end())
		{
			return Target->second;
		}
	}
	return Base;
}

MotionID WorldTorso::SelectWeapon(MotionID Base, const CWeapon& Weapon, bool Crouched, const CBlend** ModelBlend) const
{
	if (ModelBlend)
	{
		*ModelBlend = nullptr;
	}
	u32 Slot = Weapon.WorldAnimationSlot();
	if (!Slot || Slot > LastSlot || !Enabled())
	{
		return Base;
	}
	const u32 State = Weapon.GetState();
	const bool Shooting = State == CWeapon::eFire || State == CWeapon::eFire2 || State == CWeapon::ePump;
	if (State == CWeapon::eReload || (Shooting && ModelBlend && Weapon.HasWorldShotPair()))
	{
		const char* Name = Weapon.WorldPairedAction(Shooting);
		if (Name)
		{
			const MotionID Paired = Select(MotionID(), Slot, Crouched, Name);
			if (Paired)
			{
				if (ModelBlend)
				{
					*ModelBlend = Weapon.WorldPairedBlend();
				}
				return Paired;
			}
		}
		else if (Shooting)
		{
			// State changes before OnShot starts the paired model cycle.
			return Select(Base, Slot, Crouched, Weapon.IsZoomed() ? "aim_0" : "aim_1");
		}
	}

	const char* Action = nullptr;
	if (State == CWeapon::eSwitch)
	{
		Action = "switch_gl";
	}
	else if (State == CWeapon::eReload)
	{
		if (Weapon.IsGrenadeMode() && Crouched && pSettings->section_exist("world_gl_props") &&
			!Profiles[Slot].Clips[true].contains("reload_0"))
		{
			return Select(Base, Slot, false, "reload_0");
		}
		if (Weapon.IsWorldPartialReload())
		{
			Action = "reload_half_0";
		}
		else if (Weapon.IsTriStateReload() && !Weapon.IsGrenadeMode())
		{
			// Keep higher-priority poses such as panic movement.
			const auto Source = Actions.find(Base.val);
			if (Source != Actions.end() && !xr_string_view(*Source->second).starts_with("reload_"))
			{
				return Select(Base, Slot, Crouched);
			}

			// The legacy slot may only have reload_0 while this profile has all stages.
			switch (Weapon.GetReloadState())
			{
			case CWeapon::eSubstateReloadInProcess:
				Action = "reload_1";
				break;
			case CWeapon::eSubstateReloadEnd:
				Action = "reload_2";
				break;
			default:
				Action = "reload_0";
				break;
			}
		}
		// Some attachment profiles only have standing clips.
		if (Crouched && !Weapon.IsGrenadeMode())
		{
			const auto& Clips = Profiles[Slot].Clips[true];
			const u32 BaseSlot = Weapon.BaseWorldAnimationSlot();
			if (BaseSlot && BaseSlot <= LastSlot && !Clips.contains("reload_0") && !(Action && Clips.contains(Action)))
			{
				Slot = BaseSlot;
			}
		}
		const MotionID Selected = Select(Base, Slot, Crouched, Action);
		const MotionID Reload = Selected ? Selected : Select({}, Slot, Crouched, "reload_0");
		if (Reload && ModelBlend && !Weapon.IsGrenadeMode() && !Weapon.IsTriStateReload())
		{
			*ModelBlend = Weapon.WorldPairedBlend();
		}
		return Reload;
	}
	return Select(Base, Slot, Crouched, Action);
}
