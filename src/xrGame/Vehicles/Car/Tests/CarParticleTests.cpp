#include "StdAfx.h"

#ifdef IXRAY_UNIT_TEST
#include "GamePersistent.h"
#include "ParticlesObject.h"
#include "../Include/xrRender/EnvironmentRender.h"
#include "../Include/xrRender/particles_systems_library_interface.hpp"
#include <cstring>

bool ValidateCarParticlesForTest()
{
	if (g_dedicated_server)
	{
		return true;
	}

	// Use the loaded game's library rather than assuming any one stock effect exists.
	shared_str First;
	shared_str Second;
	const auto& Library = GamePersistent().Environment().m_pRender->particles_systems_library();
	for (const shared_str& Name : Library.vec_all_particles())
	{
		if (!Particles::EffectExists(*Name) || std::strpbrk(*Name, ",; \t\r\n\"") || Name == First)
		{
			continue;
		}
		if (!First)
		{
			First = Name;
			continue;
		}
		Second = Name;
		break;
	}
	if (!Second || Particles::EffectExists("__ixray_missing_fx"))
	{
		return false;
	}

	xr_string Config = "[damage_particles]\ncar_damage_particles1 = ";
	Config += *First;
	Config += "\ncar_damage_particles2 = ";
	Config += *Second;
	Config += ", ";
	Config += *First;
	Config += "\ncar_damage_particles3 = , __ixray_missing_fx, , ";
	Config += *First;
	Config += ", ";
	Config += *Second;
	Config += "\nmissing = __ixray_missing_fx, __ixray_missing_fx\nempty = \n";
	IReader Reader(Config.data(), Config.size());
	CInifile Ini(&Reader, nullptr);
	constexpr const char* Section = "damage_particles";
	return Particles::ReadEffect(Ini, Section, "car_damage_particles1") == First &&
		Particles::ReadEffect(Ini, Section, "car_damage_particles2", *First) == Second &&
		Particles::ReadEffect(Ini, Section, "car_damage_particles3", *Second) == First &&
		!Particles::ReadEffect(Ini, Section, "missing") &&
		Particles::ReadEffect(Ini, Section, "missing", *Second) == Second &&
		!Particles::ReadEffect(Ini, Section, "empty") &&
		!Particles::ReadEffect(Ini, Section, "absent") &&
		Particles::ReadEffect(Ini, Section, "absent", *First) == First;
}
#endif
