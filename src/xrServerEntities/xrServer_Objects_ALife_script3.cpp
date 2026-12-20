////////////////////////////////////////////////////////////////////////////
//	Module 		: xrServer_Objects_ALife_script3.cpp
//	Created 	: 19.09.2002
//  Modified 	: 04.06.2003
//	Author		: Dmitriy Iassenev
//	Description : Server objects for ALife simulator, script export, the third part
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "pch_script.h"
#include "xrServer_Objects_ALife_Monsters.h"
#include "xrServer_script_macroses.h"

//#ifdef XRGAME_EXPORTS
//#	include "alife_smart_terrain_task.h"
//#endif

using namespace luabind;

#pragma optimize("s",on)


void set_yaw (CSE_ALifeObjectPhysic *obj, const float yaw)
{
	obj->o_Angle.y = yaw;
}


static bool SetLightProperties(CSE_ALifeObjectHangingLamp* Lamp, const Fcolor& Tint,
    float Range, float ConeDegrees, const char* Bone, bool Spot, bool Shadows)
{
    if (!Lamp || !Bone || !*Bone || !std::isfinite(Range) || Range <= 0.f || Range > 1000.f ||
        !std::isfinite(ConeDegrees) || ConeDegrees <= 0.f || ConeDegrees >= 180.f ||
        !std::isfinite(Tint.r) || !std::isfinite(Tint.g) || !std::isfinite(Tint.b) || !std::isfinite(Tint.a))
    {
        return false;
    }
    Lamp->color = Tint.get();
    Lamp->brightness = 1.f;
    Lamp->range = Range;
    Lamp->spot_cone_angle = deg2rad(ConeDegrees);
    Lamp->light_main_bone = Bone;
    Lamp->light_ambient_bone = Bone;
    Lamp->flags.set(CSE_ALifeObjectHangingLamp::flPhysic, false);
    Lamp->flags.set(CSE_ALifeObjectHangingLamp::flTypeSpot, Spot);
    Lamp->flags.set(CSE_ALifeObjectHangingLamp::flCastShadow, Shadows);
    Lamp->flags.set(CSE_ALifeObjectHangingLamp::flVolumetric, Spot);
    return true;
}

void CSE_ALifeObjectHangingLamp::script_register(lua_State *L)
{
	module(L)[
		luabind_class_dynamic_alife2(
			CSE_ALifeObjectHangingLamp,
			"cse_alife_object_hanging_lamp",
			CSE_ALifeDynamicObjectVisual,
			CSE_PHSkeleton
		)
		.def("set_light_properties", &SetLightProperties)
	];
}
void CSE_ALifeObjectPhysic::script_register(lua_State *L)
{
	module(L)[
		luabind_class_dynamic_alife2(
			CSE_ALifeObjectPhysic,
			"cse_alife_object_physic",
			CSE_ALifeDynamicObjectVisual,
			CSE_PHSkeleton
		)
		.def("set_yaw",				&set_yaw)
	];
}

void CSE_ALifeSmartZone::script_register(lua_State *L)
{
	module(L)[
		luabind_class_zone2(
			CSE_ALifeSmartZone,
			"cse_alife_smart_zone",
			CSE_ALifeSpaceRestrictor,
			CSE_ALifeSchedulable
		)
	];
}
