#include "StdAfx.h"
#include "Vehicles/Car/Car.h"
#include "Level.h"
#include "ui/UIGameCustom.h"
#include "../xrCore/Save/SaveInterface.h"
#include "../xrCore/net_utils.h"
#include <algorithm>

namespace CarBatteryStorage
{
	constexpr u32 Magic = 0x42415431; // BAT1

	float Fraction(float Value, float Fallback)
	{
		return _valid(Value) ? std::clamp(Value, 0.f, 1.f) : Fallback;
	}
}

void CarBattery::Configure(const char* Section)
{
	Item = IsGameTypeSingle() ? pSettings->r_string_wb_nullable(Section, "battery_item") : shared_str{};
	if (!Enabled())
	{
		return;
	}

	const auto Read = [Section](const char* Key, float Default)
	{
		return CarBatteryStorage::Fraction(pSettings->read_if_exists<float>(Section, Key, Default), Default);
	};
	const char* Initial = pSettings->read_if_exists<str_c>(Section, "battery_initial_charge", "");
	if (Initial && *Initial && _GetItemCount(Initial) == 2)
	{
		const Fvector2 Range = pSettings->r_fvector2(Section, "battery_initial_charge");
		InitialMin = CarBatteryStorage::Fraction(Range.x, 0.7f);
		InitialMax = CarBatteryStorage::Fraction(Range.y, 0.7f);
		if (InitialMin > InitialMax)
		{
			std::swap(InitialMin, InitialMax);
		}
	}
	else
	{
		InitialMin = InitialMax = Read("battery_initial_charge", 0.7f);
	}
	StartCost = Read("battery_start_consumption", 0.02f);
	ChargeRate = Read("battery_charge_rate", 0.001f);
	LightRate = Read("battery_light_consumption", 0.0005f);
}

void CarBattery::Initialize()
{
	// Client data has already had a chance to restore a previously rolled value.
	if (Enabled() && Charge < 0.)
	{
		Charge = InitialMin < InitialMax ? Random.randF(InitialMin, InitialMax) : InitialMin;
	}
}

bool CarBattery::SetCharge(float Value)
{
	if (!Enabled() || !_valid(Value) || Value < 0.f || Value > 1.f)
	{
		return false;
	}
	Charge = Value;
	return true;
}

bool CarBattery::CanStart() const
{
	// A float save/load round trip must not lose the last complete start.
	return !Enabled() || (Charge > 0. && Charge + 1.e-7 >= StartCost);
}

bool CarBattery::TryStart()
{
	if (!CanStart())
	{
		return false;
	}
	if (Enabled())
	{
		Charge -= StartCost;
		if (Charge < 1.e-7)
		{
			Charge = 0.;
		}
	}
	return true;
}

bool CarBattery::CanReplace(const char* Section) const
{
	return Enabled() && GetCharge() < 1.f && Section && xr_strcmp(Item.c_str(), Section) == 0;
}

double CarBattery::GetNetRate(bool Running, bool Starting, float RpmFraction, bool HeadlightsOn) const
{
	double NetRate = 0.;
	if (Running && !Starting)
	{
		const float Output = 0.5f + std::clamp(RpmFraction, 0.f, 0.5f);
		NetRate = double(ChargeRate) * Output;
	}
	if (HeadlightsOn)
	{
		NetRate -= LightRate;
	}
	return NetRate;
}

float CarBattery::GetCurrentRatio(bool Running, bool Starting, float RpmFraction, bool HeadlightsOn) const
{
	if (!Enabled())
	{
		return 0.f;
	}

	// Read generator output and load before the battery capacity clips the integrated charge.
	const double NetRate = GetNetRate(Running, Starting, RpmFraction, HeadlightsOn);
	if (ChargeRate == 0.f)
	{
		return NetRate < 0. ? -1.f : 0.f;
	}
	return float(std::clamp(NetRate / ChargeRate, -1., 1.));
}

void CarBattery::Update(u32 Milliseconds, bool Running, bool Starting, float RpmFraction, bool HeadlightsOn)
{
	if (!Enabled())
	{
		return;
	}
	const double Seconds = double(Milliseconds) / 1000.;
	const double NetRate = GetNetRate(Running, Starting, RpmFraction, HeadlightsOn);
	Charge = std::clamp(Charge + Seconds * NetRate, 0., 1.);
}

void CarBattery::Save(NET_Packet& Packet) const
{
	if (Enabled())
	{
		Packet.w_u32(CarBatteryStorage::Magic);
		Packet.w_float(GetCharge());
	}
}

void CarBattery::Load(IReader& Packet)
{
	// Older saves may have script binder data immediately after the glass.
	if (Packet.elapsed() < intptr_t(sizeof(u32) + sizeof(float)))
	{
		return;
	}
	const intptr_t Start = Packet.tell();
	if (Packet.r_u32() != CarBatteryStorage::Magic)
	{
		Packet.seek(Start);
		return;
	}
	SetCharge(Packet.r_float());
}

void CarBattery::Serialize(ISaveObject& Object)
{
	if (Object.IsSave() && !Enabled())
	{
		return;
	}
	BEGIN_CHUNK(Object, "CCar::battery")
	{
		float Value = GetCharge();
		Object << Value;
		if (!Object.IsSave())
		{
			SetCharge(Value);
		}
	}
}

float CCar::GetBatteryCharge()
{
	// A Lua spawn callback may query a fresh car before net_Spawn returns.
	Battery.Initialize();
	return Battery.GetCharge();
}

bool CCar::HasElectricalPower() const
{
	return b_engine_on || Battery.GetCharge() > 0.f;
}

bool CCar::CanReplaceBattery(const char* Section) const
{
	return !b_exploded && !b_engine_on && !b_starting && Battery.CanReplace(Section);
}

float CCar::BatteryRpmFraction() const
{
	const float Range = m_max_rpm - m_min_rpm;
	return Range > EPS ? (m_current_rpm - m_min_rpm) / Range : 0.f;
}

void CCar::UpdateBattery(u32 Milliseconds)
{
	if (!Battery.Enabled() || b_exploded || getDestroy() || m_has_saved_runtime_state)
	{
		return;
	}
	// The automatic cabin light follows the doors, not the headlight switch.
	Battery.Update(Milliseconds, b_engine_on, b_starting, BatteryRpmFraction(), HasElectricalPower() && m_lights.HasLoad());
	if (!HasElectricalPower() && (m_lights.IsOn() || m_indoorlights.IsOn()))
	{
		for (auto& Hideaway : headlight_hideaways)
		{
			Hideaway.Switch(false);
		}
		TurnOffAllLights();
		SyncServerRuntimeState();
	}
}

void CCar::NotifyBatteryLow()
{
	if (auto* UI = CurrentGameUI(); UI && OwnerActor())
	{
		UI->AddHudMessage("st_car_battery_low", nullptr, "car_battery_low");
	}
}
