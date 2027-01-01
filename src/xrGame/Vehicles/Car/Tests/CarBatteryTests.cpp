#include "StdAfx.h"

#ifdef IXRAY_UNIT_TEST
#include "Vehicles/Car/CarBattery.h"
#include "../xrCore/FS.h"
#include "../xrCore/net_utils.h"

bool ValidateCarBatteryForTest()
{
	CarBattery Battery;
	NET_Packet Packet;
	// A car without battery_item has unlimited power, even with its lights on.
	Battery.Initialize();
	Battery.Update(3600000, false, false, 0.f, true);
	Battery.Save(Packet);
	if (Packet.B.data.size() != 0 || !Battery.TryStart() || Battery.GetCharge() != 1.f ||
		Battery.GetDisplayCharge() != -1.f || Battery.GetCurrentRatio(false, false, 0.f, true) != 0.f ||
		Battery.SetCharge(0.f) || Battery.CanReplace("medkit"))
	{
		return false;
	}

	Battery.Item = "medkit";
	Battery.Initialize();
	if (!Battery.CanReplace("medkit") || Battery.CanReplace("other") || Battery.SetCharge(-1.f) || Battery.SetCharge(2.f))
	{
		return false;
	}
	// With the headlights off a parked car must retain its nonzero charge.
	const float ParkedCharge = Battery.GetCharge();
	Battery.Update(60000, false, false, 0.f, false);
	if (Battery.GetCharge() != ParkedCharge)
	{
		return false;
	}
	// Every actual attempt costs the same, including failed ignition.
	for (int Attempt = 0; Attempt < 35; ++Attempt)
	{
		if (!Battery.TryStart())
		{
			return false;
		}
	}
	if (Battery.GetCharge() != 0.f || Battery.TryStart())
	{
		return false;
	}
	CarBattery Ranged = Battery;
	Ranged.Charge = -1.;
	Ranged.InitialMin = 0.32f;
	Ranged.InitialMax = 0.89f;
	Ranged.Initialize();
	const float Rolled = Ranged.GetCharge();
	Ranged.Initialize();
	if (Rolled < Ranged.InitialMin || Rolled > Ranged.InitialMax || Ranged.GetCharge() != Rolled)
	{
		return false;
	}

	Battery.SetCharge(0.019f);
	if (Battery.TryStart() || Battery.GetCharge() != 0.019f)
	{
		return false;
	}
	Battery.SetCharge(0.02f);
	if (!Battery.TryStart() || Battery.GetCharge() != 0.f)
	{
		return false;
	}

	Battery.Update(1000, true, true, 1.f, true);
	Battery.Update(1000, false, false, 1.f, false);
	if (Battery.GetCharge() != 0.f)
	{
		return false;
	}
	// At idle the default generator output only covers the headlights.
	Battery.Update(20000, true, false, 0.f, true);
	if (Battery.GetCharge() != 0.f)
	{
		return false;
	}
	Battery.Update(20000, true, false, 0.5f, false);
	if (!fsimilar(Battery.GetCharge(), 0.02f))
	{
		return false;
	}
	Battery.Update(20000, true, false, 0.5f, true);
	if (!fsimilar(Battery.GetCharge(), 0.03f))
	{
		return false;
	}
	Battery.Update(1000000, true, false, 1.f, false);
	if (Battery.GetCharge() != 1.f || Battery.CanReplace("medkit"))
	{
		return false;
	}

	// A full battery stays full when generation exceeds the light load.
	Battery.Update(20000, true, false, 1.f, true);
	if (Battery.GetCharge() != 1.f || !fsimilar(Battery.GetCurrentRatio(true, false, 1.f, true), 0.5f))
	{
		return false;
	}
	// Use Car Pack's headlight load and check both the meter and integrated charge.
	CarBattery Meter = Battery;
	Meter.LightRate = 0.0004f;
	Meter.SetCharge(0.7f);
	Meter.Update(10000, true, false, 0.f, true);
	if (!fsimilar(Meter.GetCharge(), 0.701f) ||
		!fsimilar(Meter.GetCurrentRatio(false, false, 0.f, true), -0.4f) ||
		!fsimilar(Meter.GetCurrentRatio(true, true, 1.f, true), -0.4f) ||
		!fsimilar(Meter.GetCurrentRatio(true, false, 0.f, true), 0.1f) ||
		!fsimilar(Meter.GetCurrentRatio(true, false, 0.25f, false), 0.75f) ||
		!fsimilar(Meter.GetCurrentRatio(true, false, 0.5f, true), 0.6f) ||
		!fsimilar(Meter.GetCurrentRatio(true, false, 1.f, false), 1.f))
	{
		return false;
	}
	Meter.ChargeRate = 0.f;
	if (Meter.GetCurrentRatio(true, false, 1.f, false) != 0.f || Meter.GetCurrentRatio(true, false, 0.f, true) != -1.f)
	{
		return false;
	}
	CarBattery Starting = Battery;
	Starting.Update(20000, true, true, 1.f, true);
	if (!fsimilar(Starting.GetCharge(), 0.99f))
	{
		return false;
	}
	// A light load above generator output discharges even a running car.
	CarBattery Overloaded = Battery;
	Overloaded.LightRate = 0.002f;
	Overloaded.Update(20000, true, false, 1.f, true);
	if (!fsimilar(Overloaded.GetCharge(), 0.98f) || Overloaded.GetCurrentRatio(true, false, 0.f, true) != -1.f)
	{
		return false;
	}
	Overloaded.Update(2000000, true, false, 1.f, true);
	if (Overloaded.GetCharge() != 0.f)
	{
		return false;
	}

	CarBattery Fast = Battery;
	for (int Index = 0; Index < 1000; ++Index)
	{
		Fast.Update(10, false, false, 0.f, true);
	}
	Battery.Update(10000, false, false, 0.f, true);
	if (!fsimilar(Battery.GetCharge(), 0.995f) || Battery.GetCharge() != Fast.GetCharge())
	{
		return false;
	}
	Battery.Update(2000000, false, false, 0.f, true);
	if (Battery.GetCharge() != 0.f)
	{
		return false;
	}

	// Battery data must never consume the script binder's next field.
	Battery.Save(Packet);
	Packet.w_u32(0x12345678);
	Packet.w_u32(0x87654321);
	IReader Reader(Packet.B.data.data(), Packet.B.data.size());
	Fast.Load(Reader);
	Fast.Initialize();
	if (Fast.GetCharge() != 0.f || Reader.tell() != 8 || Reader.r_u32() != 0x12345678)
	{
		return false;
	}
	Reader.seek(0);
	CarBattery Disabled;
	Disabled.Load(Reader);
	const intptr_t Binder = Reader.tell();
	if (Binder != 8 || Disabled.Enabled() || Disabled.GetCharge() != 1.f)
	{
		return false;
	}
	Fast.SetCharge(0.6f);
	Fast.Load(Reader);
	if (Reader.tell() != Binder || Fast.GetCharge() != 0.6f)
	{
		return false;
	}
	IReader Truncated(Packet.B.data.data(), Binder - 1);
	Fast.Load(Truncated);
	return Truncated.tell() == 0 && Fast.GetCharge() == 0.6f;
}
#endif
