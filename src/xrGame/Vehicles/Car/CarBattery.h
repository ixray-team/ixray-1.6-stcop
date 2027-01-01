#pragma once

class NET_Packet;
class IReader;
class ISaveObject;

class CarBattery
{
public:
	void Configure(const char* Section);
	void Initialize();
	bool Enabled() const { return Item.size() != 0; }
	float GetCharge() const { return Enabled() ? float(Charge) : 1.f; }
	// Keep the original gauges and HUD on vehicles without battery simulation.
	float GetDisplayCharge() const { return Enabled() ? float(Charge) : -1.f; }
	bool SetCharge(float Value);
	bool CanStart() const;
	bool TryStart();
	bool CanReplace(const char* Section) const;
	float GetCurrentRatio(bool Running, bool Starting, float RpmFraction, bool HeadlightsOn) const;
	void Update(u32 Milliseconds, bool Running, bool Starting, float RpmFraction, bool HeadlightsOn);
	void Save(NET_Packet& Packet) const;
	void Load(IReader& Packet);
	void Serialize(ISaveObject& Object);

private:
	double GetNetRate(bool Running, bool Starting, float RpmFraction, bool HeadlightsOn) const;

	shared_str Item;
	// Avoid frame-rate dependent rounding when integrating small loads.
	double Charge = -1.;
	float InitialMin = 0.7f;
	float InitialMax = 0.7f;
	float StartCost = 0.02f;
	float ChargeRate = 0.001f;
	float LightRate = 0.0005f;

#ifdef IXRAY_UNIT_TEST
	friend bool ValidateCarBatteryForTest();
#endif
};
