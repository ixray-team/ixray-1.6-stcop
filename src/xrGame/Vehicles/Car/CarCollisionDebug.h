#pragma once

#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
#include "../xrPhysics/PHContact.h"
#include "../xrPhysics/console_vars.h"

class CCar;

class CarCollisionDebug
{
public:
	static void Observe(const CPHContact& Contact, bool First, const SContactOrigin& Origin, bool Accepted);
	static void Sound(IPhysicsShellHolder* Object, const char* Source, const Fvector& Point);
	static void ImpactSound(IPhysicsShellHolder* Object, const char* Source, const Fvector& Point, const char* Result,
		float Volume, float Input, float Threshold, u32 RemainingMs = 0);
	static void Finish(CCar& Car, float Step);

private:
	struct Hit
	{
		u16 Bone = BI_NONE;
		bool Wheel = false;
		bool Accepted = false;
		bool Dynamic = false;
		const char* Shape = nullptr;
		SContactOrigin Origin;
		Fvector Point{}, Normal{};
		float Depth = 0.f;
	};
	struct WheelSample
	{
		u16 Bone = BI_NONE;
		float Travel = 0.f, Delta = 0.f, RelativeSpeed = 0.f, Depth = 0.f;
		u32 Contacts = 0;
		const char* Support = "none";
	};
	struct Frame
	{
		u64 Number = u64(-1);
		Fvector Velocity{};
		float SpeedDelta = 0.f;
		xr_vector<Hit> Hits;
		xr_vector<WheelSample> Wheels;
		const char* Trigger = nullptr;
		u32 Dropped = 0;
	};
	static constexpr u32 Capacity = 13;
	Frame History[Capacity];
	u64 LastDump = 0, Tail = 0;
	bool HasDump = false;
	static Frame& Current(CCar& Car);
	static void Print(CCar& Car, const Frame& Sample);
};
#endif
