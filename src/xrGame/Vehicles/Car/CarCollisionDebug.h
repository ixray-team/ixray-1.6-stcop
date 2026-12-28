#pragma once

#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
#include "../xrPhysics/PHContact.h"
#include "../xrPhysics/console_vars.h"

class CCar;
class IWriter;

class CarCollisionDebug
{
public:
	~CarCollisionDebug();
	static void Observe(const CPHContact& Contact, bool First, const SContactOrigin& Origin, bool Accepted);
	static void Sound(IPhysicsShellHolder* Object, const char* Source, const Fvector& Point);
	static void ImpactSound(IPhysicsShellHolder* Object, const char* Source, const Fvector& Point, const char* Result,
		float Volume, float Input, float Threshold, u32 RemainingMs = 0);
	static void Finish(CCar& Car, float Step);
	static void ResetEvent(CCar& Car, int Shapes);
	void Drain(CCar& Car);

private:
	struct Hit
	{
		uintptr_t Key = 0;
		u16 Bone = BI_NONE;
		bool Wheel = false;
		bool Accepted = false;
		bool Dynamic = false;
		const char* Shape = nullptr;
		SContactOrigin Origin;
		SContactImpulse Impulse;
		u16 CoverBone = BI_NONE;
		float CoverMargin = 0.f;
		bool CoverChecked = false;
		int Opposite = -1;
		float OppositeDot = 1.f, Lever = 0.f;
		Fvector Point{}, Normal{};
		float NormalChange = -1.f;
		float Depth = 0.f;
	};
	struct RecoverySample
	{
		SRecoveryTrace Event;
		int HitIndex = -1, Opposing = -1, OtherBodyOpposing = -1;
		u32 Age = 0, Window = 0;
		float Start = 0.f, Middle = 0.f, Progress = 0.f;
		u32 Split = 0;
		bool Candidate = false, OtherBodyCandidate = false;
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
		float Step = 0.f;
		bool Fixes = false;
		bool File = false;
		Fvector Velocity{};
		float SpeedDelta = 0.f;
		int ContactCountChange = 0;
		bool Comparable = false;
		xr_vector<Hit> Hits;
		xr_vector<RecoverySample> Recoveries;
		u32 Bodies = 0, EnabledBodies = 0, Resets = 0, ResetShapes = 0;
		u64 ResetStep = 0;
		bool Active = false, Enabled = false, Sleep = false, Wake = false;
		xr_vector<WheelSample> Wheels;
		const char* Trigger = nullptr;
		u32 Dropped = 0;
	};
	static constexpr u32 Capacity = 13;
	Frame History[Capacity];
	xr_vector<SRecoveryTrace> Queries;
	u32 PendingResets = 0, PendingShapes = 0;
	u64 PendingResetStep = 0;
	void CaptureRecovery(CCar& Car, Frame& Sample, const Frame& Previous, bool Continuous);
	u64 LastDump = 0, Tail = 0;
	bool HasDump = false;
	static Frame& Current(CCar& Car);
	struct Dump
	{
		Frame Sample;
		float Step = 0.f;
	};
	static constexpr u32 QueueSize = 128;
	Dump Pending[QueueSize];
	u32 Head = 0, Count = 0, Skipped = 0, LastFrame = u32(-1);
	size_t Line = 0;
	IWriter* Output = nullptr;
	xr_string Batch;
	bool OpenFailed = false;
	void CloseOutput();
	void Queue(const Frame& Sample, float EventStep = 0.f);
	void PrintLine(CCar& Car, const Frame& Sample, size_t Index);
};
#endif
