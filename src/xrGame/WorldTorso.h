#pragma once

#include "../Include/xrRender/animation_motion.h"

class CBlend;
class CWeapon;
class IKinematicsAnimated;

// Visual profiles are independent of inventory and AI action indices.
class WorldTorso
{
public:
	static constexpr u32 Svd = 23;
	static constexpr u32 LastSlot = 36;
	enum SpecialSlot : u32
	{
		Detector = LastSlot + 1,
		KnifeDetector,
		PistolDetector,
		BoltDetector,
		Pda,
		Item,
		Flashlight,
		KnifeFlashlight,
		PistolFlashlight,
		BoltFlashlight,
		Count
	};

	static bool IsConfigured();
	void Load(IKinematicsAnimated* Skeleton);
	MotionID Select(MotionID Base, u32 Slot, bool Crouched, const char* Action = nullptr) const;
	MotionID SelectWeapon(MotionID Base, const CWeapon& Weapon, bool Crouched, const CBlend** ModelBlend = nullptr) const;
	bool IsDraw(MotionID Id) const;
	bool Enabled() const { return !Profiles.empty(); }
	MotionID WeaponRun(MotionID Id) const;
	void TraceMotion(const char* Owner, MotionID Id) const;

private:
	struct Profile
	{
		xr_hash_map<shared_str, MotionID> Clips[2];
	};

	xr_vector<Profile> Profiles;
	xr_hash_map<u32, MotionID> WeaponRuns;
	xr_hash_map<u32, shared_str> Actions;
	xr_hash_map<u32, shared_str> TraceNames;
};
