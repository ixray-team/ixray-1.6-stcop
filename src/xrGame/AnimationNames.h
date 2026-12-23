#pragma once

class CStalkerAnimationNames
{
public:
	CStalkerAnimationNames();

	enum class ECollectionType
	{
		State,
		Weapon,
		WeaponAction,
		Movement,
		MovementAction,
		InPlace,
		Global,
		Head,
		Torso
	};

	// Positions in weapon_action_names.json.
	enum class WeaponAction : u32
	{
		Draw = 0,
		Attack = 1,
		Holster = 3,
		Reload = 4,
		Aim = 6,
		Walk = 7,
		Run = 8,
		Idle = 9,
		Strap = 11,
		Unstrap = 12,
		LookLeft = 13,
		LookRight = 14,
		Escape = 15
	};

private:
	void Load();

	xr_vector<shared_str> StateNames;
	xr_vector<shared_str> WeaponNames;
	xr_vector<shared_str> WeaponActionNames;
	xr_vector<shared_str> MovementNames;
	xr_vector<shared_str> MovementActionNames;
	xr_vector<shared_str> InPlaceNames;
	xr_vector<shared_str> GlobalNames;
	xr_vector<shared_str> HeadNames;
	xr_vector<shared_str> TorsoNames;

public:
	const xr_vector<shared_str>& GetCollection(ECollectionType Type) const &;
};

extern CStalkerAnimationNames GAnimationNames;
