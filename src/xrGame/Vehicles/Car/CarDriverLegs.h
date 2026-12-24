#pragma once
#include "../xrEngine/bone.h"

class IRenderVisual;
class IKinematics;
class CActor;

// First-person legs rendered in a car from the local actor's legs_visual.
// The legs model skips player_hud and is drawn in the HUD pass after the
// first-person hands.
class CCarDriverLegs
{
public:
	enum class EMode : u8
	{
		Auto,
		None,
		On
	};

	CCarDriverLegs() = default;
	~CCarDriverLegs();

	CCarDriverLegs(const CCarDriverLegs&) = delete;
	CCarDriverLegs& operator=(const CCarDriverLegs&) = delete;

	// HUD section of the actor with a usable legs_visual: outfit, current
	// player HUD, then actor.player_hud_default. Auto requires the OGF to exist
	// in the VFS; On accepts the section even when its file is missing so Load
	// can report the error.
	static shared_str ResolveSection(CActor* Actor, EMode Mode);

	void Load(const shared_str& Section, EMode Mode);
	void Destroy();
	void Render(CActor* Driver, float VisualRotation) const;

	bool IsReady() const
	{
		return Ready && Visual != nullptr && Kinematics != nullptr;
	}

	const shared_str& SourceSection() const
	{
		return SourceSectionName;
	}

	EMode SourceMode() const
	{
		return SourceModeValue;
	}

private:
	IRenderVisual* Visual = nullptr;
	IKinematics* Kinematics = nullptr;
	shared_str SourceSectionName;
	EMode SourceModeValue = EMode::Auto;
	bool Ready = false;
};
