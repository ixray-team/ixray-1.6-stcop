#pragma once

#include "../xrEngine/AI/alife_space.h"

// An optional response from the physical damage source, sampled before contact resolution.
// It travels with the winning contact; no object references survive the physics step.
struct SRagdollImpact
{
	ALife::_OBJECT_ID SourceID = ALife::INVALID_OBJECT_ID;
	Fvector Center{};
	Fvector MotionDirection{}; // Horizontal fallback for coincident centers.
	float SourceSpeed = 0.f; // m/s, including vertical motion.
	float TravelDistance = 0.f; // Requested horizontal displacement in meters.
	xr_optional<float> LaunchSpeed; // An engaged zero stops the body; absent preserves its native velocity.

	bool HasSource() const { return SourceID != ALife::INVALID_OBJECT_ID; }
};
