#pragma once
extern ContactCallbackFun *ContactShotMark;
extern ContactCallbackFun *CharacterContactShotMark;

namespace XRay::Physics::CollideSound
{
	// Returns false if a collide sound was already started near Position recently
	// Prevents dozens of contact points per physics step from stacking the same sound
	bool TryAcquire(const Fvector& Position);
}
