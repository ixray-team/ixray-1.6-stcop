#pragma once

// A trace result is copied into the delayed hit event. Never keep pointers
// to the renderer, an OGF child or a pose across the simulation boundary.
struct SkeletonBulletHit
{
	Fvector Point{};
	Fvector Normal{};
	float Distance = 0.f;
	float U = 0.f;
	float V = 0.f;
	u32 Face = u32(-1);
	u32 Pane = u32(-1);
	u16 Bone = u16(-1);
	u16 Group = u16(-1);
	bool Glass = false;

	bool Valid() const { return Bone != u16(-1); }
};
