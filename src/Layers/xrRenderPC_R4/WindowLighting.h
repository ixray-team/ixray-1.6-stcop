#pragma once

#include <span>

namespace WindowLighting
{
inline constexpr char Material[] = "models\\window";
inline constexpr u32 MaxLights = 4;

struct BoneBounds
{
	u32 Bone;
	Fbox Box;
};

// Rain drops on the outer side of the glass, per vehicle instance.
class GlassRain
{
public:
	void Update(const Fbox& WorldBox);
	float GetAmount() const { return Amount; }
	float GetTime() const { return Time; }

private:
	float Amount = 0.f;
	float Time = 0.f;
	u32 LastFrame = u32(-1);
	u32 LastRayPickTime = 0;
	bool HasRayPick = false;
	bool IsUnderCover = false;
	Fvector LastProbe = {};
};

class LightList
{
public:
	void Select(std::span<const Fbox> Bounds);
	void Upload(float RainAmount = 0.f, float RainTime = 0.f) const;

private:
	struct Source
	{
		u64 Id;
		Fvector Position;
		float InvRangeSquared;
		Fvector Direction;
		float CosOuter;
		Fvector4 Color;
	};
	Source Lights[MaxLights];
	u32 Count = 0;
};

struct Instance
{
	u32 Frame = u32(-1);
	Fmatrix World;
	xr_vector<Fbox> Bounds;
	LightList Lights;
	GlassRain Rain;
};

void ApplyRigid(const Fbox& LocalBox, const Fmatrix& World);
}
