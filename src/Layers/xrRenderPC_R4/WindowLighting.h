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

class LightList
{
public:
	void Select(std::span<const Fbox> Bounds);
	void Upload() const;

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
};

void ApplyRigid(const Fbox& LocalBox, const Fmatrix& World);
}
