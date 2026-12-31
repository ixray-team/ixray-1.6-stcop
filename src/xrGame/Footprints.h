#pragma once

#include "../Include/xrRender/FactoryPtr.h"
#include "../Include/xrRender/WallMarkArray.h"

// Marks which the feet of one kind of creature leave on the ground.
//
// The section [footprints] switches them on: its lines map the step_params section of a creature to a list
// of mark sections, the first one that accepts the material of the ground is used. The line "footprints" in
// the section of a creature overrides that list. See docs/engine/footprints.md.
class CFootprints
{
	struct SMark
	{
		xr_vector<shared_str> Materials;
		FactoryPtr<IWallMarkArray> Left;
		FactoryPtr<IWallMarkArray> Right;
		Fvector2 HalfSize; // across and along the foot
		Fvector2 Offset; // outwards and forward from the foot bone
		float Reach; // how far below the foot bone the ground may be
		float LifeTime;
	};

	xr_vector<SMark> Marks;
	float DistanceSqr = 0.0f;
	float Stride = 0.0f;

	void Load(const char* MarkSections);

public:
	// Creatures of one kind share the marks. Returns nullptr when the creature leaves none.
	static xr_shared_ptr<CFootprints> Create(const char* CreatureSection);

	// Metres between prints when they follow the way of the creature, 0 when they follow the step events
	float GetStride() const { return Stride; }

	bool IsNear(const Fvector& Point) const;
	void Place(const Fvector& Foot, const Fvector& Direction, bool IsLeft, CObject* Owner) const;
};
