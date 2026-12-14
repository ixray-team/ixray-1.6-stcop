#ifndef VEHICLE_CABIN_HLSLI
#define VEHICLE_CABIN_HLSLI

// Vehicle cabins from cb_frame (CEffect_Rain shelters): the occupied car and the cars the actor sees.
// Cabin volumes are boxes in the vehicle's model space; all functions take world-space input.

float3 VehicleCabin_ToModel(uint Cabin, float3 WorldPoint)
{
	float3x4 Xform = float3x4(vehicle_cabin_xform[Cabin * 3], vehicle_cabin_xform[Cabin * 3 + 1], vehicle_cabin_xform[Cabin * 3 + 2]);
	return mul(Xform, float4(WorldPoint, 1.0f));
}

float3 VehicleCabin_DirToModel(uint Cabin, float3 WorldDir)
{
	float3x3 Xform = float3x3(vehicle_cabin_xform[Cabin * 3].xyz, vehicle_cabin_xform[Cabin * 3 + 1].xyz, vehicle_cabin_xform[Cabin * 3 + 2].xyz);
	return mul(Xform, WorldDir);
}

// Inside the cabin volume of the vehicle the view is inside (vehicle_cabin_center.w)
bool VehicleCabin_ContainsOccupied(float3 WorldPoint)
{
	// The cabin volumes clip growth only from the first-person cabin camera: from outside, the hole in
	// the grass and the bushes vanishing under a car are visible, so they stay in the world.
	if (vehicle_cabin_clip.x < 0.5f)
	{
		return false;
	}

	[loop]
	for (uint Cabin = 0; Cabin < (uint)vehicle_cabin_count.x; ++Cabin)
	{
		if (vehicle_cabin_center[Cabin].w < 0.5f)
		{
			continue;
		}

		float3 Point = VehicleCabin_ToModel(Cabin, WorldPoint);
		if (all(Point >= vehicle_cabin_min[Cabin].xyz) && all(Point <= vehicle_cabin_max[Cabin].xyz))
		{
			return true;
		}
	}
	return false;
}

// Under a cabin roof within its footprint, at any depth: grass roots lie on the ground at the model bottom,
// or below it on a slope
bool VehicleCabin_ContainsRoot(float3 WorldPoint)
{
	if (vehicle_cabin_clip.x < 0.5f)
	{
		return false;
	}

	[loop]
	for (uint Cabin = 0; Cabin < (uint)vehicle_cabin_count.x; ++Cabin)
	{
		float3 Point = VehicleCabin_ToModel(Cabin, WorldPoint);
		if (all(Point.xz >= vehicle_cabin_min[Cabin].xz) && all(Point <= vehicle_cabin_max[Cabin].xyz))
		{
			return true;
		}
	}
	return false;
}

// An interior surface: inside a cabin volume and facing its center (driver head).
// The outer skin and roof face away from it.
bool VehicleCabin_IsInterior(float3 WorldPoint, float3 WorldNormal)
{
	[loop]
	for (uint Cabin = 0; Cabin < (uint)vehicle_cabin_count.x; ++Cabin)
	{
		float3 Point = VehicleCabin_ToModel(Cabin, WorldPoint);
		if (any(Point < vehicle_cabin_min[Cabin].xyz) || any(Point > vehicle_cabin_max[Cabin].xyz))
		{
			continue;
		}

		float3 Normal = VehicleCabin_DirToModel(Cabin, WorldNormal);
		if (dot(Normal, vehicle_cabin_center[Cabin].xyz - Point) > 0.0f)
		{
			return true;
		}
	}
	return false;
}

#endif
