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

// How dry a surface is inside a cabin: 1 for an interior surface, 0 for a wet one, with a soft
// transition over Fade meters outside the volume. The fade only expands the box outwards, so the
// cabin itself stays completely dry, and the outer skin and roof, which face away from the center,
// are not dried at all. Fade is in model space meters, so the fade stays below the ground clearance
// of the box (see rain_cabin_min) and the ground under a car does not start drying.
float VehicleCabin_Dryness(float3 WorldPoint, float3 WorldNormal, float Fade)
{
	float Dry = 0.0f;

	[loop]
	for (uint Cabin = 0; Cabin < (uint)vehicle_cabin_count.x; ++Cabin)
	{
		float3 Point = VehicleCabin_ToModel(Cabin, WorldPoint);
		// Signed per-axis offset from the box: positive outside, negative inside
		float3 Outside = max(vehicle_cabin_min[Cabin].xyz - Point, Point - vehicle_cabin_max[Cabin].xyz);
		if (max(max(Outside.x, Outside.y), Outside.z) >= Fade)
		{
			continue;
		}

		// The facing test stays binary: a flat door has one normal, so only the distance fades
		float3 Normal = VehicleCabin_DirToModel(Cabin, WorldNormal);
		if (dot(Normal, vehicle_cabin_center[Cabin].xyz - Point) <= 0.0f)
		{
			continue;
		}

		float Distance = length(max(Outside, float3(0.0f, 0.0f, 0.0f))); // 0 inside, Euclidean outside
		Dry = max(Dry, 1.0f - smoothstep(0.0f, Fade, Distance));
	}
	return Dry;
}

#endif
