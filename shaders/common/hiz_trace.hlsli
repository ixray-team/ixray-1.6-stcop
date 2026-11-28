/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Shaders
***************************************************************************************
* Anyone may use, copy, modify and distribute this shader file, changed or
* unchanged, as part of the IX-Ray engine, its games and their modifications.
* It may not be sold on its own.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of this file.
**************************************************************************************/
#ifndef HIZ_TRACE_HLSLI
#define HIZ_TRACE_HLSLI

// Stochastic Screen-Space Reflections, Tomasz Stachowiak (SIGGRAPH 2015).
// Hierarchical trace over the min-Z pyramid: the ray walks cell by cell in screen space
// (uv, device z), goes one level coarser after an empty cell and one level finer
// when it dips below the cell minimum. A hit is reported once it is below level 0.
Texture2D<float> s_hiz : register(t25);

// Rays just above a surface cannot use the coarse levels and step a pixel or two per iteration: the cap is the trace distance
#define HIZ_MAX_ITERATIONS 128
#define HIZ_ROUGH_ITERATIONS 24
#define HIZ_RAY_EPS 0.005f
#define HIZ_THICKNESS 0.5f
#define HIZ_THICKNESS_SCALE 0.05f

float HiZViewDepth(float Depth)
{
	return m_P._34 / (Depth - m_P._33);
}

// returns .xy where the ray meets the depth on the screen, .z the depth there, .w one on a hit. VslrStart: view-space
// length along the ray from which the cube march has to continue, -1 when the trace reached the sky at the fog distance
float4 HiZTrace(float3 Point, float3 Reflect, uint MaxIterations, out float VslrStart)
{
	// Keep the end point in front of the near plane
	float Near = -m_P._34 / m_P._33;
	float RayLength = Reflect.z < 0.0f ? min(fog_params.z, (Point.z - Near) * 0.99f / -Reflect.z) : fog_params.z;

	float4 StartProj = mul(m_P, float4(Point, 1.0f));
	float4 EndProj = mul(m_P, float4(Point + Reflect * RayLength, 1.0f));

	float3 Origin = StartProj.xyz * rcp(StartProj.w);
	float3 End = EndProj.xyz * rcp(EndProj.w);

	Origin.xy = Origin.xy * float2(0.5f, -0.5f) + 0.5f;
	End.xy = End.xy * float2(0.5f, -0.5f) + 0.5f;

	// Keep the sign of tiny components, the cell boundary choice depends on it
	float3 Dir = End - Origin;
	Dir = abs(Dir) > 1e-7f ? Dir : (Dir >= 0.0f ? 1e-7f : -1e-7f);

	float3 InvDir = rcp(Dir);

	// Ray leaves the screen or the depth range
	float3 TExit = ((Dir > 0.0f ? 1.0f : 0.0f) - Origin) * InvDir;
	float TMax = min(1.0f, min(TExit.x, min(TExit.y, TExit.z)));

	// The pyramid holds the view in its corner, a pixel a texel
	uint2 HizSize;
	uint HizLevels;
	s_hiz.GetDimensions(0, HizSize.x, HizSize.y, HizLevels);
	HizSize = uint2(pos_decompression_params2.xy);

	int MaxLevel = int(HizLevels) - 1;

	float2 CrossStep = Dir.xy >= 0.0f ? 1.0f : 0.0f;
	float2 CrossOffset = (Dir.xy >= 0.0f ? 1.0f : -1.0f) * HIZ_RAY_EPS / float2(HizSize);

	// Leave the origin pixel first, so the ray does not hit its own surface
	float2 Plane = (floor(Origin.xy * float2(HizSize)) + CrossStep) / float2(HizSize) + CrossOffset;
	float2 TPlane = (Plane - Origin.xy) * InvDir.xy;

	float T = min(TPlane.x, TPlane.y);
	float3 Ray = Origin + Dir * T;

	int Level = 0;
	uint Iteration = 0;
	bool Hold = false;

	[loop]
	while (Level >= 0 && Iteration < MaxIterations && T < TMax)
	{
		// Interior texels of level L cover [c, c + 1) << L pixels, the last one also covers the odd remainder
		uint2 CellCount = max(HizSize >> uint(Level), 1u);
		uint2 Cell = min(uint2(saturate(Ray.xy) * float2(HizSize)) >> uint(Level), CellCount - 1u);

		float SurfaceZ = s_hiz.Load(int3(Cell, Level)).x;

		uint2 Edge = Cell + uint2(CrossStep);
		Plane = float2(Edge >= CellCount ? HizSize : Edge << uint(Level)) / float2(HizSize) + CrossOffset;
		TPlane = (Plane - Origin.xy) * InvDir.xy;

		float TCell = min(TPlane.x, TPlane.y);
		float TSurface = Dir.z > 0.0f ? (SurfaceZ - Origin.z) * InvDir.z : 1e20f;

		bool Above = Ray.z < SurfaceZ;

		// Deeper than the thickness behind a level 0 surface the ray passes behind that object (grass, poles, characters)
		// and goes on pixel by pixel, instead of ending as a miss at the first one
		float SurfaceViewZ = HiZViewDepth(SurfaceZ);
		bool Behind = Level == 0 && !Above && HiZViewDepth(Ray.z) - SurfaceViewZ > max(HIZ_THICKNESS, SurfaceViewZ * HIZ_THICKNESS_SCALE);

		bool Skip = Above ? TCell < TSurface : Behind;

		T = Above ? min(TCell, TSurface) : (Behind ? TCell : T);
		Ray = Origin + Dir * T;

		// After a descent the parent cell has failed: going back up before the ray leaves it would fail again
		// and cost two iterations per cell, grazing rays then run out of iterations in blocks of coarse cells
		uint2 Parent = uint2(saturate(Ray.xy) * float2(HizSize)) >> uint(Level + 1);
		Hold = Behind || (Skip ? Hold && all(Parent == (Cell >> 1u)) : true);

		Level = Behind ? 0 : (Skip ? min(Level + (Hold ? 0 : 1), MaxLevel) : Level - 1);
		++Iteration;
	}

	bool Hit = Level < 0 && T < TMax && all(Ray.xy > 0.0f) && all(Ray.xy < 1.0f);

	float HitDepth = s_position.Load(int3(Ray.xy * pos_decompression_params2.xy, 0)).x;
	Hit = Hit && HitDepth > 0.02f && HitDepth < 1.0f;

	// Depth buffer has no thickness: reject rays which went too far behind the surface
	float SurfaceViewZ = HiZViewDepth(HitDepth);
	float Thickness = max(HIZ_THICKNESS, SurfaceViewZ * HIZ_THICKNESS_SCALE);
	Hit = Hit && HiZViewDepth(Ray.z) - SurfaceViewZ < Thickness;

	// Screen parameter to view-space length: 1/w is linear on screen
	float TEnd = min(T, TMax);
	// The ray escapes where its end at the fog distance shows the sky. Ending behind something drawn it passed behind that
	// out of sight, and taken as escaped every pane along a wall mirrored the dimmed sky up to the roofline across the
	// street, a grey diagonal: the cube is marched from the ray's start
	bool Reached = TEnd >= 1.0f && RayLength >= fog_params.z;
	bool Resolved = Reached && s_position.Load(int3(saturate(End.xy) * pos_decompression_params2.xy, 0)).x >= 1.0f;
	VslrStart = Resolved ? -1.0f : (Reached ? 0.0f : 0.9f * RayLength * TEnd * StartProj.w / lerp(EndProj.w, StartProj.w, TEnd));

	return float4(Ray.xy, HitDepth, Hit ? 1.0f : 0.0f);
}

#endif
