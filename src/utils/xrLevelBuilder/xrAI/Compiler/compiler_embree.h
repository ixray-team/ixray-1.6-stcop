#pragma once
#include "../../xrLC/Light/Embree/EmbreeGeometryBuilder.h"

#include <embree4/rtcore.h>

struct CoverRay
{
	Fvector Direction;
	float Range;
};

class CEmbreeRayTracer
{
private:
	RTCDevice EmbreeDevice = nullptr;
	RTCScene Scene = nullptr;
	bool UsePackets = false;

	void LoadGeomBuffer();

public:
	static constexpr u32 PacketSize = 8;
	TriangleContainer static_geom;

	void Initialize();
	void Deinitialize();

	void Trace(const Fvector& Origin, const CoverRay* Rays, u32 Count, float* Energy) const;
};

extern CEmbreeRayTracer CAIRayTrace;
