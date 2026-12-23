#pragma once

struct LevelSurfaceHit
{
	Fvector Vertices[3];
	Fvector Position;
	Fvector2 UV;
	float Distance;
	u32 Visual;
	u32 Triangle;
	bool HasUV;
};

class ILevelSurfacePicker
{
public:
	virtual ~ILevelSurfacePicker() = default;
	virtual void Trace(const Fvector& Origin, const Fvector& Direction, float Near, float Far, xr_vector<LevelSurfaceHit>& Hits) = 0;
	virtual void DrawMaterial(const LevelSurfaceHit& Hit) = 0;
};
