#pragma once

enum class SurfaceSource : u8
{
	Level,
	World,
	Hud
};

struct SurfaceAim
{
	// Normalized screen coordinates. HUD and world share the view but not the projection.
	float X = 0.f;
	float Y = 0.f;

	Fvector Direction(const Fmatrix& View, const Fmatrix& Projection, float& ClipScale) const
	{
		Fvector Ray;
		Ray.set(View._13, View._23, View._33);
		Ray.mad(Fvector(View._11, View._21, View._31), X / Projection._11);
		Ray.mad(Fvector(View._12, View._22, View._32), Y / Projection._22);
		// Convert clipping depths to distances along the off-axis ray.
		ClipScale = Ray.magnitude();
		Ray.mul(1.f / ClipScale);
		return Ray;
	}
};

struct LevelSurfaceHit
{
	SurfaceSource Source = SurfaceSource::Level;
	Fvector Vertices[3];
	Fvector Position;
	Fvector2 UV;
	float Distance;
	u32 Visual;
	u32 Triangle;
	bool HasUV;
	shared_str BoneName;
	u16 BoneMaterial = u16(-1);
};

class ILevelSurfacePicker
{
public:
	virtual ~ILevelSurfacePicker() = default;
	virtual bool HasLevelGeometry() const = 0;
	virtual void Trace(const Fvector& Origin, const Fvector& Direction, float Near, float Far, xr_vector<LevelSurfaceHit>& Hits) = 0;
	virtual void SetDynamicCapture(bool Enabled, const SurfaceAim& Aim) = 0;
	virtual void AppendDynamicHits(xr_vector<LevelSurfaceHit>& Hits) const = 0;
	virtual void DrawMaterial(const LevelSurfaceHit& Hit) = 0;
};
