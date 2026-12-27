#pragma once

#include "../../Include/xrRender/LevelSurfacePicker.h"

class DynamicSurfacePicker
{
	struct Vertex
	{
		Fvector Position;
		Fvector2 UV;
	};

	struct Model
	{
		xr_string ShaderName;
		xr_string Textures;
		xr_vector<Vertex> Vertices;
		xr_vector<u16> Indices;
		bool HasUV = false;

		void Load(const char* Name, bool ReadGeometry);
	};

	struct Material
	{
		shared_str Name;
		ref_shader Shader;
	};

	SurfaceAim Aim;
	Fvector Direction = {};
	float Near = 0.f;
	float Far = 0.f;
	u32 Frame = u32(-1);
	xr_vector<LevelSurfaceHit> Hits;
	xr_vector<Material> Materials;
	xr_hash_map<shared_str, Model> Models;
	xr_vector<Vertex> Skinned;

	Model& GetModel(const shared_str& Name, bool ReadGeometry);
	bool Skin(class CSkeletonX& Mesh, u32 Count, const Fmatrix& World);

public:
	~DynamicSurfacePicker();
	void SetCapture(bool Enabled, const SurfaceAim& Point);
	bool BeginPass(bool Hud);
	void Inspect(dxRender_Visual& Visual, const Fmatrix& Transform, float Lod, bool Hud);
	void AppendHits(xr_vector<LevelSurfaceHit>& Output) const;
	const Shader* DrawMaterial(const LevelSurfaceHit& Hit);
};
