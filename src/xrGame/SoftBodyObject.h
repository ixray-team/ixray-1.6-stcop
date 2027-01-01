#pragma once

#include "GameObject.h"

class ISoftBodyVisual;

// Prototype: game object that owns a soft body. The shape comes from a model with tetrahedra.
class CSoftBodyObject final : public CGameObject
{
	using inherited = CGameObject;

	float Density = 300.f;
	float EdgeCompliance = 1.e-4f;
	float VolumeCompliance = 0.f;
	float Damping = 0.5f;
	float Friction = 0.6f;
	float ContactRadius = 0.04f;
	float Skin = 0.005f;

	u32 BodyID = 0;
	float BoundsRadius = 0.5f;
	ISoftBodyVisual* Model = nullptr;
	xr_vector<Fvector> Pose;
	xr_vector<Fvector> LastPose;

	void CreateBody();
	void UpdateModel(const Fbox& Bounds);

public:
	void Load(const char* Section) override;
	bool net_Spawn(CSE_Abstract* ServerObject) override;
	void net_Destroy() override;
	void UpdateCL() override;

	void Center(Fvector& Result) const override;
	float Radius() const override;
	bool UsedAI_Locations() override { return false; }
};
