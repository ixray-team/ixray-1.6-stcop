#include "StdAfx.h"
#include "SoftBodyObject.h"
#include "../xrPhysics/SoftBody.h"
#include "../Include/xrRender/RenderVisual.h"
#include "../Include/xrRender/SoftBodyVisual.h"

#include <algorithm>

void CSoftBodyObject::Load(const char* Section)
{
	inherited::Load(Section);

	Density = pSettings->read_if_exists<float>(Section, "soft_density", Density);
	EdgeCompliance = pSettings->read_if_exists<float>(Section, "soft_compliance", EdgeCompliance);
	VolumeCompliance = pSettings->read_if_exists<float>(Section, "soft_volume_compliance", VolumeCompliance);
	Damping = pSettings->read_if_exists<float>(Section, "soft_damping", Damping);
	Friction = pSettings->read_if_exists<float>(Section, "soft_friction", Friction);
	ContactRadius = pSettings->read_if_exists<float>(Section, "soft_radius", ContactRadius);
	Skin = pSettings->read_if_exists<float>(Section, "soft_skin", Skin);

	clamp(Density, 10.f, 10000.f);
	clamp(EdgeCompliance, 0.f, 1.f);
	clamp(VolumeCompliance, 0.f, 1.f);
	clamp(Damping, 0.f, 100.f);
	clamp(Friction, 0.f, 2.f);
	clamp(Skin, 0.001f, 0.05f);
	clamp(ContactRadius, 0.005f, 0.1f);
}

bool CSoftBodyObject::net_Spawn(CSE_Abstract* ServerObject)
{
	if (!inherited::net_Spawn(ServerObject))
	{
		return false;
	}

	Model = Visual() ? Visual()->dcast_SoftBody() : nullptr;
	if (!Model)
	{
		Msg("! [%s]: a soft body needs a model with tetrahedra", *cNameSect());
	}
	// The model is shown after the first pose arrives.
	setVisible(false);
	setEnabled(true);
	CreateBody();
	return true;
}

void CSoftBodyObject::CreateBody()
{
#ifndef IXRAY_PHYSICS_BOX3D
	if (!Model)
	{
		return;
	}

	SSoftBodyParams Params;
	Params.Density = Density;
	Params.EdgeCompliance = EdgeCompliance;
	Params.VolumeCompliance = VolumeCompliance;
	Params.Damping = Damping;
	Params.Friction = Friction;
	Params.Skin = Skin;
	Params.Radius = ContactRadius;

	// The spawn point lies on the ground, so the bottom of the body goes above it.
	STetMesh Mesh;
	float Bottom = 0.f;
	for (const Fvector& Vertex : Model->GetTetVertices())
	{
		XFORM().transform_dir(Mesh.Vertices.emplace_back(), Vertex);
		Bottom = std::min(Bottom, Mesh.Vertices.back().y);
	}
	const xr_vector<u32>& Indices = Model->GetTetIndices();
	for (size_t First = 0; First + 3 < Indices.size(); First += 4)
	{
		Mesh.Tetrahedra.push_back({ { Indices[First], Indices[First + 1], Indices[First + 2], Indices[First + 3] } });
	}
	Fvector BodyCenter = Position();
	BodyCenter.y += Params.Radius - Bottom;
	BodyID = SoftBodies::Spawn(Mesh, BodyCenter, Params);
#endif
}

void CSoftBodyObject::net_Destroy()
{
#ifndef IXRAY_PHYSICS_BOX3D
	SoftBodies::Destroy(BodyID);
#endif
	BodyID = 0;
	Model = nullptr;
	LastPose.clear();
	inherited::net_Destroy();
}

void CSoftBodyObject::UpdateCL()
{
	inherited::UpdateCL();

#ifndef IXRAY_PHYSICS_BOX3D
	if (!Model)
	{
		return;
	}
	if (!BodyID)
	{
		// The world was frozen or busy during the spawn.
		CreateBody();
	}
	if (!SoftBodies::GetPose(BodyID, Pose))
	{
		setVisible(false);
		return;
	}

	const bool IsSame = std::equal(Pose.begin(), Pose.end(), LastPose.begin(), LastPose.end(), [](const Fvector& First, const Fvector& Second)
	{
		return First.x == Second.x && First.y == Second.y && First.z == Second.z;
	});
	if (IsSame)
	{
		return;
	}
	LastPose = Pose;

	Fbox Bounds;
	Bounds.invalidate();
	for (const Fvector& Vertex : Pose)
	{
		Bounds.modify(Vertex);
	}
	UpdateModel(Bounds);
#endif
}

void CSoftBodyObject::UpdateModel(const Fbox& Bounds)
{
	// All rotation is already in the pose, the object only carries the place.
	const Fvector NewCenter = (Bounds.min + Bounds.max) * 0.5f;
	XFORM().identity();
	Position().set(NewCenter);
	for (Fvector& Vertex : Pose)
	{
		Vertex -= NewCenter;
	}
	Model->SetPose(Pose, XFORM());
	BoundsRadius = Visual()->getVisData().sphere.R;
	setVisible(true);
	// The common update tolerates a shift larger than a small body.
	spatial_move();
}

void CSoftBodyObject::Center(Fvector& Result) const
{
	Result.set(Position());
}

float CSoftBodyObject::Radius() const
{
	return BoundsRadius;
}
