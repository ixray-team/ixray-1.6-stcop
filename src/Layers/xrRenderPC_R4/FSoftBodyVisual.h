#pragma once

#include "FVisual.h"
#include "../../Include/xrRender/SoftBodyVisual.h"

// Mesh deformed by tetrahedra, without a skeleton. Vertices are computed on the CPU once per pose
// and go to the dynamic vertex stream.
class FSoftBodyVisual final : public Fvisual, public ISoftBodyVisual
{
	using inherited = Fvisual;

	// Deformation: images of the axes and the shift.
	struct SFrame
	{
		Fvector X;
		Fvector Y;
		Fvector Z;
		Fvector Shift;

		Fvector Apply(const Fvector& Direction) const { return X * Direction.x + Y * Direction.y + Z * Direction.z; }
	};

	// Layout of OGF_VERTICES.
	struct SSourceVertex
	{
		Fvector Position;
		Fvector Normal;
		Fvector Tangent;
		Fvector Binormal;
		float U;
		float V;
	};

	struct SRenderVertex
	{
		Fvector Position;
		float Padding;
		u32 Normal;
		u32 Tangent;
		u32 Binormal;
		float U;
		float V;
	};

	// Tetrahedron that holds a vertex, or its face closest to the vertex, and the barycentric weights.
	struct SBinding
	{
		u32 Nodes[4];
		float Weights[4];
	};

	struct STetRest
	{
		u32 Nodes[4];
		Fvector Gradients[3];	// rows of the inverse rest matrix
		float Volume;
	};

	// Shared by all instances of the model.
	struct SShared
	{
		xr_vector<Fvector> Nodes;
		xr_vector<u32> Indices;
		xr_vector<STetRest> Tets;
		xr_vector<float> NodeVolumes;
		xr_vector<SSourceVertex> Vertices;
		xr_vector<SBinding> Bindings;
		float SkinOffset = 0.f;	// how far the surface goes outside of the tetrahedra
	};

	xr_shared_ptr<const SShared> Shared;

	xr_vector<Fvector> Pose;
	xr_vector<Fvector> PreviousPose;
	Fmatrix PoseTransform;
	Fmatrix PreviousTransform;
	u32 PoseFrame = 0;
	bool HasHistory = false;

	u32 PoseRevision = 1;
	u32 DeformedRevision = 0;
	u32 UploadedRevision = 0;
	u32 StreamDiscardID = 0;
	u32 StreamOffset = 0;
	xr_vector<SFrame> Frames;
	xr_vector<SRenderVertex> Deformed;

	static void LoadTets(SShared& Target, IReader& Data, const char* Name);
	static void LoadVertices(SShared& Target, IReader& Data, const char* Name);
	static void BindVertices(SShared& Target);

	void ResetPose();
	void UpdateBounds();
	void Deform();
	Fmatrix GetPreviousWorld(const Fmatrix& World) const;

public:
	void Load(const char* Name, IReader* Data, u32 Flags) override;
	void Copy(dxRender_Visual* Source) override;
	void Spawn() override;
	void Render(float LOD) override;

	ISoftBodyVisual* dcast_SoftBody() override { return this; }

	const xr_vector<Fvector>& GetTetVertices() const override { return Shared->Nodes; }
	const xr_vector<u32>& GetTetIndices() const override { return Shared->Indices; }
	void SetPose(const xr_vector<Fvector>& Positions, const Fmatrix& Transform) override;
};
