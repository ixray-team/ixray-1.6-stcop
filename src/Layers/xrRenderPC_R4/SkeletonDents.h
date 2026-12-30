#pragma once
#include "SkeletonX.h"

namespace BodyDentSampling
{
	struct Lookup;
}

struct BodyDentField
{
	struct Imprint
	{
		IKinematics::BodyDentSpan Span;
		xr_shared_ptr<const IKinematics::BodyDentPatch> Patch;
		Fvector Up{};
		Fvector PatchCenter{};
		struct Lip;
		xr_shared_ptr<const Lip> EdgeFlow;
		bool Constrained = false;
		bool SamplePatch(const Fvector& Delta, BodyDentSampling::Lookup& Sample, float& Strength, Fvector& Gradient) const;
		Fvector Center;
		Fvector Offset;
		float RadiusSquared;
		Fvector Axis;
		float SpreadScale;
		float BuckleScale = 0.f;
		float InverseFlowLimit = 0.f;
		Fvector Waves[3]{};
		float Phases[3]{};

		float Crease = 0.f;
		Fbox Bounds;
		void InitWaves(u32 Seed, float Depth);
		void InitBounds();
	};

	enum BoneMode : u8
	{
		Deformable,
		Rigid,
		WheelPivot,
		ControlPivot
	};

	IKinematics::BodyDentSettings Settings;
	xr_vector<BoneMode> BoneModes;
	void SetDents(const xr_vector<IKinematics::BodyDent>& Values);
	xr_vector<Imprint> Dents;
	xr_vector<IKinematics::BodyDentLight> Lights;
	xr_vector<IKinematics::BodyDentHinge> Hinges;
	// References into the immutable layout shared by skeleton copies.
	xr_vector<const WindowLighting::GlassPiece*> BrokenGlass;

	template <typename Vertex>
	bool IsRigid(const Vertex& V) const
	{
		const auto Protected = [this](u32 Bone)
		{
			return Bone < BoneModes.size() && BoneModes[Bone] != Deformable;
		};
		if constexpr (std::is_same_v<Vertex, vertBoned1W>)
		{
			return Protected(V.m);
		}
		else if constexpr (std::is_same_v<Vertex, vertBoned2W>)
		{
			return (V.w < 1.f && Protected(V.m[0])) || (V.w > 0.f && Protected(V.m[1]));
		}
		else
		{
			constexpr u32 Last = std::is_same_v<Vertex, vertBoned3W> ? 2 : 3;
			float Remaining = 1.f;
			for (u32 Index = 0; Index < Last; ++Index)
			{
				if (V.w[Index] > 0.f && Protected(V.m[Index]))
				{
					return true;
				}
				Remaining -= V.w[Index];
			}
			return Remaining > EPS_S && Protected(V.m[Last]);
		}
	}

	// The derivative of the same shift applies to every UV island at a
	// position, even when tangents and handedness differ between copies.
	struct Mapping
	{
		Fvector Shift;
		Fvector Basis[3];
		bool Affected;
	};

	template <int Count>
	bool Evaluate(const Fvector& Position, Fvector& Shift, Fvector* Directions) const;
	bool Sample(const Fvector& Position, Fvector& Shift) const;
	bool Deform(Fvector& Position, Fvector& Normal, Fvector& Tangent, Fvector& Binormal,
		xr_vector<Mapping>& Cache, u16 Slot) const;
};

// Compact position indices, allocated only for meshes with enough repeated
// vertices. Rigid vertices are never assigned a deformable position.
struct BodyDentPart
{
	CSkeletonX* Mesh = nullptr;
	Fbox Bounds;
	xr_vector<u16> Slots;
	u32 Unique = 0;
	bool Ready = false;
	bool Rigid = false;

	void Prepare(const BodyDentField& Field, xrCriticalSection& Mutex);
};

// Only the draw thread owns these buffers. Picking and physics keep the original mesh.
struct BodyDentSurface : IRender_Mesh
{
	xr_vector<vertBoned1W> Soft1;
	xr_vector<vertBoned2W> Soft2;
	xr_vector<vertBoned3W> Soft3;
	xr_vector<vertBoned4W> Soft4;

	void Build(CSkeletonX& Mesh, const BodyDentField& Field, const BodyDentPart* Part, bool InRange);
};

struct CKinematics::BodyDentState
{
	struct Pivot
	{
		u16 Bone;
		Fvector Position;
		Fmatrix ModelToParent;
	};

	// The skeleton owns its children for the lifetime of this state. Read
	// only immutable bind vertices, never the active render/visibility list.
	xr_vector<BodyDentPart> BindMeshes;
	xrCriticalSection LayoutMutex;
	xr_vector<Pivot> Pivots;
	xr_vector<Fvector> LocalOffsets;
	xrCriticalSection Mutex;
	BodyDentField Pending;
	u32 Revision = 0;
	xr_atomic_bool Dirty = false;
	xr_vector<BodyDentField::Imprint> Posed;
	xr_vector<IKinematics::BodyDentLight> PosedLights;
	xr_vector<IKinematics::BodyDentHinge> PosedHinges;
	// Either cause hides a pane. A glass-only update never changes the
	// deformation revision or forces a full bullet mesh refit.
	enum PaneFlag : u8 { Crushed = 1, Shot = 2 };
	xr_vector<u8> PaneDamage;
	u32 GlassRevision = 0;
	xr_atomic_bool GlassChanged = false;
	void PublishGlass(const WindowLighting::GlassLayout& Layout);
	xr_vector<IKinematics::BodyDentGlassBreak> UpdateGlass(const WindowLighting::GlassLayout& Layout, xr_vector<u8>* CrushedPanes);
	xr_atomic_bool PoseChanged = false;
	u32 PoseFrame = u32(-1);
	void PreparePose();

	// Apply wheel and door corrections after the physics and axle callbacks.
	// Never write them back into the gameplay skeleton.
	struct WheelOffset
	{
		u16 Bone;
		Fvector Shift;
	};
	xr_vector<IKinematics::BodyDentWheel> Wheels;
	xr_vector<WheelOffset> WheelOffsets;
	xr_vector<CBoneInstance> PivotPose;
	u32 PivotFrame = u32(-1);
	bool PivotPoseUsed = false;
	CBoneInstance* ApplyPivotOffsets(CKinematics& Model, CBoneInstance* Pose, const Fmatrix& World);

	u32 Frame = u32(-1);
	BodyDentField Current;
	u32 DrawRevision = 0;
	xr_vector<u8> MaskedGlassChildren;
	xr_vector<xr_unique_ptr<BodyDentSurface>> Surfaces;

	void PrepareDraw();
	BodyDentSurface* GetSurface(CSkeletonX& Mesh);
};
