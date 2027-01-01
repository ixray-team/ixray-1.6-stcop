#include "stdafx.h"
#include "FSoftBodyVisual.h"
#include "../../xrEngine/Fmesh.h"
#include "../../xrEngine/EngineAPI.h"

#include <algorithm>
#include <cstring>

// Unusably slow without optimization, so Debug optimizes this file too.
#if defined(DEBUG) && defined(_MSC_VER) && !defined(__clang__)
#pragma optimize("gty", on)
#endif

namespace SoftBodyVisualMath
{
	static RHIInputElementDesc Declaration[] =
	{
		{ "POSITION", 0, ERHI_FORMAT::R32G32B32A32_FLOAT, 0, 0, ERHI_INPUT_CLASSIFICATION::VERTEX_DATA, 0 },
		{ "NORMAL", 0, ERHI_FORMAT::R8G8B8A8_UNORM, 0, 16, ERHI_INPUT_CLASSIFICATION::VERTEX_DATA, 0 },
		{ "TANGENT", 0, ERHI_FORMAT::R8G8B8A8_UNORM, 0, 20, ERHI_INPUT_CLASSIFICATION::VERTEX_DATA, 0 },
		{ "BINORMAL", 0, ERHI_FORMAT::R8G8B8A8_UNORM, 0, 24, ERHI_INPUT_CLASSIFICATION::VERTEX_DATA, 0 },
		{ "TEXCOORD", 0, ERHI_FORMAT::R32G32_FLOAT, 0, 28, ERHI_INPUT_CLASSIFICATION::VERTEX_DATA, 0 }
	};

	static Fvector Cross(const Fvector& A, const Fvector& B)
	{
		return Fvector().crossproduct(A, B);
	}

	static u32 PackDirection(Fvector Direction)
	{
		Direction.normalize_safe();
		const auto Pack = [](float Value) { return u32(clampr(iFloor((Value + 1.f) * 127.5f), 0, 255)); };
		return color_rgba(Pack(Direction.x), Pack(Direction.y), Pack(Direction.z), 0);
	}

	// Barycentric weights of the triangle point closest to the given one.
	static Fvector ClosestWeights(const Fvector& Point, const Fvector& A, const Fvector& B, const Fvector& C)
	{
		const Fvector AB = B - A;
		const Fvector AC = C - A;
		const Fvector AP = Point - A;
		const float D1 = AB.dotproduct(AP);
		const float D2 = AC.dotproduct(AP);
		if (D1 <= 0.f && D2 <= 0.f)
		{
			return Fvector(1.f, 0.f, 0.f);
		}

		const Fvector BP = Point - B;
		const float D3 = AB.dotproduct(BP);
		const float D4 = AC.dotproduct(BP);
		if (D3 >= 0.f && D4 <= D3)
		{
			return Fvector(0.f, 1.f, 0.f);
		}

		const float VC = D1 * D4 - D3 * D2;
		if (VC <= 0.f && D1 >= 0.f && D3 <= 0.f)
		{
			const float T = D1 / (D1 - D3);
			return Fvector(1.f - T, T, 0.f);
		}

		const Fvector CP = Point - C;
		const float D5 = AB.dotproduct(CP);
		const float D6 = AC.dotproduct(CP);
		if (D6 >= 0.f && D5 <= D6)
		{
			return Fvector(0.f, 0.f, 1.f);
		}

		const float VB = D5 * D2 - D1 * D6;
		if (VB <= 0.f && D2 >= 0.f && D6 <= 0.f)
		{
			const float T = D2 / (D2 - D6);
			return Fvector(1.f - T, 0.f, T);
		}

		const float VA = D3 * D6 - D5 * D4;
		if (VA <= 0.f && D4 >= D3 && D5 >= D6)
		{
			const float T = (D4 - D3) / ((D4 - D3) + (D5 - D6));
			return Fvector(0.f, 1.f - T, T);
		}

		const float Scale = 1.f / (VA + VB + VC);
		return Fvector(1.f - (VB + VC) * Scale, VB * Scale, VC * Scale);
	}
}

void FSoftBodyVisual::LoadTets(SShared& Target, IReader& Data, const char* Name)
{
	using SoftBodyVisualMath::Cross;
	const size_t Size = Data.find_chunk(OGF_TETMESH);
	R_ASSERT3(Size >= sizeof(u32) * 2, "Soft body model has no tetrahedra", Name);

	const u32 NodeCount = Data.r_u32();
	R_ASSERT3(NodeCount && (Size - sizeof(u32) * 2) / sizeof(Fvector) >= NodeCount, "Broken tetrahedra of a soft body model", Name);
	Target.Nodes.resize(NodeCount);
	Data.r(Target.Nodes.data(), NodeCount * sizeof(Fvector));

	const u32 TetCount = Data.r_u32();
	R_ASSERT3(TetCount && Size == sizeof(u32) * 2 + NodeCount * sizeof(Fvector) + size_t(TetCount) * 4 * sizeof(u32), "Broken tetrahedra of a soft body model", Name);
	Target.Indices.resize(size_t(TetCount) * 4);
	Data.r(Target.Indices.data(), Target.Indices.size() * sizeof(u32));

	Target.NodeVolumes.assign(NodeCount, 0.f);
	Target.Tets.reserve(TetCount);
	for (size_t First = 0; First < Target.Indices.size(); First += 4)
	{
		STetRest Tet;
		for (u32 I = 0; I < 4; ++I)
		{
			Tet.Nodes[I] = Target.Indices[First + I];
			R_ASSERT3(Tet.Nodes[I] < NodeCount, "Bad index in tetrahedra of a soft body model", Name);
		}
		const Fvector A = Target.Nodes[Tet.Nodes[1]] - Target.Nodes[Tet.Nodes[0]];
		const Fvector B = Target.Nodes[Tet.Nodes[2]] - Target.Nodes[Tet.Nodes[0]];
		const Fvector C = Target.Nodes[Tet.Nodes[3]] - Target.Nodes[Tet.Nodes[0]];
		const float Determinant = A.dotproduct(Cross(B, C));
		R_ASSERT3(std::abs(Determinant) > 1.e-12f, "Flat tetrahedron in a soft body model", Name);
		Tet.Gradients[0] = Cross(B, C) / Determinant;
		Tet.Gradients[1] = Cross(C, A) / Determinant;
		Tet.Gradients[2] = Cross(A, B) / Determinant;
		Tet.Volume = std::abs(Determinant) / 6.f;
		for (const u32 Node : Tet.Nodes)
		{
			Target.NodeVolumes[Node] += Tet.Volume;
		}
		Target.Tets.push_back(Tet);
	}
	R_ASSERT3(std::ranges::all_of(Target.NodeVolumes, [](float Volume) { return Volume > 0.f; }), "Loose vertex in tetrahedra of a soft body model", Name);
}

void FSoftBodyVisual::LoadVertices(SShared& Target, IReader& Data, const char* Name)
{
	const size_t Size = Data.find_chunk(OGF_VERTICES);
	R_ASSERT3(Size >= sizeof(u32) * 2, "Soft body model has no vertices", Name);
	Data.r_u32(); // vertex format, there is only one
	const u32 Count = Data.r_u32();
	R_ASSERT3(Count && Size == sizeof(u32) * 2 + Count * sizeof(SSourceVertex), "Unknown vertex format of a soft body model", Name);
	Target.Vertices.resize(Count);
	Data.r(Target.Vertices.data(), Count * sizeof(SSourceVertex));
}

void FSoftBodyVisual::BindVertices(SShared& Target)
{
	Target.Bindings.reserve(Target.Vertices.size());
	for (const SSourceVertex& Vertex : Target.Vertices)
	{
		SBinding Best = {};
		float BestDistance = flt_max;
		for (const STetRest& Tet : Target.Tets)
		{
			const Fvector Offset = Vertex.Position - Target.Nodes[Tet.Nodes[0]];
			SBinding Binding = {};
			std::copy_n(Tet.Nodes, 4, Binding.Nodes);
			Binding.Weights[0] = 1.f;
			for (u32 I = 0; I < 3; ++I)
			{
				Binding.Weights[I + 1] = Tet.Gradients[I].dotproduct(Offset);
				Binding.Weights[0] -= Binding.Weights[I + 1];
			}
			if (std::ranges::all_of(Binding.Weights, [](float Weight) { return Weight >= 0.f; }))
			{
				Best = Binding;
				BestDistance = 0.f;
				break;
			}

			for (u32 Skipped = 0; Skipped < 4; ++Skipped)
			{
				const u32 Corners[3] = { (Skipped + 1) % 4, (Skipped + 2) % 4, (Skipped + 3) % 4 };
				const Fvector& A = Target.Nodes[Tet.Nodes[Corners[0]]];
				const Fvector& B = Target.Nodes[Tet.Nodes[Corners[1]]];
				const Fvector& C = Target.Nodes[Tet.Nodes[Corners[2]]];
				const Fvector Weights = SoftBodyVisualMath::ClosestWeights(Vertex.Position, A, B, C);
				const float Distance = (Vertex.Position - (A * Weights.x + B * Weights.y + C * Weights.z)).magnitude();
				if (Distance < BestDistance)
				{
					BestDistance = Distance;
					std::copy_n(Tet.Nodes, 4, Best.Nodes);
					Best.Weights[Skipped] = 0.f;
					Best.Weights[Corners[0]] = Weights.x;
					Best.Weights[Corners[1]] = Weights.y;
					Best.Weights[Corners[2]] = Weights.z;
				}
			}
		}
		Target.Bindings.push_back(Best);
		Target.SkinOffset = std::max(Target.SkinOffset, BestDistance);
	}
}

void FSoftBodyVisual::Load(const char* Name, IReader* Data, u32 Flags)
{
	PROF_EVENT("FSoftBodyVisual::Load");
	// Shaders need the vertex layout of models, but no bones.
	const int OldMode = Engine.External.GetSkinningMode();
	Engine.External.SetSkinningMode(0);
	inherited::Load(Name, Data, Flags | VLOAD_NOVERTICES);
	Engine.External.SetSkinningMode(OldMode);

	auto Loaded = xr_make_shared<SShared>();
	LoadTets(*Loaded, *Data, Name);
	LoadVertices(*Loaded, *Data, Name);
	BindVertices(*Loaded);
	vBase = 0;
	vCount = u32(Loaded->Vertices.size());
	Shared = std::move(Loaded);

	rm_geom.create(SoftBodyVisualMath::Declaration, std::size(SoftBodyVisualMath::Declaration), RCache.Vertex.Buffer(), p_rm_Indices);
	ResetPose();
}

void FSoftBodyVisual::Copy(dxRender_Visual* Source)
{
	inherited::Copy(Source);
	Shared = static_cast<FSoftBodyVisual*>(Source)->Shared;
	ResetPose();
}

void FSoftBodyVisual::Spawn()
{
	inherited::Spawn();
	// Instances from the model pool keep the shape of the previous owner.
	ResetPose();
}

void FSoftBodyVisual::ResetPose()
{
	Pose = Shared->Nodes;
	PreviousPose = Pose;
	PoseTransform.identity();
	PreviousTransform.identity();
	PoseFrame = 0;
	HasHistory = false;
	++PoseRevision;
	UpdateBounds();
}

void FSoftBodyVisual::SetPose(const xr_vector<Fvector>& Positions, const Fmatrix& Transform)
{
	if (!I_ASSERT(Positions.size() == Shared->Nodes.size()))
	{
		return;
	}
	if (PoseFrame != RDEVICE.dwFrame)
	{
		HasHistory = PoseFrame != 0;
		PreviousPose.swap(Pose);
		PreviousTransform = PoseTransform;
		PoseFrame = RDEVICE.dwFrame;
	}
	Pose = Positions;
	PoseTransform = Transform;
	++PoseRevision;
	UpdateBounds();
}

void FSoftBodyVisual::UpdateBounds()
{
	vis.box.invalidate();
	for (const Fvector& Position : Pose)
	{
		vis.box.modify(Position);
	}
	vis.box.grow(Shared->SkinOffset);
	vis.box.getsphere(vis.sphere.P, vis.sphere.R);
}

void FSoftBodyVisual::Deform()
{
	PROF_EVENT("FSoftBodyVisual::Deform");
	using SoftBodyVisualMath::Cross;
	using SoftBodyVisualMath::PackDirection;
	const Fvector Zero(0.f, 0.f, 0.f);

	// Deformation is constant inside a tetrahedron. Averaged in the nodes it changes smoothly,
	// so the surface does not show the edges of the tetrahedra.
	Frames.assign(Pose.size(), SFrame{ Zero, Zero, Zero, Zero });
	for (const STetRest& Tet : Shared->Tets)
	{
		SFrame Frame = { Zero, Zero, Zero, Zero };
		for (u32 I = 0; I < 3; ++I)
		{
			const Fvector Edge = (Pose[Tet.Nodes[I + 1]] - Pose[Tet.Nodes[0]]) * Tet.Volume;
			Frame.X += Edge * Tet.Gradients[I].x;
			Frame.Y += Edge * Tet.Gradients[I].y;
			Frame.Z += Edge * Tet.Gradients[I].z;
		}
		for (const u32 Node : Tet.Nodes)
		{
			Frames[Node].X += Frame.X;
			Frames[Node].Y += Frame.Y;
			Frames[Node].Z += Frame.Z;
		}
	}
	for (size_t Node = 0; Node < Frames.size(); ++Node)
	{
		const float Scale = 1.f / Shared->NodeVolumes[Node];
		Frames[Node].X *= Scale;
		Frames[Node].Y *= Scale;
		Frames[Node].Z *= Scale;
		Frames[Node].Shift = Pose[Node] - Frames[Node].Apply(Shared->Nodes[Node]);
	}

	Deformed.resize(Shared->Vertices.size());
	for (size_t Index = 0; Index < Deformed.size(); ++Index)
	{
		const SSourceVertex& Source = Shared->Vertices[Index];
		const SBinding& Binding = Shared->Bindings[Index];
		SFrame Frame = { Zero, Zero, Zero, Zero };
		for (u32 I = 0; I < 4; ++I)
		{
			const float Weight = Binding.Weights[I];
			const SFrame& NodeFrame = Frames[Binding.Nodes[I]];
			Frame.X += NodeFrame.X * Weight;
			Frame.Y += NodeFrame.Y * Weight;
			Frame.Z += NodeFrame.Z * Weight;
			Frame.Shift += NodeFrame.Shift * Weight;
		}

		SRenderVertex& Target = Deformed[Index];
		Target.Position = Frame.Apply(Source.Position) + Frame.Shift;
		Target.Padding = 1.f;
		// Normals follow the cofactor matrix, otherwise they tilt when the body is squeezed.
		Target.Normal = PackDirection(Cross(Frame.Y, Frame.Z) * Source.Normal.x + Cross(Frame.Z, Frame.X) * Source.Normal.y + Cross(Frame.X, Frame.Y) * Source.Normal.z);
		Target.Tangent = PackDirection(Frame.Apply(Source.Tangent));
		Target.Binormal = PackDirection(Frame.Apply(Source.Binormal));
		Target.U = Source.U;
		Target.V = Source.V;
	}
	DeformedRevision = PoseRevision;
}

// The shader knows one previous matrix per draw, so the motion of all nodes since the last frame
// is reduced to the closest affine one. It covers flight, rolling and even squeezing.
Fmatrix FSoftBodyVisual::GetPreviousWorld(const Fmatrix& World) const
{
	if (!HasHistory || PoseFrame != RDEVICE.dwFrame)
	{
		return World;
	}

	const float InvCount = 1.f / float(Pose.size());
	const Fvector Shift = PreviousTransform.c - PoseTransform.c;
	const auto GetOffset = [&](size_t Node)
	{
		Fvector Previous;
		Fvector Current;
		PreviousTransform.transform_dir(Previous, PreviousPose[Node]);
		PoseTransform.transform_dir(Current, Pose[Node]);
		return Previous - Current + Shift;
	};

	Fvector Center(0.f, 0.f, 0.f);
	Fvector MeanOffset(0.f, 0.f, 0.f);
	for (size_t Node = 0; Node < Pose.size(); ++Node)
	{
		Center += Pose[Node] * InvCount;
		MeanOffset += GetOffset(Node) * InvCount;
	}

	Fvector Spread[3] = { Fvector(0.f, 0.f, 0.f), Fvector(0.f, 0.f, 0.f), Fvector(0.f, 0.f, 0.f) };
	Fvector Mixed[3] = { Fvector(0.f, 0.f, 0.f), Fvector(0.f, 0.f, 0.f), Fvector(0.f, 0.f, 0.f) };
	for (size_t Node = 0; Node < Pose.size(); ++Node)
	{
		const Fvector Arm = Pose[Node] - Center;
		const Fvector Offset = GetOffset(Node) - MeanOffset;
		for (u32 Axis = 0; Axis < 3; ++Axis)
		{
			Spread[Axis] += Arm * Arm[Axis];
			Mixed[Axis] += Offset * Arm[Axis];
		}
	}

	// A flat body has no spread along one axis.
	const float Regularization = (Spread[0].x + Spread[1].y + Spread[2].z) * 1.e-3f;
	for (u32 Axis = 0; Axis < 3; ++Axis)
	{
		Spread[Axis][Axis] += Regularization;
	}
	using SoftBodyVisualMath::Cross;
	const Fvector Inverse[3] = { Cross(Spread[1], Spread[2]), Cross(Spread[2], Spread[0]), Cross(Spread[0], Spread[1]) };
	const float Determinant = Spread[0].dotproduct(Inverse[0]);

	Fmatrix Result = World;
	Result.c += MeanOffset;
	if (Determinant > 0.f && _valid(Determinant) && _valid(1.f / Determinant))
	{
		Fvector Linear[3];
		for (u32 Axis = 0; Axis < 3; ++Axis)
		{
			Linear[Axis] = (Mixed[0] * Inverse[0][Axis] + Mixed[1] * Inverse[1][Axis] + Mixed[2] * Inverse[2][Axis]) / Determinant;
			Result.c -= Linear[Axis] * Center[Axis];
		}
		Result.i += Linear[0];
		Result.j += Linear[1];
		Result.k += Linear[2];
	}
	return Result;
}

void FSoftBodyVisual::Render(float)
{
	if (RImplementation.phase == CRender::PHASE_NORMAL)
	{
		RCache.set_xform_world_old(GetPreviousWorld(RCache.xforms.m_w));
	}

	if (DeformedRevision != PoseRevision)
	{
		Deform();
	}

	// Several passes of one frame share the vertices until the stream starts over.
	_VertexStream& Stream = RCache.Vertex;
	if (UploadedRevision != PoseRevision || StreamDiscardID != Stream.DiscardID())
	{
		void* Target = Stream.Lock(vCount, sizeof(SRenderVertex), StreamOffset);
		std::memcpy(Target, Deformed.data(), Deformed.size() * sizeof(SRenderVertex));
		StreamDiscardID = Stream.DiscardID();
		UploadedRevision = PoseRevision;
		Stream.Unlock(vCount, sizeof(SRenderVertex));
	}

	RCache.set_Geometry(rm_geom);
	RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, StreamOffset, 0, vCount, 0, dwPrimitives);
	RCache.stat.r.s_dynamic.add(vCount);
}
