#include "stdafx.h"
#include "SkeletonDents.h"
#include "dxWallMarkArray.h"
#include "../../xrEngine/Render.h"
#include <algorithm>
#include <cmath>

namespace BulletGeometryR4
{
	// Most car triangles are rigid, even in meshes exported with 2W skinning.
	// Keep weights only for the small set that really needs skinning.
	struct Skin
	{
		u16 Bones[4]{};
		float Weights[4]{};
		u32 Count = 0;

		void Add(u16 Bone, float Weight)
		{
			if (Weight <= 0.f)
			{
				return;
			}
			for (u32 I = 0; I < Count; ++I)
			{
				if (Bones[I] == Bone)
				{
					Weights[I] += Weight;
					return;
				}
			}
			Bones[Count] = Bone;
			Weights[Count++] = Weight;
		}

		template <typename Vertex>
		void Load(const Vertex& V)
		{
			if constexpr (std::is_same_v<Vertex, vertBoned1W>)
			{
				Add(u16(V.m), 1.f);
			}
			else if constexpr (std::is_same_v<Vertex, vertBoned2W>)
			{
				Add(V.m[0], 1.f - V.w);
				Add(V.m[1], V.w);
			}
			else
			{
				constexpr u32 Last = std::is_same_v<Vertex, vertBoned3W> ? 2 : 3;
				float Remaining = 1.f;
				for (u32 I = 0; I < Last; ++I)
				{
					Add(V.m[I], V.w[I]);
					Remaining -= V.w[I];
				}
				Add(V.m[Last], Remaining);
			}
		}

		Fvector Transform(const Fvector& Point, const xr_vector<Fmatrix>& Pose) const
		{
			Fvector Result(0.f, 0.f, 0.f);
			for (u32 I = 0; I < Count; ++I)
			{
				Fvector P;
				Pose[Bones[I]].transform_tiny(P, Point);
				Result.mad(P, Weights[I]);
			}
			return Result;
		}
	};

	struct Face
	{
		u32 Vertex[3];
		u32 Pane;
		u16 Child;
		bool Glass;
		bool Lamp;
	};

	// Depth-first layout. Skip is the first node outside this subtree.
	struct Node
	{
		u32 Skip;
		u32 Start;
		u32 Count;
	};

	struct Group
	{
		xr_vector<Fvector> Points;
		xr_vector<Skin> Skins;
		xr_vector<Face> Faces;
		xr_vector<Node> Nodes;
		xr_vector<Fbox> Bounds;

		Fbox LeafBounds(u32 Start, u32 Count, const xr_vector<Fvector>& Positions) const
		{
			Fbox Box;
			Box.invalidate();
			for (u32 I = Start; I < Start + Count; ++I)
			{
				for (u32 Vertex : Faces[I].Vertex)
				{
					Box.modify(Positions[Vertex]);
				}
			}
			return Box;
		}

		void Build(u32 Start, u32 Count)
		{
			const u32 Index = u32(Nodes.size());
			Nodes.push_back({ Index + 1, Start, Count });
			const Fbox Box = LeafBounds(Start, Count, Points);
			Bounds.push_back(Box);
			if (Count <= 8)
			{
				return;
			}
			Fvector Size;
			Size.sub(Box.max, Box.min);
			int Axis = Size.x > Size.y ? 0 : 1;
			if (Size.z > Size[Axis])
			{
				Axis = 2;
			}
			const auto Center = [&](const Face& F)
			{
				return Points[F.Vertex[0]][Axis] + Points[F.Vertex[1]][Axis] + Points[F.Vertex[2]][Axis];
			};
			auto First = Faces.begin() + Start;
			std::nth_element(First, First + Count / 2, First + Count, [&](const Face& A, const Face& B)
			{
				return Center(A) < Center(B);
			});
			Build(Start, Count / 2);
			Build(Start + Count / 2, Count - Count / 2);
			Nodes[Index].Count = 0;
			Nodes[Index].Skip = u32(Nodes.size());
		}

		void Refit(const xr_vector<Fvector>& Positions, xr_vector<Fbox>& Boxes) const
		{
			Boxes.resize(Nodes.size());
			for (size_t I = Nodes.size(); I != 0; )
			{
				const auto& N = Nodes[--I];
				if (N.Count)
				{
					Boxes[I] = LeafBounds(N.Start, N.Count, Positions);
				}
				else
				{
					Boxes[I].merge(Boxes[I + 1], Boxes[Nodes[I + 1].Skip]);
				}
			}
		}

		template <typename TestBox, typename Visit>
		void Query(const xr_vector<Fbox>& Boxes, TestBox Intersects, Visit TestFace) const
		{
			for (u32 I = 0; I < Nodes.size(); )
			{
				const Node& N = Nodes[I];
				if (!Intersects(Boxes[I]))
				{
					I = N.Skip;
					continue;
				}
				for (u32 J = N.Start; J < N.Start + N.Count; ++J)
				{
					TestFace(J, Faces[J]);
				}
				++I;
			}
		}

		u16 HitBone(const Face& F, float U, float V) const
		{
			const float Factors[] = { 1.f - U - V, U, V };
			u16 Bones[12]{};
			float Weights[12]{};
			u32 Count = 0;
			for (u32 K = 0; K < 3; ++K)
			{
				const auto& S = Skins[F.Vertex[K]];
				for (u32 J = 0; J < S.Count; ++J)
				{
					u32 I = 0;
					while (I < Count && Bones[I] != S.Bones[J])
					{
						++I;
					}
					if (I == Count)
					{
						Bones[Count++] = S.Bones[J];
					}
					Weights[I] += Factors[K] * S.Weights[J];
				}
			}
			return Bones[std::max_element(Weights, Weights + Count) - Weights];
		}
	};

	struct Surface
	{
		xr_vector<Fvector> Dented;
		xr_vector<Fvector> Skinned;
		xr_vector<Fbox> Boxes;

		const xr_vector<Fvector>& BindPoints(const Group& G) const
		{
			return Dented.empty() ? G.Points : Dented;
		}

		const xr_vector<Fvector>& Points(const Group& G) const
		{
			return Skinned.empty() ? BindPoints(G) : Skinned;
		}

		void Deform(const Group& G, u16 Bone, const BodyDentField& Field, const xr_vector<Fbox>& Regions, xr_vector<u8>& Visited)
		{
			// Start from the shared bind pose so removed and repaired dents
			// need no special handling. Only touched leaves need new bounds.
			Dented.clear();
			Boxes.clear();
			const bool RigidGroup = G.Skins.empty();
			if (Regions.empty() || (RigidGroup && Field.BoneModes[Bone] != BodyDentField::Deformable))
			{
				return;
			}
			const auto Overlaps = [&](const Fbox& Box)
			{
				for (const auto& Region : Regions)
				{
					if (Box.intersectAABB(Region))
					{
						return true;
					}
				}
				return false;
			};
			if (!Overlaps(G.Bounds.front()))
			{
				return;
			}
			// A shared vertex is sampled once, but every incident leaf must
			// include its displaced position in its own bounds.
			Visited.assign(G.Points.size(), 0);
			const auto Move = [&](u32 I)
			{
				if (Visited[I])
				{
					return Visited[I] == 2;
				}
				Visited[I] = 1;
				if (!RigidGroup)
				{
					const auto& S = G.Skins[I];
					for (u32 J = 0; J < S.Count; ++J)
					{
						if (Field.BoneModes[S.Bones[J]] != BodyDentField::Deformable)
						{
							return false;
						}
					}
				}
				Fvector Offset;
				if (!Field.Sample(G.Points[I], Offset))
				{
					return false;
				}
				if (Dented.empty())
				{
					Dented = G.Points;
					if (RigidGroup)
					{
						Boxes = G.Bounds;
					}
				}
				Dented[I].add(Offset);
				Visited[I] = 2;
				return true;
			};
			const auto Visit = [&](const auto& Self, u32 Index) -> bool
			{
				if (Index && !Overlaps(G.Bounds[Index]))
				{
					return false;
				}
				const auto& N = G.Nodes[Index];
				bool Changed = false;
				if (N.Count)
				{
					for (u32 J = N.Start; J < N.Start + N.Count; ++J)
					{
						for (u32 Vertex : G.Faces[J].Vertex)
						{
							Changed |= Move(Vertex);
						}
					}
					if (Changed && RigidGroup)
					{
						Boxes[Index] = G.LeafBounds(N.Start, N.Count, Dented);
					}
				}
				else
				{
					const u32 Left = Index + 1;
					const u32 Right = G.Nodes[Left].Skip;
					Changed = Self(Self, Left);
					Changed |= Self(Self, Right);
					if (Changed && RigidGroup)
					{
						Boxes[Index].merge(Boxes[Left], Boxes[Right]);
					}
				}
				return Changed;
			};
			Visit(Visit, 0);
		}
	};

	// Use angle rather than triangle area to reject parallel rays. Tiny
	// details on a vehicle can be smaller than the global CDB tolerance.
	bool IntersectFace(const Fvector& Start, const Fvector& Direction, const Fvector* Points, float& U, float& V, float& Distance)
	{
		Fvector E1, E2, P, T, Q;
		E1.sub(Points[1], Points[0]);
		E2.sub(Points[2], Points[0]);
		P.crossproduct(Direction, E2);
		const float Det = E1.dotproduct(P);
		if (std::abs(Det) < EPS)
		{
			Fvector Normal;
			Normal.crossproduct(E1, E2);
			const float Area2 = Normal.square_magnitude();
			if (!(Area2 > 1.e-20f && Det * Det > EPS * EPS * Area2 * Direction.square_magnitude()))
			{
				return false;
			}
		}
		const float Inverse = 1.f / Det;
		T.sub(Start, Points[0]);
		U = T.dotproduct(P) * Inverse;
		if (U < 0.f || U > 1.f)
		{
			return false;
		}
		Q.crossproduct(T, E1);
		V = Direction.dotproduct(Q) * Inverse;
		if (V < 0.f || U + V > 1.f)
		{
			return false;
		}
		Distance = E2.dotproduct(Q) * Inverse;
		return true;
	}

	bool Intersects(const Fbox& Box, const Fvector& Start, const Fvector& Dir, float Far)
	{
		float Near = 0.f;
		for (int I = 0; I < 3; ++I)
		{
			const float Lo = Box.min[I] - Start[I] - EPS_S;
			const float Hi = Box.max[I] - Start[I] + EPS_S;
			if (std::abs(Dir[I]) < 1.e-12f)
			{
				if (Lo > 0.f || Hi < 0.f)
				{
					return false;
				}
				continue;
			}
			const float A = Lo / Dir[I];
			const float B = Hi / Dir[I];
			Near = std::max(Near, std::min(A, B));
			Far = std::min(Far, std::max(A, B));
			if (Near > Far)
			{
				return false;
			}
		}
		return true;
	}
}

struct CKinematics::BulletMesh
{
	xrCriticalSection Mutex;
	using GroupsType = xr_vector<BulletGeometryR4::Group>;
	xr_weak_ptr<GroupsType> Cache;

	template <typename Vertex>
	void Add(GroupsType& Groups, CSkeletonX& Mesh, ref_smem<Vertex>& Vertices, bool Glass, bool Lamp, const WindowLighting::GlassLayout* Layout)
	{
		using namespace BulletGeometryR4;
		const u32 Start = Mesh.BulletIndexStart();
		const u32 Count = Mesh.BulletIndexCount();
		const u16 Mixed = u16(Groups.size() - 1);
		if (Start > Mesh.m_Indices.size() || Count > Mesh.m_Indices.size() - Start)
		{
			return;
		}
		xr_vector<u32> Panes;
		if (Glass && Layout)
		{
			Panes.resize(Count / 3, u32(-1));
			for (u32 I = 0; I < Layout->size(); ++I)
			{
				for (const auto& Piece : (*Layout)[I].Pieces)
				{
					if (Piece.Child != Mesh.ChildIDX)
					{
						continue;
					}
					for (u32 Offset : Piece.Triangles)
					{
						if (Offset >= Start && Offset + 2 < Start + Count)
						{
							Panes[(Offset - Start) / 3] = I;
						}
					}
				}
			}
		}

		// A vertex can occur in its own rigid group and in the mixed group.
		xr_vector<u32> RigidMap(Vertices.size(), u32(-1));
		xr_vector<u32> MixedMap(Vertices.size(), u32(-1));
		for (u32 I = 0; I + 2 < Count; I += 3)
		{
			Skin Influences[3];
			u32 Source[3];
			bool Valid = true;
			for (u32 J = 0; J < 3; ++J)
			{
				Source[J] = Mesh.BulletVertexStart() + Mesh.m_Indices[Start + I + J];
				if (Source[J] >= Vertices.size())
				{
					Valid = false;
					break;
				}
				auto& S = Influences[J];
				S.Load(Vertices[Source[J]]);
				Valid &= S.Count != 0;
				for (u32 K = 0; K < S.Count; ++K)
				{
					Valid &= S.Bones[K] < Mixed;
				}
			}
			if (!Valid)
			{
				continue;
			}
			u16 Bone = Influences[0].Bones[0];
			for (const auto& S : Influences)
			{
				if (S.Count != 1 || S.Bones[0] != Bone)
				{
					Bone = Mixed;
					break;
				}
			}
			auto& G = Groups[Bone];
			auto& Map = Bone == Mixed ? MixedMap : RigidMap;
			auto& F = G.Faces.emplace_back();
			F.Child = Mesh.ChildIDX;
			F.Glass = Glass;
			F.Lamp = Lamp;
			F.Pane = Panes.empty() ? u32(-1) : Panes[I / 3];
			for (u32 J = 0; J < 3; ++J)
			{
				u32& Index = Map[Source[J]];
				if (Index == u32(-1))
				{
					Index = u32(G.Points.size());
					G.Points.push_back(Vertices[Source[J]].P);
					if (Bone == Mixed)
					{
						G.Skins.push_back(Influences[J]);
					}
				}
				F.Vertex[J] = Index;
			}
		}
	}
};

struct CKinematics::BulletPose
{
	xr_shared_ptr<const BulletMesh::GroupsType> Geometry;
	xr_vector<BulletGeometryR4::Surface> Surfaces;
	xr_vector<IKinematics::BodyDentLight> Lights;
	xr_vector<Fmatrix> Bones;
	xr_vector<const CSkeletonX*> Visible;
	xr_vector<Fmatrix> Inverses;
	xr_vector<u8> Invertible;
	Fvector LastUp{};
	xr_vector<u8> Broken;
	xr_vector<IKinematics::BodyDentHinge> Hinges;
	xr_vector<BodyDentState::WheelOffset> Wheels;
	u32 Revision = 0;
	u32 GlassRevision = 0;
	u32 PoseRevision = u32(-1);

	void UpdateDamage(BodyDentState& State)
	{
		BodyDentField Field;
		{
			xrCriticalSectionGuard Guard(State.Mutex);
			if (GlassRevision != State.GlassRevision)
			{
				Broken = State.PaneDamage;
				GlassRevision = State.GlassRevision;
			}
			if (State.Revision == Revision)
			{
				return;
			}
			// Snapshot the latest gameplay damage even if no pass has drawn
			// the car yet. Never read or construct GPU surface buffers here.
			Field.Settings = State.Current.Settings;
			Field.BoneModes = State.Current.BoneModes;
			if (State.Dirty)
			{
				Field.Dents = State.Pending.Dents;
				Hinges = State.Pending.Hinges;
				Lights = State.Pending.Lights;
			}
			else if (State.PoseChanged)
			{
				Field.Dents = State.Posed;
				Hinges = State.PosedHinges;
				Lights = State.PosedLights;
			}
			else
			{
				Field.Dents = State.Current.Dents;
				Hinges = State.Current.Hinges;
				Lights = State.Current.Lights;
			}
			Revision = State.Revision;
		}
		Bones.clear();
		Wheels.clear();
		for (const auto& Wheel : State.Wheels)
		{
			Fvector Offset;
			if (Field.Sample(Wheel.Center, Offset))
			{
				Wheels.push_back({ Wheel.Bone, Offset });
			}
		}
		xr_vector<Fbox> Regions;
		Regions.reserve(Field.Dents.size());
		for (const auto& Dent : Field.Dents)
		{
			const auto& Span = Dent.Span;
			auto& Box = Regions.emplace_back();
			Box.min.mad(Dent.Center, Span.Axis, -Span.Back);
			Box.max = Box.min;
			Fvector End;
			End.mad(Dent.Center, Span.Axis, Span.Front);
			Box.modify(End);
			Box.grow(std::sqrt(Dent.RadiusSquared) + EPS_L);
		}
		xr_vector<u8> Visited;
		for (u16 I = 0; I < Geometry->size(); ++I)
		{
			const auto& G = (*Geometry)[I];
			if (!G.Faces.empty())
			{
				Surfaces[I].Deform(G, I, Field, Regions, Visited);
			}
		}
	}

	void Translate(const CBoneData& Bone, const Fvector& Shift)
	{
		Bones[Bone.GetSelfID()].c.add(Shift);
		for (const CBoneData* Child : Bone.children)
		{
			Translate(*Child, Shift);
		}
	}

	void Update(CKinematics& Model, const Fmatrix& World)
	{
		if (Model.BodyDamage)
		{
			UpdateDamage(*Model.BodyDamage);
		}
		const Fvector Up(World.i.y, World.j.y, World.k.y);
		if (PoseRevision == Model.BoneRevision && !Bones.empty() && (Wheels.empty() || LastUp == Up))
		{
			return;
		}
		LastUp = Up;
		PoseRevision = Model.BoneRevision;
		Visible.assign(Model.children.size() + Model.children_invisible.size(), nullptr);
		for (auto* Child : Model.children)
		{
			const auto& Part = *static_cast<CSkeletonX*>(Child);
			if (Part.ChildIDX < Visible.size())
			{
				Visible[Part.ChildIDX] = &Part;
			}
		}
		Bones.resize(Model.LL_BoneCount());
		for (u16 I = 0; I < Bones.size(); ++I)
		{
			Bones[I] = Model.bone_instances[I].mRenderTransform;
		}
		if (!Wheels.empty())
		{
			Fvector Vertical = Up;
			Vertical.normalize_safe();
			for (const auto& Wheel : Wheels)
			{
				Translate(Model.LL_GetData(Wheel.Bone), IKinematics::BodyDentWheel::HorizontalShift(Wheel.Shift, Vertical));
			}
		}
		for (const auto& Hinge : Hinges)
		{
			const Fmatrix& Parent = Hinge.Parent < Bones.size() ? Bones[Hinge.Parent] : Fidentity;
			Translate(Model.LL_GetData(Hinge.Bone), Hinge.Correction(Parent, Bones[Hinge.Bone]));
		}
		// Invert once per pose, including any visual pivot corrections.
		Inverses.resize(Bones.size());
		Invertible.resize(Bones.size());
		for (u16 I = 0; I < Bones.size(); ++I)
		{
			Invertible[I] = !(*Geometry)[I].Faces.empty() && Model.LL_GetBoneVisible(I) && Inverses[I].invert_b(Bones[I]);
		}
		const auto& Mixed = Geometry->back();
		if (!Mixed.Faces.empty())
		{
			auto& Surface = Surfaces.back();
			const auto& Bind = Surface.BindPoints(Mixed);
			Surface.Skinned.resize(Bind.size());
			for (u32 I = 0; I < Bind.size(); ++I)
			{
				Surface.Skinned[I] = Mixed.Skins[I].Transform(Bind[I], Bones);
			}
			Mixed.Refit(Surface.Skinned, Surface.Boxes);
		}
	}

	bool Enabled(const BulletGeometryR4::Face& Face, u16 Group) const
	{
		if (Face.Child >= Visible.size() || !Visible[Face.Child] || !Visible[Face.Child]->visible || (Face.Pane < Broken.size() && Broken[Face.Pane]))
		{
			return false;
		}
		if (Face.Lamp && !Lights.empty())
		{
			const auto& G = (*Geometry)[Group];
			const auto Primary = [&](u32 Vertex)
			{
				if (G.Skins.empty())
				{
					return Group;
				}
				const auto& S = G.Skins[Vertex];
				return S.Bones[std::max_element(S.Weights, S.Weights + S.Count) - S.Weights];
			};
			const u16 Bone = Primary(Face.Vertex[0]);
			if (Bone == Primary(Face.Vertex[1]) && Bone == Primary(Face.Vertex[2]))
			{
				Fvector Center;
				Center.add(G.Points[Face.Vertex[0]], G.Points[Face.Vertex[1]]).add(G.Points[Face.Vertex[2]]).mul(1.f / 3.f);
				return !IKinematics::BodyDentLight::Hidden(Lights, Bone, Center);
			}
		}
		return true;
	}
};

void CKinematics::InitBulletGeometry()
{
	// Model copies share the holder. Only opted-in cars populate it.
	BulletGeometry = xr_make_shared<BulletMesh>();
}

bool CKinematics::BindBulletMesh()
{
	xrCriticalSectionGuard Guard(UCalc_Mutex);
	if (!BulletGeometry || !LL_BoneCount())
	{
		return false;
	}
	auto& Mesh = *BulletGeometry;
	xrCriticalSectionGuard BuildGuard(Mesh.Mutex);
	// The pool keeps only a weak reference after the last live car departs.
	auto Shared = Mesh.Cache.lock();
	if (!Shared)
	{
		Shared = xr_make_shared<BulletMesh::GroupsType>();
		Shared->resize(size_t(LL_BoneCount()) + 1);
		static const shared_str Window(WindowLighting::Material);
		static const shared_str Planes("models\\lightplanes");
		static const shared_str LegacyPlanes("models_lightplanes");
		static const shared_str SelfLight("models\\selflight");
		static const shared_str SelfLightL("models\\selflightl");
		const auto Collect = [&](const auto& Children)
		{
			for (auto* Child : Children)
			{
				auto& Part = *static_cast<CSkeletonX*>(Child);
				const shared_str Material = Part.getCompiledShaderName();
				if (Material == Planes || Material == LegacyPlanes || !*Part.m_Indices)
				{
					continue;
				}
				const bool Glass = Material == Window;
				const bool Lamp = Material == SelfLight || Material == SelfLightL;
				if (*Part.Vertices1W)
				{
					Mesh.Add(*Shared, Part, Part.Vertices1W, Glass, Lamp, GlassPanes.get());
				}
				else if (*Part.Vertices2W)
				{
					Mesh.Add(*Shared, Part, Part.Vertices2W, Glass, Lamp, GlassPanes.get());
				}
				else if (*Part.Vertices3W)
				{
					Mesh.Add(*Shared, Part, Part.Vertices3W, Glass, Lamp, GlassPanes.get());
				}
				else if (*Part.Vertices4W)
				{
					Mesh.Add(*Shared, Part, Part.Vertices4W, Glass, Lamp, GlassPanes.get());
				}
			}
		};
		Collect(children);
		Collect(children_invisible);
		for (auto& Group : *Shared)
		{
			if (!Group.Faces.empty())
			{
				Group.Build(0, u32(Group.Faces.size()));
			}
		}
		Mesh.Cache = Shared;
	}
	BulletInstance = xr_make_shared<BulletPose>();
	BulletInstance->Geometry = Shared;
	BulletInstance->Surfaces.resize(Shared->size());
	return true;
}

bool CKinematics::TraceBullet(const Fmatrix& World, const Fvector& Start, const Fvector& Direction, float Range, u32 PreviousPane, bool Continuing, SkeletonBulletHit& Hit)
{
	PROF_EVENT("CKinematics::TraceBullet");
	Hit = {};
	CalculateBones(true);
	xrCriticalSectionGuard Guard(UCalc_Mutex);
	if (!BulletInstance || !bone_instances)
	{
		return false;
	}
	auto& Pose = *BulletInstance;
	Pose.Update(*this, World);
	Fmatrix Inverse;
	if (!Inverse.invert_b(World))
	{
		return false;
	}
	Fvector Origin, Ray;
	Inverse.transform_tiny(Origin, Start);
	Inverse.transform_dir(Ray, Direction);
	const auto& Groups = *Pose.Geometry;
	for (u16 I = 0; I < Groups.size(); ++I)
	{
		const auto& G = Groups[I];
		const bool Rigid = G.Skins.empty();
		if (G.Faces.empty() || (Rigid && !LL_GetBoneVisible(I)))
		{
			continue;
		}
		Fvector S = Origin;
		Fvector D = Ray;
		if (Rigid)
		{
			if (!Pose.Invertible[I])
			{
				continue;
			}
			Pose.Inverses[I].transform_tiny(S, Origin);
			Pose.Inverses[I].transform_dir(D, Ray);
		}
		const auto& Surface = Pose.Surfaces[I];
		const auto& Points = Surface.Points(G);
		const auto TestBox = [&](const Fbox& Box)
		{
			return BulletGeometryR4::Intersects(Box, S, D, Range);
		};
		G.Query(Surface.Boxes.empty() ? G.Bounds : Surface.Boxes, TestBox, [&](u32 Index, const BulletGeometryR4::Face& F)
		{
			if (!Pose.Enabled(F, I))
			{
				return;
			}
			Fvector P[] = { Points[F.Vertex[0]], Points[F.Vertex[1]], Points[F.Vertex[2]] };
			float U, V, Distance;
			if (!BulletGeometryR4::IntersectFace(S, D, P, U, V, Distance) || !(Distance > 0.f && Distance <= Range))
			{
				return;
			}
			// Numerical re-entry and the back skin of one glass pane are
			// not new obstacles. The opposite window has its own pane ID.
			if (Continuing && (Distance < 0.0005f || (PreviousPane != u32(-1) && PreviousPane == F.Pane && Distance < 0.05f)))
			{
				return;
			}
			const u16 Bone = Rigid ? I : G.HitBone(F, U, V);
			if (!LL_GetBoneVisible(Bone))
			{
				return;
			}
			Fvector Normal;
			Normal.mknormal(P[0], P[1], P[2]);
			if (Rigid)
			{
				Pose.Bones[I].transform_dir(Normal);
			}
			World.transform_dir(Normal);
			Normal.normalize_safe();
			if (Normal.dotproduct(Direction) > 0.f)
			{
				Normal.invert();
			}
			Range = Distance;
			Hit.Point.mad(Start, Direction, Distance);
			Hit.Normal = Normal;
			Hit.Distance = Distance;
			Hit.U = U;
			Hit.V = V;
			Hit.Face = Index;
			Hit.Pane = F.Pane;
			Hit.Bone = Bone;
			Hit.Group = I;
			Hit.Glass = F.Glass;
		});
	}
	return Hit.Valid();
}

void CKinematics::AddBulletMark(const Fmatrix* World, IWallMarkArray* Marks, const SkeletonBulletHit& Hit, float Size)
{
	if (!RImplementation.Wallmarks || !Marks || Size <= EPS_L)
	{
		return;
	}
	if (ref_shader* Shader = static_cast<dxWallMarkArray*>(Marks)->dxGenerateWallmark())
	{
		xrCriticalSectionGuard Guard(UCalc_Mutex);
		RImplementation.Wallmarks->AddSkeletonWallmark(World, this, *Shader, Hit.Point, Hit.Normal, Size, &Hit);
	}
}

void CKinematics::ProjectBulletMark(const Fmatrix* World, ref_shader& Shader, const SkeletonBulletHit& Hit, float Size)
{
	if (!BulletInstance || Hit.Group >= BulletInstance->Geometry->size())
	{
		return;
	}
	auto& Pose = *BulletInstance;
	const auto& G = (*Pose.Geometry)[Hit.Group];
	if (Hit.Face >= G.Faces.size())
	{
		return;
	}
	Pose.Update(*this, *World);
	const auto& Target = G.Faces[Hit.Face];
	if (!Pose.Enabled(Target, Hit.Group))
	{
		return;
	}

	// Reconstruct from the actual triangle so that even a moving door
	// receives its mark on the same panel when the event is delivered.
	const auto& Surface = Pose.Surfaces[Hit.Group];
	const auto& Points = Surface.Points(G);
	const auto& A = Points[Target.Vertex[0]];
	const auto& B = Points[Target.Vertex[1]];
	const auto& C = Points[Target.Vertex[2]];
	Fvector Center = A * (1.f - Hit.U - Hit.V) + B * Hit.U + C * Hit.V;
	Fvector Normal, Up, Right;
	Normal.mknormal(A, B, C);
	Fvector::generate_orthonormal_basis(Normal, Up, Right);
	Fvector Contact = Center;
	if (G.Skins.empty())
	{
		Pose.Bones[Hit.Group].transform_tiny(Contact);
	}

	intrusive_ptr<CSkeletonWallmark> Mark = new CSkeletonWallmark(this, World, Shader, Contact, RDEVICE.fTimeGlobal);
	Mark->BulletBone = Hit.Bone;
	Mark->BulletPane = Hit.Pane;
	Mark->m_LocalBounds.set(Contact, Size * 2.f);
	World->transform_tiny(Mark->m_Bounds.P, Contact);
	Mark->m_Bounds.R = Mark->m_LocalBounds.R;
	const Fvector Half(Size, Size, Size);
	const auto TestBox = [&](const Fbox& Box)
	{
		return Box.intersectAABB(Center, Half);
	};
	G.Query(Surface.Boxes.empty() ? G.Bounds : Surface.Boxes, TestBox, [&](u32 Index, const BulletGeometryR4::Face& F)
	{
		if (F.Child != Target.Child || F.Pane != Target.Pane || Mark->m_Faces.size() >= 4096)
		{
			return;
		}
		Fvector P[] = { Points[F.Vertex[0]], Points[F.Vertex[1]], Points[F.Vertex[2]] };
		if (Index != Hit.Face)
		{
			Fvector N;
			N.mknormal(P[0], P[1], P[2]);
			if (N.dotproduct(Normal) < 0.5f || !CDB::TestSphereTri(Center, Size, P))
			{
				return;
			}
		}
		auto& Output = Mark->m_Faces.emplace_back();
		for (u32 J = 0; J < 3; ++J)
		{
			const u32 Vertex = F.Vertex[J];
			Output.vert[J] = G.Points[Vertex];
			if (G.Skins.empty())
			{
				Output.bone_id[J][0] = Hit.Group;
			}
			else
			{
				const auto& Skin = G.Skins[Vertex];
				for (u32 K = 0; K < Skin.Count; ++K)
				{
					Output.bone_id[J][K] = Skin.Bones[K];
					if (K + 1 < Skin.Count)
					{
						Output.weight[J][K] = Skin.Count == 2 ? Skin.Weights[1] : Skin.Weights[K];
					}
				}
			}
			Fvector Delta;
			Delta.sub(P[J], Center);
			Output.uv[J].set(0.5f + Delta.dotproduct(Right) / (1.8f * Size), 0.5f - Delta.dotproduct(Up) / (1.8f * Size));
		}
	});
	if (!Mark->m_Faces.empty())
	{
		wallmarks.erase(std::remove_if(wallmarks.begin(), wallmarks.end(), [&](const auto& Old)
		{
			return Old && Old->BulletBone == Hit.Bone && Old->BulletPane == Hit.Pane && Old->Similar(Shader, Contact, 0.02f);
		}), wallmarks.end());
		wallmarks.push_back(Mark);
	}
}
