#include "stdafx.h"
#include "xrCDB.h"
#include "override/Model.h"
#include "cl_intersect.h"

#include <algorithm>

namespace CDB::Internal
{
	class RayCollider final
	{
		COLLIDER& Destination;
		float Range;
		const bool Cull;
		const bool First;
		const bool Nearest;

		bool IntersectBounds(const Fbox& Bounds, const Fvector& Start, const Fvector& Direction, double& Near) const
		{
			Near = 0.0;
			double Far = Range;
			for (int Axis = 0; Axis < 3; ++Axis)
			{
				// Handle parallel rays explicitly, including signed zero on box faces.
				// Slab parameters remain comparable across differently scaled instances.
				if (Direction[Axis] == 0.f)
				{
					if (Start[Axis] < Bounds.min[Axis] || Start[Axis] > Bounds.max[Axis])
					{
						return false;
					}
					continue;
				}
				double Entry = (double(Bounds.min[Axis]) - Start[Axis]) / Direction[Axis];
				double Exit = (double(Bounds.max[Axis]) - Start[Axis]) / Direction[Axis];
				if (Entry > Exit)
				{
					std::swap(Entry, Exit);
				}
				Near = std::max(Near, Entry);
				Far = std::min(Far, Exit);
				if (Near > Far)
				{
					return false;
				}
			}
			return true;
		}

		void Triangle(const MODEL& Model, size_t Index, const Fvector& Start, const Fvector& Direction,
			const Fmatrix& ToWorld, u16 Sector, bool Instanced)
		{
			const TRI& Face = Model.tris[Index];
			Fvector Vertices[]{Model.verts[Face.verts[0]], Model.verts[Face.verts[1]], Model.verts[Face.verts[2]]};
			float U, V, Distance;
			if (!TestRayTri(Start, Direction, Vertices, U, V, Distance, Cull) || !_valid(Distance) || Distance < 0.f || Distance > Range)
			{
				return;
			}
			if (Nearest && Destination.r_count() != 0 && Distance >= Range)
			{
				return;
			}

			RESULT& Result = Nearest && Destination.r_count() != 0 ? Destination.r_vec().front() : Destination.r_add();
			Result.model = &Model;
			Result.tris_id = Index;
			Result.range = Distance;
			Result.u = U;
			Result.v = V;
			Result.ModelWorldTransform = ToWorld;
			Result.Sector = Instanced ? Sector : u16(Face.sector);
			if (Nearest)
			{
				// One shared bound is tightened for the entire traversal, not per instance.
				Range = Distance;
			}
		}

		void Traverse(const MODEL& Model, const BVHNode& Node, const Fvector& Start, const Fvector& Direction,
			const Fmatrix& ToWorld, u16 Sector, bool Instanced)
		{
			struct ChildHit
			{
				size_t Index;
				double Near;
			};
			xr_array<ChildHit, 4> Children;
			size_t Count = 0;
			for (size_t Index = 0; Index < Node.GetSize(); ++Index)
			{
				double Near;
				if (!IntersectBounds(Node.GetAABB(Index), Start, Direction, Near))
				{
					continue;
				}
				// Visit closer boxes first without allocating a traversal stack on the heap.
				size_t Position = Count++;
				while (Position != 0 && Children[Position - 1].Near > Near)
				{
					Children[Position] = Children[Position - 1];
					--Position;
				}
				Children[Position] = {Index, Near};
			}
			for (size_t Position = 0; Position < Count; ++Position)
			{
				if (Children[Position].Near > Range)
				{
					break;
				}
				const size_t Index = Children[Position].Index;
				if (Node.HasNode(Index))
				{
					Traverse(Model, Node.GetNode(Index), Start, Direction, ToWorld, Sector, Instanced);
				}
				else
				{
					const ElementID Element = Node.GetElement(Index);
					if (Element.IsInstance)
					{
						const InstanceData& Instance = Model.instances[Element.Index];
						const MODEL& ChildModel = *Model.models[Instance.ModelIndex];
						Fvector LocalStart, LocalDirection;
						Instance.InvTransform.transform_tiny(LocalStart, Start);
						Instance.InvTransform.transform_dir(LocalDirection, Direction);
						// Do not normalize: Start + t * Direction must use the same t
						// in every coordinate system, even with nonuniform scale or shear.
						Fmatrix ChildToWorld;
						ChildToWorld.mul(ToWorld, Instance.Transform);
						Query(ChildModel, LocalStart, LocalDirection, ChildToWorld, Instance.Sector, true);
					}
					else
					{
						Triangle(Model, Element.Index, Start, Direction, ToWorld, Sector, Instanced);
					}
				}
				if (First && Destination.r_count() != 0)
				{
					return;
				}
			}
		}

	public:
		RayCollider(COLLIDER& Collider, float MaxRange, u32 Options)
			: Destination(Collider), Range(MaxRange), Cull((Options & OPT_CULL) != 0),
			  First((Options & OPT_ONLYFIRST) != 0), Nearest(!First && (Options & OPT_ONLYNEAREST) != 0)
		{
		}

		void Query(const MODEL& Model, const Fvector& Start, const Fvector& Direction, const Fmatrix& ToWorld,
			u16 Sector = u16(-1), bool Instanced = false)
		{
			if (!Model.IsBuilt)
			{
				Model.load_task.wait();
			}
			if (Model.root == nullptr)
			{
				return;
			}
			Traverse(Model, *Model.root, Start, Direction, ToWorld, Sector, Instanced);
		}
	};
}

void CDB::COLLIDER::ray_query(const MODEL& Model, const Fvector& Start, const Fvector& Direction, float Range)
{
	PROF_EVENT("COLLIDER::ray_query");
	r_clear();
	if (!_valid(Start) || !_valid(Direction) || !_valid(Range) || Range < 0.f
		|| (Direction.x == 0.f && Direction.y == 0.f && Direction.z == 0.f))
	{
		return;
	}
	r_vec().reserve(16);
	Internal::RayCollider Query(*this, Range, ray_mode);
	Query.Query(Model, Start, Direction, Fmatrix{Fmatrix::EIdentity::Identity});
}
