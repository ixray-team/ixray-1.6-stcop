#include "stdafx.h"
#include "Model.h"

#include <algorithm>

namespace CDB::Internal
{
	constexpr size_t MaxLeafSize = 4;

	struct BuildPrimitive
	{
		Fbox Bounds;
		Fvector Center;
		ElementID ID{};
	};

	float GetAxis(const Fvector& Value, size_t Axis)
	{
		switch (Axis)
		{
		case 0:
			return Value.x;
		case 1:
			return Value.y;
		default:
			return Value.z;
		}
	}

	// The median split depends only on the range size, so reserve exactly once.
	// Node addresses and parent links must stay stable throughout construction.
	size_t CountNodes(size_t Count)
	{
		if (Count <= MaxLeafSize)
		{
			return Count != 0 ? 1 : 0;
		}
		const size_t LeftCount = Count / 2;
		return 1 + CountNodes(LeftCount) + CountNodes(Count - LeftCount);
	}

	class ModelBuilder final
	{
		xr_vector<BuildPrimitive> Primitives;
		BVHModel& Model;

		BVHNode* BuildRange(size_t Begin, size_t End, BVHNode* Parent, Fbox& Bounds)
		{
			auto& Nodes = Model.GetNodes();
			BVHNode* Node = &Nodes.emplace_back();
			Node->SetParent(Parent);
			Bounds.invalidate();
			Fbox CenterBounds;
			CenterBounds.invalidate();
			for (size_t Index = Begin; Index < End; ++Index)
			{
				const auto& Primitive = Primitives[Index];
				Bounds.modify(Primitive.Bounds.min);
				Bounds.modify(Primitive.Bounds.max);
				CenterBounds.modify(Primitive.Center);
			}

			const size_t Count = End - Begin;
			if (Count <= MaxLeafSize)
			{
				Node->SetSize(Count);
				for (size_t Index = 0; Index < Count; ++Index)
				{
					const auto& Primitive = Primitives[Begin + Index];
					Node->GetAABB(Index) = Primitive.Bounds;
					Node->GetElement(Index) = Primitive.ID;
				}
				return Node;
			}

			const Fvector Extent = CenterBounds.max - CenterBounds.min;
			size_t Axis = Extent.y > Extent.x ? 1 : 0;
			if (Extent.z > GetAxis(Extent, Axis))
			{
				Axis = 2;
			}
			const size_t Middle = Begin + Count / 2;
			std::nth_element(Primitives.begin() + Begin, Primitives.begin() + Middle, Primitives.begin() + End,
				[Axis](const BuildPrimitive& Left, const BuildPrimitive& Right)
				{
					const float LeftCenter = GetAxis(Left.Center, Axis);
					const float RightCenter = GetAxis(Right.Center, Axis);
					if (LeftCenter != RightCenter)
					{
						return LeftCenter < RightCenter;
					}
					// Coincident centers still produce a deterministic, balanced tree.
					if (Left.ID.IsInstance != Right.ID.IsInstance)
					{
						return Left.ID.IsInstance < Right.ID.IsInstance;
					}
					return Left.ID.Index < Right.ID.Index;
				});

			Node->SetSize(2);
			Node->GetElement(0).p = BuildRange(Begin, Middle, Node, Node->GetAABB(0));
			Node->GetElement(1).p = BuildRange(Middle, End, Node, Node->GetAABB(1));
			return Node;
		}

	public:
		ModelBuilder(BVHModel& Destination, const BuilderConfig& Config) : Model(Destination)
		{
			const size_t FacesCount = Config.Faces != nullptr ? Config.Faces->size() : 0;
			const size_t InstancesCount = Config.Instances != nullptr ? Config.Instances->size() : 0;
			Primitives.reserve(FacesCount + InstancesCount);
			for (size_t Index = 0; Index < FacesCount; ++Index)
			{
				const auto& Face = Config.Faces->at(Index);
				auto& Primitive = Primitives.emplace_back();
				Primitive.Bounds.invalidate();
				for (u32 Vertex : Face.verts)
				{
					Primitive.Bounds.modify(Config.Vertices->at(Vertex));
				}
				Primitive.Bounds.getcenter(Primitive.Center);
				Primitive.ID.Index = Index;
				Primitive.ID.IsInstance = false;
				Primitive.ID.IsNotPointer = true;
			}
			for (size_t Index = 0; Index < InstancesCount; ++Index)
			{
				auto& Primitive = Primitives.emplace_back();
				Primitive.Bounds = Config.Instances->at(Index).GlobalAABB;
				Primitive.Bounds.getcenter(Primitive.Center);
				Primitive.ID.Index = Index;
				Primitive.ID.IsInstance = true;
				Primitive.ID.IsNotPointer = true;
			}
		}

		BVHNode* Build()
		{
			Model.GetAABB().invalidate();
			if (Primitives.empty())
			{
				return nullptr;
			}
			Model.GetNodes().reserve(CountNodes(Primitives.size()));
			return BuildRange(0, Primitives.size(), nullptr, Model.GetAABB());
		}
	};
}

CDB::BVHModel* CDB::BuildModel(const BuilderConfig& Config)
{
	auto Model = xr_make_unique<BVHModel>();
	Internal::ModelBuilder Builder(*Model, Config);
	*Config.UserData->Ptr = Builder.Build();
	return Model.release();
}
