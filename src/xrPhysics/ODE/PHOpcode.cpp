#include "StdAfx.h"
#include "PHWorld.h"
#include "../../xrCore/Collision/xr_area.h"
#include <bit>
#include <Opcode.h>

// Keep the original CDB triangle indices and materials. OPCODE owns only the
// acceleration structure, never the level geometry or the shared CDB tree.
class CPHOpcode
{
	xr_shared_ptr<CDB::MODEL> Source;
	const CDB::TRI* Faces;
	const Fvector* Vertices;
	Opcode::MeshInterface Mesh;
	Opcode::Model Tree;
	xr_vector<xr_shared_ptr<CPHOpcode>> Children;

	void Visit(const Opcode::AABBNoLeafNode& Node, Fbox& Box, const Fmatrix& World,
		xr_vector<CDB::RESULT>& Results) const
	{
		const auto& C = Node.mAABB.mCenter;
		const auto& E = Node.mAABB.mExtents;
		if (!Box.intersectAABB(Fvector().set(C.x, C.y, C.z), Fvector().set(E.x, E.y, E.z)))
			return;

		// Contact selection depends on the legacy positive-before-negative order.
		if (Node.HasPosLeaf())
			Add(Node.GetPosPrimitive(), Box, World, Results);
		else
			Visit(*Node.GetPos(), Box, World, Results);
		if (Node.HasNegLeaf())
			Add(Node.GetNegPrimitive(), Box, World, Results);
		else
			Visit(*Node.GetNeg(), Box, World, Results);
	}

	void Add(size_t Id, Fbox& Box, const Fmatrix& World, xr_vector<CDB::RESULT>& Results) const
	{
		const auto& V = Faces[Id].verts;
		const Fvector Points[] = {Vertices[V[0]], Vertices[V[1]], Vertices[V[2]]};
		if (!Box.intersectTri(Points, false))
			return;
		auto& Hit = Results.emplace_back();
		Hit.model = Source.get();
		Hit.tris_id = Id;
		Hit.ModelWorldTransform = World;
	}

public:
	explicit CPHOpcode(const xr_shared_ptr<CDB::MODEL>& Model) : Source(Model)
	{
		Model->wait_loading();
		Faces = Model->tris.data();
		Vertices = Model->verts.data();
		for (auto* Child : Model->models)
			Children.push_back(xr_make_shared<CPHOpcode>(xr_shared_ptr<CDB::MODEL>(Model, Child)));

		if (Model->tris.size() < 2)
			return;

		static_assert(offsetof(CDB::TRI, verts) == 0 && sizeof(IceMaths::Point) == sizeof(Fvector));
		Mesh.SetNbTriangles(static_cast<udword>(Model->tris.size()));
		Mesh.SetNbVertices(static_cast<udword>(Model->verts.size()));
		Mesh.SetPointers(reinterpret_cast<const IceMaths::IndexedTriangle*>(Faces),
			reinterpret_cast<const IceMaths::Point*>(Vertices));
		Mesh.SetStrides(sizeof(CDB::TRI), sizeof(Fvector));
		Opcode::OPCODECREATE Config;
		Config.mIMesh = &Mesh;
		Config.mSettings.mRules = Opcode::SPLIT_SPLATTER_POINTS | Opcode::SPLIT_GEOM_CENTER;
		Config.mNoLeaf = true;
		Config.mQuantized = false;
		const bool Built = Tree.Build(Config);
		R_ASSERT2(Built, "Failed to build ODE OPCODE tree");
	}

	bool Matches(const CDB::MODEL* Model) const
	{
		// Level resources can swap geometry without replacing the object space.
		return Source.get() == Model && Faces == Model->tris.data() && Vertices == Model->verts.data();
	}

	void Query(Fbox& Box, const Fmatrix& World, xr_vector<CDB::RESULT>& Results, Fbox& WorldBox) const
	{
		if (Source->tris.size() == 1)
			Add(0, Box, World, Results);
		else if (const auto* Nodes = static_cast<const Opcode::AABBNoLeafTree*>(Tree.GetTree()))
			Visit(*Nodes->GetNodes(), Box, World, Results);

		for (const auto& Instance : Source->instances)
		{
			if (!Box.intersectAABB(Instance.GlobalAABB))
				continue;
			Fbox Local;
			Local.invalidate().modify(Box, Instance.InvTransform);
			Fmatrix Transform;
			Transform.mul(World, Instance.Transform);
			const size_t First = Results.size();
			Children[Instance.ModelIndex]->Query(Local, Transform, Results, WorldBox);

			// The inverse-transformed AABB can include extra faces after rotation.
			auto End = std::remove_if(Results.begin() + First, Results.end(), [&](const CDB::RESULT& Hit)
			{
				Fvector Points[3];
				const auto& Tri = Hit.model->tris[Hit.tris_id];
				for (size_t I = 0; I < 3; ++I)
					Hit.ModelWorldTransform.transform_tiny(Points[I], Hit.model->verts[Tri.verts[I]]);
				return !WorldBox.intersectTri(Points, false);
			});
			Results.erase(End, Results.end());
		}
	}
};

void CPHWorld::QueryStaticBox(const Fvector& Center, const Fvector& Extents, xr_vector<CDB::RESULT>& Results)
{
	Results.clear();
	auto& Space = ObjectSpace();
	const bool Streaming = Space.IsStreamingEnabled();
	const u64 Revision = Streaming ? Space.GetStreamingRevision() : 0;
	xrCriticalSectionGuard Guard(&m_opcodeLock);
	if (m_opcode.empty() || Revision != m_opcodeRevision ||
		(!Streaming && !m_opcode.front()->Matches(Space.GetStaticModel())))
	{
		xr_vector<xr_shared_ptr<CPHOpcode>> Active;
		for (const auto& Model : Space.GetStaticModels())
		{
			auto It = std::find_if(m_opcode.begin(), m_opcode.end(),
				[&](const auto& Entry) { return Entry->Matches(Model.get()); });
			Active.push_back(It == m_opcode.end() ? xr_make_shared<CPHOpcode>(Model) : *It);
		}
		m_opcode.swap(Active);
		m_opcodeRevision = Revision;
	}

	Fbox Box;
	Box.setb(Center, Extents);
	for (const auto& Model : m_opcode)
		Model->Query(Box, Fmatrix{Fmatrix::EIdentity::Identity}, Results, Box);

	if (m_opcode.size() < 2)
		return;

	// As in CDB::COLLIDER::QueryModels, overlapping tiles must not double contacts.
	xr_set<xr_array<u32, 11>> Seen;
	std::erase_if(Results, [&](const CDB::RESULT& Hit)
	{
		const auto& Tri = Hit.model->tris[Hit.tris_id];
		xr_array<u32, 11> Key{Tri.dummy, Hit.Sector};
		size_t Index = 2;
		for (u32 Id : Tri.verts)
		{
			Fvector P;
			Hit.ModelWorldTransform.transform_tiny(P, Hit.model->verts[Id]);
			for (float Value : {P.x, P.y, P.z})
				Key[Index++] = std::bit_cast<u32>(Value == 0.f ? 0.f : Value);
		}
		return !Seen.insert(Key).second;
	});
}
