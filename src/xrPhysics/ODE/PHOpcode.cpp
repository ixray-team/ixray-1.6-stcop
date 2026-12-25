#include "StdAfx.h"
#include "PHWorld.h"
#include "../../xrCore/Collision/xr_area.h"
#include <bit>
#include <Opcode.h>
#include "../console_vars.h"
#include <algorithm>
#include <iterator>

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

		// Pos/Neg are tree branches, not the facing of triangles relative to a body.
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

namespace
{
	void LogBoxQueryCandidates(u64 Query, const char* Source, const xr_vector<CDB::RESULT>& Results, const Fvector& Center)
	{
		const size_t Count = std::min(Results.size(), size_t(64));
		for (size_t Index = 0; Index < Count; ++Index)
		{
			const auto& Hit = Results[Index];
			const auto& Tri = Hit.model->tris[Hit.tris_id];
			const auto& A = Hit.model->verts[Tri.verts[0]];
			Fvector Side0, Side1, Normal;
			Side0.sub(Hit.model->verts[Tri.verts[1]], A);
			Side1.sub(Hit.model->verts[Tri.verts[2]], A);
			Normal.crossproduct(Side0, Side1);
			Normal.normalize_safe();
			const float Distance = Normal.dotproduct(Center) - Normal.dotproduct(A);
			Msg("[ph_box_query] q=%llu source=%s rank=%zu tri=%zu material=%u verts=(%u %u %u) n=(%.6f %.6f %.6f) dist=%.9g",
				Query, Source, Index, Hit.tris_id, u32(Tri.material), Tri.verts[0], Tri.verts[1], Tri.verts[2],
				Normal.x, Normal.y, Normal.z, Distance);
		}
		if (Count < Results.size())
		{
			Msg("[ph_box_query] q=%llu source=%s omitted=%zu (comparison still covers all candidates)",
				Query, Source, Results.size() - Count);
		}
	}
}

u64 CPHWorld::QueryPhysicsStaticBox(const Fvector& Center, const Fvector& Extents, xr_vector<CDB::RESULT>& Results)
{
	auto Settings = ph_console::GetBoxQueryTest();
	if (Settings.Mode == 4 || Settings.Mode == 5)
	{
		// Pure global OPCODE control: do not execute CDB even as a shadow query.
		QueryStaticBox(Center, Extents, Results);
		return 0;
	}
	thread_local CDB::COLLIDER Collider;
	Collider.box_options(0);
	Collider.box_query(ObjectSpace(), Center, Extents);
	Results.assign(Collider.r_vec().begin(), Collider.r_vec().end());

	if (Settings.Mode == 0 || Settings.Mode == 6 || (Settings.Radius > 0.f && Center.distance_to(Settings.Center) > Settings.Radius))
	{
		return 0;
	}

	// Serialize diagnostic output/budgets, not the ordinary mode-0 physics path.
	static xrCriticalSection TestLock;
	xrCriticalSectionGuard Guard(&TestLock);
	// Read again under TestLock so concurrent queries cannot roll generations back.
	Settings = ph_console::GetBoxQueryTest();
	if (Settings.Mode == 0 || Settings.Mode >= 4 || (Settings.Radius > 0.f && Center.distance_to(Settings.Center) > Settings.Radius))
	{
		return 0;
	}
	static u64 Generation = u64(-1);
	static u64 NextQuery = 0;
	static int Logged = 0;
	static bool Warned = false;
	if (Generation != Settings.Generation)
	{
		Generation = Settings.Generation;
		Logged = 0;
		Warned = false;
	}
	auto& Space = ObjectSpace();
	const auto* Model = Space.IsStreamingEnabled() ? nullptr : Space.GetStaticModel();
	if (Space.IsStreamingEnabled() || !Model || !Model->instances.empty() || !Model->models.empty())
	{
		if (!Warned)
		{
			Msg("! [ph_box_query] skipped: test supports only a single static model without instances; using native query");
			Warned = true;
		}
		return 0;
	}

	thread_local xr_vector<CDB::RESULT> Opcode;
	QueryStaticBox(Center, Extents, Opcode);
	xr_vector<size_t> NativeIDs, OpcodeIDs;
	NativeIDs.reserve(Results.size());
	OpcodeIDs.reserve(Opcode.size());
	bool SameModel = true;
	for (const auto& Hit : Results)
	{
		SameModel = SameModel && Hit.model == Model;
		NativeIDs.push_back(Hit.tris_id);
	}
	for (const auto& Hit : Opcode)
	{
		SameModel = SameModel && Hit.model == Model;
		OpcodeIDs.push_back(Hit.tris_id);
	}
	const bool SameOrder = SameModel && NativeIDs == OpcodeIDs;
	std::sort(NativeIDs.begin(), NativeIDs.end());
	std::sort(OpcodeIDs.begin(), OpcodeIDs.end());
	const bool SameSet = SameModel && NativeIDs == OpcodeIDs;
	const bool Unique = std::adjacent_find(NativeIDs.begin(), NativeIDs.end()) == NativeIDs.end() &&
		std::adjacent_find(OpcodeIDs.begin(), OpcodeIDs.end()) == OpcodeIDs.end();
	const bool CanReorder = SameSet && Unique;
	const bool Log = Logged < Settings.LogLimit;
	const u64 Query = Log ? ++NextQuery : 0;
	if (Log)
	{
		++Logged;
		Msg("[ph_box_query] q=%llu step=%llu mode=%d center=(%.9g %.9g %.9g) extents=(%.9g %.9g %.9g) native=%zu opcode=%zu same_model=%d same_set=%d same_order=%d unique=%d applied=%s",
			Query, StepsNum(), Settings.Mode, Center.x, Center.y, Center.z, Extents.x, Extents.y, Extents.z,
			Results.size(), Opcode.size(), int(SameModel), int(SameSet), int(SameOrder), int(Unique),
			Settings.Mode == 3 ? "opcode" : Settings.Mode == 2 && CanReorder ? "native_in_opcode_order" : "native");
		LogBoxQueryCandidates(Query, "native", Results, Center);
		LogBoxQueryCandidates(Query, "opcode", Opcode, Center);
		if (!SameSet)
		{
			xr_vector<size_t> NativeOnly, OpcodeOnly;
			std::set_difference(NativeIDs.begin(), NativeIDs.end(), OpcodeIDs.begin(), OpcodeIDs.end(), std::back_inserter(NativeOnly));
			std::set_difference(OpcodeIDs.begin(), OpcodeIDs.end(), NativeIDs.begin(), NativeIDs.end(), std::back_inserter(OpcodeOnly));
			for (size_t Index = 0; Index < std::min(NativeOnly.size(), size_t(64)); ++Index)
			{
				Msg("[ph_box_query] q=%llu native_only=%zu", Query, NativeOnly[Index]);
			}
			for (size_t Index = 0; Index < std::min(OpcodeOnly.size(), size_t(64)); ++Index)
			{
				Msg("[ph_box_query] q=%llu opcode_only=%zu", Query, OpcodeOnly[Index]);
			}
			if (NativeOnly.size() > 64 || OpcodeOnly.size() > 64)
			{
				Msg("[ph_box_query] q=%llu difference_omitted native=%zu opcode=%zu",
					Query, NativeOnly.size() > 64 ? NativeOnly.size() - 64 : 0, OpcodeOnly.size() > 64 ? OpcodeOnly.size() - 64 : 0);
			}
		}
	}
	if (Settings.Mode == 2)
	{
		if (CanReorder)
		{
			// Keep the native RESULT objects and multiset; change only their order.
			xr_map<size_t, size_t> Ranks;
			for (size_t Index = 0; Index < Opcode.size(); ++Index)
			{
				Ranks.emplace(Opcode[Index].tris_id, Index);
			}
			std::sort(Results.begin(), Results.end(), [&](const auto& Left, const auto& Right)
			{
				return Ranks.at(Left.tris_id) < Ranks.at(Right.tris_id);
			});
		}
		else if (!Warned)
		{
			Msg("! [ph_box_query] reorder refused: candidate multisets differ or contain duplicates; using native order");
			Warned = true;
		}
	}
	else if (Settings.Mode == 3)
	{
		Results.assign(Opcode.begin(), Opcode.end());
	}
	if (Log && Logged == Settings.LogLimit)
	{
		Msg("[ph_box_query] log budget exhausted; selected query mode remains active");
	}
	return Query;
}
