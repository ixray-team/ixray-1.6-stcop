#pragma once
#include "PenetrationRecovery.h"
#include "../ContactValidity.h"

IC bool negative_tri_set_ignored_by_positive_tri(const Triangle& neg_tri, const Triangle& pos_tri)
{
	if (neg_tri.T.model != pos_tri.T.model)
	{
		return false;
	}

	auto& neg_tri_ref = neg_tri.T.GetTri();
	auto& pos_tri_ref = pos_tri.T.GetTri();

	bool common0 = neg_tri_ref.verts[0] == pos_tri_ref.verts[0] ||
	               neg_tri_ref.verts[0] == pos_tri_ref.verts[1] ||
	               neg_tri_ref.verts[0] == pos_tri_ref.verts[2];

	bool common1 = neg_tri_ref.verts[1] == pos_tri_ref.verts[0] ||
	               neg_tri_ref.verts[1] == pos_tri_ref.verts[1] ||
	               neg_tri_ref.verts[1] == pos_tri_ref.verts[2];

	bool common2 = neg_tri_ref.verts[2] == pos_tri_ref.verts[0] ||
	               neg_tri_ref.verts[2] == pos_tri_ref.verts[1] ||
	               neg_tri_ref.verts[2] == pos_tri_ref.verts[2];

	if (common0 && common1 && common2)
	{
		return true;
	}

	Fvector PosVertsArr[3];
	pos_tri.T.GetVerts(PosVertsArr);

	return !common0 && !(dDOT(neg_tri.norm, (dReal*)&PosVertsArr[0]) > neg_tri.pos) ||
	       !common1 && !(dDOT(neg_tri.norm, (dReal*)&PosVertsArr[1]) > neg_tri.pos) ||
	       !common2 && !(dDOT(neg_tri.norm, (dReal*)&PosVertsArr[2]) > neg_tri.pos);
}

IC int SetBackTrajectoryCnt(const dReal* p, const dReal* last_pos, Triangle& neg_tri, dxGeom* o1, dxGeom* o2, dContactGeom* Contacts,
	bool CylinderReturn = false)
{
	if (!ContactValidity::History(last_pos) || !ContactValidity::Vector(p))
	{
		return 0;
	}
	Contacts->g1 = const_cast<dxGeom*>(o2);
	Contacts->g2 = const_cast<dxGeom*>(o1);
	Contacts->pos[0] = p[0];
	Contacts->pos[1] = p[1];
	Contacts->pos[2] = p[2];

	bool FaceReturn = false;
	if (CylinderReturn)
	{
		const auto Cylinder = PenetrationRecovery::ReadCylinder(o1);
		Fvector Vertices[3];
		neg_tri.T.GetVerts(Vertices);
		FaceReturn = PenetrationRecovery::CylinderFaceReturn(Cylinder, cast_fv(p), cast_fv(last_pos), Vertices, cast_fv(neg_tri.norm), *Contacts);
	}

	if (!FaceReturn)
	{
		Contacts->normal[0] = -(last_pos[0] - p[0]);
		Contacts->normal[1] = -(last_pos[1] - p[1]);
		Contacts->normal[2] = -(last_pos[2] - p[2]);

		dReal sq_mag = dDOT(Contacts->normal, Contacts->normal);
		if (!ContactValidity::Finite(sq_mag))
		{
			return 0;
		}
		if (sq_mag < EPS_S)
		{
			Contacts->normal[0] = 0;
			Contacts->normal[1] = -1;
			Contacts->normal[2] = 0;
			Contacts->depth = 0.f;
		}
		else
		{
			Contacts->depth = dSqrt(sq_mag);
			dReal r_mag = 1.f / Contacts->depth;
			Contacts->normal[0] *= r_mag;
			Contacts->normal[1] *= r_mag;
			Contacts->normal[2] *= r_mag;
		}
	}

	if (!ContactValidity::Contact(*Contacts))
	{
		return 0;
	}
	SURFACE(Contacts, 0)->mode = neg_tri.T.GetTri().material;

	if (dGeomGetUserData(o1)->callback)
	{
		PHCallContactCallback(dGeomGetUserData(o1)->callback, neg_tri.T, Contacts);
	}
	return 1;
}

// The return segment still crosses the entry face, but the box can be
// wedged against another side of the same obstacle. Keep a solid contact.
template <class Query>
bool dcTriListCollider::TransferBoxSupport(dxGeom* Shape, dxGeomUserData& Data, Triangle& Saved, Query&& CrossOnly)
{
	using PenetrationRecovery::Margin;
	constexpr float MaxSpeed = 0.05f;
	constexpr float MinAlignment = 0.5f; // cos(60 degrees)
	if (Data.RecoveryStall < PenetrationRecovery::StallDelay || Data.RecoveryStep % PenetrationRecovery::ProbePeriod != 0 || Data.pushing_b_neg ||
		std::abs(Saved.norm[1]) >= PenetrationRecovery::MinGroundUp || !PenetrationRecovery::DynamicBox(Shape, Data))
	{
		return false;
	}

	const auto Body = dGeomGetBody(Shape);
	const auto* Center = dGeomGetPosition(Shape);
	const auto Box = PenetrationRecovery::ReadBox(Shape, cast_fv(Center));
	dVector3 Velocity;
	dBodyGetPointVel(Body, Center[0], Center[1], Center[2], Velocity);
	// A rotating or sliding box can make no progress along the return ray.
	const float SpeedBound = cast_fv(Velocity).magnitude() + cast_fv(dBodyGetAngularVel(Body)).magnitude() * Box.Half.magnitude();
	if (!(SpeedBound < MaxSpeed))
	{
		return false;
	}

	Fvector Entry[3];
	Saved.T.GetVerts(Entry);
	const auto& Last = cast_fv(Data.last_pos);
	const auto& Normal = cast_fv(Saved.norm);
	if (!(Normal.dotproduct(Last - Entry[0]) > Margin && BoxTriangle::Measure(Box, Entry, Normal).Gap > Margin))
	{
		return false;
	}

	const auto& Original = Saved.T.GetTri();
	const auto SharesVertex = [&](const CDB::TRI& Face)
	{
		for (int Corner = 0; Corner < 3; ++Corner)
		{
			const auto Vertex = Face.verts[Corner];
			if (Vertex == Original.verts[0] || Vertex == Original.verts[1] || Vertex == Original.verts[2])
			{
				return true;
			}
		}
		return false;
	};
	const TriabgleCDBData* Support = nullptr;
	Fvector Out{};
	float Clearance = 0.f;
	for (const auto& Face : Data.cashed_tries)
	{
		if (Face.tris_id == Saved.T.tris_id || !SameInstance(Saved.T, Face) || !SharesVertex(Face.GetTri()) ||
			GMLibrary().GetMaterialByIdx(Face.GetTri().material)->Flags.test(SGameMtl::flPassable))
		{
			continue;
		}
		Fvector Vertices[3], Area;
		Face.GetVerts(Vertices);
		if (!(Area.crossproduct(Vertices[1] - Vertices[0], Vertices[2] - Vertices[0]).square_magnitude() > EPS_S * EPS_S))
		{
			continue;
		}
		Triangle Next;
		CalculateTri(Face, Center, Next, reinterpret_cast<const TriPoint*>(Vertices));
		const auto& Direction = cast_fv(Next.norm);
		if (!(Next.dist < -Margin && std::abs(Direction.y) < PenetrationRecovery::MinGroundUp && Normal.dotproduct(Direction) >= MinAlignment &&
			Direction.dotproduct(Last - Vertices[0]) > Margin &&
			TriContainPoint(cast_fp(Vertices[0]), cast_fp(Vertices[1]), cast_fp(Vertices[2]), Next.norm, Next.side0, Next.side1, Center)))
		{
			continue;
		}
		// The projected centre must be a point common to the finite face
		// and the interior of the oriented box, not just its AABB.
		const Fvector Offset = Direction * Next.dist;
		if (!(std::abs(Offset.dotproduct(Box.Axis[0])) < Box.Half.x - Margin &&
			std::abs(Offset.dotproduct(Box.Axis[1])) < Box.Half.y - Margin &&
			std::abs(Offset.dotproduct(Box.Axis[2])) < Box.Half.z - Margin))
		{
			continue;
		}
		if (Support)
		{
			return false; // Ambiguous. Never select by cache order.
		}
		Support = &Face;
		Out = Direction;
		Clearance = Box.Radius(Out) - Next.dist + Margin;
	}
	if (!Support)
	{
		return false;
	}

	// Require exactly one entry and one unobstructed way out. Neither
	// segment may cross a second wall missing from the local cache.
	const Fvector Travel = Box.Center - Last;
	const float Distance = Travel.magnitude();
	if (!(Distance > Margin && Distance <= PenetrationRecovery::MaxPath && Clearance <= PenetrationRecovery::MaxPath) ||
		!CrossOnly(Last, Travel * (1.f / Distance), Distance, Saved.T.tris_id) ||
		!CrossOnly(Box.Center, Out, Clearance, Support->tris_id))
	{
		return false;
	}

	CalculateTri(*Support, Center, Saved);
	Data.neg_tri = Saved.T;
	Data.RecoveryStep = 0;
	Data.RecoveryStall = 0.f;
	return true;
}

template <class T>
int dcTriListCollider::CollidePositive(T& Primitive, Triangle& Face, Fvector (&Vertices)[3], dxGeom* Shape, dxGeom* Mesh,
	dContactGeom* Contacts, int Stride, float RadiusSquared, size_t& Budget)
{
#ifdef DEBUG_DRAW
	Seam = {};
#endif
	if (CollisionFixes)
	{
		const auto& State = gl_cl_tries_state[I - B];
		if (State.test(PatchCovered))
		{
			return 0;
		}
		if (Budget && !State.test(PatchVisited) && Face.dist <= Primitive.Proj(Shape, Face.norm) &&
			CollectFlatPatch(Face, cast_fv(dGeomGetPosition(Shape)), RadiusSquared, Budget, dGeomGetClass(Shape) == dCylinderClassUser))
		{
			// Boxes use their ordinary four-corner manifold, bypassing only
			// the separating axes of internal edges in dTriBox.
			if (dGeomGetClass(Shape) != dBoxClass)
			{
				const int Count = Primitive.CollidePlain(Face.side0, Face.side1, Face.norm, Face.T, Face.dist, Shape, Mesh, 3, Contacts, Stride);
				if (dGeomGetClass(Shape) == dCylinderClassUser || dGeomGetClass(Shape) == dSphereClass)
				{
					for (int J = 0; J < Count; ++J)
					{
						CylinderSupports.push_back({size_t(I - B), CONTACT(Contacts, J * Stride)});
					}
				}
#ifdef DEBUG_DRAW
				ContactOrigin::Record(Contacts, Count, "face-patch", cast_fv(Face.norm));
#endif
				return Count;
			}
		}
	}
	const int Limit = CollisionFixes && dGeomGetClass(Shape) == dBoxClass ? 4 : 3;
	return Primitive.Collide(&Vertices[0].x, &Vertices[1].x, &Vertices[2].x, &Face, Shape, Mesh, Limit, Contacts, Stride);
}

template <class _T>
IC int dcTriListCollider::dSortTriPrimitiveCollide(
	_T primitive,
	dxGeom* o1,
	dxGeom* o2,
	int flags,
	dContactGeom* contact,
	int skip,
	const Fvector& AABB
)
{
	PROF_EVENT("dcTriListCollider::dSortTriPrimitiveCollide");
	dxGeomUserData* data = dGeomGetUserData(o1);
	dReal* last_pos = data->last_pos;
	bool no_last_pos = !ContactValidity::History(last_pos);
	const dReal* p = dGeomGetPosition(o1);

	Fbox last_box;
	last_box.setb(data->last_aabb_pos, data->last_aabb_size);
	Fbox box;
	box.setb(cast_fv(p), AABB);

	auto& ObjectSpace = inl_ph_world().ObjectSpace();
	const bool Streaming = ObjectSpace.IsStreamingEnabled();
	const auto StaticModels = Streaming ? ObjectSpace.GetActiveStreamedModels() : xr_vector<xr_shared_ptr<CDB::MODEL>>{};
	const u64 Revision = Streaming ? ObjectSpace.GetStreamingRevision() : 0;
	if (data->CollisionStreamingRevision != Revision)
	{
		// Cached triangle pointers and negative contacts may refer to unloaded tiles.
		data->CollisionStreamingRevision = Revision;
		data->ResetPenetration();
		no_last_pos = true;
	}
	if (no_last_pos || !last_box.contains(box))
	{
		Fvector aabb;
		aabb.set(AABB);
		aabb.mul(ph_console::ph_tri_query_ex_aabb_rate);
		///////////////////////////////////////////////////////////////////////////////////////////////
		thread_local CDB::COLLIDER XRC;
		XRC.box_options(0);

#ifdef DEBUG

		debug_output().dbg_total_saved_tries() -= (u32)data->cashed_tries.size();
		debug_output().dbg_new_queries_per_step()++;
#endif
		data->cashed_tries.resize(0);
		XRC.box_query(ObjectSpace, cast_fv(p), aabb);
		for (auto& elem : XRC.r_vec())
		{
			auto& Slot = data->cashed_tries.emplace_back();
			Slot.model = elem.model;
			Slot.InvXFORM = elem.ModelWorldTransform;
			Slot.tris_id = elem.tris_id;
		}
#ifdef DEBUG
		debug_output().dbg_total_saved_tries() += (u32)data->cashed_tries.size();
#endif
		data->last_aabb_pos.set(cast_fv(p));
		data->last_aabb_size.set(aabb);
	}
#ifdef DEBUG
	else
		debug_output().dbg_reused_queries_per_step()++;
#endif
	///////////////////////////////////////////////////////////////////////////////////////////////	
	int ret = 0;

	pos_tries.clear();
	dReal neg_depth = dInfinity, b_neg_depth = dInfinity;
	UINT b_count = 0;
	bool intersect = false;

#ifdef DEBUG
	if (debug_output().ph_dbg_draw_mask().test(phDbgDrawTriTestAABB))
		debug_output().DBG_DrawAABB(cast_fv(p), AABB, color_xrgb(0, 0, 255));
#endif


	bool* pushing_neg = &data->pushing_neg;
	bool* pushing_b_neg = &data->pushing_b_neg;
	bool spushing_neg = *pushing_neg;
	bool spushing_b_neg = *pushing_b_neg;
	Triangle neg_tri;
	Triangle b_neg_tri;
	bool neg_tri_contains_point = true;
	const bool Enabled = ph_console::CollisionFixesEnabled();
	const float ShapeRadius = Enabled ? PenetrationRecovery::ShapeRadius(o1) + 0.0005f : 0.f;
	const bool Recovery = Enabled && (*pushing_neg || *pushing_b_neg);
	const bool RecoverCylinder = Recovery && !no_last_pos && PenetrationRecovery::DynamicCylinder(o1, *data);
#ifdef DEBUG_DRAW
	const bool TraceRecovery = ContactOrigin::Base && ph_console::CarCollisionDebug() == 3;
	SRecoveryTrace Event;
	if (TraceRecovery && *pushing_b_neg && !*pushing_neg)
	{
		Event.Reason = "back-only";
	}
#endif
	if (!Recovery || !*pushing_neg || no_last_pos)
	{
		data->RecoveryStep = 0;
		data->RecoveryStall = 0.f;
	}
	if (*pushing_neg)
	{
		Fvector verts[3];
		data->neg_tri.GetVerts(verts);
		CalculateTri(data->neg_tri, p, neg_tri, reinterpret_cast<const TriPoint*>(verts));
		const dReal* neg_vertices[3] = {cast_fp(verts[0]), cast_fp(verts[1]), cast_fp(verts[2])};
		neg_tri_contains_point = TriContainPoint(neg_vertices[0],
		                                         neg_vertices[1],
		                                         neg_vertices[2],
		                                         neg_tri.norm,
		                                         neg_tri.side0,
		                                         neg_tri.side1,
		                                         p);
#ifdef DEBUG_DRAW
		if (TraceRecovery)
		{
			Event.Saved = u32(data->neg_tri.tris_id);
		}
#endif
		// Check the local ground before either releasing the old plane or
		// pulling the cylinder back towards the historical crossing. Secondary
		// passable contacts are independent of this solid support.
		const bool GroundTransfer = RecoverCylinder && !neg_tri_contains_point && neg_tri.norm[1] >= PenetrationRecovery::MinGroundUp &&
			TransferGroundSupport(o1, data->cashed_tries, neg_tri);
		if (GroundTransfer)
		{
			data->neg_tri = neg_tri.T;
			neg_tri_contains_point = true;
			data->RecoveryStep = 0;
			data->RecoveryStall = 0.f;
		}
		bool b_neg_dist = neg_tri.dist < 0.f;
		bool Release = Recovery && !b_neg_dist && !neg_tri_contains_point;
#ifdef DEBUG_DRAW
		if (TraceRecovery)
		{
			Event.Reason = GroundTransfer ? "ground-transfer" : Release ? "release-front" : !Recovery ? "fixes-off" : !b_neg_dist ? "front" :
				neg_tri_contains_point ? "projection-inside" : no_last_pos ? "no-history" : "waiting";
		}
#endif
		if (Recovery && b_neg_dist && !no_last_pos && neg_tri_contains_point && !*pushing_b_neg &&
			PenetrationRecovery::DynamicBox(o1, *data) &&
			std::abs(neg_tri.norm[1]) < PenetrationRecovery::MinGroundUp && PenetrationRecovery::Stalled(*data, p) &&
			data->RecoveryStall >= PenetrationRecovery::StallDelay && data->RecoveryStep % PenetrationRecovery::ProbePeriod == 0)
		{
			// A box can be wholly beyond a trunk while its centre still projects
			// onto the entry face. Test the actual box, not the whole assembly.
			const auto Box = PenetrationRecovery::ReadBox(o1, cast_fv(p));
			const auto& Normal = cast_fv(neg_tri.norm);
			u32 Blocker = u32(-1);
			if (!(BoxTriangle::Measure(Box, verts, Normal).Gap > PenetrationRecovery::Margin))
			{
				Blocker = u32(data->neg_tri.tris_id);
			}
			else
			{
				for (auto& Candidate : data->cashed_tries)
				{
					if (GMLibrary().GetMaterialByIdx(Candidate.GetTri().material)->Flags.test(SGameMtl::flPassable))
					{
						continue;
					}
					Fvector Points[3];
					Candidate.GetVerts(Points);
					Triangle Plane;
					InitTriangle(Candidate, Plane, reinterpret_cast<const TriPoint*>(Points));
					if (!(BoxTriangle::Measure(Box, Points, cast_fv(Plane.norm)).Gap > PenetrationRecovery::Margin))
					{
						Blocker = u32(Candidate.tris_id);
						break;
					}
				}
			}
			[[maybe_unused]] const char* Result = "local-face";
			if (Blocker == u32(-1))
			{
				// Probe along the retained constraint. Rotation can move the
				// historical chord off the original triangle after impact.
				Fvector Entry;
				Entry.mad(Box.Center, Normal, -neg_tri.dist);
				const auto Cast = [&](const Fvector& Start, const Fvector& Direction, float Range, PenetrationRecovery::Crossing* Hits, int Expected)
				{
					return PenetrationRecovery::SolidHits(ObjectSpace, data->neg_tri, Start, Direction, Range, Hits, Expected);
				};
				Result = PenetrationRecovery::CheckExit(Cast, Entry, Box.Center, Normal, data->neg_tri.tris_id, ShapeRadius, Release, nullptr, &Box);
			}
#ifdef DEBUG_DRAW
			if (TraceRecovery)
			{
				Event.Tether = true;
				Event.Blocker = Blocker;
				Event.Blocked = Blocker != u32(-1);
				Event.TetherCheck = Result;
				Event.Reason = Release ? "release-box" : "projection-inside";
			}
#endif
		}
		if (Recovery && b_neg_dist && !no_last_pos && !neg_tri_contains_point && PenetrationRecovery::Stalled(*data, p))
		{
			const float StartDistance = dDOT(last_pos, neg_tri.norm) - neg_tri.pos;
			bool CrossesFace = false;
			if (StartDistance >= 0.f)
			{
				dVector3 Crossing;
				PlanePoint(neg_tri, last_pos, p, StartDistance, Crossing);
				CrossesFace = TriContainPoint(neg_vertices[0], neg_vertices[1], neg_vertices[2], neg_tri.norm, neg_tri.side0, neg_tri.side1, Crossing);
			}
			u32* Blocker = nullptr;
#ifdef DEBUG_DRAW
			Blocker = TraceRecovery ? &Event.Blocker : nullptr;
#endif
			Release = !CrossesFace && !PenetrationRecovery::HasBlockingFace(*data, p, AABB, Blocker);
#ifdef DEBUG_DRAW
			Event.Crosses = CrossesFace;
			Event.Stall = data->RecoveryStall;
			Event.Blocked = CrossesFace ? -1 : int(!Release);
			Event.Reason = CrossesFace ? "crosses-face" : Release ? "release-clear" : "blocking-face";
#endif
			// A clear local query alone cannot rule out a wall between the two
			// centres. Reconsider a local blocker only after a longer stall.
			if (!CrossesFace && (Release || data->RecoveryStall >= PenetrationRecovery::StallDelay) && std::abs(neg_tri.norm[1]) < PenetrationRecovery::MinGroundUp &&
				PenetrationRecovery::DynamicBox(o1, *data) && inl_ph_world().Processing())
			{
				const bool ProbeStep = data->RecoveryStep % PenetrationRecovery::ProbePeriod == 0;
				u32 Obstacle = u32(-1);
				const auto ClearPath = [&](const Fvector& Start, const Fvector& Direction, float Range, u32& Hit)
				{
					return PenetrationRecovery::SolidHits(ObjectSpace, data->neg_tri, Start, Direction, Range, nullptr, 0, &Hit);
				};
				Release = ProbeStep && PenetrationRecovery::ClearBoxTrajectory(*data, PenetrationRecovery::ReadBox(o1, cast_fv(p)),
					AABB, neg_tri, verts, Obstacle, ClearPath);
#ifdef DEBUG_DRAW
				if (TraceRecovery)
				{
					Event.Tether = ProbeStep;
					if (ProbeStep)
					{
						Event.Blocker = Obstacle;
						Event.Blocked = int(!Release);
						Event.TetherCheck = Release ? "box-path-clear" : "box-path-blocked";
					}
					Event.Reason = !ProbeStep ? "waiting" : Release ? "release-box-trajectory" : "blocking-face";
				}
#endif
			}
			const auto CrossOnly = [&](const Fvector& Start, const Fvector& Direction, float Range, size_t Face)
			{
				PenetrationRecovery::Crossing Hit;
				return PenetrationRecovery::SolidHits(ObjectSpace, data->neg_tri, Start, Direction, Range, &Hit, 1) && Hit.Id == Face;
			};
			if (CrossesFace && inl_ph_world().Processing() && TransferBoxSupport(o1, *data, neg_tri, CrossOnly))
			{
				neg_tri_contains_point = true;
#ifdef DEBUG_DRAW
				if (TraceRecovery)
				{
					Event.Reason = "box-transfer";
				}
#endif
			}
			// A short return needs a longer stall and clearance for the actual
			// oriented cylinder. Never infer a release from a timeout alone.
			const float Distance = cast_fv(last_pos).distance_to(cast_fv(p));
			const bool Nearby = dGeomGetClass(o1) == dCylinderClassUser && PenetrationRecovery::NearReturn(Distance, ShapeRadius, data->RecoveryStall);
			if (CrossesFace && !neg_tri_contains_point && !*pushing_b_neg && std::abs(neg_tri.norm[1]) < PenetrationRecovery::MinGroundUp &&
				(Nearby || Distance > PenetrationRecovery::DistantReturn(ShapeRadius)))
			{
				const bool SolidProbe = data->ph_object && data->ph_object->CastType() != CPHObject::tpCharacter &&
					data->ph_object->CastType() != CPHObject::tpStaticShell;
				const bool ProbeStep = data->RecoveryStep % PenetrationRecovery::ProbePeriod == 0;
				const bool SheetProbe = ProbeStep && Distance <= PenetrationRecovery::MaxPath && RecoverCylinder;
#ifdef DEBUG_DRAW
				Event.Tether = SolidProbe || SheetProbe;
				Event.NearTether = Nearby && Event.Tether;
#endif
				if (ProbeStep && (SolidProbe || SheetProbe))
				{
					PenetrationRecovery::CylinderProbe Probe{};
					if (Nearby)
					{
						Probe = PenetrationRecovery::ReadCylinder(o1);
					}
					const bool SavedOverlap = Nearby ? !Probe.Separated(cast_fv(p), verts, cast_fv(neg_tri.norm)) :
						__aabb_tri(TriPoint(p), TriPoint(AABB.x, AABB.y, AABB.z), reinterpret_cast<const TriPoint*>(verts));
					const bool Local = SavedOverlap || PenetrationRecovery::HasBlockingFace(*data, p, AABB, Blocker, Nearby ? &Probe : nullptr);
					[[maybe_unused]] const char* Result = "local-face";
					bool Sheet = false;
					bool Blocked = Local;
					if (!Local)
					{
						const auto Cast = [&](const Fvector& Start, const Fvector& Direction, float Range, PenetrationRecovery::Crossing* Hits, int Expected)
						{
							if (!PenetrationRecovery::SolidHits(ObjectSpace, data->neg_tri, Start, Direction, Range, Hits, Expected))
							{
								return false;
							}
							if (Expected == 2 && SheetProbe)
							{
								Sheet = PenetrationRecovery::PairedSheet(data->neg_tri, Hits);
							}
							// Unregistered elements only qualify for verified double-sided
							// sheets. Keep the existing narrow-solid policy unchanged.
							return SolidProbe && !Sheet;
						};
						Result = PenetrationRecovery::CheckExit(Cast, cast_fv(last_pos), cast_fv(p), cast_fv(neg_tri.norm), data->neg_tri.tris_id, ShapeRadius, Release, Nearby ? &Probe : nullptr);
						if (Sheet)
						{
							const PenetrationRecovery::ReturnBounds Bounds(cast_fv(p), cast_fv(neg_tri.norm), neg_tri.dist, ShapeRadius);
							Blocked = !PenetrationRecovery::ClearSheetReturn(ObjectSpace, Bounds, Blocker);
							Release = !Blocked;
							Result = Blocked ? "sheet-blocked" : "sheet-clear";
						}
					}
#ifdef DEBUG_DRAW
					Event.Blocked = Blocked;
					if (SavedOverlap)
					{
						Event.Blocker = Event.Saved;
					}
					Event.ExitGap = Probe.ExitGap;
					Event.TetherCheck = Result;
					if (Release)
					{
						Event.Reason = Sheet ? "release-sheet" : Nearby ? "release-near-tether" : "release-tether";
					}
#endif
				}
			}
		}
#ifdef DEBUG_DRAW
		if (TraceRecovery)
		{
			// A support transfer resets the timer before this event is emitted.
			Event.Stall = std::max(Event.Stall, data->RecoveryStall);
			if (!no_last_pos)
			{
				Event.Last = cast_fv(last_pos);
				Event.Distance = Event.Last.distance_to(cast_fv(p));
			}
		}
#endif
		// A saved plane from an initial overlap has no swept entry point.
		// Once outside its finite footprint, rebuild contacts in this pass.
		if (ContactValidity::LostPlane(no_last_pos, neg_tri_contains_point))
		{
			*pushing_neg = false;
			spushing_neg = false;
			neg_tri_contains_point = true;
#ifdef DEBUG_DRAW
			Event.Reason = "release-no-history";
#endif
		}
		else if (Release)
		{
			// Rebase the trace before testing current triangles. A sweep from
			// the frozen position would immediately recreate the stale contact.
			*pushing_neg = false;
			spushing_neg = false;
			neg_tri_contains_point = true;
			dVectorSet(last_pos, p);
		}
		else if (b_neg_dist || (!neg_tri_contains_point && !no_last_pos))
		{
			dReal sidePr = primitive.Proj(o1, neg_tri.norm);
			neg_tri.depth = sidePr - neg_tri.dist;
			neg_depth = neg_tri.depth;
			intersect = true;
		}
		else
		{
			*pushing_neg = false;
		}

#ifdef DEBUG
		if (debug_output().ph_dbg_draw_mask().test(phDbgDrawSavedTries))
			debug_output().DBG_DrawTri(neg_tri.T, color_xrgb(255, 0, 0));
#endif
	}

	if (*pushing_b_neg)
	{
		Fvector SecondaryVerts[3];
		data->b_neg_tri.GetVerts(SecondaryVerts);
		CalculateTri(data->b_neg_tri, p, b_neg_tri, reinterpret_cast<const TriPoint*>(SecondaryVerts));
		if (b_neg_tri.dist < 0.f && (!Recovery || __aabb_tri(TriPoint(p), TriPoint(AABB.x, AABB.y, AABB.z), reinterpret_cast<const TriPoint*>(SecondaryVerts))))
		{
			dReal sidePr = primitive.Proj(o1, b_neg_tri.norm);
			b_neg_tri.depth = sidePr - b_neg_tri.dist;
			b_neg_depth = b_neg_tri.depth;
		}
		else
		{
			*pushing_b_neg = false;
		}

#ifdef DEBUG
		if (debug_output().ph_dbg_draw_mask().test(phDbgDrawSavedTries))
			debug_output().DBG_DrawTri(b_neg_tri.T, color_xrgb(0, 0, 255));
#endif
	}

	bool b_pushing = *pushing_neg; //||*pushing_b_neg;
	// Snapshot once for this primitive. Geometry queries and penetration history
	// are independent of the mode. Never carry feature flags across a toggle.
	if (Enabled || CollisionFixes != Enabled)
	{
		gl_cl_tries_state.clear();
	}
	CollisionFixes = Enabled;
	ResetContactQuery();
	gl_cl_tries_state.resize(data->cashed_tries.size(), Flags8().assign(0));

	size_t PatchBudget = SeamScanLimit; // Independent budget, same bound on candidate indices.
	const float RadiusSquared = ShapeRadius * ShapeRadius;
	B=data->cashed_tries.begin();E=data->cashed_tries.end();
	bool gb_pased = false;
	for (I=B; I!=E; ++I)
	{
#ifdef DEBUG
		debug_output().dbg_saved_tries_for_active_objects()++;
#endif
		Fvector vertices[3];
		I->GetVerts(vertices);
		if (!aabb_tri_aabb(TriPoint(p), TriPoint((float*)&AABB), (TriPoint*)&vertices))
		{
			continue;
		}
#ifdef DEBUG
		if (debug_output().ph_dbg_draw_mask().test(phDBgDrawIntersectedTries))
			debug_output().DBG_DrawTri(*I, color_xrgb(0, 255, 0));
		debug_output().dbg_tries_num()++;
#endif
		Triangle tri;
		CalculateTri(*I, p, tri, reinterpret_cast<const TriPoint*>(vertices));
		if (tri.dist < 0.f)
		{
#ifdef DEBUG
			if (debug_output().ph_dbg_draw_mask().test(phDBgDrawNegativeTries))
				debug_output().DBG_DrawTri(*I, color_xrgb(0, 0, 255));
#endif
			// Missing history is an initial overlap, never a point at infinity.
			const float last_pos_dist = no_last_pos ? 0.f : dDOT(last_pos, tri.norm) - tri.pos;
			if ((last_pos_dist >= 0.f || b_pushing) && __aabb_tri(TriPoint(p), TriPoint((float*)&AABB), (TriPoint*)&vertices))
				{
#ifdef DEBUG
					if (debug_output().ph_dbg_draw_mask().test(phDBgDrawTriesChangesSign))
						debug_output().DBG_DrawTri(*I, color_xrgb(0, 255, 0));
#endif
					SGameMtl* material = GMLibrary().GetMaterialByIdx(I->GetTri().material);
					VERIFY(material);
					bool b_passable = !!material->Flags.test(SGameMtl::flPassable);
					bool contain_pos = TriContainPoint(
						(dReal*)&vertices[0],
						(dReal*)&vertices[1],
						(dReal*)&vertices[2],
						tri.norm,
						tri.side0,
						tri.side1,
						p);
					bool b_pased = false;
					if (!b_pushing && !gb_pased)
					{
						if (!no_last_pos && !b_passable)
						{
#ifdef DEBUG
							if (debug_output().ph_dbg_draw_mask().test(phDbgDrawTriTrace))
								debug_output().DBG_DrawLine(cast_fv(last_pos), cast_fv(p), color_xrgb(255, 0, 255));
#endif
							dVector3 tri_point;
							PlanePoint(tri, last_pos, p, last_pos_dist, tri_point);
#ifdef DEBUG
							if (debug_output().ph_dbg_draw_mask().test(phDbgDrawTriPoint))
								debug_output().DBG_DrawPoint(cast_fv(tri_point), 0.01f, color_xrgb(255, 0, 255));
#endif
							bool was_intersect = intersect;
							intersect = intersect || TriContainPoint(
								            (dReal*)&vertices[0],
								            (dReal*)&vertices[1],
								            (dReal*)&vertices[2],
								            tri.norm,
								            tri.side0,
								            tri.side1,
								            tri_point);
							b_pased = intersect && !was_intersect;
							gb_pased = b_pased || gb_pased;
#ifdef	DEBUG
							if (b_pased && debug_output().ph_dbg_draw_mask().test(phDbgDrawTriPoint))
							{
								dVectorSet(last_pos, tri_point);
								debug_output().DBG_OpenCashedDraw();
								debug_output().DBG_DrawPoint(cast_fv(tri_point), 0.01f, color_xrgb(255, 0, 255));
								debug_output().DBG_ClosedCashedDraw(1000000);
							}
#endif
						}
						else
						{
							if (contain_pos && primitive.Proj(o1, tri.norm) > -tri.dist)
								intersect = true;
						}
					}
					else
					{
						intersect = true;
					}

					if (!b_passable && (b_pased ||
					                    contain_pos && no_last_pos)
					)
					{
						dReal sidePr = primitive.Proj(o1, tri.norm);
						tri.depth = sidePr - tri.dist;
						if (neg_depth > tri.depth && (!(*pushing_neg || spushing_neg) || dDOT(neg_tri.norm, tri.norm) > -M_SQRT1_2) && (!(*pushing_b_neg || spushing_b_neg) || dDOT(b_neg_tri.norm, tri.norm) > -M_SQRT1_2)) //exclude switching on opposite side &&(!*pushing_b_neg||dDOT(b_neg_tri->norm,tri.norm)>-M_SQRT1_2)
						{
							neg_depth = tri.depth;
							neg_tri = tri;
							data->neg_tri = tri.T;
						}
					}

					if (!b_pased && b_passable)
					{
						++b_count;
						dReal sidePr = primitive.Proj(o1, tri.norm);
						tri.depth = sidePr - tri.dist;
						if (b_neg_depth > tri.depth && (!(*pushing_b_neg || spushing_b_neg) || dDOT(b_neg_tri.norm, tri.norm) > -M_SQRT1_2) && ((!*pushing_neg || !spushing_neg) || dDOT(neg_tri.norm, tri.norm) > -M_SQRT1_2))
						{
							//exclude switching on opposite side &&(!*pushing_neg||dDOT(neg_tri->norm,tri.norm)>-M_SQRT1_2)
							b_neg_depth = tri.depth;
							b_neg_tri = tri;
							data->b_neg_tri = tri.T;
						}
					}
				}
		}
		else
		{
#ifdef DEBUG
			if (debug_output().ph_dbg_draw_mask().test(phDBgDrawPositiveTries))
				debug_output().DBG_DrawTri(*I, color_xrgb(255, 0, 0));
#endif
			if (ret > flags - 10)
				continue;
			if (!b_pushing && (!intersect || no_last_pos))
			{
				ret += CollidePositive(primitive, tri, vertices, o1, o2, CONTACT(contact, ret * skip), skip, RadiusSquared, PatchBudget);
			}
			if (no_last_pos)
				pos_tries.push_back(tri);
		}
	}

	if (!PendingFeatures.empty())
	{
		ret = dGeomGetClass(o1) == dSphereClass ? FinishSphereFeatures(o1, o2, contact, skip, ret, flags - 9) :
			FinishCylinderFeatures(o1, o2, contact, skip, ret, flags - 9);
	}
	typename xr_vector<Triangle>::iterator i;

	if (intersect)
	{
		if (neg_depth < dInfinity)
		{
			bool include = true;
			if (no_last_pos && !pos_tries.empty())
			{
				Fvector Verts[3];
				for (i = pos_tries.begin(); pos_tries.end() != i; ++i)
				{
					VERIFY(i->T.Valid());
					i->T.GetVerts(Verts);
					if (TriContainPoint(
						(dReal*)&Verts[0],
						(dReal*)&Verts[1],
						(dReal*)&Verts[2],
						i->norm,
						i->side0,
						i->side1,
						p))
					{
						if (negative_tri_set_ignored_by_positive_tri(neg_tri, *i))
						{
							include = false;
							break;
						}
					}
				}
			}

			if (include)
			{
				VERIFY(neg_tri.T.Valid()&&neg_tri.dist!=-dInfinity);
				if (neg_tri_contains_point)
				{
					int bret = primitive.CollidePlain(
						neg_tri.side0,
						neg_tri.side1,
						neg_tri.norm,
						neg_tri.T,
						neg_tri.dist,
						o1,
						o2,
						flags,
						CONTACT(contact, 0),
						skip);
#ifdef DEBUG_DRAW
					ContactOrigin::Record(contact, bret, "negative", cast_fv(neg_tri.norm), Recovery, TraceRecovery ? u32(neg_tri.T.tris_id) : u32(-1));
#endif
					*pushing_neg = !!bret;
					if (*pushing_neg)
						ret = bret;
				}
				else
				{
					const bool CylinderReturn = RecoverCylinder && !*pushing_b_neg && neg_tri.dist < 0.f &&
						std::abs(neg_tri.norm[1]) < PenetrationRecovery::MinGroundUp;
					const int Count = SetBackTrajectoryCnt(p, last_pos, neg_tri, o1, o2, CONTACT(contact, 0), CylinderReturn);
					if (!Count)
					{
						*pushing_neg = false;
					}
					else
					{
						ret = Count;
					}
#ifdef DEBUG_DRAW
					ContactOrigin::Record(contact, Count, "trajectory", cast_fv(neg_tri.norm), Recovery, TraceRecovery ? u32(neg_tri.T.tris_id) : u32(-1));
					if (TraceRecovery && Count)
					{
						Event.Trajectory = true;
						Event.Last = cast_fv(last_pos);
						Event.Distance = Event.Last.distance_to(cast_fv(p));
					}
#endif
				}
			}
		}
	}

	if (b_neg_depth < dInfinity)
	{
		bool include = true;
		if (no_last_pos)
			for (i = pos_tries.begin(); pos_tries.end() != i; ++i)
			{
				VERIFY(b_neg_tri.T.Valid()&&b_neg_tri.dist!=-dInfinity);
				if (
					negative_tri_set_ignored_by_positive_tri(b_neg_tri, *i)

				)
				{
					include = false;
					break;
				}
			};

		if (include)
		{
			VERIFY(b_neg_tri.T.Valid());
			int bret = 0;
			if (ret < flags - 10)
				bret = primitive.CollidePlain(
					b_neg_tri.side0,
					b_neg_tri.side1,
					b_neg_tri.norm,
					b_neg_tri.T,
					b_neg_tri.dist,
					o1,
					o2,
					flags,
					CONTACT(contact, *pushing_neg ? ret * skip : 0),
					skip);
#ifdef DEBUG_DRAW
			ContactOrigin::Record(CONTACT(contact, *pushing_neg ? ret * skip : 0), bret, "negative-back", cast_fv(b_neg_tri.norm), Recovery, TraceRecovery ? u32(b_neg_tri.T.tris_id) : u32(-1));
#endif
			*pushing_b_neg = !!bret;
			if (*pushing_neg)
				ret += bret;
			else
				if (*pushing_b_neg)
					ret = bret;
		}
	}
#ifdef DEBUG_DRAW
	// Log the query even when releasing the saved face leaves no solver contact.
	if (TraceRecovery && (Recovery || *pushing_neg || *pushing_b_neg || Event.Trajectory))
	{
		Event.Key = reinterpret_cast<uintptr_t>(data);
		Event.Bone = data->bone_id;
		Event.Retained = *pushing_neg;
		Event.Back = *pushing_b_neg;
		Event.Triangle = *pushing_neg ? u32(data->neg_tri.tris_id) : *pushing_b_neg ? u32(data->b_neg_tri.tris_id) : u32(-1);
		ContactOrigin::Recovery(data->ph_ref_object, Event);
	}
#endif
	if (!*pushing_neg) //no_last_pos|| && !*pushing_b_neg
		dVectorSet(last_pos, p);
	return ret;
}
