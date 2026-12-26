#pragma once
#include "dTriCollideK.h"
#include "dTriColliderCommon.h"
#include "dTriColliderMath.h"
#include "__aabb_tri.h"
#include "../../MathUtils.h"
#include "../../console_vars.h"
#include "../PHWorld.h"
#include "../ContactOrigin.h"
#include "../dcylinder/dCylinder.h"
#include "../../../xrCore/Collision/xr_area.h"
#include "../../../xrEngine/GameMtlLib.h"
#ifdef DEBUG
#include "../../debug_output.h"
#endif
#include "../../../xrCore/Collision/xrCDB.h"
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

	return (common0 && common1 && common2) ||
	       !common0 && !(dDOT(neg_tri.norm, (dReal*)&PosVertsArr[0]) > neg_tri.pos) ||
	       !common1 && !(dDOT(neg_tri.norm, (dReal*)&PosVertsArr[1]) > neg_tri.pos) ||
	       !common2 && !(dDOT(neg_tri.norm, (dReal*)&PosVertsArr[2]) > neg_tri.pos);
}

namespace PenetrationRecovery
{
	// Count simulated time once per step, even if the same shape is queried twice.
	inline bool Stalled(dxGeomUserData& Data, const dReal* Position)
	{
		const u64 Step = inl_ph_world().StepsNum();
		if (Step != Data.RecoveryStep)
		{
			const float Distance = cast_fv(Position).distance_to(cast_fv(Data.last_pos));
			if (!Data.RecoveryStep || Step - Data.RecoveryStep != 1 || Distance + 0.005f < Data.RecoveryDistance)
			{
				Data.RecoveryDistance = Distance;
				Data.RecoveryStall = 0.f;
			}
			else
			{
				Data.RecoveryStall += fixed_step;
			}
			Data.RecoveryStep = Step;
		}
		return Data.RecoveryStall >= 0.5f;
	}

	inline bool HasBlockingFace(dxGeomUserData& Data, const dReal* Position, const Fvector& Bounds)
	{
		// A centre behind the plane of a neighbouring solid face may still be
		// under the terrain. Never release it on the timeout alone.
		for (auto& Candidate : Data.cashed_tries)
		{
			Fvector Vertices[3];
			Candidate.GetVerts(Vertices);
			if (!__aabb_tri(TriPoint(Position), TriPoint(Bounds.x, Bounds.y, Bounds.z), reinterpret_cast<const TriPoint*>(Vertices)))
			{
				continue;
			}
			Triangle Face;
			CalculateTri(Candidate, Position, Face);
			if (Face.dist < 0.f && !GMLibrary().GetMaterialByIdx(Candidate.GetTri().material)->Flags.test(SGameMtl::flPassable))
			{
				return true;
			}
		}
		return false;
	}
}

IC int SetBackTrajectoryCnt(const dReal* p, const dReal* last_pos, Triangle& neg_tri, dxGeom* o1, dxGeom* o2, dContactGeom* Contacts, bool Recovery)
{
	Contacts->g1 = const_cast<dxGeom*>(o2);
	Contacts->g2 = const_cast<dxGeom*>(o1);
	Contacts->normal[0] = -(last_pos[0] - p[0]);
	Contacts->normal[1] = -(last_pos[1] - p[1]);
	Contacts->normal[2] = -(last_pos[2] - p[2]);

	dReal sq_mag = dDOT(Contacts->normal, Contacts->normal);
	if (sq_mag < EPS_S)
	{
		Contacts->normal[0] = 0;
		Contacts->normal[1] = -1;
		Contacts->normal[2] = 0;
		Contacts->depth = 0.f;
	}
	else
	{
		Contacts->depth = dSqrt(sq_mag); //neg_tri.depth;//
		dReal r_mag = 1.f / Contacts->depth;
		Contacts->normal[0] *= r_mag;
		Contacts->normal[1] *= r_mag;
		Contacts->normal[2] *= r_mag;
		if (Recovery)
		{
			// Normalize using the full distance first. ERP <= 1 bounds the
			// requested correction speed without clipping physical impacts.
			constexpr float MaxReturnSpeed = 6.f;
			Contacts->depth = std::min(Contacts->depth, MaxReturnSpeed * fixed_step);
		}
	}

	Contacts->pos[0] = p[0];
	Contacts->pos[1] = p[1];
	Contacts->pos[2] = p[2];

	SURFACE(Contacts, 0)->mode = neg_tri.T.GetTri().material;

	if (dGeomGetUserData(o1)->callback)
	{
		PHCallContactCallback(dGeomGetUserData(o1)->callback, neg_tri.T, Contacts);
	}
	return 1;
}

template <class T>
int dcTriListCollider::CollidePositive(T& Primitive, Triangle& Face, Fvector (&Vertices)[3], dxGeom* Shape, dxGeom* Mesh,
	dContactGeom* Contacts, int Stride, float RadiusSquared, size_t& Budget)
{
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
				if (dGeomGetClass(Shape) == dCylinderClassUser)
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
	bool no_last_pos = last_pos[0] == -dInfinity;
	const dReal* p = dGeomGetPosition(o1);

	Fbox last_box;
	last_box.setb(data->last_aabb_pos, data->last_aabb_size);
	Fbox box;
	box.setb(cast_fv(p), AABB);

	//VERIFY( g_pGameLevel );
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
	Triangle neg_tri; //=&(data->neg_tri);
	Triangle b_neg_tri; //=&(data->b_neg_tri);
	bool neg_tri_contains_point = true;
	const bool Recovery = (*pushing_neg || *pushing_b_neg) && ph_console::PenetrationRecoveryEnabled();
	if (!Recovery || !*pushing_neg || no_last_pos)
	{
		data->RecoveryStep = 0;
		data->RecoveryStall = 0.f;
	}
	if (*pushing_neg)
	{
		CalculateTri(data->neg_tri, p, neg_tri);
		Fvector verts[3];
		data->neg_tri.GetVerts(verts);
		const dReal* neg_vertices[3] = {cast_fp(verts[0]), cast_fp(verts[1]), cast_fp(verts[2])};
		neg_tri_contains_point = TriContainPoint(neg_vertices[0],
		                                         neg_vertices[1],
		                                         neg_vertices[2],
		                                         neg_tri.norm,
		                                         neg_tri.side0,
		                                         neg_tri.side1,
		                                         p);
		bool b_neg_dist = neg_tri.dist < 0.f;
		bool Release = Recovery && !b_neg_dist && !neg_tri_contains_point;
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
			Release = !CrossesFace && !PenetrationRecovery::HasBlockingFace(*data, p, AABB);
		}
		if (Release)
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
		CalculateTri(data->b_neg_tri, p, b_neg_tri);
		Fvector SecondaryVerts[3];
		if (Recovery)
		{
			data->b_neg_tri.GetVerts(SecondaryVerts);
		}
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
	const bool Enabled = ph_console::CollisionFixesEnabled();
	if (Enabled || CollisionFixes != Enabled)
	{
		gl_cl_tries_state.clear();
	}
	CollisionFixes = Enabled;
	ResetContactQuery();
	gl_cl_tries_state.resize(data->cashed_tries.size(), Flags8().assign(0));

	size_t PatchBudget = CylinderScanLimit; // Independent budget, same bound on candidate indices.
	float RadiusSquared = 0.f;
	if (CollisionFixes)
	{
		const int Shape = dGeomGetClass(o1);
		float Radius;
		if (Shape == dSphereClass)
		{
			Radius = dGeomSphereGetRadius(o1);
		}
		else if (Shape == dBoxClass)
		{
			dVector3 Sides;
			dGeomBoxGetLengths(o1, Sides);
			Radius = 0.5f * _sqrt(dDOT(Sides, Sides));
		}
		else
		{
			float Length;
			dGeomCylinderGetParams(o1, &Radius, &Length);
			Radius = _sqrt(Radius * Radius + 0.25f * Length * Length);
		}
		Radius += 0.0005f;
		RadiusSquared = Radius * Radius;
	}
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
		CalculateTri(*I, p, tri);
		if (tri.dist < 0.f)
		{
#ifdef DEBUG
			if (debug_output().ph_dbg_draw_mask().test(phDBgDrawNegativeTries))
				debug_output().DBG_DrawTri(*I, color_xrgb(0, 0, 255));
#endif
			float last_pos_dist = dDOT(last_pos, tri.norm) - tri.pos;
#ifdef _M_X64
			bool test_nan = isnan(last_pos_dist);
#else
			const bool test_nan = false;
#endif
			if ((!(last_pos_dist < 0.f)) || b_pushing || test_nan)
				if (__aabb_tri(TriPoint(p), TriPoint((float*)&AABB), (TriPoint*)&vertices))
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
							//ret=0;
							//if(intersect)*pushing_neg=true;
						}
					}

					if (!b_pased && b_passable)
					{
						//!contain_pos&&
						++b_count;
						dReal sidePr = primitive.Proj(o1, tri.norm);
						tri.depth = sidePr - tri.dist;
						if (b_neg_depth > tri.depth && (!(*pushing_b_neg || spushing_b_neg) || dDOT(b_neg_tri.norm, tri.norm) > -M_SQRT1_2) && ((!*pushing_neg || !spushing_neg) || dDOT(neg_tri.norm, tri.norm) > -M_SQRT1_2))
						{
							//exclude switching on opposite side &&(!*pushing_neg||dDOT(neg_tri->norm,tri.norm)>-M_SQRT1_2)
							b_neg_depth = tri.depth;
							b_neg_tri = tri;
							data->b_neg_tri = tri.T;
							//ret=0;
							//if(intersect)*pushing_b_neg=true;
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
		ret = FinishCylinderFeatures(o1, o2, contact, skip, ret, flags - 9);
	}
	//if(intersect) ret=0;
	typename xr_vector<Triangle>::iterator i;

	if (intersect)
	{
		if (neg_depth < dInfinity)
		{
			bool include = true;
			if (no_last_pos)
			{
				Fvector Verts[3];
				for (i = pos_tries.begin(); pos_tries.end() != i; ++i)
				{
					VERIFY(neg_tri.T.Valid());
					neg_tri.T.GetVerts(Verts);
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
				//const dReal* neg_vertices[3]={cast_fp(V_array[neg_tri.T->verts[0]]),cast_fp(V_array[neg_tri.T->verts[1]]),cast_fp(V_array[neg_tri.T->verts[2]])};
				//neg_tri_contains_point = TriContainPoint(neg_vertices[0],neg_vertices[1],neg_vertices[2],	neg_tri.norm,neg_tri.side0,
				//neg_tri.side1,p);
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
					ContactOrigin::Record(contact, bret, "negative", cast_fv(neg_tri.norm), Recovery);
#endif
					*pushing_neg = !!bret;
					if (*pushing_neg)
						ret = bret;
				}
				else
				{
					ret = SetBackTrajectoryCnt(p, last_pos, neg_tri, o1, o2, CONTACT(contact, 0), Recovery);
#ifdef DEBUG_DRAW
					ContactOrigin::Record(contact, ret, "trajectory", cast_fv(neg_tri.norm), Recovery);
#endif
				}
			}
		}


		//for(i=pos_tries.begin();pos_tries.end() != i;++i){
		//	CDB::TRI* T=i->T;
		//	ret+=dTriPrimitive(
		//		(const dReal*)&V_array[T->verts[0]],
		//		(const dReal*)&V_array[T->verts[1]],
		//		(const dReal*)&V_array[T->verts[2]],
		//		T,
		//		o1,
		//		o2,
		//		3,
		//		CONTACT(contact, ret * skip),   skip);

		//}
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
			ContactOrigin::Record(CONTACT(contact, *pushing_neg ? ret * skip : 0), bret, "negative-back", cast_fv(b_neg_tri.norm), Recovery);
#endif
			*pushing_b_neg = !!bret;
			if (*pushing_neg)
				ret += bret;
			else
				if (*pushing_b_neg)
					ret = bret;
		}
	}
	if (!*pushing_neg) //no_last_pos|| && !*pushing_b_neg
		dVectorSet(last_pos, p);
	return ret;
}
