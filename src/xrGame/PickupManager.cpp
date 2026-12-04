#include "StdAfx.h"
#include "PickupManager.h"
#include "Actor.h"
#include "Level.h"
#include "inventory_item.h"
#include "../xrEngine/GameMtlLib.h"
#include "../xrEngine/CameraBase.h"
#include "../xrEngine/FontManager.h"
#include "DestroyablePhysicsObject.h"

CPickUpManager::CPickUpManager(CActor* NewOwner) :
	Owner(NewOwner)
{
	PickupMode = false;
	PickupInfoRadius = 100;
}

void CPickUpManager::RenderInfo()
{
	Owner->feel_touch_update(Owner->CamPivot, PickupInfoRadius);

	for (CObject* Object : Owner->feel_touch)
	{
		CInventoryItem* Item = Object->cast_inventory_item();
		if (Item && Object->getVisible() && Item->CanTake() && Item->Useful())
		{
			PickupInfoDraw(*Item);
		}
	}
}

void CPickUpManager::PickupInfoDraw(CInventoryItem& Item)
{
	CObject& Object = Item.object();
	Fvector4 Projected;
	Device.mFullTransform.transform(Projected, Object.Position());
	if (Projected.z < 0 || Projected.w < 0 || Projected.x < -1.f || Projected.x > 1.f || Projected.y < -1.f || Projected.y > 1.f)
	{
		return;
	}
	if (!HasPickupLineOfSight(Owner->CamPivot, GetPickupPoint(Owner->CamPivot, Object), &Object))
	{
		return;
	}

	float x = (1.f + Projected.x) / 2.f * (Device.TargetWidth);
	float y = (1.f - Projected.y) / 2.f * (Device.TargetHeight);

	CGameFont* font = g_FontManager->pFontSystem;
	font->SetAligment(CGameFont::alCenter);
	font->SetColor(color_rgba(221u, 221u, 221u, 255u));

	font->Out(x, y, Item.NameItem());
}

ICF void closest_point_on_bone_shape(const SBoneShape& shape, const Fvector& point, Fvector& result, Fvector& d)
{
	constexpr float bone_shape_shrink = 0.89f;
	switch (shape.type)
	{
		case SBoneShape::stSphere:
		{
			const Fsphere& S = shape.sphere;
			d.sub(point, S.P);
			float l = d.magnitude();
			float r = S.R * bone_shape_shrink;
			if (l > r)
			{
				result.mad(S.P, d.div(l), r);
			}
			else
			{
				result.set(point);
			}
		}
		break;

		case SBoneShape::stBox:
		{
			const Fobb& B = shape.box;
			d.sub(point, B.m_translate);
			float x = d.dotproduct(B.m_rotate.i);
			float y = d.dotproduct(B.m_rotate.j);
			float z = d.dotproduct(B.m_rotate.k);
			float hx = B.m_halfsize.x * bone_shape_shrink;
			float hy = B.m_halfsize.y * bone_shape_shrink;
			float hz = B.m_halfsize.z * bone_shape_shrink;
			clamp(x, -hx, hx);
			clamp(y, -hy, hy);
			clamp(z, -hz, hz);
			result.set(B.m_translate);
			result.mad(B.m_rotate.i, x);
			result.mad(B.m_rotate.j, y);
			result.mad(B.m_rotate.k, z);
		}
		break;

		case SBoneShape::stCylinder:
		{
			const Fcylinder& C = shape.cylinder;
			d.sub(point, C.m_center);
			float h = d.dotproduct(C.m_direction);
			Fvector radial = d;
			radial.mad(C.m_direction, -h);

			float hh = C.m_height * 0.5f * bone_shape_shrink;
			float r = C.m_radius * bone_shape_shrink;
			clamp(h, -hh, hh);

			float l = radial.magnitude();
			if (l > r)
			{
				radial.mul(r / l);
			}

			result.set(C.m_center);
			result.mad(C.m_direction, h);
			result.add(radial);
		}
		break;

		default:
			result.set(point);
			break;
	}
}

bool get_nearest_bone_position(IKinematics* pK, const Fvector& dest_pos, const Fvector& dest_dir, Fvector& target_pos, const Fmatrix& xform)
{
	bool found = false;
	Fmatrix inv_xform;
	inv_xform.invert(xform);
	Fvector ray_pos, ray_dir;
	inv_xform.transform_tiny(ray_pos, dest_pos);
	inv_xform.transform_dir(ray_dir, dest_dir);
	ray_dir.normalize_safe();

	float min_dist = 1000.f;
	Fvector t_pos, proj, d;
	for (auto& pair : *pK->LL_Bones())
	{
		CBoneData& bData = pK->LL_GetData(pair.second);
		CBoneInstance& BI = pK->LL_GetBoneInstance(pair.second);

		if (bData.shape.flags.test(SBoneShape::sfNoPickable) ||
			bData.shape.flags.test(SBoneShape::sfNoPhysics) || bData.shape.type == SBoneShape::stNone || !pK->LL_GetBoneVisible(pair.second))
		{
			continue;
		}

		Fmatrix inv_bone;
		inv_bone.invert(BI.mTransform);
		Fvector b_pos, b_dir;
		inv_bone.transform_tiny(b_pos, ray_pos);
		inv_bone.transform_dir(b_dir, ray_dir);
		b_dir.normalize_safe();

		closest_point_on_bone_shape(bData.shape, b_pos, t_pos, d);

		for (int it = 0; it < 4; it++)
		{
			d.sub(t_pos, b_pos);
			float t = d.dotproduct(b_dir);
			if (t < 0.f)
			{
				t = 0.f;
			}
			proj.mad(b_pos, b_dir, t);
			closest_point_on_bone_shape(bData.shape, proj, t_pos, d);
		}

		BI.mTransform.transform_tiny(t_pos);

		d.sub(t_pos, ray_pos);
		float t = d.dotproduct(ray_dir);
		if (t < 0.f)
		{
			t = 0.f;
		}
		proj.mad(ray_pos, ray_dir, t);
		float curr_dist = t_pos.distance_to_sqr(proj);
		if (curr_dist < min_dist)
		{
			min_dist = curr_dist;
			target_pos = t_pos;
			found = true;
		}
	}

	if (found)
	{
		xform.transform_tiny(target_pos);
	}

	return found;
}
Fvector CPickUpManager::GetPickupPoint(const Fvector& From, CObject& Item) const
{
	Fvector Point;
	IKinematics* Kinematics = PKinematics(Item.Visual());
	if (!Kinematics || !get_nearest_bone_position(Kinematics, From, Owner->cam_Active()->vDirection, Point, Item.XFORM()))
	{
		Item.Center(Point);
	}
	return Point;
}

bool CPickUpManager::HasPickupLineOfSight(const Fvector& From, const Fvector& To, const CObject* Item)
{
	Fvector Direction;
	const float Range = Direction.sub(To, From).magnitude();
	if (Range <= EPS_S)
	{
		return true;
	}
	Direction.div(Range);

	collide::ray_defs RD(From, Direction, Range, CDB::OPT_CULL, collide::rqtBoth);
	VERIFY(!fis_zero(RD.dir.square_magnitude()));
	struct SOverlaped
	{
		const CObject* item = nullptr;
		bool bOverlaped = false;
	} tmp_s{Item, false};
	Level().ObjectSpace.RayQuery(RQR, RD, [](collide::rq_result& result, void* params) -> bool
	{
		SOverlaped& tmp_s = *(SOverlaped*)params;

		if (result.O)
		{
			// Level-placed items may carry the SDK "Model\Obstacle" flag, so the target must be skipped first
			if (result.O == tmp_s.item)
			{
				return true;
			}

			if ((result.O->SpatialComponent->type & ESPATIAL_TYPE::OBSTACLE) != ESPATIAL_TYPE::NONE)
			{
				tmp_s.bOverlaped = true;
				return false;
			}

			CGameObject* GO = result.O->cast_game_object();
			if (GO == nullptr)
			{
				return true;
			}

			if (!GO->getVisible())
			{
				return true;
			}

			if (GO->cast_inventory_item())
			{
				return true;
			}

			CEntity* entity = GO->cast_entity();
			if (entity != nullptr && !entity->g_Alive())
			{
				return true;
			}

			CDestroyablePhysicsObject* dstobj = smart_cast<CDestroyablePhysicsObject*>(GO);
			if (dstobj != nullptr && dstobj->HasChildPart())
			{
				return true;
			}

			if (GO->spawn_ini() && GO->spawn_ini()->section_exist("story_object"))
			{
				return true;
			}

			tmp_s.bOverlaped = true;
			return false;
		}

		CDB::TRI& T = Level().ObjectSpace.GetStaticTris()[result.element];
		if (GMLib.GetMaterialByIdx(T.material)->Flags.is(SGameMtl::flPassable))
		{
			return true;
		}

		tmp_s.bOverlaped = true;
		return false;
	}, &tmp_s, nullptr, Owner);

	return !tmp_s.bOverlaped;
}
