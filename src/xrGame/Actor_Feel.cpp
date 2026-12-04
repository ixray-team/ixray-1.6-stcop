#include "StdAfx.h"
#include "Actor.h"
#include "Inventory.h"
#include "InventoryWeaponSlotLayout.h"
#include "AnomalyZone.h"
#include "ui/UIMainIngameWnd.h"
#include "UIGameCustom.h"
#include "Grenade.h"
#include "HUDManager.h"
#include "HUDTarget.h"
#include "../xrEngine/CameraBase.h"
#include "PickupManager.h"
#include "ai/monsters/ai_monster_utils.h"

bool g_b_COD_PickUpMode = true;

namespace
{
constexpr float PickupDistance = 2.2f;
constexpr float PickupHorizontalDistance = 2.0f;
}

bool CActor::IsInPickupReach(CObject& Target, const Fvector& PickupPoint, const Fvector& RayOrigin) const
{
	if (Target.cast_inventory_item())
	{
		return RayOrigin.distance_to_sqr(PickupPoint) < PickupDistance * PickupDistance &&
			Position().distance_to_xz_sqr(PickupPoint) <= PickupHorizontalDistance * PickupHorizontalDistance;
	}

	constexpr float ReachSquared = 6.0f;
	Fvector TorsoPosition = Position();
	TorsoPosition.y += ACTOR_HEIGHT * 0.5f;
	return TorsoPosition.distance_to_sqr(PickupPoint) < ReachSquared;
}

void CActor::feel_touch_new(CObject* O)
{

}

void CActor::feel_touch_delete(CObject* O)
{

}

bool CActor::feel_touch_contact(CObject* O)
{
	if (O == nullptr || O->getDestroy())
	{
		return false;
	}

	CGameObject* GO = O->cast_game_object();
	if (GO == nullptr)
	{
		return false;
	}

	CInventoryItem* item = GO->cast_inventory_item();
	CInventoryOwner* inventory_owner = GO->cast_inventory_owner();

	if (item != nullptr && item->Useful() && item->object().H_Parent() == nullptr)
	{
		return true;
	}

	if (inventory_owner != nullptr && inventory_owner != cast_inventory_owner())
	{
		return true;
	}

	return false;
}

bool CActor::feel_touch_on_contact(CObject* O)
{
	if (O == nullptr || O->getDestroy())
	{
		return false;
	}

	CGameObject* GO = O->cast_game_object();
	if (GO == nullptr)
	{
		return false;
	}

	CAnomalyZone* custom_zone = GO->cast_anomaly_zone();
	if (custom_zone == nullptr)
	{
		return true;
	}

	// Probe vertically from feet to torso center so low ground zones (e.g., campfires) hit while standing.
	constexpr float ProbeRadius = 0.1f;
	constexpr float ProbeStep = 0.15f;

	Fvector CenterPos;
	Center(CenterPos);

	Fsphere Sphere;
	Sphere.P = CenterPos;
	Sphere.R = ProbeRadius;

	if (custom_zone->inside(Sphere))
	{
		return true;
	}

	const Fvector& FeetPos = Position();
	const float SegmentLength = FeetPos.distance_to(CenterPos);
	if (SegmentLength > EPS_L)
	{
		for (float Distance = 0.0f; Distance < SegmentLength; Distance += ProbeStep)
		{
			Sphere.P.lerp(FeetPos, CenterPos, Distance / SegmentLength);
			if (custom_zone->inside(Sphere))
			{
				return true;
			}
		}
	}

	return false;
}

bool CActor::CanSelectPickupItem(CInventoryItem& Item) const
{
	CGameObject& Object = Item.object();
	return !Object.getDestroy() && Object.getVisible() && !Object.H_Parent() && !Object.cast_explosive_rocket() &&
		Item.CanTake() && Item.Useful() && !Level().m_feel_deny.is_object_denied(&Object);
}

void CActor::PickupModeUpdate(CInventoryItem* DirectItem, const SPickParam& Aim)
{
	if (Level().CurrentViewEntity() != this)
	{
		return;
	}

	CUIGameCustom* GameUI = g_dedicated_server ? nullptr : CurrentGameUI();
	CUIMainIngameWnd* MainWindow = GameUI ? GameUI->UIMainIngameWnd : nullptr;
	if (!g_Alive() || eacFreeLook == cam_active || input_external_handler_installed() ||
		(HudAnimator() && HudAnimator()->PdaAnimator() && HudAnimator()->PdaAnimator()->IsActive()))
	{
		if (MainWindow)
		{
			MainWindow->SetPickUpItem(nullptr);
		}
		return;
	}

	const bool SinglePlayer = IsGameTypeSingle();
	CInventoryItem* Item = SinglePlayer ? DirectItem : nullptr;
	if (g_b_COD_PickUpMode && !Item)
	{
		Item = FindAssistedPickupItem(Aim, SinglePlayer);
	}

	if (MainWindow)
	{
		MainWindow->SetPickUpItem(g_b_COD_PickUpMode ? Item : nullptr);
	}

	if (!pPickup->GetPickupMode())
	{
		return;
	}

	if (Item)
	{
		CGameObject* Object = &Item->object();
		const u16 ItemID = Object->ID();
		CUsableScriptObject* Usable = Object->cast_usable_script_object();
		if (Usable && (g_b_COD_PickUpMode ? (!m_pUsableObject || Usable == m_pUsableObject) : !Usable->nonscript_usable()))
		{
			Usable->use(this);
		}

		if (Level().Objects.net_Find(ItemID) == Object && !Object->getDestroy() && !Object->H_Parent())
		{
			Game().SendPickUpEvent(ID(), ItemID);
		}
		else if (MainWindow)
		{
			MainWindow->SetPickUpItem(nullptr);
		}
	}

	if (SinglePlayer)
	{
		pPickup->RenderInfo();
	}
}

CInventoryItem* CActor::FindAssistedPickupItem(const SPickParam& Aim, bool SkipAimedItem)
{
	const CCameraBase& Camera = *cam_Active();
	const Fvector& RayOrigin = Aim.RayOrigin;
	const Fvector& PickupOrigin = cam_active == eacFirstEye ? RayOrigin : CamPivot;
	const bool ClearAim = cam_active == eacFirstEye && Aim.UnobstructedFrom == this && !pPickup->GetPickupMode();
	Fmatrix Projection, View, Transform;
	View.build_camera_dir(RayOrigin, Device.vCameraDirection, Device.vCameraTop);
	Projection.build_projection(deg2rad(Camera.f_fov), Camera.f_aspect, Device.fViewportNear, PickupDistance);
	Transform.mul(Projection, View);
	CFrustum Frustum;
	Frustum.CreateFromMatrix(Transform, FRUSTUM_P_LRTB | FRUSTUM_P_FAR);

	g_SpatialSpace->q_frustum(ISpatialResult, 0, ESPATIAL_TYPE::ITEM, Frustum);

	float BestOffsetSquared = 1.0f;
	CInventoryItem* BestItem = nullptr;
	for (const ISpatialShared& Spatial : ISpatialResult)
	{
		CObject* Object = Spatial->dcast_CObject();
		const bool AimedItem = Object == Aim.RQ.O;
		CInventoryItem* Item = Object ? Object->cast_inventory_item() : nullptr;
		if (!Item || (AimedItem && SkipAimedItem) || !Object->Visual())
		{
			continue;
		}

		Fvector Center;
		Object->Center(Center);
		Fvector ToItem;
		ToItem.sub(Center, RayOrigin);
		const float Depth = ToItem.dotproduct(Device.vCameraDirection);
		if (Depth <= 0.0f)
		{
			continue;
		}

		ToItem.mad(Device.vCameraDirection, -Depth);
		const float OffsetSquared = ToItem.square_magnitude();
		if (OffsetSquared >= BestOffsetSquared || !CanSelectPickupItem(*Item))
		{
			continue;
		}

		const Fvector PickupPoint = AimedItem ? Aim.HitPosition : pPickup->GetPickupPoint(PickupOrigin, *Object);
		if (IsInPickupReach(*Object, PickupPoint, RayOrigin) &&
			((AimedItem && ClearAim) || pPickup->HasPickupLineOfSight(PickupOrigin, PickupPoint, Object)))
		{
			BestOffsetSquared = OffsetSquared;
			BestItem = Item;
		}
	}

	return BestItem;
}

void CActor::Check_for_AutoPickUp()
{
	if (!psActorFlags.test(AF_AUTO_PICKUP))
	{
		return;
	}

	if (IsGameTypeSingleCompatible())
	{
		return;
	}

	if (Level().CurrentControlEntity() != this)
	{
		return;
	}

	if (!g_Alive())
	{
		return;
	}

	Fvector bc;
	bc.add(Position(), m_AutoPickUp_AABB_Offset);
	Fbox APU_Box;
	APU_Box.set(Fvector().sub(bc, m_AutoPickUp_AABB), Fvector().add(bc, m_AutoPickUp_AABB));

	g_SpatialSpace->q_box(ISpatialResult, 0, ESPATIAL_TYPE::ITEM, bc, m_AutoPickUp_AABB);

	// Determine visibility for dynamic part of scene
	for (ISpatialShared& spatial : ISpatialResult)
	{
		ISpatial* spatial_ = spatial.get();
		CObject* O = spatial_->dcast_CObject();
		if (O == nullptr || O->getDestroy() || O->H_Parent() || Level().m_feel_deny.is_object_denied(O))
		{
			continue;
		}

		CGameObject* GO = O->cast_game_object();
		if (GO == nullptr || GO->cast_explosive_rocket())
		{
			continue;
		}

		CInventoryItem* pIItem = GO->cast_inventory_item();
		if (pIItem == nullptr || !pIItem->CanTake())
			continue;

		CMissile* pMissile = GO->cast_missile();
		if (pMissile != nullptr && !pMissile->Useful())
		{
			continue;
		}

		if (APU_Box.Pick(pIItem->object().Position(), pIItem->object().Position()))
		{
			if (GameID() & eGameIDDeathmatch || GameID() & eGameIDTeamDeathmatch)
			{
				if (IsSidearmOrPrimaryPhysicalSlot(pIItem->BaseSlot()))
				{
					if (inventory().ItemFromSlot(pIItem->BaseSlot()))
					{
						continue;
					}
				}
			}

			Game().SendPickUpEvent(ID(), pIItem->object().ID());
		}
	}
}

void CActor::feel_sound_new(CObject* who, int type, CSound_UserDataPtr user_data, const Fvector& Position, float power)
{
	if (who == this)
	{
		m_snd_noise = std::max(m_snd_noise, power);
	}
}

void CActor::Feel_Grenade_Update(float rad)
{
	if (!IsGameTypeSingle())
	{
		return;
	}

	// Find all nearest objects
	Fvector pos_actor;
	Center(pos_actor);

	// select only grenade
	g_SpatialSpace->q_sphere(q_nearest, 0, ESPATIAL_TYPE::COLLIDEABLE|ESPATIAL_TYPE::MISSILE, pos_actor, rad);
	for (ISpatialShared& SS : q_nearest)
	{
		ISpatial* S = SS.get();
		if (!S) continue;
		CObject* O = S->dcast_CObject();
		if (!O || O->getDestroy()) continue;

		CGrenade* grn = O->cast_grenade();
		if (grn == nullptr || grn->Initiator() == ID() || grn->Useful() || grn->IsExploding())
		{
			continue;
		}

		if (grn->time_from_begin_throw() < m_fFeelGrenadeTime)
		{
			continue;
		}

		HUD().AddGrenade_ForMark(grn);
	}

	HUD().Update_GrenadeView(pos_actor);
}

