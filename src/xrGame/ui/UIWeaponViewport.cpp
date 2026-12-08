#include "StdAfx.h"
#include "pch_script.h"
#include "UIWeaponViewport.h"

#include "../Level.h"
#include "../inventory_item.h"
#include "../../xrUI/UICursor.h"
#include "../../xrUI/ui_base.h"
#include "../../xrEngine/Render.h"
#include "../../xrEngine/vis_common.h"
#include "../../Include/xrRender/Kinematics.h"
#include "../../Include/xrRender/RenderVisual.h"
#include "../../Include/xrRender/UIRender.h"
#include "../../xrEngine/bone.h"

using namespace luabind;

namespace WeaponViewport
{
constexpr float ViewDistance = 2.0f;
constexpr float RotateSpeed = 0.012f;
constexpr float PitchLimit = PI / 2.0f * 0.95f;
constexpr float ZoomStep = 1.15f;
constexpr float ClickTolerance = 4.0f;
constexpr float MarkerRadius = 20.0f;
constexpr float BodyRadius = 60.0f;
constexpr float FitWidth = 0.74f;
constexpr float FitHeight = 0.55f;
constexpr int SpreadIterations = 16;
constexpr u32 AutoRotateDelay = 4000;
}

CUIWeaponViewport::CUIWeaponViewport()
{
	LineShader->create("hud\\crosshair");
}

CUIWeaponViewport::~CUIWeaponViewport()
{
	ClearPreview();
}

CInventoryItem* CUIWeaponViewport::ResolveItem() const
{
	if (!g_pGameLevel || ItemId == ALife::INVALID_OBJECT_ID)
	{
		return nullptr;
	}
	CObject* Object = Level().Objects.net_Find(ItemId);
	return Object ? Object->cast_inventory_item() : nullptr;
}

void CUIWeaponViewport::SetItem(ALife::_OBJECT_ID Id)
{
	if (ItemId == Id)
	{
		return;
	}
	ReleaseCapture();
	ClickedSlot = -1;
	EmptyClick = false;
	HoverSlot = -1;
	Draws.clear();
	Slots.clear();
	Callouts.clear();
	ItemId = Id;
	BoundsValid = false;
	TreeSignature = 0;
	ClearPreview();
	ResetView();
}

void CUIWeaponViewport::Rotate(float DeltaYaw, float DeltaPitch)
{
	TargetYaw += DeltaYaw;
	TargetPitch = std::clamp(TargetPitch + DeltaPitch, -WeaponViewport::PitchLimit, WeaponViewport::PitchLimit);
	IdleTime = 0;
}

void CUIWeaponViewport::SetAngles(float NewYaw, float NewPitch)
{
	TargetYaw = NewYaw;
	TargetPitch = std::clamp(NewPitch, -WeaponViewport::PitchLimit, WeaponViewport::PitchLimit);
	IdleTime = 0;
}

void CUIWeaponViewport::Zoom(float Steps)
{
	SetZoom(TargetZoom * powf(WeaponViewport::ZoomStep, Steps));
}

void CUIWeaponViewport::SetZoom(float Value)
{
	TargetZoom = std::clamp(Value, MinZoom, MaxZoom);
	IdleTime = 0;
}

void CUIWeaponViewport::SetZoomLimits(float Min, float Max)
{
	MinZoom = std::max(0.05f, std::min(Min, Max));
	MaxZoom = std::max(MinZoom, std::max(Min, Max));
	SetZoom(TargetZoom);
}

void CUIWeaponViewport::SetFov(float Degrees)
{
	Fov = std::clamp(Degrees, 5.0f, 90.0f);
}

void CUIWeaponViewport::ResetView()
{
	TargetYaw = PI * 0.5f;
	TargetPitch = 0.0f;
	TargetZoom = 1.0f;
	TargetPan.set(0.0f, 0.0f);
	ClearFocus();
	IdleTime = 0;
}

void CUIWeaponViewport::FocusSlot(ALife::_OBJECT_ID Owner, const char* Bone)
{
	HasFocusSlot = Bone && Bone[0];
	FocusOwner = Owner;
	FocusBone = Bone;
	TargetPan.set(0.0f, 0.0f);
	IdleTime = 0;
}

void CUIWeaponViewport::ClearFocus()
{
	HasFocusSlot = false;
	FocusOwner = ALife::INVALID_OBJECT_ID;
	FocusBone = nullptr;
}

ALife::_OBJECT_ID CUIWeaponViewport::GetSlotOwner(u32 Index) const
{
	return Index < Slots.size() ? Slots[Index].Owner : ALife::INVALID_OBJECT_ID;
}

const char* CUIWeaponViewport::GetSlotBone(u32 Index) const
{
	return Index < Slots.size() ? Slots[Index].Bone.c_str() : "";
}

const CUIWeaponViewport::SSlot* CUIWeaponViewport::FindSlot(ALife::_OBJECT_ID Owner, const shared_str& Bone) const
{
	for (const SSlot& Slot : Slots)
	{
		if (Slot.Owner == Owner && Slot.Bone == Bone)
		{
			return &Slot;
		}
	}
	return nullptr;
}

Fvector2 CUIWeaponViewport::GetSlotPoint(ALife::_OBJECT_ID Owner, const char* Bone) const
{
	const SSlot* Slot = FindSlot(Owner, shared_str(Bone));
	return Slot && Slot->Valid ? Slot->Point : Fvector2().set(-10000.0f, -10000.0f);
}

bool CUIWeaponViewport::HasSlotPoint(ALife::_OBJECT_ID Owner, const char* Bone) const
{
	const SSlot* Slot = FindSlot(Owner, shared_str(Bone));
	return Slot && Slot->Valid;
}

int CUIWeaponViewport::PopClickedSlot()
{
	const int Result = ClickedSlot;
	ClickedSlot = -1;
	return Result;
}

bool CUIWeaponViewport::PopEmptyClick()
{
	const bool Result = EmptyClick;
	EmptyClick = false;
	return Result;
}

void CUIWeaponViewport::AddBlockedRect(float X, float Y, float Width, float Height)
{
	BlockedRects.push_back(Frect().set(X, Y, X + Width, Y + Height));
}

bool CUIWeaponViewport::IsBlocked(const Fvector2& Point) const
{
	for (const Frect& Rect : BlockedRects)
	{
		if (Rect.in(Point.x, Point.y))
		{
			return true;
		}
	}
	return false;
}

void CUIWeaponViewport::SetCallout(ALife::_OBJECT_ID Owner, const char* Bone, float X, float Y)
{
	const shared_str Name = Bone;
	for (SCallout& Callout : Callouts)
	{
		if (Callout.Owner == Owner && Callout.Bone == Name)
		{
			Callout.Point.set(X, Y);
			return;
		}
	}
	Callouts.push_back({ Owner, Name, Fvector2().set(X, Y) });
}

void CUIWeaponViewport::SetSelected(ALife::_OBJECT_ID Owner, const char* Bone)
{
	SelectedOwner = Owner;
	SelectedBone = Bone;
}

void CUIWeaponViewport::SetLineColors(u32 Normal, u32 Selected, u32 Empty)
{
	LineColor = Normal;
	SelectedColor = Selected;
	EmptyColor = Empty;
}

void CUIWeaponViewport::SetPreview(ALife::_OBJECT_ID Owner, const char* Bone, const char* Section)
{
	if (Preview.Visual && Preview.Owner == Owner && Preview.Bone == Bone && Preview.Section == Section)
	{
		Preview.Hidden.clear();
		return;
	}

	ClearPreview();
	if (!Section || !Section[0] || !pSettings->line_exist(Section, "visual"))
	{
		return;
	}

	IRenderVisual* Visual = ::Render->model_Create(pSettings->r_string(Section, "visual"));
	if (!Visual)
	{
		return;
	}

	if (!PKinematics(Visual))
	{
		::Render->model_Delete(Visual);
		return;
	}

	PKinematics(Visual)->CalculateBones_Invalidate();
	PKinematics(Visual)->CalculateBones(true);

	Preview.Owner = Owner;
	Preview.Bone = Bone;
	Preview.Section = Section;
	Preview.Visual = Visual;
}

void CUIWeaponViewport::HidePreviewItem(ALife::_OBJECT_ID Id)
{
	if (Id != ALife::INVALID_OBJECT_ID && Id != ItemId)
	{
		Preview.Hidden.insert(Id);
	}
}

void CUIWeaponViewport::ClearPreview()
{
	if (!HasPreview())
	{
		return;
	}
	Draws.clear();
	if (Preview.Visual)
	{
		::Render->model_Delete(Preview.Visual);
	}
	Preview = SPreview();
}

void CUIWeaponViewport::Collect(CInventoryItem* Item, const Fmatrix& Xform, int ParentSlot)
{
	IKinematics* Model = PKinematics(Item->object().Visual());
	if (!Model)
	{
		return;
	}

	Model->CalculateBones_Invalidate();
	Model->CalculateBones(true);
	Draws.push_back({ Item->object().Visual(), Xform, Fidentity, false, Item->object_id(), ParentSlot });

	for (const auto& [Bone, Sections] : Item->ItemDesc().m_customize_bones)
	{
		const u16 BoneId = Model->LL_BoneID(Bone);
		if (BoneId == BI_NONE)
		{
			continue;
		}

		Fmatrix BoneXform;
		BoneXform.mul_43(Xform, Model->LL_GetTransform(BoneId));

		CInventoryItem* Attached = nullptr;
		for (const auto& [Id, Child] : Item->m_children)
		{
			if (Child->m_attach_bone == Bone)
			{
				Attached = Child;
				break;
			}
		}

		SSlot Slot;
		Slot.Owner = Item->object_id();
		Slot.Bone = Bone;
		Slot.Occupied = Attached != nullptr;
		Slot.Selectable = Attached || !Sections.empty();
		Slot.BoneId = BoneId;
		Slot.Local = BoneXform.c;
		const int SlotIndex = int(Slots.size());
		Slots.push_back(Slot);

		if (Preview.Visual && Preview.Owner == Item->object_id() && Preview.Bone == Bone)
		{
			const auto Placement = Item->ItemDesc().m_attach_placements.find(Preview.Section);
			Fmatrix PreviewXform;
			PreviewXform.mul_43(BoneXform, Placement != Item->ItemDesc().m_attach_placements.end() ? Placement->second.m_world : Fidentity);
			PKinematics(Preview.Visual)->CalculateBones(true);
			Draws.push_back({ Preview.Visual, PreviewXform, Fidentity, true, ALife::INVALID_OBJECT_ID, SlotIndex });
			continue;
		}

		if (Attached && !Preview.Hidden.contains(Attached->object_id()))
		{
			Fmatrix ChildXform;
			ChildXform.mul_43(BoneXform, Attached->m_attach_offset);
			Collect(Attached, ChildXform, SlotIndex);
		}
	}
}

void CUIWeaponViewport::UpdateBounds()
{
	Fbox Total;
	Total.invalidate();
	for (const SDrawItem& Item : Draws)
	{
		if (Item.IsPreview)
		{
			continue;
		}
		Fbox Box = Item.Visual->getVisData().box;
		Box.xform(Item.Local);
		Total.merge(Box);
	}

	if (!Total.is_valid())
	{
		BoundsCenter.set(0.0f, 0.0f, 0.0f);
		BoundsHalf.set(1.0f, 1.0f, 1.0f);
		BoundsValid = false;
		return;
	}

	Total.getcenter(BoundsCenter);
	Total.getradius(BoundsHalf);
	if (!BoundsValid && !HasFocusSlot)
	{
		Focus = BoundsCenter;
		TargetFocus = BoundsCenter;
	}
	BoundsValid = true;
}

void CUIWeaponViewport::BuildTransforms()
{
	const float ScreenWidth = float(Device.TargetWidth);
	const float ScreenHeight = float(Device.TargetHeight);
	const float ScaleX = UI().ClientToScreenScaledX(1.0f);
	const float ScaleY = UI().ClientToScreenScaledY(1.0f);
	if (ScreenWidth < 1.0f || ScreenHeight < 1.0f || ScaleX <= 0.0f || ScaleY <= 0.0f)
	{
		return;
	}

	Frect Rect;
	GetAbsoluteRect(Rect);

	const Fvector2 PixelSize = { Rect.width() * ScaleX, Rect.height() * ScaleY };
	const Fvector2 PixelCenter = { (Rect.left + Rect.width() * 0.5f + Pan.x) * ScaleX, (Rect.top + Rect.height() * 0.5f + Pan.y) * ScaleY };

	ViewMatrix.build_camera_dir(Fidentity.c, Fidentity.k, Fidentity.j);
	ProjectMatrix.build_projection(deg2rad(Fov), ScreenHeight / ScreenWidth, 0.1f, 50.0f);

	Fvector Unit;
	ProjectMatrix.transform(Unit, Fvector().set(1.0f, 1.0f, WeaponViewport::ViewDistance));

	const Fvector2 NdcCenter = { PixelCenter.x / ScreenWidth * 2.0f - 1.0f, 1.0f - PixelCenter.y / ScreenHeight * 2.0f };
	const Fvector2 HalfWorld = { PixelSize.x / ScreenWidth / Unit.x, PixelSize.y / ScreenHeight / Unit.y };
	const float LongSide = std::max({ BoundsHalf.x, BoundsHalf.z, 0.01f });
	const float TallSide = std::max(BoundsHalf.y, 0.01f);
	const float Scale = std::min(WeaponViewport::FitWidth * HalfWorld.x / LongSide, WeaponViewport::FitHeight * HalfWorld.y / TallSide) * ZoomValue;

	Fmatrix Step;
	ModelXform.translate(-Focus.x, -Focus.y, -Focus.z);
	Step.scale(Scale, Scale, Scale);
	ModelXform.mulA_43(Step);
	Step.setHPB(Yaw, Pitch, 0.0f);
	ModelXform.mulA_43(Step);
	Step.translate(NdcCenter.x / Unit.x, NdcCenter.y / Unit.y, WeaponViewport::ViewDistance);
	ModelXform.mulA_43(Step);

	for (SDrawItem& Item : Draws)
	{
		Item.World.mul_43(ModelXform, Item.Local);
	}

	for (SSlot& Slot : Slots)
	{
		Fvector World;
		ModelXform.transform_tiny(World, Slot.Local);
		Slot.Valid = ProjectPoint(World, Slot.Anchor);
		Slot.Point = Slot.Anchor;
	}
	SpreadMarkers();
}

void CUIWeaponViewport::SpreadMarkers()
{
	const float ScaleX = UI().ClientToScreenScaledX(1.0f);
	const float ScaleY = UI().ClientToScreenScaledY(1.0f);
	const float Aspect = ScaleX / ScaleY;

	const float PadX = std::min(WeaponViewport::MarkerRadius / Aspect, GetWidth() * 0.5f);
	const float PadY = std::min(WeaponViewport::MarkerRadius, GetHeight() * 0.5f);
	const Frect Area = { PadX, PadY, GetWidth() - PadX, GetHeight() - PadY };
	auto Constrain = [&](SSlot& Slot)
	{
		Fvector2& Point = Slot.Point;
		Point.x = std::clamp(Point.x, Area.left, Area.right);
		Point.y = std::clamp(Point.y, Area.top, Area.bottom);
		for (Frect Panel : BlockedRects)
		{
			Panel.grow(PadX, PadY);
			if (!Panel.in(Point))
			{
				continue;
			}

			// Project the marker onto the nearest accessible edge.
			const Fvector2 Edges[] = {
				{ Point.x, Panel.top - 1.0f }, { Point.x, Panel.bottom + 1.0f },
				{ Panel.left - 1.0f / Aspect, Point.y }, { Panel.right + 1.0f / Aspect, Point.y }
			};
			float Best = flt_max;
			Fvector2 Target = Point;
			for (const Fvector2& Edge : Edges)
			{
				if (Area.in(Edge.x, Edge.y) && !IsBlocked(Edge))
				{
					const float Offset = Distance(Edge, Point);
					if (Offset < Best)
					{
						Best = Offset;
						Target = Edge;
					}
				}
			}
			Point = Target;
		}
		Slot.Valid = !IsBlocked(Point);
	};

	for (SSlot& Slot : Slots)
	{
		if (Slot.Valid && Slot.Selectable)
		{
			if (Slot.Anchor.x < 0.0f || Slot.Anchor.x > GetWidth() || Slot.Anchor.y < 0.0f || Slot.Anchor.y > GetHeight())
			{
				Slot.Valid = false;
				continue;
			}
			Constrain(Slot);
		}
	}

	for (int Iteration = 0; Iteration < WeaponViewport::SpreadIterations; ++Iteration)
	{
		bool Moved = false;
		for (u32 First = 0; First < Slots.size(); ++First)
		{
			SSlot& A = Slots[First];
			if (!A.Valid || !A.Selectable)
			{
				continue;
			}
			for (u32 Second = First + 1; Second < Slots.size(); ++Second)
			{
				SSlot& B = Slots[Second];
				if (!B.Valid || !B.Selectable)
				{
					continue;
				}

				Fvector2 Delta = { (B.Point.x - A.Point.x) * Aspect, B.Point.y - A.Point.y };
				float Length = _sqrt(Delta.x * Delta.x + Delta.y * Delta.y);
				if (Length >= MarkerSpacing)
				{
					continue;
				}
				if (Length < 0.5f)
				{
					Delta.set(0.0f, 1.0f);
				}
				else
				{
					Delta.mul(1.0f / Length);
				}
				const float Push = (MarkerSpacing - Length) * 0.5f;
				A.Point.x -= Delta.x * Push / Aspect;
				A.Point.y -= Delta.y * Push;
				B.Point.x += Delta.x * Push / Aspect;
				B.Point.y += Delta.y * Push;
				Constrain(A);
				Constrain(B);
				Moved = true;
			}
		}
		if (!Moved)
		{
			break;
		}
	}
}

float CUIWeaponViewport::Distance(const Fvector2& A, const Fvector2& B) const
{
	const float Aspect = UI().ClientToScreenScaledX(1.0f) / UI().ClientToScreenScaledY(1.0f);
	const float DX = (A.x - B.x) * Aspect;
	const float DY = A.y - B.y;
	return _sqrt(DX * DX + DY * DY);
}

bool CUIWeaponViewport::ProjectPoint(const Fvector& World, Fvector2& Result)
{
	if (World.z <= 0.1f)
	{
		return false;
	}

	Fvector Ndc;
	ProjectMatrix.transform(Ndc, World);

	Frect Rect;
	GetAbsoluteRect(Rect);

	const float PixelX = (Ndc.x + 1.0f) * 0.5f * float(Device.TargetWidth);
	const float PixelY = (1.0f - Ndc.y) * 0.5f * float(Device.TargetHeight);
	Result.set(PixelX / UI().ClientToScreenScaledX(1.0f) - Rect.left, PixelY / UI().ClientToScreenScaledY(1.0f) - Rect.top);
	return true;
}

int CUIWeaponViewport::SlotAt(const Fvector2& Point, float Radius) const
{
	int Best = -1;
	float BestDistance = Radius;
	for (u32 Index = 0; Index < Slots.size(); ++Index)
	{
		const SSlot& Slot = Slots[Index];
		if (!Slot.Valid || !Slot.Selectable)
		{
			continue;
		}
		const float Current = Distance(Slot.Point, Point);
		if (Current < BestDistance)
		{
			BestDistance = Current;
			Best = int(Index);
		}
	}
	return Best;
}

CUIWeaponViewport::PickResult CUIWeaponViewport::Pick(const Fvector2& Point)
{
	if (!ResolveItem() || Draws.empty() || !Device.TargetWidth || !Device.TargetHeight)
	{
		return {};
	}
	const int Marker = SlotAt(Point, WeaponViewport::MarkerRadius);
	if (Marker >= 0)
	{
		return { Marker, false };
	}

	Frect Rect;
	GetAbsoluteRect(Rect);

	const float PixelX = (Rect.left + Point.x) * UI().ClientToScreenScaledX(1.0f);
	const float PixelY = (Rect.top + Point.y) * UI().ClientToScreenScaledY(1.0f);
	const Fvector Origin = { 0.0f, 0.0f, 0.0f };
	const Fvector Direction = {
		(PixelX / float(Device.TargetWidth) * 2.0f - 1.0f) / ProjectMatrix._11,
		(1.0f - PixelY / float(Device.TargetHeight) * 2.0f) / ProjectMatrix._22,
		1.0f
	};

	const SDrawItem* HitItem = nullptr;
	IKinematics* HitModel = nullptr;
	u16 HitBone = BI_NONE;
	float HitDistance = flt_max;
	for (const SDrawItem& Item : Draws)
	{
		// Draws describes the previous frame. Resolve ownership before touching a visual.
		IRenderVisual* Visual = Preview.Visual;
		if (!Item.IsPreview)
		{
			CObject* Owner = Level().Objects.net_Find(Item.Owner);
			Visual = Owner ? Owner->Visual() : nullptr;
		}
		if (!Visual || Visual != Item.Visual)
		{
			continue;
		}
		Fbox Box = Visual->getVisData().box;
		if (Box.is_valid())
		{
			Box.xform(Item.World);
			if (!Box.Pick(Origin, Direction))
			{
				continue;
			}
		}
		IKinematics* Model = PKinematics(Visual);
		if (!Model)
		{
			continue;
		}
		for (u16 Bone = 0; Bone < Model->LL_BoneCount(); ++Bone)
		{
			if (!Model->LL_GetBoneVisible(Bone))
			{
				continue;
			}
			IKinematics::pick_result Result;
			// PickBone returns the first closer face, not necessarily the nearest one.
			while (Model->PickBone(Item.World, Result, HitDistance, Origin, Direction, Bone) && Result.dist < HitDistance)
			{
				if (Result.dist <= 0.1f)
				{
					break;
				}
				HitDistance = Result.dist;
				HitItem = &Item;
				HitModel = Model;
				HitBone = Bone;
			}
		}
	}
	if (!HitItem)
	{
		return { -1, true };
	}

	for (u16 Bone = HitBone; Bone != BI_NONE; Bone = HitModel->LL_GetData(Bone).GetParentID())
	{
		for (u32 Index = 0; Index < Slots.size(); ++Index)
		{
			const SSlot& Slot = Slots[Index];
			if (Slot.Selectable && Slot.Owner == HitItem->Owner && Slot.BoneId == Bone)
			{
				return { int(Index), false };
			}
		}
	}

	if (HitItem->Slot >= 0)
	{
		return { HitItem->Slot, false };
	}

	int Best = -1;
	float BestDistance = WeaponViewport::BodyRadius;
	for (u32 Index = 0; Index < Slots.size(); ++Index)
	{
		const SSlot& Slot = Slots[Index];
		if (!Slot.Valid || !Slot.Selectable)
		{
			continue;
		}
		const float Current = Distance(Slot.Anchor, Point);
		if (Current < BestDistance)
		{
			BestDistance = Current;
			Best = int(Index);
		}
	}
	return { Best, false };
}

void CUIWeaponViewport::Update()
{
	inherited::Update();

	const u32 Now = Device.dwTimeContinual;
	const u32 Elapsed = LastUpdateTime ? Now - LastUpdateTime : 0;
	LastUpdateTime = Now;
	const float Dt = std::clamp(float(Elapsed) * 0.001f, 0.0f, 0.1f);

	if (Drag == EDrag::None)
	{
		IdleTime += Elapsed;
	}
	if (AutoRotate && IdleTime > WeaponViewport::AutoRotateDelay)
	{
		TargetYaw += Dt * 0.35f;
	}

	if (HasFocusSlot)
	{
		if (const SSlot* Slot = FindSlot(FocusOwner, FocusBone))
		{
			TargetFocus = Slot->Local;
		}
	}
	else if (BoundsValid)
	{
		TargetFocus = BoundsCenter;
	}

	const float Blend = std::clamp(Dt * 10.0f, 0.0f, 1.0f);
	Yaw += (TargetYaw - Yaw) * Blend;
	Pitch += (TargetPitch - Pitch) * Blend;
	ZoomValue += (TargetZoom - ZoomValue) * Blend;
	Pan.x += (TargetPan.x - Pan.x) * Blend;
	Pan.y += (TargetPan.y - Pan.y) * Blend;
	Focus.lerp(Focus, TargetFocus, Blend);

	HoverSlot = -1;
	if (Drag == EDrag::None && IsShown())
	{
		Frect Rect;
		GetAbsoluteRect(Rect);
		const Fvector2 Cursor = GetUICursor().GetCursorPosition();
		const Fvector2 Local = { Cursor.x - Rect.left, Cursor.y - Rect.top };
		if (Rect.in(Cursor.x, Cursor.y) && !IsBlocked(Local))
		{
			HoverSlot = Pick(Local).Slot;
		}
	}
}

void CUIWeaponViewport::ReleaseCapture()
{
	if (Drag != EDrag::None && GetParent())
	{
		GetParent()->SetCapture(this, false);
	}
	Drag = EDrag::None;
}

bool CUIWeaponViewport::OnMouseAction(float X, float Y, EUIMessages Action)
{
	const Fvector2 Cursor = { X, Y };
	if (Drag != EDrag::None)
	{
		if (Action == WINDOW_MOUSE_MOVE)
		{
			const bool CrossedPanel = IsBlocked(DragLast) || IsBlocked(Cursor);
			const Fvector2 Delta = { Cursor.x - DragLast.x, Cursor.y - DragLast.y };
			DragLast = Cursor;
			DragDistance += std::abs(Delta.x) + std::abs(Delta.y);
			if (CrossedPanel)
			{
				DragDistance = WeaponViewport::ClickTolerance;
				return true;
			}
			if (Drag == EDrag::Rotate)
			{
				Rotate(Delta.x * WeaponViewport::RotateSpeed, Delta.y * WeaponViewport::RotateSpeed);
			}
			else
			{
				TargetPan.add(Delta);
				Pan.add(Delta);
				IdleTime = 0;
			}
		}
		else if (Action == DragButtonUp)
		{
			if (Drag == EDrag::Rotate && DragDistance < WeaponViewport::ClickTolerance && !IsBlocked(Cursor)
				&& Cursor.x >= 0.0f && Cursor.y >= 0.0f && Cursor.x <= GetWidth() && Cursor.y <= GetHeight())
			{
				const PickResult Result = Pick(Cursor);
				ClickedSlot = Result.Slot;
				EmptyClick = Result.Empty;
			}
			ReleaseCapture();
		}
		return true;
	}

	if (IsBlocked(Cursor))
	{
		return false;
	}

	if (inherited::OnMouseAction(X, Y, Action))
	{
		return true;
	}

	switch (Action)
	{
	case WINDOW_LBUTTON_DOWN:
	case WINDOW_RBUTTON_DOWN:
	case WINDOW_CBUTTON_DOWN:
	{
		Drag = Action == WINDOW_LBUTTON_DOWN ? EDrag::Rotate : EDrag::Pan;
		DragButtonUp = Action == WINDOW_LBUTTON_DOWN ? WINDOW_LBUTTON_UP : Action == WINDOW_RBUTTON_DOWN ? WINDOW_RBUTTON_UP : WINDOW_CBUTTON_UP;
		DragLast = Cursor;
		DragDistance = 0.0f;
		IdleTime = 0;
		if (GetParent())
		{
			GetParent()->SetCapture(this, true);
		}
		return true;
	}
	case WINDOW_MOUSE_WHEEL_UP:
		Zoom(1.0f);
		return true;
	case WINDOW_MOUSE_WHEEL_DOWN:
		Zoom(-1.0f);
		return true;
	default:
		break;
	}
	return false;
}

void CUIWeaponViewport::DrawCallouts()
{
	Frect Rect;
	GetAbsoluteRect(Rect);

	auto IsShifted = [this](const SSlot& Slot)
	{
		return Slot.Valid && Slot.Selectable && Distance(Slot.Anchor, Slot.Point) > 4.0f;
	};

	u32 Count = 0;
	for (const SCallout& Callout : Callouts)
	{
		const SSlot* Slot = FindSlot(Callout.Owner, Callout.Bone);
		Count += Slot && Slot->Valid ? 1 : 0;
	}
	for (const SSlot& Slot : Slots)
	{
		Count += IsShifted(Slot) ? 1 : 0;
	}
	if (!Count)
	{
		return;
	}

	UIRender->SetShader(*LineShader);
	UIRender->StartPrimitive(Count * 2, IUIRender::ptLineList, UI().m_currentPointType);
	for (const SCallout& Callout : Callouts)
	{
		const SSlot* Slot = FindSlot(Callout.Owner, Callout.Bone);
		if (!Slot || !Slot->Valid)
		{
			continue;
		}

		const bool Selected = Slot->Owner == SelectedOwner && Slot->Bone == SelectedBone;
		const u32 Color = Selected ? SelectedColor : Slot->Occupied ? LineColor : EmptyColor;

		Fvector2 From;
		Fvector2 To;
		UI().ClientToScreenScaled(From, Rect.left + Slot->Point.x, Rect.top + Slot->Point.y);
		UI().ClientToScreenScaled(To, Rect.left + Callout.Point.x, Rect.top + Callout.Point.y);
		UIRender->PushPoint(From.x, From.y, 0.0f, Color, 0.0f, 0.0f);
		UIRender->PushPoint(To.x, To.y, 0.0f, Color, 0.0f, 0.0f);
	}
	for (const SSlot& Slot : Slots)
	{
		if (!IsShifted(Slot))
		{
			continue;
		}

		Fvector2 From;
		Fvector2 To;
		UI().ClientToScreenScaled(From, Rect.left + Slot.Anchor.x, Rect.top + Slot.Anchor.y);
		UI().ClientToScreenScaled(To, Rect.left + Slot.Point.x, Rect.top + Slot.Point.y);
		UIRender->PushPoint(From.x, From.y, 0.0f, LineColor, 0.0f, 0.0f);
		UIRender->PushPoint(To.x, To.y, 0.0f, LineColor, 0.0f, 0.0f);
	}
	UIRender->FlushPrimitive();
}

void CUIWeaponViewport::Draw()
{
	Draws.clear();
	Slots.clear();

	CInventoryItem* Item = ResolveItem();
	if (!Item)
	{
		inherited::Draw();
		return;
	}

	Collect(Item, Fidentity, -1);

	u32 Signature = u32(Slots.size()) * 31u;
	for (const SDrawItem& Entry : Draws)
	{
		Signature = Signature * 16777619u + (Entry.IsPreview ? 0u : 1u);
	}
	for (const SSlot& Slot : Slots)
	{
		Signature = Signature * 16777619u + (Slot.Occupied ? 7u : 3u);
	}
	if (!BoundsValid || (!HasPreview() && Signature != TreeSignature))
	{
		TreeSignature = Signature;
		UpdateBounds();
	}

	BuildTransforms();

	Frect Rect;
	GetAbsoluteRect(Rect);
	UI().PushScissor(Rect);

	Device.vCameraTop.set(Fidentity.j);
	Device.vCameraRight.set(Fidentity.i);
	Device.vCameraDirection.set(Fidentity.k);
	Device.vCameraPosition.set(Fidentity.c);
	Device.mView = ViewMatrix;
	Device.mProject = ProjectMatrix;
	Device.m_pRender->SetCacheXform(Device.mView, Device.mProject);

	::Render->set_UI(true);
	for (SDrawItem& Entry : Draws)
	{
		Entry.Visual->getVisData().marker = u32(-1);
		::Render->set_Transform(Entry.World);
		::Render->add_Visual(Entry.Visual, true);
	}
	::Render->set_UI(false);

	Fcolor Color;
	Color.set(1.0f, 1.0f, 1.0f, 1.0f);
	::Render->RenderUI(&Color);

	UI().PopScissor();

	Device.vCameraPosition.set(Device.vCameraPosition_saved);
	Device.vCameraDirection.set(Device.vCameraDirection_saved);
	Device.vCameraRight.set(Device.vCameraRight_saved);
	Device.vCameraTop.set(Device.vCameraTop_saved);
	Device.mView = Device.mView_saved;
	Device.mProject = Device.mProject_saved;
	Device.m_pRender->SetCacheXform(Device.mView, Device.mProject);

	DrawCallouts();
	inherited::Draw();
}

void CUIWeaponViewport::script_register(lua_State* L)
{
	module(L)
	[
		class_<CUIWeaponViewport, CUIWindow>("CUIWeaponViewport")
			.def(constructor<>())
			.def("SetItem", &CUIWeaponViewport::SetItem)
			.def("GetItem", &CUIWeaponViewport::GetItem)
			.def("Rotate", &CUIWeaponViewport::Rotate)
			.def("SetAngles", &CUIWeaponViewport::SetAngles)
			.def("GetYaw", &CUIWeaponViewport::GetYaw)
			.def("GetPitch", &CUIWeaponViewport::GetPitch)
			.def("Zoom", &CUIWeaponViewport::Zoom)
			.def("SetZoom", &CUIWeaponViewport::SetZoom)
			.def("GetZoom", &CUIWeaponViewport::GetZoom)
			.def("SetZoomLimits", &CUIWeaponViewport::SetZoomLimits)
			.def("SetFov", &CUIWeaponViewport::SetFov)
			.def("ResetView", &CUIWeaponViewport::ResetView)
			.def("FocusSlot", &CUIWeaponViewport::FocusSlot)
			.def("ClearFocus", &CUIWeaponViewport::ClearFocus)
			.def("SetAutoRotate", &CUIWeaponViewport::SetAutoRotate)
			.def("GetSlotCount", &CUIWeaponViewport::GetSlotCount)
			.def("GetSlotOwner", &CUIWeaponViewport::GetSlotOwner)
			.def("GetSlotBone", &CUIWeaponViewport::GetSlotBone)
			.def("GetSlotPoint", &CUIWeaponViewport::GetSlotPoint)
			.def("HasSlotPoint", &CUIWeaponViewport::HasSlotPoint)
			.def("GetHoverSlot", &CUIWeaponViewport::GetHoverSlot)
			.def("PopClickedSlot", &CUIWeaponViewport::PopClickedSlot)
			.def("PopEmptyClick", &CUIWeaponViewport::PopEmptyClick)
			.def("SetMarkerSpacing", &CUIWeaponViewport::SetMarkerSpacing)
			.def("AddBlockedRect", &CUIWeaponViewport::AddBlockedRect)
			.def("ClearBlockedRects", &CUIWeaponViewport::ClearBlockedRects)
			.def("IsDragging", &CUIWeaponViewport::IsDragging)
			.def("SetCallout", &CUIWeaponViewport::SetCallout)
			.def("ClearCallouts", &CUIWeaponViewport::ClearCallouts)
			.def("SetSelected", &CUIWeaponViewport::SetSelected)
			.def("SetLineColors", &CUIWeaponViewport::SetLineColors)
			.def("SetPreview", &CUIWeaponViewport::SetPreview)
			.def("HidePreviewItem", &CUIWeaponViewport::HidePreviewItem)
			.def("ClearPreview", &CUIWeaponViewport::ClearPreview)
			.def("HasPreview", &CUIWeaponViewport::HasPreview)
	];
}
