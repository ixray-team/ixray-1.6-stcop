#include "stdafx.h"
#include "ScopeLens.h"
#include "SkeletonX.h"
#include "SkeletonCustom.h"

namespace ScopeLensBounds
{
	constexpr u32 MaxAge = 2;

	static void Merge(Fbox& Bounds, dxRender_Visual* Visual, const Fmatrix& ModelToHud)
	{
		bool Skinned = false;
		if (auto Skeleton = dynamic_cast<CSkeletonX*>(Visual))
		{
			CKinematics* Parent = Skeleton->GetParent();
			const u32 BoneCount = Parent != nullptr ? Skeleton->GetUsedBoneCount() : 0;
			for (u32 Index = 0; Index < BoneCount; ++Index)
			{
				const u16 BoneID = Skeleton->GetUsedBone(Index);
				if (BoneID >= Parent->LL_BoneCount())
				{
					continue;
				}

				Fmatrix BoneToHud;
				BoneToHud.mul_43(ModelToHud, Parent->LL_GetTransform_R(BoneID));

				Fbox Box;
				Box.xform(Visual->vis.box, BoneToHud);
				Bounds.merge(Box);
				Skinned = true;
			}
		}

		if (!Skinned)
		{
			Fbox Box;
			Box.xform(Visual->vis.box, ModelToHud);
			Bounds.merge(Box);
		}
	}
}

void CScopeLens::Capture(R_dsgraph::mapHUD_T& LensNodes)
{
	const Fmatrix* HudTransform = Device.ScopeView.GetHudTransform(Device.dwFrame);
	if (CaptureFrame == Device.dwFrame || LensNodes.size() == 0 || HudTransform == nullptr)
	{
		return;
	}

	Fmatrix HudInverse;
	HudInverse.invert(*HudTransform);

	Fbox Captured;
	Captured.invalidate();

	for (auto& Node : LensNodes)
	{
		if (Node.val.pVisual && Node.val.se && (Node.val.se->flags.bScopeMask || Node.val.se->flags.WritesLensMask))
		{
			Fmatrix ModelToHud;
			ModelToHud.mul_43(HudInverse, Node.val.Matrix);
			ScopeLensBounds::Merge(Captured, Node.val.pVisual, ModelToHud);
		}
	}

	if (Captured.is_valid())
	{
		Bounds = Captured;
		CaptureFrame = Device.dwFrame;
	}
}

xr_optional<SScopeLensRect> CScopeLens::Project() const
{
	const Fmatrix* HudTransform = Device.ScopeView.GetHudTransform(Device.dwFrame);
	if (CaptureFrame == 0 || Device.dwFrame - CaptureFrame > ScopeLensBounds::MaxAge || HudTransform == nullptr)
	{
		return std::nullopt;
	}

	Fmatrix LensToClip;
	LensToClip.mul(Device.mFullTransform_hud, *HudTransform);

	SScopeLensRect Rect;
	Rect.Min.set(flt_max, flt_max);
	Rect.Max.set(-flt_max, -flt_max);

	for (int Index = 0; Index < 8; ++Index)
	{
		Fvector Corner;
		Bounds.getpoint(Index, Corner);

		Fvector4 Point;
		Point.set(Corner.x, Corner.y, Corner.z, 1.0f);

		Fvector4 Clip;
		LensToClip.transform(Clip, Point);
		if (Clip.w <= EPS_S)
		{
			return std::nullopt;
		}

		Fvector2 Ndc;
		Ndc.set(Clip.x / Clip.w, Clip.y / Clip.w);
		Rect.Min.min(Ndc);
		Rect.Max.max(Ndc);
	}

	Fvector Center;
	Bounds.getcenter(Center);
	Fvector4 Point;
	Point.set(Center.x, Center.y, Center.z, 1.0f);
	Fvector4 Clip;
	LensToClip.transform(Clip, Point);
	Rect.Center.set(Clip.x / Clip.w, Clip.y / Clip.w);

	Fmatrix LensToView;
	LensToView.mul_43(Device.mView_hud, *HudTransform);
	Fvector Axis;
	LensToView.transform_dir(Axis, Fvector().set(0.0f, 0.0f, 1.0f));
	Fvector4 AimClip;
	Device.mProject.transform(AimClip, Fvector4().set(Axis.x, Axis.y, Axis.z, 0.0f));
	if (AimClip.w > EPS_S)
	{
		Rect.Aim.set(AimClip.x / AimClip.w, AimClip.y / AimClip.w);
	}
	else
	{
		Rect.Aim = Rect.Center;
	}

	Rect.Min.set(std::max(Rect.Min.x, -1.0f), std::max(Rect.Min.y, -1.0f));
	Rect.Max.set(std::min(Rect.Max.x, 1.0f), std::min(Rect.Max.y, 1.0f));
	return Rect;
}

bool CScopeLens::Depth(float& Result) const
{
	const Fmatrix* HudTransform = Device.ScopeView.GetHudTransform(Device.dwFrame);
	if (CaptureFrame == 0 || HudTransform == nullptr)
	{
		return false;
	}

	Fmatrix LensToView;
	LensToView.mul_43(Device.mView_hud, *HudTransform);

	Fvector Center;
	Bounds.getcenter(Center);
	LensToView.transform_tiny(Center);
	Result = std::max(Center.z, 0.0f);
	return true;
}

bool CScopeLens::ClipPlane(float Offset, Fplane& Plane) const
{
	const Fmatrix* HudTransform = Device.ScopeView.GetHudTransform(Device.dwFrame);
	if (CaptureFrame == 0 || HudTransform == nullptr)
	{
		return false;
	}

	Fmatrix LensToView;
	LensToView.mul_43(Device.mView_hud, *HudTransform);

	Fvector Center;
	Bounds.getcenter(Center);
	LensToView.transform_tiny(Center);

	Fvector Normal;
	LensToView.transform_dir(Normal, Fvector().set(0.0f, 0.0f, 1.0f));

	Fvector Point;
	Point.mad(Center, Normal.normalize(), Offset);

	Plane.build(Point, Normal);
	return true;
}
