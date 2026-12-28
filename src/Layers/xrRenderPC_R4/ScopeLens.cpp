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

std::optional<SScopeLensRect> CScopeLens::Project() const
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

	Rect.Min.set(std::max(Rect.Min.x, -1.0f), std::max(Rect.Min.y, -1.0f));
	Rect.Max.set(std::min(Rect.Max.x, 1.0f), std::min(Rect.Max.y, 1.0f));
	return Rect;
}

std::optional<float> CScopeLens::Depth() const
{
	const Fmatrix* HudTransform = Device.ScopeView.GetHudTransform(Device.dwFrame);
	if (CaptureFrame == 0 || Device.dwFrame - CaptureFrame > ScopeLensBounds::MaxAge || HudTransform == nullptr)
	{
		return std::nullopt;
	}

	Fmatrix LensToView;
	LensToView.mul_43(Device.mView_hud, *HudTransform);

	float Result = 0.0f;
	for (int Index = 0; Index < 8; ++Index)
	{
		Fvector Corner;
		Bounds.getpoint(Index, Corner);
		LensToView.transform_tiny(Corner);
		Result = std::max(Result, Corner.z);
	}
	return Result;
}
