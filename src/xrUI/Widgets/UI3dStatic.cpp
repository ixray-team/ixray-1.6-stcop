#include "stdafx.h"
#include "UI3dStatic.h"
#include "../UI3dIconCache.h"
#include "../Include/xrRender/RenderVisual.h"

#include "../xrEngine/device.h"
#include "../xrEngine/vis_common.h"
#include "../xrEngine/Render.h"
#include "../../Include/xrRender/KinematicsAnimated.h"
#include "../../Include/xrRender/Kinematics.h"
#include "../xrEngine/xr_ioc_cmd.h"
#include "../xrUI/UICursor.h"

CUI3dStatic::CUI3dStatic()
{
	fViewportNear = 0.2f;
	fViewportDist = 0.3f;

	fViewportFOV = deg2rad(2.0f);
	fViewportSize = fViewportNear * tanf(fViewportFOV * 0.5f);

	fViewportAspect = (float)Device.TargetHeight / (float)Device.TargetWidth;

	mProject.build_projection(fViewportFOV, fViewportAspect, fViewportNear, 20.0f);

	mView.build_camera_dir(Fidentity.c, Fidentity.k, Fidentity.j);
	mInvView.invert(mView);

	mRotate.set(Fidentity);
	fScaleFactor = 1.0f;

	pCurrentVisual = nullptr;
    m_bCaptMoving = false;
}

CUI3dStatic::~CUI3dStatic()
{
	SetVisual(nullptr);
}

void CUI3dStatic::SetBonesVisible(IKinematics* pVisual)
{
	if (!pCurrentVisual || !pVisual)
	{
		return;
	}

	if (auto pK = pCurrentVisual->dcast_PKinematics())
	{
		if (pK == pVisual)
		{
			CaptureIconBones();
			return;
		}
		pK->LL_SetBonesVisibleAll();

		for (auto& [bonename, bone_id] : *pVisual->LL_Bones())
		{
			if (auto BoneID = pK->LL_BoneID(bonename); BoneID != BI_NONE)
			{
				pK->LL_SetBoneVisible(BoneID, pVisual->LL_GetBoneVisible(bone_id), false);
			}
		}

		pK->CalculateBones_Invalidate();
		pK->CalculateBones(true);
		CaptureIconBones();
	}
}

Fvector2 CUI3dStatic::GetIconViewportSize(const Fvector2& Size) const
{
	const float ViewHeight = 2.0f * fViewportSize * fViewportDist / fViewportNear;
	return {ViewHeight * Size.x / (UI_BASE_WIDTH * fViewportAspect), ViewHeight * Size.y / UI_BASE_HEIGHT};
}

static void GetRealBoundBox(IKinematics* m_model, const Fmatrix& xform, Fbox& bbox, bool IncludeBonesWithoutShapes)
{
	Fmatrix Mbox { }, X { };
	Fvector P { }, A { }, S { };

	for (u16 BoneID = 0, BoneCount = m_model->LL_BoneCount(); BoneID < BoneCount; ++BoneID)
	{
		if (!m_model->LL_GetBoneVisible(BoneID))
		{
			continue;
		}

		auto& BiData = m_model->LL_GetData(BoneID);
		auto& Shape = BiData.shape;

		if (Shape.type == SBoneShape::stNone || !Shape.Valid())
		{
			const auto& Bounds = BiData.obb;
			if (!IncludeBonesWithoutShapes || Bounds.m_halfsize.square_magnitude() <= EPS_S)
			{
				continue;
			}
			Bounds.xform_get(Mbox);
			S = Bounds.m_halfsize;
		}
		else if (Shape.type == Shape.stBox)
		{
			Shape.box.xform_get(Mbox);
			S = Shape.box.m_halfsize;
		}
		else if (Shape.type == Shape.stCylinder)
		{
			auto& Cylinder = Shape.cylinder;

			Mbox.c = Cylinder.m_center;
			Mbox.k = Cylinder.m_direction;

			Fvector::generate_orthonormal_basis(Mbox.k, Mbox.j, Mbox.i);

			S.set(Cylinder.m_radius, Cylinder.m_radius, Cylinder.m_height * 0.5f);
		}
		else if (Shape.type == Shape.stSphere)
		{
			auto& Sphere = Shape.sphere;

			Mbox.translate(Sphere.P);
			S.set(Sphere.R, Sphere.R, Sphere.R);
		}

		auto& BiInstance = m_model->LL_GetBoneInstance(BoneID);

		X.mul_43(xform, BiInstance.mTransform);
		X.mulB_43(Mbox);

		A.set(-S.x, -S.y, -S.z); X.transform_tiny(P, A); bbox.modify(P);
		A.set(-S.x, -S.y, +S.z); X.transform_tiny(P, A); bbox.modify(P);
		A.set(+S.x, -S.y, +S.z); X.transform_tiny(P, A); bbox.modify(P);
		A.set(+S.x, -S.y, -S.z); X.transform_tiny(P, A); bbox.modify(P);
		A.set(-S.x, +S.y, -S.z); X.transform_tiny(P, A); bbox.modify(P);
		A.set(-S.x, +S.y, +S.z); X.transform_tiny(P, A); bbox.modify(P);
		A.set(+S.x, +S.y, +S.z); X.transform_tiny(P, A); bbox.modify(P);
		A.set(+S.x, +S.y, -S.z); X.transform_tiny(P, A); bbox.modify(P);
	}
}

Fbox CUI3dStatic::GetModelBounds(IRenderVisual& Visual, const Fmatrix& Rotation, bool IncludeBonesWithoutShapes)
{
	auto* Model = Visual.dcast_PKinematics();
	Model->CalculateBones_Invalidate();
	Model->CalculateBones(true);

	Fbox Bounds;
	Bounds.invalidate();
	GetRealBoundBox(Model, Rotation, Bounds, IncludeBonesWithoutShapes);
	if (!Bounds.is_valid())
	{
		Bounds = Visual.getVisData().box;
		Bounds.xform(Rotation);
	}
	return Bounds;
}

void CUI3dStatic::Draw()
{
	// PIE has no game render device. Use the static icon without changing the scene camera.
	if (pCurrentVisual && Device.m_pRender)
	{
		ApplyIconBones();

		Frect rect{};
		GetAbsoluteRect(rect);

		if (rect.x1 > UI_BASE_WIDTH || rect.x2 < 0 || rect.y1 > UI_BASE_HEIGHT || rect.y2 < 0)
		{
			return;
		}

		const Fvector2 ViewportSize = GetIconViewportSize(GetWndSize());
		const Fbox mBox = GetModelBounds(*pCurrentVisual, mRotate, UseGeometryBounds);

		Fmatrix translate_matrix = Fidentity;

		mBox.getcenter(translate_matrix.c);
		translate_matrix.c.mul(-1.0f);

		Fmatrix matrix = Fidentity;

		matrix.mulA_44(mRotate);
		matrix.mulA_44(translate_matrix);

		Fvector2 item_size; item_size.set(mBox.max.x - mBox.min.x, mBox.max.y - mBox.min.y);
		constexpr float FitRatio = 0.95f;
		float scale = FitRatio * std::min(std::abs(ViewportSize.x / item_size.x), std::abs(ViewportSize.y / item_size.y)) * fScaleFactor;

		static Fmatrix scale_matrix;

		scale_matrix.scale(scale, scale, scale);
		matrix.mulA_44(scale_matrix);

		Fvector2 Position = GetIconViewportSize({
			rect.left + GetWidth() * (0.5f + IconOffset.x) - UI_BASE_WIDTH * 0.5f,
			UI_BASE_HEIGHT * 0.5f - (rect.top + GetHeight() * (0.5f + IconOffset.y))
		});
		if (AlignIconLeft)
		{
			const float FreeWidth = FitRatio * ViewportSize.x - std::abs(item_size.x * scale);
			Position.x -= 0.5f * std::max(FreeWidth, 0.0f);
		}

		translate_matrix.identity();
		translate_matrix.translate(Position.x, Position.y, fViewportDist);

		matrix.mulA_44(translate_matrix);
		matrix.mulA_44(mInvView);

		Device.vCameraTop.set(Fidentity.j);
		Device.vCameraRight.set(Fidentity.i);
		Device.vCameraDirection.set(Fidentity.k);

		Device.vCameraPosition.set(Fidentity.c);

		// The UI depth buffer is D16: fit near and far around the item, or thin parts z-fight.
		Fvector BoxSize;
		mBox.getsize(BoxSize);
		const float Radius = std::max(0.5f * BoxSize.magnitude() * scale * 1.1f, 1e-5f);
		Fmatrix Project;
		Project.build_projection(fViewportFOV, fViewportAspect, std::max(fViewportDist - Radius, 1e-5f), fViewportDist + Radius);

		Device.mView = mView;
		Device.mProject = Project;

		Device.m_pRender->SetCacheXform(Device.mView, Device.mProject);

		UI().PushScissor(rect);
		
		::Render->set_UI(true);

		pCurrentVisual->getVisData().marker = u32(-1);

		// The last world object may already be destroyed; icons use fixed UI lighting.
		::Render->set_Object(nullptr);
		::Render->set_Transform(&matrix);
		::Render->add_Visual(pCurrentVisual, true);

		Fcolor static_color { };
		static_color.set(GetTextureColor());

		::Render->set_UI(false);
		::Render->RenderUI(&static_color);

		UI().PopScissor();

		Device.vCameraPosition.set(Device.vCameraPosition_saved);

		Device.vCameraDirection.set(Device.vCameraDirection_saved);
		Device.vCameraRight.set(Device.vCameraRight_saved);
		Device.vCameraTop.set(Device.vCameraTop_saved);

		Device.mView = Device.mView_saved;
		Device.mProject = Device.mProject_saved;

		Device.m_pRender->SetCacheXform(Device.mView, Device.mProject);

		CUIWindow::Draw();
		return;
	}
	
	inherited::Draw ();
}

Fvector CUI3dStatic::GetXYZ() const
{
	static Fvector rotate_vector{};
	mRotate.getXYZ(rotate_vector);

	return rotate_vector;
}

Fvector CUI3dStatic::GetHPB() const
{
	static Fvector rotate_vector{};
	mRotate.getHPB(rotate_vector);

	return rotate_vector;
}

void CUI3dStatic::SetVisual(const shared_str& cVisualName)
{
	ReleaseVisual();

	if (!cVisualName)
	{
		return;
	}

    pCurrentVisual = ::Render->model_Create(*cVisualName);

	if (pCurrentVisual == nullptr)
	{
		return;
	}
	if (!pCurrentVisual->dcast_PKinematics())
	{
		::Render->model_Delete(pCurrentVisual);
		pCurrentVisual = nullptr;
		return;
	}

	if (auto pKa = pCurrentVisual->dcast_PKinematicsAnimated())
	{
		auto MotionID = pKa->ID_Cycle_Safe("idle");

		if (!MotionID)
		{
			MotionID.set(0, 0);
		}

		pKa->PlayCycle(MotionID, false);
	}

	pCurrentVisual->dcast_PKinematics()->CalculateBones_Invalidate();
	pCurrentVisual->dcast_PKinematics()->CalculateBones(true);
}

void CUI3dStatic::SetVisual(IRenderVisual* pVisual)
{
	ReleaseVisual();

	if (!pVisual) 
	{
		return;
	}

	pCurrentVisual = ::Render->model_Duplicate(pVisual);
	
	if (auto pK = pCurrentVisual->dcast_PKinematics())
	{
		pK->LL_SetBonesVisible(pVisual->dcast_PKinematics()->LL_GetBonesVisible());
	}

	if (auto pKa = pCurrentVisual->dcast_PKinematicsAnimated())
	{
		auto MotionID = pKa->ID_Cycle_Safe("idle");

		if (!MotionID)
		{
			MotionID.set(0, 0);
		}

		pKa->PlayCycle(MotionID, false);
	}
}

void CUI3dStatic::ReleaseVisual()
{
	if (pCurrentVisual)
	{
		if (IsCachedIcon)
		{
			UI3dIconCache::Instance().Release(pCurrentVisual);
		}
		else
		{
			::Render->model_Delete(pCurrentVisual);
		}
		pCurrentVisual = nullptr;
	}
	IsCachedIcon = false;
}

void CUI3dStatic::SetIconVisual(const shared_str& Name)
{
	if (IsCachedIcon && UI3dIconCache::Instance().Matches(pCurrentVisual, Name))
	{
		pCurrentVisual->dcast_PKinematics()->LL_SetBonesVisibleAll();
		CaptureIconBones();
		return;
	}
	auto* Visual = UI3dIconCache::Instance().Acquire(Name);
	ReleaseVisual();
	pCurrentVisual = Visual;
	IsCachedIcon = pCurrentVisual != nullptr;
	if (IsCachedIcon)
	{
		pCurrentVisual->dcast_PKinematics()->LL_SetBonesVisibleAll();
		CaptureIconBones();
	}
}

void CUI3dStatic::CaptureIconBones()
{
	if (IsCachedIcon)
	{
		IconBones = pCurrentVisual->dcast_PKinematics()->LL_GetBonesVisible();
	}
}

void CUI3dStatic::ApplyIconBones()
{
	if (IsCachedIcon)
	{
		auto* Kinematics = pCurrentVisual->dcast_PKinematics();
		Kinematics->LL_SetBonesVisible(IconBones);
		Kinematics->CalculateBones_Invalidate();
	}
}

IRenderVisual* CUI3dStatic::GetVisual()
{
	ApplyIconBones();
	return pCurrentVisual;
}
