#include "StdAfx.h"
#include "Vehicles/Car/Car.h"
#include "Actor.h"
#include "Inventory.h"
#include "CustomDevice.h"
#include "SimpleDetector.h"
#include "player_hud.h"
#include "../Include/xrRender/Kinematics.h"
#include "../Include/xrRender/RenderVisual.h"
#include "../xrEngine/Render.h"
#include "../xrEngine/bone.h"

namespace
{
	// Gunslinger HUD meshes are exported in the hand pose. Find the casing's
	// axes once in bone space, independently of the animated hand pivot.
	u16 DetectorMountFrame(IKinematics& Model, Fmatrix& BodyToMount, bool CorrectRoll)
	{
		u16 Body = Model.LL_BoneID("body");
		if (Body == BI_NONE)
		{
			Body = Model.LL_BoneID("wpn_body");
		}
		if (Body == BI_NONE)
		{
			return BI_NONE;
		}

		const Fobb& Box = Model.LL_GetBox(Body);
		const Fvector& Size = Box.m_halfsize;
		const float HalfLength = std::max({Size.x, Size.y, Size.z});
		// Stock models already use the dashboard pivot (14-15 cm long).
		if (HalfLength < 0.09f || HalfLength > 0.14f)
		{
			return BI_NONE;
		}

		u16 Hinge = Model.LL_BoneID("cover");
		if (Hinge == BI_NONE)
		{
			Hinge = Model.LL_BoneID("lid");
		}
		const u16 Right = Model.LL_BoneID("light_bone_1");
		const u16 Left = Model.LL_BoneID("light_bone_2");
		for (u16 Bone : {Hinge, Right, Left})
		{
			if (Bone == BI_NONE || Model.LL_GetData(Bone).GetParentID() != Body)
			{
				return BI_NONE;
			}
		}

		// Long axis towards the hinge, middle axis towards the right LED.
		struct Axis
		{
			float Extent;
			Fvector Direction;
		};
		Axis Axes[] = {{Size.x, Box.m_rotate.i}, {Size.y, Box.m_rotate.j}, {Size.z, Box.m_rotate.k}};
		std::sort(Axes, Axes + 3, [](const Axis& A, const Axis& B) { return A.Extent < B.Extent; });
		Fmatrix Frame = Fidentity;
		Frame.i = Axes[1].Direction;
		Frame.k = Axes[2].Direction;
		const Fvector ToHinge = Fvector().sub(Model.LL_GetData(Hinge).bind_transform.c, Box.m_translate);
		const Fvector ToRight = Fvector().sub(Model.LL_GetData(Right).bind_transform.c, Model.LL_GetData(Left).bind_transform.c);
		if (Frame.k.dotproduct(ToHinge) < 0.f)
		{
			Frame.k.invert();
		}
		if (Frame.i.dotproduct(ToRight) < 0.f)
		{
			Frame.i.invert();
		}
		Frame.j.crossproduct(Frame.k, Frame.i);
		Frame.c.mad(Box.m_translate, Frame.j, -Axes[0].Extent);
		Fmatrix Scale;
		constexpr float StockHalfLength = 0.072f;
		const float Ratio = StockHalfLength / HalfLength;
		Scale.scale(Ratio, Ratio, Ratio);
		BodyToMount.mul_43(Scale, Fmatrix().invert(Frame));
		if (CorrectRoll)
		{
			BodyToMount.mulA_43(Fmatrix().rotateZ(-PI * 0.5f));
		}
		return Body;
	}
}

// An artefact detector mounted in a car keeps the normal inventory item, so the
// scanning logic, battery, sounds and item UI stay shared with the hands. The
// car supplies a world transform and draws the HUD model in the scene instead of
// the first-person HUD pass; the model is kept in a separate pooled HUD item and
// is not attached to the hand slots.

void CCar::LoadDetectorDefinitions(CInifile* ini, IKinematics* pKinematics)
{
	DetectorBone = BI_NONE;
	DetectorOffset.set(0.f, 0.f, 0.f);
	DetectorRotation.set(0.f, 0.f, 0.f);

	if (ini == nullptr || pKinematics == nullptr || !ini->section_exist("car_definition"))
		return;

	if (!ini->line_exist("car_definition", "detector_bone"))
		return;

	const char* BoneName = ini->r_string("car_definition", "detector_bone");
	const u16 Bone = pKinematics->LL_BoneID(BoneName);
	if (Bone == BI_NONE)
	{
		Msg("! [%s] detector_bone '%s' not found, detector mount disabled", cNameSect_str(), BoneName);
		return;
	}

	DetectorBone = Bone;
	DetectorOffset = ini->read_if_exists<Fvector3>("car_definition", "detector_offset", Fvector().set(0.f, 0.f, 0.f));
	DetectorRotation = ini->read_if_exists<Fvector3>("car_definition", "detector_rotation", Fvector().set(0.f, 0.f, 0.f));
}

Fmatrix CCar::CalcDetectorWorld() const
{
	Fmatrix Result = Fidentity;

	IKinematics* Kinematics = PKinematics(Visual());
	if (Kinematics == nullptr || DetectorBone == BI_NONE)
		return Result;

	// The bone only supplies a static anchor point. Its live rotation is
	// deliberately ignored, so steering the wheel or moving a door does not
	// turn the detector.
	Fmatrix Local;
	Local.setXYZ(deg2rad(DetectorRotation.x), deg2rad(DetectorRotation.y), deg2rad(DetectorRotation.z));
	Local.c.set(Kinematics->LL_GetTransform(DetectorBone).c);
	Local.c.add(DetectorOffset);

	Result.mul_43(XFORM(), Local);
	return Result;
}

void CCar::UpdateDetectorTransform()
{
	if (MountedDetector == nullptr)
		return;

	if (!HasDetectorMount() || b_exploded)
	{
		UnmountDetector(true);
		return;
	}

	// The mounted device is always the item in the local actor's device slot.
	// A slot change, drop or destruction removes the mount silently.
	CActor* Actor = OwnerActor();
	PIItem Item = Actor != nullptr ? Actor->inventory().ItemFromSlot(DEVICE_SLOT) : nullptr;
	if (Item == nullptr || Item->cast_custom_device() != MountedDetector)
	{
		UnmountDetector(true);
		return;
	}

	// The mounted model is not in the hand slots, so the HUD update does not
	// advance it. Drive its transform, tracks and bones from the car frame; this
	// also keeps the world-space panel attached to the screen bone.
	if (attachable_hud_item* Data = MountedDetector->HudItemData())
	{
		if (Data->m_model != nullptr)
		{
			Data->update(true);
			DetectorWorldXform = CalcDetectorWorld();
			if (DetectorBody != BI_NONE)
			{
				// Cancel only the live casing pose. Lid and screen animations stay local.
				DetectorWorldXform.mulB_43(DetectorBodyToMount);
				DetectorWorldXform.mulB_43(Fmatrix().invert(Data->m_model->LL_GetTransform(DetectorBody)));
			}
			MountedDetector->SetCarMountTransform(DetectorWorldXform);
			Data->m_item_transform = g_player_hud->ToHud(DetectorWorldXform);
		}
	}
}

void CCar::RenderDetector()
{
	if (MountedDetector == nullptr || !MountedDetector->UsesWorldHudModel())
		return;

	attachable_hud_item* Data = MountedDetector->HudItemData();
	if (Data == nullptr || Data->m_model == nullptr)
		return;

	if (::Render->phase != IRender_interface::PHASE_NORMAL)
		return;

	Data->m_model->CalculateBones(true);

	// set_Transform takes a non-const reference.
	Fmatrix Transform = DetectorWorldXform;
	::Render->set_Transform(Transform);
	::Render->add_Visual(Data->m_model->dcast_RenderVisual(), true);
}

void CCar::ToggleDetectorInCar()
{
	if (!HasDetectorMount())
		return;

	if (MountedDetector != nullptr)
	{
		UnmountDetector(false);
		return;
	}

	CActor* Actor = OwnerActor();
	if (Actor == nullptr)
		return;

	PIItem Item = Actor->inventory().ItemFromSlot(DEVICE_SLOT);
	CCustomDevice* Detector = Item != nullptr ? Item->cast_custom_device() : nullptr;
	if (Detector == nullptr)
		return;

	if (Detector->MountInCar(this))
	{
		MountedDetector = Detector;
		const bool CorrectRoll = smart_cast<CSimpleDetector*>(Detector) != nullptr;
		DetectorBody = DetectorMountFrame(*Detector->HudItemData()->m_model, DetectorBodyToMount, CorrectRoll);
		UpdateDetectorTransform();
	}
}

void CCar::UnmountDetector(bool Silent)
{
	CCustomDevice* Detector = MountedDetector;
	if (Detector == nullptr)
		return;

	// Clear the car-side pointer first: the device notifies the car again while
	// leaving, and that notification must find nothing to unmount.
	MountedDetector = nullptr;
	Detector->UnmountFromCar(Silent);
}

void CCar::ForgetDetectorMount()
{
	MountedDetector = nullptr;
}
