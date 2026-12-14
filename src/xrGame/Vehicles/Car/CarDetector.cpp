#include "StdAfx.h"
#include "Vehicles/Car/Car.h"
#include "Actor.h"
#include "Inventory.h"
#include "CustomDevice.h"
#include "player_hud.h"
#include "../Include/xrRender/Kinematics.h"
#include "../Include/xrRender/RenderVisual.h"
#include "../xrEngine/Render.h"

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

	DetectorWorldXform = CalcDetectorWorld();
	MountedDetector->SetCarMountTransform(DetectorWorldXform);

	// The mounted model is not in the hand slots, so the HUD update does not
	// advance it. Drive its transform, tracks and bones from the car frame; this
	// also keeps the world-space panel attached to the screen bone.
	if (attachable_hud_item* Data = MountedDetector->HudItemData())
	{
		if (Data->m_model != nullptr)
		{
			Data->update(true);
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
		// The first render can happen before the next UpdateEx, so do not leave
		// the car with an identity detector transform for one frame.
		DetectorWorldXform = CalcDetectorWorld();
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
