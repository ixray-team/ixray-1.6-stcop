#pragma once
#include "PlayerHudUtils.h"
#include <optional>
#include "../Include/xrRender/Kinematics.h"
#include "../Include/xrRender/KinematicsAnimated.h"

class CMotionDef;
class CWeapon;
class IKinematics;
struct attachable_hud_item;

namespace PlayerHudIK
{
	struct SHandsIkFrame;

	namespace HudAttachMarks
	{
		constexpr const char* Ik = "mm_ik";
		constexpr const char* Fingers = "mm_ik_fingers";
	}

	struct SHudVectorSpring
	{
		Fvector Value = {};
		Fvector Velocity = {};
	};

	struct SHudLeftFollow
	{
		Fquaternion Rotation;
		Fvector Position = {};
		Fvector PositionVelocity = {};
		Fvector RotationVelocity = {};
		u32 Frame = u32(-1);
	};

	struct SHudTurnPivot
	{
		Fvector2 Rate = {};
		float LiftSpeed = 0.f;
		SHudVectorSpring Lag;
		SHudVectorSpring Lift;
		float Tilt = 0.f;
		float TiltVelocity = 0.f;
	};

	struct SHudPoseTrack
	{
		IKinematicsAnimated* Model = nullptr;
		MotionID Motion;
		float Speed = 1.f;
		xr_vector<u16> Bones;
		xr_vector<Fquaternion> Reference;
		xr_vector<Fvector> ReferencePos;
	};

	struct SHudShotFingers
	{
		bool Pending = false;
		bool Active = false;
		bool Stopping = false;
		bool Full = false;
		float Weight = 0.f;
		float SinceShot = 0.f;
		u32 BurstShots = 0;
		u32 PrevState = 0;
		float Time = 0.f;
		float First = 0.f;
		float Second = 0.f;
		float Fade = 1.f;
		SHudPoseTrack Track;
	};

	struct SHudEmptyShotFingers
	{
		bool Active = false;
		bool Stopping = false;
		float Fade = 1.f;
		float Time = 0.f;
		float Length = 0.f;
		float Weight = 0.f;
		SHudPoseTrack Hands;
		SHudPoseTrack Item;
	};

	struct SHudHandJump
	{
		u32 StatePrev = 0;
		float FallSpeed = 0.f;
		float Time = 1000.f;
		float Power = 0.f;
		float Weight = 0.f;
		float Velocity = 0.f;
	};

	struct SHudRightTransition
	{
		MotionID Motion;
		float Time = 1000.f;
		float Window = 0.f;
	};

	struct SHudHandsIk
	{
		u16 LeftIkChain[3] = { BI_NONE, BI_NONE, BI_NONE };
		u16 RightIkChain[3] = { BI_NONE, BI_NONE, BI_NONE };
		float LeftIkWeight = 0.f;
		bool LayersIk = false;
		Fmatrix LayersIkOffset = Fidentity;
		SHudVectorSpring LeftSway;
		SHudVectorSpring RightSway;
		SHudTurnPivot TurnPivot;
		SHudShotFingers ShotFingers;
		SHudEmptyShotFingers EmptyShotFingers;
		SHudHandJump HandJump;
		SHudLeftFollow LeftFollow;
		SHudRightTransition RightTransition;

		float RetargetWeight = 0.f;
		Fmatrix RetargetLeftTarget = Fidentity;
		Fmatrix RetargetRightTarget = Fidentity;
		bool RetargetLeftValid = false;
		bool RetargetRightValid = false;

		float LeftHandAttachWeight = 0.f;
		bool LeftHandAttachReaching = false;
		u32 LeftHandAttachSnapFrame = u32(-1);
		float LeftHandAttachHold = 0.f;
		float LeftHandAttachArmWeight = 1.f;
		bool LeftHandAttachAnimatedArm = false;
		bool LeftGripActive = false;
		std::optional<float> GripArmWeight;

		xr_vector<u16> FingerGripBones;
		xr_vector<Fquaternion> FingerPrevRot;
		xr_vector<Fvector> FingerPrevPos;
		xr_vector<Fquaternion> FingerResidualRot;
		xr_vector<Fvector> FingerResidualPos;
		u32 FingerResidualFrame = u32(-1);

		MotionID ArmRetargetMotion;
		xr_vector<Fquaternion> ArmRetargetPose;
		Fmatrix ArmRetargetRootRef = Fidentity;

		MotionID AttachOffsetMotion;
		bool AttachOffsetSampled = false;
		Fmatrix AttachOffsetRef = Fidentity;

		void ResetModel()
		{
			ShotFingers = {};
			EmptyShotFingers = {};
			FingerGripBones.clear();
			ArmRetargetMotion = MotionID();
		}

		void ResetItem()
		{
			GripArmWeight.reset();
			RetargetWeight = 0.f;
			RetargetLeftValid = false;
			RetargetRightValid = false;
			RightTransition = {};
			ArmRetargetMotion = MotionID();
			ShotFingers = {};
			EmptyShotFingers = {};
		}
	};

	struct SHudAimReload
	{
		Fmatrix Ref = Fidentity;
		bool RefValid = false;
		float Weight = 0.f;
		float Release = 1.f;
		float PoseValue = 0.f;
		float PoseVelocity = 0.f;
		float PushValue = 0.f;
		float PushVelocity = 0.f;
		float DropValue = 0.f;
		float DropVelocity = 0.f;

		float Pose() const { return std::clamp(PoseValue, 0.f, 1.f); }
		float Push() const { return std::clamp(PushValue, 0.f, 1.f); }
		float Drop() const { return std::clamp(DropValue, 0.f, 1.f); }

		void ResetPose()
		{
			PoseValue = 0.f;
			PoseVelocity = 0.f;
			PushValue = 0.f;
			PushVelocity = 0.f;
			DropValue = 0.f;
			DropVelocity = 0.f;
		}

		void Reset()
		{
			Weight = 0.f;
			RefValid = false;
			Release = 1.f;
			ResetPose();
		}

		static bool Wanted(const attachable_hud_item* Item);
		void Update(const attachable_hud_item* Item, bool Active, bool Offset, bool Returning);
		void UpdateRelease(float Progress);
	};

	enum class EHudSprintStage : u8
	{
		None,
		Start,
		Loop,
		End,
		Aim
	};

	struct SHudSprintCancel
	{
		bool Active = false;
		float Time = 0.f;
		float Duration = 0.f;
		float Weight = 0.f;
		float Rate = 0.f;
		float Speed = 0.f;
	};

	struct SHudSprintLeftCancel
	{
		bool Active = false;
		float Weight = 0.f;
		float Hold = 1.f;
		float Time = 0.f;
		Fmatrix Relative = Fidentity;
	};

	constexpr const char* SprintStartAlias = "anm_idle_sprint_start";
	constexpr const char* SprintLoopAlias = "anm_idle_sprint";
	constexpr const char* SprintEndAlias = "anm_idle_sprint_end";

	struct SHudSprint
	{
		EHudSprintStage				Stage = EHudSprintStage::None;
		const attachable_hud_item*	Item = nullptr;
		MotionID					StartMotion;
		MotionID					LoopMotion;
		MotionID					EndMotion;
		MotionID					ReferenceMotion;
		bool						LayerSeam = false;
		bool						LeftFree = false;
		SHudSprintLeftCancel		LeftCancel;
		SHudSprintCancel			Cancel;
		u16							Ancor = BI_NONE;
		Fmatrix						LeftWristLast = Fidentity;
		Fmatrix						RightGrip = Fidentity;
		u32							LayerFrame = u32(-1);
		Fmatrix						LayerPrev[2] = { Fidentity, Fidentity };
		Fmatrix						LayerResidual[2] = { Fidentity, Fidentity };
		Fmatrix						BasePrev[2] = { Fidentity, Fidentity };
		Fmatrix						BaseResidual[2] = { Fidentity, Fidentity };
		MotionID					BaseMotion;
		u32							BaseState = 0;
		u32							BaseFrame = u32(-1);
		bool						HandsCut = false;
		float						CutGlue = 0.f;
		float						CutTime = 0.f;
		float						EndPower = 1.f;
		float						Pose = 0.f;
		float						PoseShape = 0.f;
		std::optional<float>		ExitDeviation;
		float						ExitPose = 0.f;
		float						Target = 0.f;
		float						PoseVelocity = 0.f;
		float						Yield = 0.f;
		float						HandWeight = 0.f;
		float						Fade = 1.f;
		float						AimFrom = 0.f;
		float						AimEndFrom = 0.f;
		bool						AimEnd = false;

		static bool		BaseTransform	(IKinematicsAnimated* Model, u16 Bone, Fmatrix& Result);
		static bool		BoneDelta		(IKinematicsAnimated* Model, u16 Bone, Fmatrix& Result);

		bool			Enabled			(IKinematicsAnimated* Model, const attachable_hud_item* Current) const;
		const char*		StageAlias		() const;
		void			Attach			(IKinematicsAnimated* Model, const attachable_hud_item* Current);
		void			Update			(IKinematicsAnimated* Model, const attachable_hud_item* Current, bool Sprinting, bool Aiming);
		void			BeginAim		(IKinematicsAnimated* Model, const attachable_hud_item* Current, CWeapon* Weapon);
		void			UpdateFade		(IKinematicsAnimated* Model, const attachable_hud_item* Current);
		void			UpdateChain		(IKinematicsAnimated* Model, const attachable_hud_item* Current);
		void			UpdatePose		(IKinematicsAnimated* Model, const attachable_hud_item* Current, u16 Ancor);
		void			CutEnd			(IKinematicsAnimated* Model);
		void			SmoothLayer		(SHandsIkFrame& F);
		void			SmoothBase		(IKinematicsAnimated* Model, SHandsIkFrame& F);
		bool			HandsSettling	();
		void			Resolve			(IKinematicsAnimated* Model, const attachable_hud_item* Current);
		bool			Play			(IKinematicsAnimated* Model, const attachable_hud_item* Current, MotionID Motion, bool Loop, float Phase, float Power = 1.f, bool Inertialize = false);
		void			Stop			(IKinematicsAnimated* Model, float Blend);
		void			StopInertial	(IKinematicsAnimated* Model, float Blend);
		float			Progress		(IKinematicsAnimated* Model, MotionID Motion) const;
		bool			PlayEnd			(IKinematicsAnimated* Model, const attachable_hud_item* Current, bool CancelStart);
		void			ApplyCancel		(IKinematicsAnimated* Model);
		void			BeginLeftCancel	();
		float			CancelPower		(IKinematicsAnimated* Model, float Blend) const;
		float			PoseTarget		(IKinematicsAnimated* Model, u16 Ancor);
		static float	LayerDeviation	(IKinematicsAnimated* Model, u16 Ancor);
		static float	DeltaDeviation	(const Fmatrix& Delta);
	};

	constexpr float FingerMarkBlend = 0.3f;

	float GripMarkWeight(const CMotionDef* Def, const char* Mark, float Time, float Length, float Blend, bool& Leaving);
	float AttachMarkWeight(const CMotionDef* Def, const char* Mark, float Time, float Length, float Blend, bool& PreStart);
	bool FingerMarkWeight(const CMotionDef* Def, const char* Mark, float Time, float Blend, float& Grab, float& Release);

	void TransformBone(IKinematics* Model, u16 Bone, const Fmatrix& Delta, u16 ExcludedSubtree = BI_NONE);
	struct UpperArmPose
	{
		float Roll; // Radians about the solved shoulder-to-elbow axis.
		float ElbowBlend;
		Fvector Outward; // Unit vector in model space.
	};

	void SolveLimb(IKinematics* Model, const u16* Chain, const Fmatrix& Target, float Weight, const Fvector& PoleOffset = Fvector().set(0.f, 0.f, 0.f), float ForearmTwistShare = 0.f, float* ForearmTwistAngle = nullptr, const UpperArmPose* ArmPose = nullptr);
}
