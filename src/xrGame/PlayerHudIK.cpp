#include "StdAfx.h"
#include "CameraRig.h"
#include "PlayerHudIK.h"
#include "Actor.h"
#include "Weapon.h"
#include "Inventory.h"
#include "CharacterPhysicsSupport.h"
#include "PHMovementControl.h"
#include "Level.h"
#include "player_hud.h"
#include "../xrEngine/CameraBase.h"
#include "../xrEngine/ObjectAnimator.h"
#include "../Include/xrRender/Kinematics.h"
#include "PlayerHudUtils.h"
#include "../xrPhysics/matrix_utils.h"
#include "HudItem.h"
#include "ActorEffector.h"
#include "InertionData.h"
#include "WeaponBinoculars.h"
#include "WeaponPistol.h"
#include "../xrEngine/motion.h"

using namespace PlayerHudIK;

namespace
{
	constexpr float AncorDeviationDistance = 0.1f;
	constexpr float AncorDeviationAngle = PI / 6.f;
	constexpr float NearPoseRange = 0.7f;
	constexpr float TwistResyncAngle = PI * 0.75f;
	constexpr float ReachSlack = 0.995f;
	constexpr int ReachIterations = 4;
	constexpr float ItemBoneDetachStart = 0.01f;
	constexpr float ItemBoneDetachRange = 0.03f;
	constexpr float FingerJumpAngle = 8.f * PI / 180.f;
	constexpr float FingerJumpAngleSpeed = 400.f * PI / 180.f;
	constexpr float FingerJumpDistance = 0.002f;
	constexpr float FingerJumpSpeed = 0.1f;
	constexpr float HandJumpImpulseTime = 0.15f;
	constexpr float HandJumpLandingSpeed = 6.f;
	constexpr float HandBobScale = 100.f;
	constexpr float AttachHoldMin = 0.3f;
	constexpr float AttachHoldPad = 0.05f;
	constexpr float AttachReleaseMin = 0.2f;
	constexpr float AttachShownWeight = 0.99f;
	constexpr float MinFadeTime = 0.1f;
	constexpr float MinBlendTime = 0.01f;
	constexpr float DefaultSprintBlend = 0.2f;
	constexpr float SprintPoseOvershoot = 0.25f;
	constexpr float SprintCutStretch = 1.5f;
	constexpr float SprintAimMaxFrom = 0.5f;
	constexpr float SprintAimMaxEndFrom = 0.9f;
	constexpr float SprintFadeEnd = 0.002f;
	constexpr u32 SprintMaxBlends = 3;
}

namespace PlayerHudIK
{
	void TransformBone(IKinematics* model, u16 bone, const Fmatrix& delta, u16 ExcludedSubtree)
	{
		if (bone == ExcludedSubtree)
		{
			return;
		}

		CBoneInstance& instance = model->LL_GetBoneInstance(bone);
		CBoneData& data = model->LL_GetData(bone);
		instance.mTransform.mulA_43(delta);
		instance.mRenderTransform.mul_43(instance.mTransform, data.m2b_transform);

		for (CBoneData* child : data.children)
		{
			TransformBone(model, child->GetSelfID(), delta, ExcludedSubtree);
		}
	}

	static Fmatrix hud_rotation_about(Fmatrix Rotation, const Fvector& Pivot)
	{
		Fvector Rotated;
		Rotation.transform_dir(Rotated, Pivot);
		Rotation.c.sub(Pivot, Rotated);
		return Rotation;
	}

	static void rig_rotate_bone(IKinematics* model, u16 bone, const Fvector& pivot, Fvector from, Fvector to)
	{
		from.normalize_safe();
		to.normalize_safe();

		Fvector axis;
		axis.crossproduct(from, to);
		const float sin = axis.magnitude();
		if (sin > EPS_S)
		{
			TransformBone(model, bone, hud_rotation_about(Fmatrix().rotation(axis.div(sin), atan2f(sin, from.dotproduct(to))), pivot));
		}
	}

	void SolveLimb(IKinematics* model, const u16* chain, const Fmatrix& target, float weight, const Fvector& PoleOffset, float ForearmTwistShare, float* ForearmTwistAngle, const UpperArmPose* ArmPose)
	{
		if (weight <= EPS || chain[0] == BI_NONE || chain[1] == BI_NONE || chain[2] == BI_NONE)
		{
			return;
		}

		const Fvector root = model->LL_GetTransform(chain[0]).c;
		const Fvector joint = model->LL_GetTransform(chain[1]).c;
		const Fvector end = model->LL_GetTransform(chain[2]).c;
		const float upper = root.distance_to(joint);
		const float lower = joint.distance_to(end);

		Fvector dir;
		dir.sub(Fvector().lerp(end, target.c, weight), root);
		const float length = dir.magnitude();
		if (upper <= EPS_L || lower <= EPS_L || length <= EPS_L)
		{
			return;
		}

		dir.div(length);
		const float reach = std::clamp(length, std::abs(upper - lower) + EPS_L, upper + lower - EPS_L);

		Fvector pole;
		pole.sub(joint, root).add(PoleOffset);
		Fvector rest = Fvector().sub(end, root).normalize_safe();
		pole.mad(rest, -pole.dotproduct(rest));
		Fvector axis;
		axis.crossproduct(rest, dir);
		if (const float sin = axis.magnitude(); sin > EPS_S)
		{
			Fmatrix().rotation(axis.div(sin), atan2f(sin, rest.dotproduct(dir))).transform_dir(pole);
		}

		pole.mad(dir, -pole.dotproduct(dir));
		if (pole.square_magnitude() <= EPS_S)
		{
			return;
		}

		pole.normalize();
		if (ArmPose && ArmPose->ElbowBlend > EPS_L)
		{
			// Swivel about the reach line, preserving the elbow circle and bend.
			// Use only the lateral component: it vanishes smoothly when reaching
			// sideways, where normalizing the projected outward vector would flip.
			Fvector Lateral;
			Lateral.crossproduct(dir, pole);
			const float Side = std::clamp(Lateral.dotproduct(ArmPose->Outward), -1.f, 1.f);
			const float Swivel = asinf(Side) * ArmPose->ElbowBlend * weight;
			Fmatrix().rotation(dir, Swivel).transform_dir(pole);
		}
		const float cos = std::clamp((upper * upper + reach * reach - lower * lower) / (2.f * upper * reach), -1.f, 1.f);

		Fvector new_joint;
		new_joint.mad(root, dir, cos * upper).mad(pole, _sqrt(1.f - cos * cos) * upper);
		rig_rotate_bone(model, chain[0], root, Fvector().sub(joint, root), Fvector().sub(new_joint, root));
		if (ArmPose && fabsf(ArmPose->Roll) > EPS_L)
		{
			// Roll before aiming the forearm. The elbow stays on the axis and
			// the following swing restores the wrist before measuring its residual twist.
			Fvector UpperAxis;
			UpperAxis.sub(new_joint, root).normalize();
			TransformBone(model, chain[0], hud_rotation_about(Fmatrix().rotation(UpperAxis, ArmPose->Roll * weight), root));
		}
		rig_rotate_bone(model, chain[1], new_joint, Fvector().sub(model->LL_GetTransform(chain[2]).c, new_joint), Fvector().mad(root, dir, reach).sub(new_joint));

		const float Share = std::clamp(ForearmTwistShare, 0.f, 1.f);
		const Fmatrix& hand = model->LL_GetTransform(chain[2]);
		Fquaternion q_from, q_to, q_blend;
		q_from.set(hand);
		q_to.set(target);
		q_blend.slerp(q_from, q_to, weight);

		Fmatrix desired;
		desired.rotation(q_blend);
		desired.c = hand.c;

		if (Share > EPS_L)
		{
			const Fvector ForearmStart = model->LL_GetTransform(chain[1]).c;
			const Fvector ForearmEnd = model->LL_GetTransform(chain[2]).c;
			Fvector ForearmAxis;
			ForearmAxis.sub(ForearmEnd, ForearmStart);
			if (ForearmAxis.magnitude() > EPS_L)
			{
				ForearmAxis.normalize();
				const Fquaternion DeltaQuat = Fquaternion().set(Fmatrix().mul_43(desired, Fmatrix().invert(hand)));
				const float TwistSin = -(DeltaQuat.x * ForearmAxis.x + DeltaQuat.y * ForearmAxis.y + DeltaQuat.z * ForearmAxis.z);
				if (fabsf(TwistSin) > EPS_L || fabsf(DeltaQuat.w) > EPS_L)
				{
					float TwistAngle = angle_normalize_signed(2.f * atan2f(TwistSin, DeltaQuat.w));
					if (ForearmTwistAngle != nullptr)
					{
						const float Delta = angle_normalize_signed(TwistAngle - *ForearmTwistAngle);
						*ForearmTwistAngle = fabsf(Delta) > TwistResyncAngle ? TwistAngle : *ForearmTwistAngle + Delta;
						TwistAngle = std::clamp(*ForearmTwistAngle, -PI, PI);
					}

					const float RollAngle = TwistAngle * Share;
					if (fabsf(RollAngle) > EPS_L)
					{
						TransformBone(model, chain[1], hud_rotation_about(Fmatrix().rotation(ForearmAxis, RollAngle), ForearmStart));
					}
				}
			}
		}

		const Fmatrix& handAfter = model->LL_GetTransform(chain[2]);
		desired.c = handAfter.c;

		Fmatrix delta;
		delta.mul_43(desired, Fmatrix().invert(handAfter));
		TransformBone(model, chain[2], delta);
	}
}

void attachable_hud_item::UpdateAttachGrip()
{
	IkMark = HudAttachMarks::Ik;
	FingersMark = HudAttachMarks::Fingers;
	if (m_parent_hud_item != nullptr)
	{
		m_parent_hud_item->item().FindAttachMarks(IkMark, FingersMark);
	}

	const bool HasGripArm = m_parent->GripArmItem(this) != nullptr;
	if (HasGripArm == GripArm)
	{
		return;
	}

	GripArm = HasGripArm;
	GripIdleReference = nullptr;
	if (GripArm)
	{
		if (const player_hud_motion* base = m_hand_motions.find_motion("anm_idle"); base != nullptr && !base->m_animations.empty())
		{
			GripIdleReference = base->m_animations[0].name;
		}
	}

	LeftHandAttachRefTried = false;
	LeftHandAttachRefValid = false;
	FingerGripPoseMotion = nullptr;
}

xr_vector<u16> player_hud::left_arm_blend_bones() const
{
	xr_vector<u16> bones;
	if (m_model == nullptr || Ik.LeftIkChain[0] == BI_NONE || Ik.LeftIkChain[1] == BI_NONE)
	{
		return bones;
	}

	IKinematics* kinematics = m_model->dcast_PKinematics();
	const u16 clavicle = kinematics->LL_GetData(Ik.LeftIkChain[0]).GetParentID();
	if (clavicle != BI_NONE && clavicle != kinematics->LL_GetBoneRoot())
	{
		bones.push_back(clavicle);
	}

	bones.push_back(Ik.LeftIkChain[0]);
	bones.push_back(Ik.LeftIkChain[1]);
	return bones;
}

EHudAttachMotion attachable_hud_item::LeftHandAttachMotionMode(const shared_str& motion) const
{
	shared_str reference;
	if (RetargetMode(motion, reference))
	{
		return EHudAttachMotion::None;
	}

	if (hud_motion_listed(LeftHandAttachAnimatedArmMotions, motion))
	{
		return EHudAttachMotion::AnimatedArm;
	}

	return hud_motion_listed(LeftHandAttachMotions, motion) ? EHudAttachMotion::Attach : EHudAttachMotion::None;
}

static bool hud_is_idle(const shared_str& Motion)
{
	return xr_string_view(Motion.c_str()).starts_with("anm_idle");
}

static float hud_motion_amount(IKinematicsAnimated* ka, MotionID motion)
{
	float amount = 0.f;
	float total = 0.f;
	for (u32 i = 0, count = ka->LL_PartBlendsCount(0); i < count; i++)
	{
		const CBlend* B = ka->LL_PartBlend(0, i);
		if (B != nullptr && B->channel == 0)
		{
			total += B->Weight();
			if (B->motionID == motion)
			{
				amount += B->Weight();
			}
		}
	}

	return total > EPS ? amount / total : 0.f;
}

static float hud_motion_time(IKinematicsAnimated* ka, MotionID motion, u8 channel = 0)
{
	float time = -1.f;
	float amount = -1.f;
	for (u32 i = 0, count = ka->LL_PartBlendsCount(0); i < count; i++)
	{
		const CBlend* B = ka->LL_PartBlend(0, i);
		if (B != nullptr && B->channel == channel && B->motionID == motion && B->blendAmount > amount)
		{
			amount = B->blendAmount;
			time = B->timeCurrent;
		}
	}

	return time;
}

static float hud_mark_time(CMotionDef* def, float motion_time)
{
	const float speed = def->Speed();
	return speed <= EPS || fsimilar(speed, 1.f) ? motion_time : motion_time / speed;
}

static float hud_mark_ramp(float delta, float blend)
{
	return blend > EPS ? std::clamp(delta / blend, 0.f, 1.f) : (delta >= 0.f ? 1.f : 0.f);
}

struct SHudMarkSpan
{
	const motion_marks::interval*	First = nullptr;
	const motion_marks::interval*	Active = nullptr;
};

static SHudMarkSpan hud_mark_span(const CMotionDef* def, const char* name, float time)
{
	SHudMarkSpan span;
	for (const motion_marks& marks : def->marks)
	{
		if (xr_strcmp(marks.name, name) != 0)
		{
			continue;
		}

		for (const motion_marks::interval& interval : marks.intervals)
		{
			if (span.First == nullptr || interval.first < span.First->first)
			{
				span.First = &interval;
			}

			if (interval.first <= time && (span.Active == nullptr || interval.first > span.Active->first))
			{
				span.Active = &interval;
			}
		}
	}

	return span;
}

float PlayerHudIK::GripMarkWeight(const CMotionDef* Def, const char* Mark, float Time, float Length, float Blend, bool& Leaving)
{
	const SHudMarkSpan Span = hud_mark_span(Def, Mark, Time);
	Leaving = Span.Active != nullptr && (Time < Span.Active->second || Span.Active->second >= Length - EPS_L);
	if (Leaving)
	{
		return 1.f - hud_mark_ramp(Time - Span.Active->first, Blend);
	}

	return Span.Active != nullptr ? hud_mark_ramp(Time - Span.Active->second, Blend) : 1.f;
}

float PlayerHudIK::AttachMarkWeight(const CMotionDef* Def, const char* Mark, float Time, float Length, float Blend, bool& PreStart)
{
	const SHudMarkSpan Span = hud_mark_span(Def, Mark, Time);
	PreStart = false;
	if (Span.Active == nullptr)
	{
		PreStart = true;
		return 1.f;
	}

	if (Span.Active->second >= Length - EPS_L || Time < Span.Active->second)
	{
		PreStart = Span.Active == Span.First;
		return PreStart ? 1.f - hud_mark_ramp(Time - Span.Active->first, Blend) : 0.f;
	}

	return hud_mark_ramp(Time - Span.Active->second, Blend);
}

bool PlayerHudIK::FingerMarkWeight(const CMotionDef* Def, const char* Mark, float Time, float Blend, float& Grab, float& Release)
{
	const SHudMarkSpan Span = hud_mark_span(Def, Mark, Time);
	Grab = 0.f;
	Release = 0.f;
	if (Span.Active != nullptr && Time <= Span.Active->second)
	{
		return false;
	}

	float Next = flt_max;
	for (const motion_marks& Marks : Def->marks)
	{
		if (xr_strcmp(Marks.name, Mark) != 0)
		{
			continue;
		}

		for (const motion_marks::interval& It : Marks.intervals)
		{
			if (It.first > Time && It.first < Next)
			{
				Next = It.first;
			}
		}
	}

	Grab = Span.Active != nullptr ? hud_mark_ramp(Time - Span.Active->second, Blend) : 1.f;
	Release = Next < flt_max ? 1.f - hud_mark_ramp(Time - (Next - Blend), Blend) : 1.f;
	return true;
}

static void hud_blend_target(Fmatrix& target, const Fmatrix& held, float weight)
{
	Fquaternion q_blend;
	q_blend.slerp(Fquaternion().set(target), Fquaternion().set(held), weight);
	const Fvector position = Fvector().lerp(target.c, held.c, weight);
	target.rotation(q_blend);
	target.c = position;
}

static Fmatrix hud_weighted_transform(const Fmatrix& Transform, float Weight)
{
	Fmatrix Result = Transform;
	Result.rotation(Fquaternion().slerp(Fquaternion().identity(), Fquaternion().set(Transform), Weight));
	Result.c.mul(Transform.c, Weight);
	return Result;
}

static Fmatrix hud_bone_local(IKinematics* model, u16 bone)
{
	return Fmatrix().mul_43(Fmatrix().invert(model->LL_GetTransform(model->LL_GetData(bone).GetParentID())), model->LL_GetTransform(bone));
}

static xr_vector<u16> hud_bone_descendants(IKinematics* kinematics, u16 bone, u16 exclude)
{
	xr_vector<u16> bones = { bone };
	for (size_t i = 0; i < bones.size(); ++i)
	{
		for (CBoneData* child : kinematics->LL_GetData(bones[i]).children)
		{
			if (child->GetSelfID() != exclude)
			{
				bones.push_back(child->GetSelfID());
			}
		}
	}

	bones.erase(bones.begin());
	return bones;
}

static bool hud_motion_relative(IKinematicsAnimated* Model, MotionID Motion, float Time, u16 From, u16 To, Fmatrix& Result)
{
	Fmatrix FromMs, ToMs;
	if (!Model->LL_GetMotionBoneTransform(Motion, Time, From, FromMs) || !Model->LL_GetMotionBoneTransform(Motion, Time, To, ToMs))
	{
		return false;
	}

	Result.mul_43(Fmatrix().invert(FromMs), ToMs);
	return true;
}

static bool hud_motion_local_pose(IKinematicsAnimated* ka, MotionID motion, float time, const xr_vector<u16>& bones, xr_vector<Fquaternion>& pose, xr_vector<Fvector>* positions = nullptr)
{
	pose.clear();
	if (positions != nullptr)
	{
		positions->clear();
	}

	IKinematics* kinematics = ka->dcast_PKinematics();
	for (u16 bone : bones)
	{
		Fmatrix local;
		if (!hud_motion_relative(ka, motion, time, kinematics->LL_GetData(bone).GetParentID(), bone, local))
		{
			pose.clear();
			if (positions != nullptr)
			{
				positions->clear();
			}

			return false;
		}

		pose.push_back(Fquaternion().set(local));
		if (positions != nullptr)
		{
			positions->push_back(local.c);
		}
	}

	return !pose.empty();
}

static float hud_ancor_deviation(const Fmatrix& current, const Fmatrix& reference)
{
	Fquaternion q_current, q_reference;
	q_current.set(current);
	q_reference.set(reference);
	const float dot = std::min(std::abs(q_current.x * q_reference.x + q_current.y * q_reference.y + q_current.z * q_reference.z + q_current.w * q_reference.w), 1.f);
	return std::max(current.c.distance_to(reference.c) / AncorDeviationDistance, 2.f * acosf(dot) / AncorDeviationAngle);
}

static float hud_near_pose(float deviation)
{
	return std::clamp((1.f - deviation) / NearPoseRange, 0.f, 1.f);
}

static MotionID hud_dominant_motion(IKinematicsAnimated* ka, u8 channel = 0)
{
	MotionID motion;
	float amount = 0.f;
	for (u32 i = 0, count = ka->LL_PartBlendsCount(0); i < count; i++)
	{
		const CBlend* B = ka->LL_PartBlend(0, i);
		if (B != nullptr && B->channel == channel && B->blend_state() != CBlend::eFREE_SLOT && B->blendAmount > amount)
		{
			amount = B->blendAmount;
			motion = B->motionID;
		}
	}

	return motion;
}

static float hud_motion_settle(IKinematicsAnimated* ka, const player_hud_motion_container& motions, float settle_time, bool ahead)
{
	xr_vector<MotionID> idles;
	for (const player_hud_motion& motion : motions.m_anims)
	{
		if (hud_is_idle(motion.m_alias_name))
		{
			for (const motion_descr& descr : motion.m_animations)
			{
				idles.push_back(descr.mid);
			}
		}
	}

	float settled = 0.f;
	float total = 0.f;
	for (u32 i = 0, count = ka->LL_PartBlendsCount(0); i < count; i++)
	{
		const CBlend* B = ka->LL_PartBlend(0, i);
		if (B == nullptr || B->channel != 0 || B->blend_state() == CBlend::eFREE_SLOT || B->blendAmount <= 0.f || B->timeTotal <= EPS || std::find(idles.begin(), idles.end(), B->motionID) != idles.end())
		{
			continue;
		}

		if (B->blend_state() == CBlend::eFalloff)
		{
			settled += B->Weight();
		}
		else if (ahead)
		{
			const float speed = std::abs(B->speed) > EPS ? std::abs(B->speed) : 1.f;
			settled += B->Weight() * (1.f - hud_mark_ramp(std::max(B->timeTotal - B->timeCurrent, 0.f) / speed, settle_time));
		}

		total += B->Weight();
	}

	return total > 0.f ? std::clamp(settled / total, 0.f, 1.f) : 0.f;
}

struct SHudFingerHold
{
	MotionID	Motion;
	float		Hold = 0.f;
	float		Idle = 0.f;
	float		Weight = 0.f;
};

static SHudFingerHold hud_finger_hold(IKinematicsAnimated* ka, const shared_str& mark, float blend)
{
	SHudFingerHold result;
	if (ka == nullptr)
	{
		return result;
	}

	float total = 0.f;
	float best = 0.f;
	for (u32 i = 0, count = ka->LL_PartBlendsCount(0); i < count; i++)
	{
		const CBlend* B = ka->LL_PartBlend(0, i);
		if (B == nullptr || B->channel != 0 || B->blend_state() == CBlend::eFREE_SLOT || B->blendAmount <= 0.f)
		{
			continue;
		}

		total += B->Weight();

		CMotionDef* def = ka->LL_GetMotionDef(B->motionID);
		if (def == nullptr || def->marks.empty() || B->Weight() <= best)
		{
			continue;
		}

		const float time = hud_mark_time(def, B->timeCurrent);
		if (hud_mark_span(def, mark.c_str(), time).First == nullptr)
		{
			continue;
		}

		best = B->Weight();
		result.Motion = B->motionID;
		float grab = 0.f;
		float release = 0.f;
		if (!FingerMarkWeight(def, mark.c_str(), time, blend, grab, release))
		{
			result.Idle = 0.f;
			result.Weight = 0.f;
			continue;
		}

		result.Idle = std::min(grab, release);
		result.Weight = std::min(hud_snap(grab), hud_snap_out(release));
	}

	result.Hold = total > 0.f ? best / total : 0.f;
	return result;
}

static const CBlend* hud_mark_blend(IKinematicsAnimated* ka, const shared_str& mark, bool skip_falloff, CMotionDef*& best_def, float& time, float& length)
{
	const CBlend* best = nullptr;
	best_def = nullptr;
	if (ka == nullptr)
	{
		return best;
	}

	for (u32 i = 0, count = ka->LL_PartBlendsCount(0); i < count; i++)
	{
		const CBlend* B = ka->LL_PartBlend(0, i);
		if (B == nullptr || B->channel != 0 || B->blend_state() == CBlend::eFREE_SLOT || B->blendAmount <= 0.f || (best != nullptr && B->blendAmount <= best->blendAmount) || (skip_falloff && B->blend_state() == CBlend::eFalloff))
		{
			continue;
		}

		CMotionDef* def = ka->LL_GetMotionDef(B->motionID);
		if (def == nullptr)
		{
			continue;
		}

		if (std::any_of(def->marks.begin(), def->marks.end(), [&mark](const motion_marks& marks) { return marks.name == mark && !marks.is_empty(); }))
		{
			best = B;
			best_def = def;
		}
	}

	if (best != nullptr)
	{
		CMotion* root = ka->LL_GetRootMotion(best->motionID);
		time = hud_mark_time(best_def, best->timeCurrent);
		length = root != nullptr ? hud_mark_time(best_def, root->GetLength()) : 0.f;
	}

	return best;
}

IKinematicsAnimated* attachable_hud_item::MotionModel() const
{
	return m_model_combined ? m_model->dcast_PKinematicsAnimated() : m_parent->GetModel();
}

MotionID attachable_hud_item::HandsClip(const player_hud_motion& Motion, const motion_descr& Clip) const
{
	MotionID Id = Clip.mid;
	shared_str Reference;
	RetargetLayer(Motion.m_alias_name, Id, Reference);
	return Id;
}

static MotionID hud_item_motion(IKinematicsAnimated* Weapon, const player_hud_motion* Motion, const shared_str& HandsName, bool Fallback)
{
	const MotionID Result = Weapon->ID_Cycle_Safe(Motion->m_base_name != Motion->m_additional_name ? Motion->m_additional_name : HandsName);
	return Result.valid() || !Fallback ? Result : Weapon->ID_Cycle_Safe("idle");
}

bool player_hud::ShellMotion(attachable_hud_item& Item, const shared_str& Alias, u8 Variant, u16 Bone, float Time, Fvector& Linear, Fvector& Angular, Fmatrix* Pose) const
{
	auto* Model = Item.m_model->dcast_PKinematicsAnimated();
	const auto* Motion = Item.m_hand_motions.find_motion(Alias);
	const u8 Index = Motion && Motion->m_animations.size() == 1 ? 0 : Variant;
	if (!Model || !Motion || Index >= Motion->m_animations.size() || Time <= 0.f)
	{
		return false;
	}

	const auto& Clip = Motion->m_animations[Index];
	const MotionID WeaponMotion = Item.m_model_combined ? Clip.mid : hud_item_motion(Model, Motion, Clip.name, false);
	if (!WeaponMotion.valid() || (!Item.m_model_combined && (!m_model || Item.m_attach_place_idx >= m_ancors.size())))
	{
		return false;
	}

	const MotionID Hands = Item.HandsClip(*Motion, Clip);
	auto* WeaponDef = Model->LL_GetMotionDef(WeaponMotion);
	auto* HandsDef = Item.m_model_combined ? nullptr : m_model->LL_GetMotionDef(Hands);
	if (!WeaponDef || (!Item.m_model_combined && !HandsDef))
	{
		return false;
	}

	// Sample both poses in the same HUD frame so camera motion cannot launch the shell.
	const auto Sample = [&](float T, Fmatrix& Transform)
	{
		T *= Motion->m_anim_speed;
		Fmatrix Local;
		if (!Model->LL_GetMotionBoneTransform(WeaponMotion, T * WeaponDef->Speed(), Bone, Local))
		{
			return false;
		}
		Transform.mul_43(Item.m_attach_offset, Local);
		if (HandsDef)
		{
			Fmatrix Anchor;
			if (!m_model->LL_GetMotionBoneTransform(Hands, T * HandsDef->Speed(), m_ancors[Item.m_attach_place_idx], Anchor))
			{
				return false;
			}
			Transform.mulA_43(Anchor);
		}
		return true;
	};

	const float Step = std::min(Time, SAMPLE_SPF * 0.01f);
	Fmatrix Previous, Current;
	if (Step <= EPS_S || !Sample(Time - Step, Previous) || !Sample(Time, Current))
	{
		return false;
	}

	// Differentiate camera-relative positions before adding the world origin.
	Fmatrix ToWorldSpace;
	ToWorldSpace.mul_43(Device.mInv3x4FullTransform, Device.mFullTransform_hud_special);
	ToWorldSpace.c.set(0.f, 0.f, 0.f);
	ToWorldSpace.mulB_43(m_transform);
	if (Pose || !Current.c.similar(Previous.c, EPS))
	{
		ToWorldSpace.transform_dir(Linear, Fvector().sub(Current.c, Previous.c));
		Linear.div(Step);
	}

	if (Pose)
	{
		for (Fmatrix* Frame : { &Previous, &Current })
		{
			Frame->mulA_43(ToWorldSpace);
			Frame->k.normalize_safe();
			Frame->i.crossproduct(Frame->j, Frame->k).normalize_safe();
			Frame->j.crossproduct(Frame->k, Frame->i);
		}
		// X-Ray stores the body axes as rows. Physics expects world-space spin.
		angular_diff(Angular, Fmatrix().mul_43(Previous, Fmatrix().transpose(Current)), Step);
		*Pose = ToWorld(Current);
	}
	return true;
}

bool player_hud::HandAttachRelative(attachable_hud_item* item, MotionID hands_motion, float hands_time, MotionID item_motion, float item_time, Fmatrix& relative, Fmatrix* ancor_ms)
{
	IKinematicsAnimated* weapon = item->m_model->dcast_PKinematicsAnimated();
	if (m_model == nullptr || weapon == nullptr || Ik.LeftIkChain[2] == BI_NONE || item->LeftIkBone == BI_NONE)
	{
		return false;
	}

	Fmatrix ancor, wrist, attach_bone;
	if (!m_model->LL_GetMotionBoneTransform(hands_motion, hands_time, m_ancors[item->m_attach_place_idx], ancor)
		|| !m_model->LL_GetMotionBoneTransform(hands_motion, hands_time, Ik.LeftIkChain[2], wrist)
		|| !weapon->LL_GetMotionBoneTransform(item_motion, item_time, item->LeftIkBone, attach_bone))
	{
		return false;
	}

	Fmatrix attach;
	attach.mul_43(ancor, item->m_attach_offset).mulB_43(attach_bone);
	relative.mul_43(Fmatrix().invert(attach), wrist);
	if (ancor_ms != nullptr)
	{
		ancor_ms->set(ancor);
	}

	return true;
}

bool player_hud::LeftHandAttachReference(attachable_hud_item* item)
{
	IKinematicsAnimated* weapon = item->m_model->dcast_PKinematicsAnimated();
	player_hud_motion* anm = item->m_hand_motions.find_motion(item->LeftHandAttachTarget);
	if (m_model == nullptr || weapon == nullptr || anm == nullptr || anm->m_animations.empty() || Ik.LeftIkChain[2] == BI_NONE)
	{
		return false;
	}

	const motion_descr& M = anm->m_animations[0];
	const MotionID item_motion = hud_item_motion(weapon, anm, M.name, true);

	const float hands_time = std::max(hud_motion_time(m_model, M.mid), 0.f);
	const float item_time = std::max(hud_motion_time(weapon, item_motion), 0.f);
	if (!HandAttachRelative(item, M.mid, hands_time, item_motion, item_time, item->LeftHandAttachRef, &item->LeftHandAttachAncorRef))
	{
		return false;
	}

	const xr_vector<u16> arm_bones = left_arm_subtree();
	hud_motion_local_pose(m_model, M.mid, hands_time, arm_bones, item->LeftHandAttachPoseRef, &item->LeftHandAttachPosRef);
	return !arm_bones.empty() && m_model->LL_GetMotionBoneTransform(M.mid, hands_time, arm_bones[0], item->LeftHandAttachArmRootRef);
}

bool player_hud::RetargetHandTarget(u16 ancor, u16 wrist, MotionID motion, u8 channel, MotionID reference, Fmatrix& result, float strength, float* deviation, const Fmatrix* base)
{
	if (m_model == nullptr || wrist == BI_NONE || !motion.valid() || !reference.valid())
	{
		return false;
	}

	const auto relative = [&](MotionID sample, float at, Fmatrix& out)
	{
		return hud_motion_relative(m_model, sample, at, ancor, wrist, out);
	};

	Fquaternion rotation;
	Fvector position = { 0.f, 0.f, 0.f };
	float total = 0.f;
	for (u32 i = 0, count = m_model->LL_PartBlendsCount(0); i < count; i++)
	{
		const CBlend* B = m_model->LL_PartBlend(0, i);
		Fmatrix sample;
		if (B == nullptr || B->channel != channel || B->blend_state() == CBlend::eFREE_SLOT || B->blendAmount <= 0.f || !(B->additive_ref == reference) || !relative(B->motionID, B->timeCurrent, sample))
		{
			continue;
		}

		const Fquaternion q = Fquaternion().set(sample);
		total += B->Weight();
		const float share = B->Weight() / total;
		if (share >= 1.f)
		{
			rotation = q;
			position = sample.c;
		}
		else
		{
			rotation.slerp(Fquaternion(rotation), q, share);
			position.lerp(position, sample.c, share);
		}
	}

	Fmatrix source, reference_relative, target;
	if (total > 0.f)
	{
		source.rotation(rotation);
		source.c = position;
	}
	else
	{
		const float time = hud_motion_time(m_model, motion, channel);
		if (time < 0.f || !relative(motion, time, source))
		{
			return false;
		}
	}

	const u8 BaseMask = u8(~((1 << channel) | (1 << LAYER_ADDITIVE_CHANNEL)));
	Fmatrix AncorBase, WristBase;
	if (!m_model->LL_GetBoneTransformMasked(ancor, BaseMask, AncorBase) || !m_model->LL_GetBoneTransformMasked(wrist, BaseMask, WristBase) || !relative(reference, 0.f, reference_relative))
	{
		return false;
	}

	target.mul_43(Fmatrix().invert(AncorBase), WristBase);
	if (base != nullptr)
	{
		target.set(*base);
	}

	if (strength < 1.f)
	{
		Fmatrix blended = reference_relative;
		hud_blend_target(blended, source, std::max(strength, 0.f));
		source = blended;
	}

	if (deviation != nullptr)
	{
		*deviation = hud_ancor_deviation(source, reference_relative);
	}

	result.mul_43(source, Fmatrix().mul_43(Fmatrix().invert(reference_relative), target));
	result.c.add(source.c, Fvector().sub(target.c, reference_relative.c));
	return true;
}

static float hud_channel_weight(IKinematicsAnimated* ka, u8 channel)
{
	float weight = 0.f;
	for (u32 i = 0, count = ka->LL_PartBlendsCount(0); i < count; i++)
	{
		const CBlend* B = ka->LL_PartBlend(0, i);
		if (B != nullptr && B->channel == channel && B->blend_state() != CBlend::eFREE_SLOT)
		{
			weight += B->blendAmount;
		}
	}

	return std::clamp(weight, 0.f, 1.f);
}

static u32 hud_channel_blends(IKinematicsAnimated* ka, u8 channel)
{
	u32 count = 0;
	for (u32 i = 0, total = ka->LL_PartBlendsCount(0); i < total; i++)
	{
		const CBlend* B = ka->LL_PartBlend(0, i);
		if (B != nullptr && B->channel == channel && B->blend_state() != CBlend::eFREE_SLOT)
		{
			++count;
		}
	}

	return count;
}

static void HudOverlayHandRelative(IKinematicsAnimated* Model, u16 Ancor, u16 Wrist, const Fmatrix& Base, Fmatrix& Result)
{
	const auto Relative = [&](MotionID Motion, float Time, Fmatrix& Out)
	{
		return hud_motion_relative(Model, Motion, Time, Ancor, Wrist, Out);
	};

	Fquaternion Rotation;
	Rotation.identity();
	Fvector Position = { 0.f, 0.f, 0.f };
	float Total = 0.f;
	for (u32 i = 0, Count = Model->LL_PartBlendsCount(0); i < Count; i++)
	{
		const CBlend* B = Model->LL_PartBlend(0, i);
		Fmatrix Now, Start;
		if (B == nullptr || B->channel != ADDITIVE_CHANNEL || B->blend_state() == CBlend::eFREE_SLOT || B->blendAmount <= 0.f || B->additive_ref.valid() || !Relative(B->motionID, B->timeCurrent, Now) || !Relative(B->motionID, 0.f, Start))
		{
			continue;
		}

		const Fquaternion Delta = Fquaternion().set(Fmatrix().mul_43(Now, Fmatrix().invert(Start)));
		const Fvector Shift = Fvector().sub(Now.c, Start.c);
		const float Weight = B->Weight();
		Total += Weight;
		const float Share = Total > EPS ? Weight / Total : 1.f;
		Rotation.slerp(Fquaternion(Rotation), Delta, Share);
		Position.lerp(Position, Shift, Share);
	}

	if (Total <= 0.f)
	{
		Result.set(Base);
		return;
	}

	const float Amount = std::min(Total, 1.f);
	Rotation.slerp(Fquaternion().identity(), Fquaternion(Rotation), Amount);
	Position.mul(Amount);

	Result.mul_43(Fmatrix().rotation(Rotation), Base);
	Result.c.add(Base.c, Position);
}

static bool HudIdleLayerCorrection(IKinematicsAnimated* Model, const attachable_hud_item* Item, u16 Ancor, float Weight, Fmatrix& Result)
{
	if (Weight <= 0.f || Item->RetargetLayers.empty())
	{
		return false;
	}

	IKinematics* Kinematics = Model->dcast_PKinematics();
	const u16 Parent = Kinematics->LL_GetData(Ancor).GetParentID();
	if (Parent == BI_NONE)
	{
		return false;
	}

	const auto IsLayer = [&](const MotionID& Motion)
	{
		for (const auto& [Alias, Layer] : Item->RetargetLayers)
		{
			if (hud_is_idle(Alias) && Layer.Motion.size() != 0 && Model->ID_Cycle_Safe(Layer.Motion) == Motion)
			{
				return true;
			}
		}

		return false;
	};

	const auto Local = [&](MotionID Motion, float Time, Fmatrix& Out)
	{
		return hud_motion_relative(Model, Motion, Time, Parent, Ancor, Out);
	};

	float Total = 0.f;
	for (u32 i = 0, Count = Model->LL_PartBlendsCount(0); i < Count; i++)
	{
		const CBlend* B = Model->LL_PartBlend(0, i);
		if (B != nullptr && B->channel == ADDITIVE_CHANNEL && B->blend_state() != CBlend::eFREE_SLOT)
		{
			Total += B->Weight();
		}
	}

	Fquaternion Rotation;
	Rotation.identity();
	Fvector Shift = { 0.f, 0.f, 0.f };
	bool Found = false;
	for (u32 i = 0, Count = Model->LL_PartBlendsCount(0); i < Count; i++)
	{
		const CBlend* B = Model->LL_PartBlend(0, i);
		Fmatrix Now, Start;
		if (B == nullptr || B->channel != ADDITIVE_CHANNEL || B->blend_state() == CBlend::eFREE_SLOT || B->blendAmount <= 0.f || !IsLayer(B->motionID))
		{
			continue;
		}

		if (!Local(B->motionID, B->timeCurrent, Now) || !Local(B->additive_ref.valid() ? B->additive_ref : B->motionID, 0.f, Start))
		{
			continue;
		}

		const float Share = Weight * B->Weight() / std::max(Total, 1.f);
		Fquaternion Step;
		Step.slerp(Fquaternion().identity(), Fquaternion().set(Fmatrix().mul_43(Fmatrix().invert(Start), Now)), Share);
		Rotation.set(Fquaternion().mul(Rotation, Step));
		Shift.mad(Fvector().sub(Now.c, Start.c), Share);
		Found = true;
	}

	if (!Found)
	{
		return false;
	}

	const Fmatrix ParentMs = Kinematics->LL_GetTransform(Parent);
	const Fmatrix AncorMs = Kinematics->LL_GetTransform(Ancor);
	const Fmatrix Current = Fmatrix().mul_43(Fmatrix().invert(ParentMs), AncorMs);
	Fmatrix Base = Fmatrix().mul_43(Current, Fmatrix().rotation(Fquaternion().inverse(Rotation)));
	Base.c.sub(Current.c, Shift);
	Result.mul_43(Fmatrix().mul_43(ParentMs, Base), Fmatrix().invert(AncorMs));
	return true;
}

static float hud_cycle_progress(IKinematicsAnimated* ka)
{
	float progress = -1.f;
	float amount = 0.f;
	for (u32 i = 0, count = ka->LL_PartBlendsCount(0); i < count; i++)
	{
		const CBlend* B = ka->LL_PartBlend(0, i);
		if (B != nullptr && B->channel == 0 && B->stop_at_end && B->blend_state() != CBlend::eFalloff && B->timeTotal > EPS && B->blendAmount >= amount)
		{
			amount = B->blendAmount;
			progress = std::clamp(B->timeCurrent / B->timeTotal, 0.f, 1.f);
		}
	}

	return progress;
}

namespace PlayerHudIK
{
	struct SHandsIkFrame
	{
		attachable_hud_item*	Item = nullptr;
		IKinematics*			Model = nullptr;
		CWeapon*				Weapon = nullptr;
		u32						State = 0;
		bool					Active = false;
		bool					HasRight = false;
		bool					HasLeft = false;
		bool					HasAttach = false;
		u16						Ancor = BI_NONE;
		bool					AncorInRightHand = false;
		bool					RetargetRight = false;
		bool					RetargetLeft = false;
		float					SprintLayer = 0.f;
		Fmatrix					SprintAncorDelta = Fidentity;
		Fmatrix					SprintRightBase = Fidentity;
		Fmatrix					SprintLeftBase = Fidentity;
		Fmatrix					SprintRightLayer = Fidentity;
		Fmatrix					SprintLeftLayer = Fidentity;
		bool					SprintRight = false;
		bool					SprintLeft = false;
		bool					SprintLayerRight = false;
		bool					SprintLayerLeft = false;
		bool					SprintCutRight = false;
		bool					SprintCutLeft = false;
		float					SprintCutWeight = 0.f;
		Fmatrix					SprintCutRightRelative = Fidentity;
		Fmatrix					SprintCutLeftRelative = Fidentity;
		float					SprintLeftLayerWeight = 1.f;
		bool					SprintLeftPin = false;
		float					SprintLeftPinWeight = 0.f;
		Fmatrix					SprintLeftPinTarget = Fidentity;
		bool					Overlay = false;
		bool					AdditiveBase = false;
		Fmatrix					AdditiveAncorBase = Fidentity;
		Fmatrix					OverlayAncorDelta = Fidentity;
		Fmatrix					OverlayRightBase = Fidentity;
		Fmatrix					OverlayLeftBase = Fidentity;
		bool					OverlayRight = false;
		bool					OverlayLeft = false;
		bool					RightTransition = false;
		float					RightTransitionWeight = 0.f;
		Fmatrix					RightTransitionRelative = Fidentity;
		bool					ReloadState = false;
		bool					Firing = false;
		bool					MoveWeapon = false;
		bool					AimLayer = false;
		Fmatrix					AimLayerCorrection = Fidentity;
		Fmatrix					SprintLayerAncor = Fidentity;
		SHudFingerHold			Finger;
		bool					FingerMark = false;
		bool					FingerHold = false;
		float					FingerSettle = 0.f;
		Fmatrix					Delta = Fidentity;
		Fmatrix					RightTarget = Fidentity;
		Fmatrix					LeftTarget = Fidentity;
		Fmatrix					AttachTarget = Fidentity;
		float					AttachWeight = 0.f;
		std::optional<float>	AttachTargetWeight;
		float					TargetWeight = 0.f;
		xr_vector<u16>			ArmBones;
		bool					GripArm = false;
		u16						GripRootBone = BI_NONE;
		bool					GripSwitching = false;
		float					GripNearIdle = 1.f;
		float					GripPoseWeight = 0.f;
		Fmatrix					GripRoot = Fidentity;
		Fmatrix					GripWrist = Fidentity;
		xr_vector<u16>			GripBones;
		xr_vector<Fmatrix>		GripLocals;
		bool					GripRetarget = false;
		Fmatrix					GripRetargetTarget = Fidentity;
		float					GripFingerFree = 0.f;
	};
}

static bool HudMaskedBoneLocal(IKinematicsAnimated* Animated, IKinematics* Model, u16 Bone, u8 Mask, Fmatrix& Result)
{
	const u16 Parent = Model->LL_GetData(Bone).GetParentID();
	Fmatrix ParentMs, BoneMs;
	if (Parent == BI_NONE || !Animated->LL_GetBoneTransformMasked(Parent, Mask, ParentMs) || !Animated->LL_GetBoneTransformMasked(Bone, Mask, BoneMs))
	{
		return false;
	}

	Result.mul_43(Fmatrix().invert(ParentMs), BoneMs);
	return true;
}

static void hud_blend_local(IKinematics* model, u16 bone, const Fquaternion& target, float weight, const Fvector* position = nullptr)
{
	const Fmatrix parent = model->LL_GetTransform(model->LL_GetData(bone).GetParentID());
	const Fmatrix bone_ms = model->LL_GetTransform(bone);
	const Fmatrix local = Fmatrix().mul_43(Fmatrix().invert(parent), bone_ms);

	Fquaternion anim, result;
	anim.set(local);
	result.slerp(anim, target, weight);

	Fmatrix new_local;
	new_local.rotation(result);
	new_local.c = position != nullptr ? Fvector().lerp(local.c, *position, weight) : local.c;
	const Fmatrix new_ms = Fmatrix().mul_43(parent, new_local);
	TransformBone(model, bone, Fmatrix().mul_43(new_ms, Fmatrix().invert(bone_ms)));
}

static Fmatrix hud_wrist_relative(IKinematics* Model, u16 Ancor, u16 Wrist)
{
	return Fmatrix().mul_43(Fmatrix().invert(Model->LL_GetTransform(Ancor)), Model->LL_GetTransform(Wrist));
}

void player_hud::update_hands_ik(const Fmatrix& cam_trans, CActor* actor)
{
	SHandsIkFrame F;
	if (!HandsIkBegin(F, actor))
	{
		return;
	}

	const Fmatrix AnimRelative = F.HasLeft ? hud_wrist_relative(F.Model, F.Ancor, Ik.LeftIkChain[2]) : Fidentity;

	HandsIkSprint(F);
	HandsIkWeaponPose(F, actor);
	HandsIkRightTransition(F);
	HandsIkFingerState(F);

	if (!F.MoveWeapon && !F.RightTransition && !F.RetargetRight && !F.RetargetLeft && !F.OverlayRight && !F.OverlayLeft && !F.SprintRight && !F.SprintLeft && !F.SprintLayerRight && !F.SprintLayerLeft && !(F.HasAttach && (Ik.LeftIkWeight > 0.f || F.Item->Rig.left_hand_attach_blend > 0.f)) && !F.FingerHold && F.FingerSettle <= 0.f && !F.GripArm && !HandsIkSwayNeeded(F) && !Sprint.HandsSettling())
	{
		HandsIkFingerInertia(F);
		Sprint.LeftWristLast = AnimRelative;
		return;
	}

	HandsIkWeaponDelta(F);
	HandsIkTurnPivot(F, cam_trans, actor);
	HandsIkHandTargets(F);
	HandsIkAttachTarget(F);
	UpdateHandJump(actor, F.Item->Rig.hand_sway_inertia);
	HandsIkLeftSway(F, cam_trans, actor);
	HandsIkRightSway(F, actor);
	HandsIkReach(F);
	const Fmatrix WristBefore[2] = { F.HasLeft ? F.Model->LL_GetTransform(Ik.LeftIkChain[2]) : Fidentity, F.HasRight ? F.Model->LL_GetTransform(Ik.RightIkChain[2]) : Fidentity };
	const Fmatrix AncorBefore = F.Model->LL_GetTransform(F.Ancor);
	HandsIkSolve(F);
	HandsIkFingers(F);
	HandsIkFingerInertia(F);
	F.Item->update(true);
	HandsIkItemBones(F, WristBefore, AncorBefore);
	if (F.HasLeft)
	{
		Sprint.LeftWristLast = hud_wrist_relative(F.Model, F.Ancor, Ik.LeftIkChain[2]);
	}
}

bool player_hud::HandsIkBegin(SHandsIkFrame& F, CActor* actor)
{
	if (Ik.LeftHandAttachSnapFrame != u32(-1) && Device.dwFrame > Ik.LeftHandAttachSnapFrame && m_model != nullptr)
	{
		for (u16 bone : left_arm_subtree())
		{
			m_model->LL_SetInertializationBone(bone, true);
		}

		Ik.LeftHandAttachSnapFrame = u32(-1);
	}

	attachable_hud_item* item = m_attached_items[0];
	IKinematics* model = m_model != nullptr ? m_model->dcast_PKinematics() : nullptr;
	if (item == nullptr || item->m_model_combined || model == nullptr || actor == nullptr || !CCameraRig::Enabled())
	{
		Ik.LeftIkWeight = 0.f;
		Ik.RetargetWeight = 0.f;
		Ik.GripArmWeight.reset();
		AimReload.ResetPose();
		return false;
	}

	const u32 state = item->m_parent_hud_item->AnimState();
	bool active = m_attached_items[1] == nullptr && item->LeftIkBone != BI_NONE;
	if (active)
	{
		active = state == CHUDState::eIdle || item->m_parent_hud_item->WpnCanShoot() && (state == CWeapon::eFire || state == CWeapon::eFire2);
	}

	const char* SprintAlias = Sprint.StageAlias();
	Sprint.LeftFree = SprintAlias != nullptr ? hud_motion_listed(item->LeftHandFreeMotions, SprintAlias) : Sprint.LeftFree && hud_channel_weight(m_model, LAYER_ADDITIVE_CHANNEL) > 0.f;
	active = active && !item->LeftHandFree && !Sprint.LeftFree && !PreviewGripBlocked;

	Ik.LeftIkWeight = HudBlend::Ramp(Ik.LeftIkWeight, active, item->Rig.left_hand_ik_blend, Device.fTimeDelta);


	Ik.LeftGripActive = active;

	const bool has_right = Ik.RightIkChain[0] != BI_NONE && Ik.RightIkChain[1] != BI_NONE && Ik.RightIkChain[2] != BI_NONE;
	const bool has_left = m_attached_items[1] == nullptr && Ik.LeftIkChain[0] != BI_NONE && Ik.LeftIkChain[1] != BI_NONE && Ik.LeftIkChain[2] != BI_NONE;
	const bool has_attach = has_left && item->LeftIkBone != BI_NONE;
	const u16 ancor = m_ancors[item->m_attach_place_idx];

	u16 ancor_parent = ancor;
	while (ancor_parent != BI_NONE && ancor_parent != Ik.RightIkChain[2])
	{
		ancor_parent = model->LL_GetData(ancor_parent).GetParentID();
	}

	const bool ancor_in_right_hand = ancor_parent != BI_NONE;

	const float RetargetLimit = item->RetargetLayerPlaying ? 1.f - hud_channel_weight(m_model, LAYER_ADDITIVE_CHANNEL) : 1.f;
	const float RetargetFade = std::max(item->Rig.idle_fade, MinFadeTime);
	Ik.RetargetWeight = std::min(HudBlend::Ramp(Ik.RetargetWeight, item->RetargetPlaying, item->RetargetLayerPlaying ? RetargetFade : 0.f, RetargetFade, Device.fTimeDelta), RetargetLimit);
	const bool retarget = Ik.RetargetWeight > 0.f && !ancor_in_right_hand;
	if (retarget)
	{
		Ik.RetargetRightValid = has_right && RetargetHandTarget(ancor, Ik.RightIkChain[2], item->RetargetMotion, ADDITIVE_CHANNEL, item->RetargetReferenceMotion, Ik.RetargetRightTarget);
		Ik.RetargetLeftValid = has_left && RetargetHandTarget(ancor, Ik.LeftIkChain[2], item->RetargetMotion, ADDITIVE_CHANNEL, item->RetargetReferenceMotion, Ik.RetargetLeftTarget);
	}

	F.Item = item;
	F.Model = model;
	F.Weapon = item->m_parent_hud_item->cast_weapon();
	F.State = state;
	F.Active = active;
	F.HasRight = has_right;
	F.HasLeft = has_left;
	F.HasAttach = has_attach;
	F.Ancor = ancor;
	F.AncorInRightHand = ancor_in_right_hand;
	F.RetargetRight = retarget && has_right && Ik.RetargetRightValid;
	F.RetargetLeft = retarget && has_left && Ik.RetargetLeftValid;

	const u8 OverlayMask = u8(~(1 << ADDITIVE_CHANNEL));
	F.AdditiveBase = item->AdditivePlaying && hud_channel_weight(m_model, ADDITIVE_CHANNEL) > 0.f && m_model->LL_GetBoneTransformMasked(ancor, OverlayMask, F.AdditiveAncorBase);
	const u8 OverlayHandMask = u8(~((1 << ADDITIVE_CHANNEL) | (1 << LAYER_ADDITIVE_CHANNEL)));
	Fmatrix OverlayAncorBase;
	const bool Overlay = item->AdditiveOverlay && F.AdditiveBase && m_model->LL_GetBoneTransformMasked(ancor, OverlayHandMask, OverlayAncorBase);
	F.Overlay = Overlay;
	if (Overlay)
	{
		F.OverlayAncorDelta.mul_43(model->LL_GetTransform(ancor), Fmatrix().invert(OverlayAncorBase));
	}

	F.OverlayRight = Overlay && has_right && !ancor_in_right_hand && m_model->LL_GetBoneTransformMasked(Ik.RightIkChain[2], OverlayHandMask, F.OverlayRightBase);
	F.OverlayLeft = Overlay && has_left && !item->LeftHandFree && m_model->LL_GetBoneTransformMasked(Ik.LeftIkChain[2], OverlayHandMask, F.OverlayLeftBase);

	const auto OverlayHand = [&](u16 Wrist, Fmatrix& Base)
	{
		const Fmatrix Relative = Fmatrix().mul_43(Fmatrix().invert(OverlayAncorBase), Base);
		Fmatrix Moved;
		HudOverlayHandRelative(m_model, ancor, Wrist, Relative, Moved);
		Base.mul_43(OverlayAncorBase, Moved);
	};

	if (F.OverlayRight)
	{
		OverlayHand(Ik.RightIkChain[2], F.OverlayRightBase);
	}

	if (F.OverlayLeft)
	{
		OverlayHand(Ik.LeftIkChain[2], F.OverlayLeftBase);
	}

	HandsIkGripArm(F);
	return true;
}

CInventoryItem* player_hud::GripArmItem(const attachable_hud_item* Item) const
{
	if (m_model == nullptr || Item->m_model_combined || Item->m_parent_hud_item == nullptr || Item->LeftIkBone == BI_NONE || !CCameraRig::Enabled())
	{
		return nullptr;
	}

	IKinematics* Hands = m_model->dcast_PKinematics();
	shared_str Names[3];
	for (int i = 0; i < 3; ++i)
	{
		if (Ik.LeftIkChain[i] == BI_NONE)
		{
			return nullptr;
		}

		Names[i] = Hands->LL_GetData(Ik.LeftIkChain[i]).name;
	}

	return Item->m_parent_hud_item->item().FindGripArm(Names, std::size(Names));
}

bool player_hud::GripIdleAttach(attachable_hud_item* Item, u16 RootBone, Fmatrix& Attach, Fmatrix& Root, Fmatrix& Ancor)
{
	IKinematicsAnimated* Weapon = Item->m_model->dcast_PKinematicsAnimated();
	const player_hud_motion* Idle = Item->m_hand_motions.find_motion(Item->LeftHandAttachTarget);
	if (Weapon == nullptr || Idle == nullptr || Idle->m_animations.empty())
	{
		return false;
	}

	const motion_descr& Hands = Idle->m_animations[0];
	const MotionID ItemMotion = hud_item_motion(Weapon, Idle, Hands.name, true);

	Fmatrix Bone;
	if (!ItemMotion.valid() || !m_model->LL_GetMotionBoneTransform(Hands.mid, 0.f, m_ancors[Item->m_attach_place_idx], Ancor) || !Weapon->LL_GetMotionBoneTransform(ItemMotion, 0.f, Item->LeftIkBone, Bone)
		|| !m_model->LL_GetMotionBoneTransform(Hands.mid, 0.f, RootBone, Root))
	{
		return false;
	}

	Attach.mul_43(Ancor, Item->m_attach_offset).mulB_43(Bone);
	return true;
}

void player_hud::HandsIkGripArm(SHandsIkFrame& F)
{
	CInventoryItem* Grip = F.HasAttach ? GripArmItem(F.Item) : nullptr;
	for (CInventoryItem* Parent = Grip; Parent != nullptr && Parent->m_attach_parent != nullptr; Parent = Parent->m_attach_parent)
	{
		if (IKinematics* ParentModel = Parent->HudModel())
		{
			ParentModel->CalculateBones(true);
		}
	}

	IKinematics* GripModel = nullptr;
	Fmatrix GripTransform;
	if (Grip == nullptr || !Grip->AttachTransform(true, GripModel, GripTransform))
	{
		if (Ik.GripArmWeight)
		{
			Ik.GripArmWeight = 0.f;
		}

		return;
	}

	const Fmatrix ToHands = Fmatrix().mul_43(Fmatrix().invert(m_transform), GripTransform);
	const auto GripBone = [&](u16 Bone)
	{
		return GripModel->LL_BoneID(F.Model->LL_GetData(Bone).name);
	};

	F.GripArm = true;
	F.GripSwitching = F.State == CHUDState::eShowing || F.State == CHUDState::eHiding;
	F.GripRootBone = left_arm_blend_bones()[0];
	if (GripBone(F.GripRootBone) == BI_NONE)
	{
		F.GripRootBone = Ik.LeftIkChain[0];
	}

	F.GripRoot.mul_43(ToHands, GripModel->LL_GetTransform(GripBone(F.GripRootBone)));
	Fmatrix IdleAttach, IdleRoot, IdleAncor;
	if (GripIdleAttach(F.Item, F.GripRootBone, IdleAttach, IdleRoot, IdleAncor))
	{
		F.GripNearIdle = hud_near_pose(hud_ancor_deviation(F.Model->LL_GetTransform(F.Ancor), IdleAncor));
		const Fmatrix Attach = Fmatrix().mul_43(Fmatrix().invert(m_transform), Fmatrix().mul_43(F.Item->m_item_transform, F.Item->m_model->LL_GetTransform(F.Item->LeftIkBone)));
		F.GripRoot.mulA_43(Fmatrix().mul_43(IdleAttach, Fmatrix().invert(Attach)));

		Fmatrix BaseRoot = IdleRoot;
		if (!F.GripSwitching)
		{
			m_model->LL_GetBoneTransformMasked(F.GripRootBone, u8(~((1 << ADDITIVE_CHANNEL) | (1 << LAYER_ADDITIVE_CHANNEL))), BaseRoot);
		}

		Fmatrix CurrentRoot = BaseRoot;
		m_model->LL_GetBoneTransformMasked(F.GripRootBone, u8(-1), CurrentRoot);
		const Fvector Position = Fvector().sub(CurrentRoot.c, BaseRoot.c).add(F.GripRoot.c);
		F.GripRoot.mulA_43(Fmatrix().mul_43(CurrentRoot, Fmatrix().invert(BaseRoot)));
		F.GripRoot.c = Position;
	}

	F.GripWrist.mul_43(ToHands, GripModel->LL_GetTransform(GripBone(Ik.LeftIkChain[2])));

	for (const u16 Bone : left_arm_subtree())
	{
		const u16 Parent = F.Model->LL_GetData(Bone).GetParentID();
		const u16 Source = GripBone(Bone);
		const u16 SourceParent = Parent != BI_NONE ? GripBone(Parent) : BI_NONE;
		if (Bone == F.GripRootBone || Source == BI_NONE || SourceParent == BI_NONE)
		{
			continue;
		}

		F.GripBones.push_back(Bone);
		F.GripLocals.push_back(Fmatrix().mul_43(Fmatrix().invert(GripModel->LL_GetTransform(SourceParent)), GripModel->LL_GetTransform(Source)));
	}

	const Fmatrix& Ancor = F.Model->LL_GetTransform(F.Ancor);
	const Fmatrix Relative = Fmatrix().mul_43(Fmatrix().invert(Ancor), F.GripWrist);
	if (F.RetargetLeft)
	{
		float Deviation = 0.f;
		F.GripRetarget = RetargetHandTarget(F.Ancor, Ik.LeftIkChain[2], F.Item->RetargetMotion, ADDITIVE_CHANNEL, F.Item->RetargetReferenceMotion, F.GripRetargetTarget, 1.f, &Deviation, &Relative);
		F.GripFingerFree = F.GripRetarget ? hud_smooth(std::clamp(Deviation, 0.f, 1.f)) * hud_smooth(Ik.RetargetWeight) : 0.f;
	}
	else if (F.OverlayLeft)
	{
		Fmatrix Moved;
		HudOverlayHandRelative(m_model, F.Ancor, Ik.LeftIkChain[2], Relative, Moved);
		F.GripWrist.mul_43(Ancor, Moved);
	}
}

void player_hud::HandsIkSprint(SHandsIkFrame& F)
{
	attachable_hud_item* item = F.Item;
	const float sprint_layer = hud_channel_weight(m_model, LAYER_ADDITIVE_CHANNEL);
	const bool sprint_action = sprint_layer > 0.f && F.State != CHUDState::eIdle && !item->RetargetPlaying && !item->AdditivePlaying;
	Sprint.HandWeight = HudBlend::Ramp(Sprint.HandWeight, sprint_action, item->SprintLayerBlend(), Device.fTimeDelta);

	const bool sprint_hands = Sprint.HandWeight > 0.f && sprint_layer > 0.f && SHudSprint::BoneDelta(m_model, F.Ancor, F.SprintAncorDelta);
	F.SprintRight = sprint_hands && F.HasRight && !F.AncorInRightHand && SHudSprint::BaseTransform(m_model, Ik.RightIkChain[2], F.SprintRightBase);
	F.SprintLeft = sprint_hands && F.HasLeft && !Sprint.LeftFree && SHudSprint::BaseTransform(m_model, Ik.LeftIkChain[2], F.SprintLeftBase);

	const MotionID sprint_motion = sprint_layer > 0.f && Sprint.Enabled(m_model, m_attached_items[0]) ? hud_dominant_motion(m_model, LAYER_ADDITIVE_CHANNEL) : MotionID();
	if (sprint_layer <= 0.f && F.HasRight && !F.AncorInRightHand)
	{
		Sprint.RightGrip.mul_43(Fmatrix().invert(F.Model->LL_GetTransform(F.Ancor)), F.Model->LL_GetTransform(Ik.RightIkChain[2]));
	}

	F.SprintLayerRight = sprint_motion.valid() && F.HasRight && !F.AncorInRightHand;
	if (F.SprintLayerRight)
	{
		F.SprintRightLayer = Sprint.RightGrip;
	}
	HandsIkSprintLeft(F, sprint_motion, sprint_layer);
	F.SprintLayer = sprint_layer;
	Sprint.SmoothLayer(F);
	HandsIkSprintCut(F);
}

void player_hud::HandsIkSprintCut(SHandsIkFrame& F)
{
	if (Sprint.CutGlue <= 0.f)
	{
		return;
	}

	Sprint.CutGlue = HudBlend::Ramp(Sprint.CutGlue, false, Sprint.CutTime, Device.fTimeDelta);
	Fmatrix Ancor;
	if (Sprint.CutGlue <= 0.f || !SHudSprint::BaseTransform(m_model, F.Ancor, Ancor))
	{
		return;
	}

	const Fmatrix AncorInverse = Fmatrix().invert(Ancor);
	Fmatrix Wrist;
	F.SprintCutWeight = hud_smooth(Sprint.CutGlue);
	F.SprintCutRight = F.HasRight && !F.AncorInRightHand && SHudSprint::BaseTransform(m_model, Ik.RightIkChain[2], Wrist);
	if (F.SprintCutRight)
	{
		F.SprintCutRightRelative.mul_43(AncorInverse, Wrist);
	}

	F.SprintCutLeft = F.HasLeft && !Sprint.LeftFree && SHudSprint::BaseTransform(m_model, Ik.LeftIkChain[2], Wrist);
	if (F.SprintCutLeft)
	{
		F.SprintCutLeftRelative.mul_43(AncorInverse, Wrist);
	}
}

void player_hud::HandsIkSprintLeft(SHandsIkFrame& F, MotionID SprintMotion, float SprintLayer)
{
	const attachable_hud_item* Item = F.Item;
	const bool Valid = SprintMotion.valid() && F.HasLeft;
	const bool Grip = Sprint.LeftFree && Item->Rig.sprint_left_grip_range > 0.f;

	float Deviation = 0.f;
	F.SprintLayerLeft = Valid && (!Sprint.LeftFree || Grip) && RetargetHandTarget(F.Ancor, Ik.LeftIkChain[2], SprintMotion, LAYER_ADDITIVE_CHANNEL, Sprint.ReferenceMotion, F.SprintLeftLayer, hud_smooth(SprintLayer) * Sprint.Fade, &Deviation);
	F.SprintLeftLayerWeight = Grip ? 1.f - hud_smooth(std::clamp(Deviation / Item->Rig.sprint_left_grip_range, 0.f, 1.f)) : 1.f;

	SHudSprintLeftCancel& Cancel = Sprint.LeftCancel;
	if (SprintLayer <= 0.f)
	{
		Cancel.Active = false;
	}

	if (!Cancel.Active)
	{
		return;
	}

	if (Sprint.Stage == EHudSprintStage::Start || Sprint.Stage == EHudSprintStage::Loop)
	{
		Cancel.Weight = HudBlend::Ramp(Cancel.Weight, false, Item->SprintLayerBlend(), Device.fTimeDelta);
		if (Cancel.Weight <= 0.f)
		{
			Cancel.Active = false;
			return;
		}
	}
	else
	{
		Cancel.Weight = 1.f;
		Cancel.Time += Device.fTimeDelta;
		Cancel.Hold = Item->Rig.sprint_left_cancel_return > 0.f ? 1.f - hud_smooth(std::clamp(Cancel.Time / Item->Rig.sprint_left_cancel_return, 0.f, 1.f)) : 0.f;
	}

	F.SprintLeftPinWeight = hud_smooth(Cancel.Weight);
	F.SprintLeftPin = Valid && RetargetHandTarget(F.Ancor, Ik.LeftIkChain[2], SprintMotion, LAYER_ADDITIVE_CHANNEL, Sprint.ReferenceMotion, F.SprintLeftPinTarget, 0.f);
	if (F.SprintLeftPin)
	{
		hud_blend_target(F.SprintLeftPinTarget, Cancel.Relative, Cancel.Hold);
	}
}

void player_hud::HandsIkWeaponPose(SHandsIkFrame& F, CActor* actor)
{
	attachable_hud_item* item = F.Item;
	const bool reload_state = F.Weapon != nullptr && (F.State == CWeapon::eReload || F.State == CWeapon::eMisfire || F.State == CWeapon::eLightMis || F.State == CWeapon::eMagCheck
		|| F.State == CWeapon::eLoadChamber || F.State == CWeapon::eUnloadChamber || F.State == CWeapon::eChamberCheck || F.State == CHUDState::eDeviceSwitch);
	Fmatrix sprint_layer_ancor = Fidentity;
	if (F.SprintLayer > 0.f)
	{
		Fmatrix full, base;
		if (m_model->LL_GetBoneTransformMasked(F.Ancor, u8(-1), full) && m_model->LL_GetBoneTransformMasked(F.Ancor, u8(~(1 << LAYER_ADDITIVE_CHANNEL)), base))
		{
			sprint_layer_ancor.mul_43(full, Fmatrix().invert(base));
		}
	}

	if (F.State == CHUDState::eIdle && AimReload.Weight <= 0.f && ShotWeight <= 0.f)
	{
		AimReload.Ref.mul_43(Fmatrix().invert(sprint_layer_ancor), F.Model->LL_GetTransform(F.Ancor));
		AimReload.RefValid = true;
	}

	const bool aim_reload = reload_state && F.Weapon->IsZoomed() && SHudAimReload::Wanted(item);
	const bool aim_reload_offset = F.State != CHUDState::eDeviceSwitch;
	if (aim_reload && AimReload.Weight <= 0.f && (!aim_reload_offset || !AimReload.RefValid))
	{
		F.Weapon->UpdateAimRestMotion(item);
		Fmatrix rest;
		if (RestAncor(item, F.Weapon->AimAlign.RestMotion, rest))
		{
			AimReload.Ref = rest;
			AimReload.RefValid = true;
		}
	}

	AimReload.Update(item, aim_reload, aim_reload_offset, aim_reload && !F.Weapon->IsPending());

	const bool firing = F.Weapon != nullptr && (F.State == CWeapon::eFire || F.State == CWeapon::eFire2) && (item->Rig.shot_anim_variation > 0.f || item->Rig.shot_anim_twist > 0.f || item->Rig.aim_shot_motion < 1.f);
	if (F.Overlay || (firing && F.AdditiveBase))
	{
		ShotRef.mul_43(Fmatrix().invert(sprint_layer_ancor), F.AdditiveAncorBase);
	}
	else if (!firing && ShotWeight <= 0.f)
	{
		ShotRef.mul_43(Fmatrix().invert(sprint_layer_ancor), F.Model->LL_GetTransform(F.Ancor));
	}

	const float shot_blend = CCameraRig::Params().shot_anim_blend;
	ShotWeight = HudBlend::Ramp(ShotWeight, firing, shot_blend, Device.fTimeDelta);

	F.ReloadState = reload_state;
	F.Firing = firing;
	F.SprintLayerAncor = sprint_layer_ancor;
	F.AimLayer = F.HasRight && F.Weapon != nullptr && HudIdleLayerCorrection(m_model, item, F.Ancor, F.Weapon->AimAlign.Weight, F.AimLayerCorrection);
	F.MoveWeapon = F.HasRight && (Ik.LayersIk || AimReload.Weight > 0.f || ShotWeight > 0.f || F.AimLayer);
}

static const CBlend* hud_target_blend(IKinematicsAnimated* ka)
{
	const CBlend* Result = nullptr;
	for (u32 i = 0, count = ka->LL_PartBlendsCount(0); i < count; i++)
	{
		const CBlend* B = ka->LL_PartBlend(0, i);
		if (B != nullptr && B->channel == 0 && B->blend_state() != CBlend::eFREE_SLOT && B->blend_state() != CBlend::eFalloff && (Result == nullptr || B->blendAmount > Result->blendAmount))
		{
			Result = B;
		}
	}

	return Result;
}

void player_hud::HandsIkRightTransition(SHandsIkFrame& F)
{
	SHudRightTransition& Transition = Ik.RightTransition;
	const CBlend* Target = F.HasRight && !F.AncorInRightHand ? hud_target_blend(m_model) : nullptr;
	if (Target == nullptr)
	{
		Transition = {};
		return;
	}

	if (!(Target->motionID == Transition.Motion))
	{
		const bool First = !Transition.Motion.valid();
		const bool Mixing = Target->blendAmount < Target->blendPower && Target->blendAccrue > EPS;
		Transition.Motion = Target->motionID;
		Transition.Time = First ? 1000.f : 0.f;
		Transition.Window = std::max(Mixing ? 1.f / Target->blendAccrue : 0.f, CCameraRig::HudInertialization());
	}
	else
	{
		Transition.Time += Device.fTimeDelta;
	}

	if (Transition.Window <= 0.f || Transition.Time >= 2.f * Transition.Window)
	{
		return;
	}

	const float Weight = 1.f - hud_smooth(std::clamp(Transition.Time / Transition.Window - 1.f, 0.f, 1.f));
	if (Weight <= 0.f || !hud_motion_relative(m_model, Target->motionID, Target->timeCurrent, F.Ancor, Ik.RightIkChain[2], F.RightTransitionRelative))
	{
		return;
	}

	F.RightTransition = true;
	F.RightTransitionWeight = Weight;
}

void player_hud::HandsIkFingerState(SHandsIkFrame& F)
{
	const attachable_hud_item* Item = F.Item;
	if (F.HasLeft && Ik.FingerGripBones.empty())
	{
		Ik.FingerGripBones = hud_bone_descendants(F.Model, Ik.LeftIkChain[2], BI_NONE);
	}

	F.Finger = F.HasLeft ? hud_finger_hold(m_model, Item->FingersMark, FingerMarkBlend) : SHudFingerHold();
	F.FingerMark = F.Finger.Motion.valid() && F.Finger.Hold > 0.f;
	F.FingerHold = F.FingerMark && F.Finger.Idle > 0.f && !Ik.FingerGripBones.empty() && !F.GripArm;
	if (!F.GripArm && F.HasAttach && F.Weapon != nullptr && !Ik.FingerGripBones.empty() && !Item->LeftHandFree && Item->Rig.left_hand_attach_blend > 0.f)
	{
		F.FingerSettle = hud_motion_settle(m_model, Item->m_hand_motions, Item->Rig.left_hand_attach_blend, !F.FingerMark && Ik.LeftHandAttachWeight <= 0.f);
	}
}

void player_hud::HandsIkWeaponDelta(SHandsIkFrame& F)
{
	F.Delta = F.MoveWeapon && Ik.LayersIk ? Ik.LayersIkOffset : Fidentity;
	if (!F.MoveWeapon)
	{
		return;
	}

	const Fmatrix& Layer = F.SprintLayerAncor;
	const Fmatrix Anim = Fmatrix().mul_43(Fmatrix().invert(Layer), F.Model->LL_GetTransform(F.Ancor));
	const auto Correct = [&](const Fmatrix& Target)
	{
		F.Delta.mulB_43(Fmatrix().mul_43(Fmatrix().mul_43(Layer, Fmatrix().mul_43(Target, Fmatrix().invert(Anim))), Fmatrix().invert(Layer)));
	};

	if (AimReload.Weight > 0.f)
	{
		if (F.ReloadState)
		{
			AimReload.UpdateRelease(hud_cycle_progress(m_model));
		}

		const float Weight = hud_smooth(AimReload.Weight * hud_smooth(AimReload.Release));
		Correct(Fmatrix().mul_43(AimReload.Ref, scale_layer_offset(Fmatrix().mul_43(Fmatrix().invert(AimReload.Ref), Anim), lerp(1.f, F.Item->Rig.aim_reload_motion, Weight))));
	}

	if (ShotWeight > 0.f && !F.Firing && F.State != CHUDState::eIdle && ShotHoldWeight > 0.f)
	{
		const float Hold = hud_smooth(std::clamp(ShotWeight / ShotHoldWeight, 0.f, 1.f));
		Fmatrix Local;
		Local.rotation(Fquaternion().slerp(Fquaternion().identity(), ShotHoldRot, Hold));
		Local.translate_over(Fvector().mul(ShotHoldPos, Hold));
		Correct(Fmatrix().mul_43(Anim, Local));
	}
	else if (ShotWeight > 0.f)
	{
		if (F.Firing)
		{
			const float Progress = hud_cycle_progress(m_model);
			const float Tail = CCameraRig::Params().shot_anim_tail;
			ShotRelease = Progress < 0.f || Tail <= 0.f ? 1.f : std::clamp((1.f - Progress) / Tail, 0.f, 1.f);
		}

		const float Weight = hud_smooth(ShotWeight * hud_smooth(ShotRelease));
		const float Aim = lerp(1.f, F.Item->Rig.aim_shot_motion, F.Weapon->GetAimFactor());
		const Fmatrix Motion = Fmatrix().mul_43(Fmatrix().invert(ShotRef), Anim);

		Fvector Rot;
		Motion.getXYZ(Rot);
		const float Climb = Rot.x;
		Rot.x *= lerp(1.f, ShotRotScale.x * Aim, Weight);
		Rot.y = Rot.y * lerp(1.f, ShotRotScale.y * Aim, Weight) + Climb * ShotTwist.x * Aim * Weight;
		Rot.z = Rot.z * lerp(1.f, ShotRotScale.z * Aim, Weight) + Climb * ShotTwist.y * Aim * Weight;

		Fvector Pos = Motion.c;
		Pos.x *= lerp(1.f, ShotPosScale.x * Aim, Weight);
		Pos.y *= lerp(1.f, ShotPosScale.y * Aim, Weight);
		Pos.z *= lerp(1.f, ShotPosScale.z * Aim, Weight);

		Fmatrix Varied;
		Varied.setXYZ(Rot);
		Varied.translate_over(Pos);
		const Fmatrix Target = Fmatrix().mul_43(ShotRef, Varied);
		const Fmatrix Held = Fmatrix().mul_43(Fmatrix().invert(Anim), Target);
		ShotHoldRot.set(Held);
		ShotHoldPos = Held.c;
		ShotHoldWeight = ShotWeight;
		Correct(Target);
	}

	if (F.AimLayer)
	{
		F.Delta.mulB_43(F.AimLayerCorrection);
	}
}

void player_hud::HandsIkHandTargets(SHandsIkFrame& F)
{
	const Fmatrix AncorMs = Fmatrix().mul_43(F.Delta, F.Model->LL_GetTransform(F.Ancor));
	const auto Blend = [&](Fmatrix& Target, const Fmatrix& Local, float Weight)
	{
		hud_blend_target(Target, Fmatrix().mul_43(AncorMs, Local), Weight);
	};

	const float SprintWeight = hud_smooth(Sprint.HandWeight);
	const auto SprintBlend = [&](Fmatrix& Target, const Fmatrix& Base)
	{
		hud_blend_target(Target, Fmatrix().mul_43(F.Delta, Fmatrix().mul_43(F.SprintAncorDelta, Base)), SprintWeight);
	};

	const float RetargetWeight = hud_smooth(Ik.RetargetWeight);
	Fmatrix& Right = F.RightTarget;
	Right = F.HasRight ? Fmatrix().mul_43(F.Delta, F.Model->LL_GetTransform(Ik.RightIkChain[2])) : Fidentity;
	if (F.RightTransition)
	{
		Blend(Right, F.RightTransitionRelative, F.RightTransitionWeight);
	}

	if (F.SprintLayerRight)
	{
		Blend(Right, F.SprintRightLayer, 1.f);
	}

	if (F.SprintCutRight)
	{
		Blend(Right, F.SprintCutRightRelative, F.SprintCutWeight);
	}

	if (F.SprintRight)
	{
		SprintBlend(Right, F.SprintRightBase);
	}

	if (F.OverlayRight)
	{
		Right.mul_43(F.Delta, Fmatrix().mul_43(F.OverlayAncorDelta, F.OverlayRightBase));
	}

	if (F.RetargetRight)
	{
		Blend(Right, Ik.RetargetRightTarget, RetargetWeight);
	}

	Fmatrix& Left = F.LeftTarget;
	Left = F.HasLeft ? Fmatrix().mul_43(F.Delta, F.Model->LL_GetTransform(Ik.LeftIkChain[2])) : Fidentity;
	if (F.SprintLayerLeft)
	{
		Blend(Left, F.SprintLeftLayer, F.SprintLeftLayerWeight);
	}

	if (F.SprintCutLeft)
	{
		Blend(Left, F.SprintCutLeftRelative, F.SprintCutWeight);
	}

	if (F.SprintLeftPin)
	{
		Blend(Left, F.SprintLeftPinTarget, F.SprintLeftPinWeight);
	}

	if (F.SprintLeft)
	{
		SprintBlend(Left, F.SprintLeftBase);
	}

	if (F.OverlayLeft)
	{
		Left.mul_43(F.Delta, Fmatrix().mul_43(F.OverlayAncorDelta, F.OverlayLeftBase));
	}

	if (F.RetargetLeft)
	{
		Blend(Left, Ik.RetargetLeftTarget, RetargetWeight);
	}

	Sprint.SmoothBase(m_model, F);
}

void player_hud::HandsIkAttachTarget(SHandsIkFrame& F)
{
	attachable_hud_item* item = F.Item;
	F.AttachTarget = F.LeftTarget;
	F.AttachWeight = hud_smooth(Ik.LeftIkWeight);
	F.AttachTargetWeight.reset();
	if (!F.HasAttach)
	{
		return;
	}

	Fmatrix attach;
	attach.mul_43(Fmatrix().invert(m_transform), Fmatrix().mul_43(item->m_item_transform, item->m_model->LL_GetTransform(item->LeftIkBone)));
	attach.mulA_43(F.Delta);
	const Fmatrix animated = Fmatrix().mul_43(Fmatrix().invert(attach), F.LeftTarget);

	if (F.GripArm)
	{
		HandsIkGripTarget(F);
		return;
	}

	if (item->Rig.left_hand_attach_blend <= 0.f)
	{
		if (F.Active && !item->LeftIkFixed)
		{
			const float follow = CCameraRig::Params().left_hand_ik_follow;
			hud_blend_target(item->LeftIkOffset, animated, Ik.LeftIkWeight < 1.f || follow <= 0.f ? 1.f : HudBlend::Smooth(follow, Device.fTimeDelta));
		}

		F.AttachTarget.mul_43(attach, item->LeftIkOffset);
		return;
	}

	if (!item->LeftHandAttachRefTried)
	{
		item->LeftHandAttachRefTried = true;
		item->LeftHandAttachRefValid = LeftHandAttachReference(item);
		Ik.ArmRetargetMotion = MotionID();
	}
	else if (item->LeftHandAttachRefValid && (Ik.LeftHandAttachReaching || Ik.LeftHandAttachWeight > 0.f || Ik.LeftHandAttachHold > 0.f))
	{
		LeftHandAttachReference(item);
	}

	if (!item->LeftHandAttachRefValid)
	{
		Ik.LeftHandAttachReaching = false;
	}

	const bool hold = Ik.LeftHandAttachHold > 0.f && item->LeftHandAttachRefValid;
	Ik.LeftHandAttachHold = std::max(Ik.LeftHandAttachHold - Device.fTimeDelta, 0.f);

	const float release_time = std::max(CCameraRig::HudInertialization(), AttachReleaseMin);
	Ik.LeftHandAttachWeight = HudBlend::Ramp(Ik.LeftHandAttachWeight, Ik.LeftHandAttachReaching || hold, item->Rig.left_hand_attach_blend, release_time, Device.fTimeDelta);

	float mark_weight = 0.f;
	bool mark_pre_start = false;
	CMotionDef* mark_def = nullptr;
	float mark_time = 0.f;
	float mark_length = 0.f;
	const CBlend* mark_blend = hud_mark_blend(m_model, item->IkMark, false, mark_def, mark_time, mark_length);
	const bool mark_attach = mark_blend != nullptr;
	const MotionID mark_motion = mark_attach ? mark_blend->motionID : MotionID();
	if (mark_attach)
	{
		mark_weight = AttachMarkWeight(mark_def, item->IkMark.c_str(), mark_time, mark_length, item->Rig.left_hand_attach_blend, mark_pre_start);
		Ik.LeftHandAttachWeight = mark_weight;
	}

	F.AttachWeight = mark_attach ? (mark_pre_start ? hud_snap_out(Ik.LeftHandAttachWeight) : hud_snap(Ik.LeftHandAttachWeight)) : hud_smooth(Ik.LeftHandAttachWeight);

	float arm_target = 1.f;
	if (Ik.LeftHandAttachAnimatedArm)
	{
		const float deviation = hud_ancor_deviation(F.Model->LL_GetTransform(F.Ancor), item->LeftHandAttachAncorRef);
		arm_target = hud_near_pose(deviation);
	}

	Ik.LeftHandAttachArmWeight = Ik.LeftHandAttachWeight <= 0.f || mark_attach ? arm_target
		: Ik.LeftHandAttachArmWeight + std::clamp(arm_target - Ik.LeftHandAttachArmWeight, -Device.fTimeDelta / item->Rig.left_hand_attach_blend, Device.fTimeDelta / item->Rig.left_hand_attach_blend);
	F.AttachTarget.mul_43(attach, item->LeftHandAttachRef);

	if (!mark_attach || !mark_pre_start)
	{
		Ik.AttachOffsetMotion = MotionID();
		return;
	}

	if (mark_weight <= 0.f)
	{
		return;
	}

	IKinematicsAnimated* weapon_model = item->m_model->dcast_PKinematicsAnimated();
	const MotionID weapon_motion = weapon_model != nullptr ? hud_dominant_motion(weapon_model) : MotionID();
	if (Ik.AttachOffsetMotion != mark_motion)
	{
		Ik.AttachOffsetMotion = mark_motion;
		Ik.AttachOffsetSampled = weapon_motion.valid() && HandAttachRelative(item, mark_motion, 0.f, weapon_motion, 0.f, Ik.AttachOffsetRef);
		if (!Ik.AttachOffsetSampled)
		{
			Ik.AttachOffsetRef.set(animated);
		}
	}

	Fmatrix source = animated;
	if (Ik.AttachOffsetSampled)
	{
		const float hands_time = std::max(hud_motion_time(m_model, mark_motion), 0.f);
		const float weapon_time = std::max(hud_motion_time(weapon_model, weapon_motion), 0.f);
		if (!HandAttachRelative(item, mark_motion, hands_time, weapon_motion, weapon_time, source))
		{
			source = animated;
		}
	}

	const float offset = hud_snap_out(mark_weight);
	Fmatrix grip_rotation, ref_rotation, source_rotation;
	grip_rotation.rotation(Fquaternion().set(item->LeftHandAttachRef));
	ref_rotation.rotation(Fquaternion().set(Ik.AttachOffsetRef));
	source_rotation.rotation(Fquaternion().set(source));

	Fquaternion q_offset;
	q_offset.slerp(Fquaternion().identity(), Fquaternion().set(Fmatrix().mul_43(grip_rotation, Fmatrix().invert(ref_rotation))), offset);

	Fmatrix shifted;
	shifted.mul_43(Fmatrix().rotation(q_offset), source_rotation);
	shifted.c.mad(source.c, Fvector().sub(item->LeftHandAttachRef.c, Ik.AttachOffsetRef.c), offset);
	F.AttachTarget.mul_43(attach, shifted);
	F.AttachTargetWeight = 1.f;
}

void player_hud::HandsIkGripTarget(SHandsIkFrame& F)
{
	attachable_hud_item* Item = F.Item;
	const float Blend = Item->Rig.left_hand_attach_blend > 0.f ? Item->Rig.left_hand_attach_blend : Item->Rig.left_hand_ik_blend;
	const bool Free = Item->LeftHandFree || Sprint.LeftFree;
	const bool Hold = !Free && (F.Active || Ik.LeftHandAttachReaching || Item->RetargetPlaying || F.GripSwitching || F.State == CHUDState::eHidden);

	float MarkWeight = 0.f;
	bool Leaving = false;
	CMotionDef* MarkDef = nullptr;
	float MarkTime = 0.f;
	float MarkLength = 0.f;
	const bool Mark = !Free && hud_mark_blend(m_model, Item->IkMark, true, MarkDef, MarkTime, MarkLength) != nullptr;
	if (Mark)
	{
		MarkWeight = GripMarkWeight(MarkDef, Item->IkMark.c_str(), MarkTime, MarkLength, Blend, Leaving);
	}

	const std::optional<float> Previous = Ik.GripArmWeight;
	float Weight;
	if (Mark && PreviewGripBlocked)
	{
		Weight = MarkWeight;
	}
	else if (!Previous)
	{
		Weight = Free ? 0.f : Mark ? MarkWeight : 1.f;
	}
	else if (Mark)
	{
		Weight = std::min(MarkWeight, Leaving ? *Previous : HudBlend::Ramp(*Previous, true, Blend, Device.fTimeDelta));
	}
	else
	{
		Weight = HudBlend::Ramp(*Previous, Hold, Blend, Device.fTimeDelta);
	}

	Ik.GripArmWeight = Weight;

	Item->LeftHandAttachRefTried = false;
	Ik.AttachOffsetMotion = MotionID();
	Ik.LeftHandAttachWeight = 0.f;
	Ik.LeftHandAttachHold = 0.f;

	const float ArmTarget = F.GripSwitching ? F.GripNearIdle : F.State == CHUDState::eHidden ? 0.f : 1.f;
	const float ArmStep = Device.fTimeDelta / (F.GripSwitching ? MinFadeTime : std::max(Blend, MinFadeTime));
	Ik.LeftHandAttachArmWeight = !Previous ? ArmTarget : Ik.LeftHandAttachArmWeight + std::clamp(ArmTarget - Ik.LeftHandAttachArmWeight, -ArmStep, ArmStep);

	F.GripWrist.mulA_43(F.Delta);
	F.AttachWeight = Mark ? (Leaving ? hud_snap_out(Weight) : hud_snap(Weight)) : hud_smooth(Weight);
	F.GripPoseWeight = F.AttachWeight * hud_smooth(Ik.LeftHandAttachArmWeight);
	F.AttachTarget = F.GripWrist;
	if (F.GripRetarget)
	{
		const Fmatrix Retargeted = Fmatrix().mul_43(F.Model->LL_GetTransform(F.Ancor), F.GripRetargetTarget);
		hud_blend_target(F.AttachTarget, Fmatrix().mul_43(F.Delta, Retargeted), hud_smooth(Ik.RetargetWeight));
	}
}

static bool hud_is_unit(const Fvector& Value)
{
	return Value.similar(Fvector().set(1.f, 1.f, 1.f));
}

static bool hud_left_follow_custom(const attachable_hud_item* Item)
{
	return Item->Rig.left_hand_follow_lag > 0.f || Item->Rig.left_hand_follow_turn < 1.f || !hud_is_unit(Item->Rig.left_hand_follow_move) || Item->Rig.left_hand_follow_move_rot < 1.f || !hud_is_unit(Item->Rig.left_hand_bob_pos) || !hud_is_unit(Item->Rig.left_hand_bob_rot);
}

static bool hud_turn_pivot_custom(const SHandsIkFrame& F)
{
	const attachable_hud_item* Item = F.Item;
	if (F.Weapon == nullptr || F.Weapon->cast_weapon_knife() != nullptr || Item->m_model_combined)
	{
		return false;
	}

	return !fis_zero(Item->Rig.turn_pivot_look.square_magnitude()) || Item->Rig.turn_pivot_grip_lag < 1.f || !fis_zero(Item->Rig.turn_pivot_lift) || !fis_zero(Item->Rig.turn_pivot_lift_pos) || !fis_zero(Item->Rig.turn_tilt);
}

static bool hud_hand_sway_custom(const attachable_hud_item* Item)
{
	return !fis_zero(Item->Rig.left_hand_sway_look.square_magnitude()) || !fis_zero(Item->Rig.left_hand_sway_bob.square_magnitude()) || !fis_zero(Item->Rig.left_hand_sway_jump.square_magnitude()) || !fis_zero(Item->Rig.right_hand_sway_look.square_magnitude()) || !fis_zero(Item->Rig.right_hand_sway_jump.square_magnitude());
}

bool player_hud::HandsIkSwayNeeded(const SHandsIkFrame& F) const
{
	if (!F.HasLeft && !F.HasRight)
	{
		return false;
	}

	const auto Moving = [](const SHudVectorSpring& Spring)
	{
		return Spring.Value.square_magnitude() > EPS_S || Spring.Velocity.square_magnitude() > EPS_S;
	};

	return hud_hand_sway_custom(F.Item) || hud_left_follow_custom(F.Item) || hud_turn_pivot_custom(F) || Moving(Ik.TurnPivot.Lag) || Moving(Ik.TurnPivot.Lift) || std::abs(Ik.TurnPivot.Tilt) > EPS_S || std::abs(Ik.TurnPivot.TiltVelocity) > EPS_S || Moving(Ik.LeftSway) || Moving(Ik.RightSway);
}

Fmatrix player_hud::LeftFollowTarget(const SHandsIkFrame& F, const Fmatrix& CamTrans, const Fmatrix& Seen, CActor* actor)
{
	attachable_hud_item* Item = F.Item;
	Fmatrix Target = Fmatrix().mul_43(Seen, Fmatrix().invert(MovementLayersOffset));

	if (!hud_is_unit(Item->Rig.left_hand_follow_move) || Item->Rig.left_hand_follow_move_rot < 1.f)
	{
		const auto& Tune = Item->m_measures.m_hands_positions.hands_offsets_tune;
		const Fquaternion Current = HudRotation::FromEuler(Item->hands_attach_rot());
		Fquaternion Wanted;
		Wanted.slerp(HudRotation::FromEuler(Tune[EHudOffsetAxis::eAxisRot][EHudOffsetType::eDefault]), Current, Item->Rig.left_hand_follow_move_rot);

		Fmatrix Attach;
		Attach.rotation(Current);
		Attach.c = Item->hands_attach_pos();
		Fmatrix Rest;
		Rest.rotation(Wanted);
		const Fvector& RestPos = Tune[EHudOffsetAxis::eAxisPos][EHudOffsetType::eDefault];
		Rest.c.sub(Item->hands_attach_pos(), RestPos).mul(Item->Rig.left_hand_follow_move).add(RestPos);
		Target.mulB_43(Fmatrix().mul_43(Fmatrix().invert(Attach), Rest));
	}

	if (Item->Rig.left_hand_follow_turn < 1.f)
	{
		Fmatrix LookPre, Look;
		if (Item->m_parent_hud_item->GetHudLookInertia(LookPre, Look))
		{
			const Fmatrix Pre = Fmatrix().mul_43(Fmatrix().invert(CamTrans), LookPre);
			const Fmatrix Scaled = Fmatrix().mul_43(scale_layer_offset(Look, Item->Rig.left_hand_follow_turn), Fmatrix().invert(Look));
			Target.mulA_43(Fmatrix().mul_43(Fmatrix().mul_43(Pre, Scaled), Fmatrix().invert(Pre)));
		}

		Target.c.mad(actor->Cameras().Rig().LookSwayOffset(), Item->Rig.left_hand_follow_turn - 1.f);
	}

	return Target;
}

void player_hud::HandsIkLeftFollow(SHandsIkFrame& F, const Fmatrix& CamTrans, float Free, CActor* actor)
{
	const attachable_hud_item* Item = F.Item;
	const Fmatrix Hud = Fmatrix().mul_43(Fmatrix().invert(CamTrans), m_transform);
	const Fmatrix Seen = Fmatrix().mul_43(Hud, F.Delta);
	const bool Continuous = Ik.LeftFollow.Frame + 1 == Device.dwFrame;
	Ik.LeftFollow.Frame = Device.dwFrame;

	if (!hud_left_follow_custom(Item))
	{
		return;
	}

	const Fmatrix Target = LeftFollowTarget(F, CamTrans, Seen, actor);
	const Fquaternion TargetRotation = Fquaternion().set(Target);
	if (!Continuous || Item->Rig.left_hand_follow_lag <= 0.f)
	{
		Ik.LeftFollow = { TargetRotation, Target.c, {}, {}, Device.dwFrame };
	}
	else
	{
		Fvector Offset = HudRotation::Delta(TargetRotation, Ik.LeftFollow.Rotation);
		HudSpring::Follow(Offset, Ik.LeftFollow.RotationVelocity, zero_vel, Item->Rig.left_hand_follow_lag, Item->Rig.hand_sway_damping, Device.fTimeDelta);
		Ik.LeftFollow.Rotation = HudRotation::Apply(Offset, TargetRotation);
		HudSpring::Follow(Ik.LeftFollow.Position, Ik.LeftFollow.PositionVelocity, Target.c, Item->Rig.left_hand_follow_lag, Item->Rig.hand_sway_damping, Device.fTimeDelta);
	}

	if (Free <= 0.f)
	{
		return;
	}

	Fmatrix Desired;
	Desired.rotation(Ik.LeftFollow.Rotation);
	Desired.c = Ik.LeftFollow.Position;

	Fvector LayerRot;
	MovementLayersOffset.getXYZ(LayerRot);
	Fmatrix Bob;
	Bob.setXYZ(Fvector().mul(LayerRot, Item->Rig.left_hand_bob_rot));
	Bob.translate_over(Fvector().mul(MovementLayersOffset.c, Item->Rig.left_hand_bob_pos));
	Desired.mulB_43(Bob);

	const Fmatrix Correction = Fmatrix().mul_43(Fmatrix().mul_43(Fmatrix().invert(Hud), Desired), Fmatrix().mul_43(Fmatrix().invert(Seen), Hud));
	F.LeftTarget.mulA_43(hud_weighted_transform(Correction, Free));
}

void player_hud::UpdateHandJump(CActor* actor, float HalfLife)
{
	const u32 State = actor->GetMovementState(ACTOR_DEFS::EMovementStates::eReal);
	const float VerticalSpeed = actor->character_physics_support()->movement()->GetVelocity().y;
	const bool Airborne = (State & (mcJump | mcFall)) != 0;

	if ((State & mcJump) != 0 && (Ik.HandJump.StatePrev & mcJump) == 0)
	{
		Ik.HandJump.Time = 0.f;
		Ik.HandJump.Power = 1.f;
	}

	constexpr u32 LandingFlags = mcLanding | mcLanding2;
	if ((State & LandingFlags) != 0 && (Ik.HandJump.StatePrev & LandingFlags) == 0)
	{
		Ik.HandJump.Time = 0.f;
		Ik.HandJump.Power = -std::clamp(-Ik.HandJump.FallSpeed / HandJumpLandingSpeed, 0.f, 1.f);
	}

	Ik.HandJump.StatePrev = State;
	Ik.HandJump.FallSpeed = Airborne ? std::min(VerticalSpeed, Ik.HandJump.FallSpeed) : 0.f;
	Ik.HandJump.Time += Device.fTimeDelta;
	if (!Airborne && Ik.HandJump.Time >= HandJumpImpulseTime)
	{
		Ik.HandJump.Power = 0.f;
	}

	const bool Rising = Airborne && VerticalSpeed > 0.f && Ik.HandJump.Power >= 1.f;
	const float Target = Rising || Ik.HandJump.Time < HandJumpImpulseTime ? Ik.HandJump.Power : 0.f;
	HudSpring::Step(Ik.HandJump.Weight, Ik.HandJump.Velocity, Target, std::abs(Target) > std::abs(Ik.HandJump.Weight) ? HalfLife * 0.5f : HalfLife, 1.f, Device.fTimeDelta);
}

static Fvector hud_look_sway(CActor* actor, const Fvector& Look)
{
	const float Yaw = std::clamp(actor->fFPCamYawMagnitude, -PI_MUL_2, PI_MUL_2);
	const float Pitch = std::clamp(actor->fFPCamPitchMagnitude, -PI_MUL_2, PI_MUL_2);
	return Fvector().set(-Yaw * Look.y, -Pitch * Look.x, Yaw * Look.z);
}

static Fvector hud_jump_sway(const Fvector& Jump, float Weight)
{
	return Fvector().set(Jump.y, Jump.x, Jump.z).mul(Weight * PI / 180.f);
}

static float hud_aim_hand_sway(const attachable_hud_item* Item)
{
	return lerp(1.f, Item->Rig.aim_hand_sway_scale, Item->m_parent_hud_item->GetAimFactor());
}

void player_hud::HandsIkLeftSway(SHandsIkFrame& F, const Fmatrix& CamTrans, CActor* actor)
{
	const attachable_hud_item* Item = F.Item;
	if (!F.HasLeft)
	{
		Ik.LeftSway = {};
		return;
	}

	const float AttachWeight = F.HasAttach ? std::clamp(F.AttachTargetWeight.value_or(F.AttachWeight), 0.f, 1.f) : 0.f;
	const float Free = 1.f - hud_smooth(AttachWeight);

	HandsIkLeftFollow(F, CamTrans, Free, actor);

	const float Scale = Free * hud_aim_hand_sway(Item);
	const Fvector Bob = Fvector().mul(MovementLayersOffset.c, HandBobScale);
	const Fvector& BobScale = Item->Rig.left_hand_sway_bob;
	const Fvector Target = hud_look_sway(actor, Item->Rig.left_hand_sway_look).add(Fvector().set(-Bob.x * BobScale.y, Bob.y * BobScale.x, Bob.x * BobScale.z)).mul(Scale * PI / 180.f);
	HudSpring::Follow(Ik.LeftSway.Value, Ik.LeftSway.Velocity, Target, Item->Rig.hand_sway_inertia, Item->Rig.hand_sway_damping, Device.fTimeDelta);

	const Fvector Hpb = hud_jump_sway(Item->Rig.left_hand_sway_jump, Ik.HandJump.Weight * Scale).add(Ik.LeftSway.Value);
	if (Hpb.square_magnitude() > EPS_S)
	{
		F.LeftTarget.mulA_43(hud_rotation_about(Fmatrix().setHPB(Hpb.x, Hpb.y, Hpb.z), F.LeftTarget.c));
	}
}

void player_hud::HandsIkRightSway(SHandsIkFrame& F, CActor* actor)
{
	const attachable_hud_item* Item = F.Item;
	if (!F.HasRight)
	{
		Ik.RightSway = {};
		return;
	}

	const float Scale = hud_aim_hand_sway(Item);
	const Fvector Target = hud_look_sway(actor, Item->Rig.right_hand_sway_look).mul(Scale * PI / 180.f);
	HudSpring::Follow(Ik.RightSway.Value, Ik.RightSway.Velocity, Target, Item->Rig.hand_sway_inertia, Item->Rig.hand_sway_damping, Device.fTimeDelta);

	const Fvector Hpb = hud_jump_sway(Item->Rig.right_hand_sway_jump, Ik.HandJump.Weight * Scale).add(Ik.RightSway.Value);
	if (Hpb.square_magnitude() <= EPS_S)
	{
		return;
	}

	const Fmatrix Rotation = hud_rotation_about(Fmatrix().setHPB(Hpb.x, Hpb.y, Hpb.z), F.RightTarget.c);
	F.RightTarget.mulA_43(Rotation);
	if (!F.AncorInRightHand)
	{
		F.Delta.mulA_43(Rotation);
		if (F.HasLeft)
		{
			F.LeftTarget.mulA_43(Rotation);
			F.AttachTarget.mulA_43(Rotation);
		}
	}
}

static float hud_soft_limit(float Value, float Max)
{
	return Max > 0.f ? Max * tanhf(Value / Max) : Value;
}

void player_hud::UpdateTurnPivot(const attachable_hud_item* Item, CActor* actor)
{
	SHudTurnPivot& T = Ik.TurnPivot;
	const float Dt = Device.fTimeDelta;
	const float Aim = lerp(1.f, Item->Rig.aim_turn_pivot_scale, Item->m_parent_hud_item->GetAimFactor());
	const float RateSmooth = HudBlend::Smooth(Item->Rig.turn_pivot_inertia * 0.5f, Dt);
	T.Rate.x += (std::clamp(actor->fFPCamYawMagnitude, -PI_MUL_2, PI_MUL_2) - T.Rate.x) * RateSmooth;
	T.Rate.y += (std::clamp(actor->fFPCamPitchMagnitude, -PI_MUL_2, PI_MUL_2) - T.Rate.y) * RateSmooth;
	const float Yaw = T.Rate.x * Aim;
	const float Pitch = T.Rate.y * Aim;

	const float Max = Item->Rig.turn_pivot_max;
	const Fvector& Look = Item->Rig.turn_pivot_look;
	const Fvector LagTarget = { deg2rad(hud_soft_limit(-Yaw * Look.y, Max)), deg2rad(hud_soft_limit(-Pitch * Look.x, Max)), deg2rad(hud_soft_limit(Yaw * Look.z, Max)) };
	HudSpring::Follow(T.Lag.Value, T.Lag.Velocity, LagTarget, Item->Rig.turn_pivot_inertia, Item->Rig.turn_pivot_damping, Dt);
	HudSpring::Step(T.Tilt, T.TiltVelocity, deg2rad(hud_soft_limit(-Yaw * Item->Rig.turn_tilt, Item->Rig.turn_tilt_max)), Item->Rig.turn_pivot_inertia, 1.f, Dt);

	const float Speed = std::abs(Yaw);
	const float Envelope = Speed > T.LiftSpeed ? Item->Rig.turn_pivot_lift_inertia : Item->Rig.turn_pivot_lift_inertia * std::max(Item->Rig.turn_pivot_lift_fall, 1.f);
	T.LiftSpeed += (Speed - T.LiftSpeed) * HudBlend::Smooth(Envelope, Dt);
	const Fvector LiftTarget = { deg2rad(hud_soft_limit(T.LiftSpeed * Item->Rig.turn_pivot_lift, Max)), hud_soft_limit(T.LiftSpeed * Item->Rig.turn_pivot_lift_pos, Item->Rig.turn_pivot_lift_max), 0.f };
	HudSpring::Follow(T.Lift.Value, T.Lift.Velocity, LiftTarget, Item->Rig.turn_pivot_lift_inertia, 1.f, Dt);
}

Fvector player_hud::TurnPivotPoint(const SHandsIkFrame& F) const
{
	const attachable_hud_item* Item = F.Item;
	Fvector Pivot;
	if (Item->TurnPivotBone != BI_NONE)
	{
		Pivot = Item->m_model->LL_GetTransform(Item->TurnPivotBone).c;
		Item->m_attach_offset.transform_tiny(Pivot);
		F.Model->LL_GetTransform(F.Ancor).transform_tiny(Pivot);
	}
	else
	{
		Pivot = F.Model->LL_GetTransform(F.HasRight ? Ik.RightIkChain[2] : F.Ancor).c;
	}

	F.Delta.transform_tiny(Pivot);
	return Pivot;
}

Fvector player_hud::TurnGripShift(const attachable_hud_item* Item, const Fvector& Pivot, const Fmatrix& CamTrans, CActor* actor) const
{
	Fvector World;
	m_transform.transform_tiny(World, Pivot);
	Fvector Settled = World;
	Fmatrix LookPre, Look;
	if (Item->m_parent_hud_item->GetHudLookInertia(LookPre, Look))
	{
		Fmatrix().mul_43(Fmatrix().mul_43(LookPre, Fmatrix().invert(Look)), Fmatrix().invert(LookPre)).transform_tiny(Settled);
	}

	Fvector Sway;
	CamTrans.transform_dir(Sway, actor->Cameras().Rig().LookSwayOffset());
	Settled.sub(Sway);

	Fvector Shift;
	Fmatrix().invert(m_transform).transform_dir(Shift, Fvector().sub(Settled, World));
	return Shift.mul(1.f - Item->Rig.turn_pivot_grip_lag);
}

void player_hud::HandsIkTurnPivot(SHandsIkFrame& F, const Fmatrix& CamTrans, CActor* actor)
{
	const attachable_hud_item* Item = F.Item;
	if (!hud_turn_pivot_custom(F))
	{
		Ik.TurnPivot = {};
		return;
	}

	UpdateTurnPivot(Item, actor);
	const SHudTurnPivot& T = Ik.TurnPivot;

	const Fmatrix ModelToCam = Fmatrix().mul_43(Fmatrix().invert(CamTrans), m_transform);
	const Fmatrix CamToModel = Fmatrix().invert(ModelToCam);
	Fvector Pivot = TurnPivotPoint(F);

	Fvector Shift = Item->Rig.turn_pivot_grip_lag < 1.f ? TurnGripShift(Item, Pivot, CamTrans, actor) : Fvector().set(0.f, 0.f, 0.f);
	Fvector Up;
	CamToModel.transform_dir(Up, Fvector().set(0.f, T.Lift.Value.y, 0.f));
	Shift.add(Up);
	F.Delta.mulA_43(Fmatrix().translate(Shift));
	Pivot.add(Shift);

	const Fmatrix CamRotation = Fmatrix().setHPB(T.Lag.Value.x, T.Lag.Value.y + T.Lift.Value.x, T.Lag.Value.z + T.Tilt);
	const Fmatrix Rotation = Fmatrix().mul_43(Fmatrix().mul_43(CamToModel, CamRotation), ModelToCam);
	F.Delta.mulA_43(hud_rotation_about(Rotation, Pivot));
}

void player_hud::HandsIkItemBones(SHandsIkFrame& F, const Fmatrix* WristBefore, const Fmatrix& AncorBefore)
{
	attachable_hud_item* Item = F.Item;
	IKinematics* ItemModel = Item->m_model;
	if (ItemModel == nullptr || Item->m_model_combined || Item->LeftHandItemBones.empty() && Item->RightHandItemBones.empty())
	{
		return;
	}

	const Fmatrix ItemBefore = Fmatrix().mul_43(AncorBefore, Item->m_attach_offset);
	const Fmatrix ItemAfterInverse = Fmatrix().invert(Fmatrix().mul_43(F.Model->LL_GetTransform(F.Ancor), Item->m_attach_offset));
	const u16 Root = ItemModel->LL_GetBoneRoot();
	const Fvector RootPos = ItemModel->LL_GetTransform(Root).c;
	const Fvector RootBind = Fmatrix().invert(ItemModel->LL_GetData(Root).m2b_transform).c;

	const auto Follow = [&](const xr_vector<u16>& Bones, u16 Wrist, const Fmatrix& Before)
	{
		if (Bones.empty() || Wrist == BI_NONE)
		{
			return;
		}

		const Fmatrix Hand = Fmatrix().mul_43(F.Model->LL_GetTransform(Wrist), Fmatrix().invert(Before));
		const Fmatrix Delta = Fmatrix().mul_43(Fmatrix().mul_43(ItemAfterInverse, Hand), ItemBefore);

		for (u16 Bone : Bones)
		{
			const float Rest = Fmatrix().invert(ItemModel->LL_GetData(Bone).m2b_transform).c.distance_to(RootBind);
			const float Separation = ItemModel->LL_GetTransform(Bone).c.distance_to(RootPos) - Rest;
			const float Weight = hud_smooth(std::clamp((Separation - ItemBoneDetachStart) / ItemBoneDetachRange, 0.f, 1.f));
			if (Weight <= 0.f)
			{
				continue;
			}

			TransformBone(ItemModel, Bone, hud_weighted_transform(Delta, Weight));
		}
	};

	Follow(Item->LeftHandItemBones, F.HasLeft ? Ik.LeftIkChain[2] : BI_NONE, WristBefore[0]);
	Follow(Item->RightHandItemBones, F.HasRight ? Ik.RightIkChain[2] : BI_NONE, WristBefore[1]);
}

void player_hud::HandsIkReach(SHandsIkFrame& F)
{
	Fvector shift = zero_vel;
	const auto reach = [&](const u16* chain, const Fvector& target, float free)
	{
		const Fvector root = F.Model->LL_GetTransform(chain[0]).c;
		const float length = (root.distance_to(F.Model->LL_GetTransform(chain[1]).c) + F.Model->LL_GetTransform(chain[1]).c.distance_to(F.Model->LL_GetTransform(chain[2]).c)) * ReachSlack;
		const Fvector dir = Fvector().sub(target, root).mad(shift, -free);
		const float distance = dir.magnitude();
		if (distance > length)
		{
			shift.mad(dir, (1.f - length / distance) * free);
		}
	};

	F.TargetWeight = F.AttachTargetWeight.value_or(F.AttachWeight);
	const Fvector left_goal = Fvector().lerp(F.LeftTarget.c, F.AttachTarget.c, F.HasAttach ? F.TargetWeight : 0.f);
	const float left_free = F.GripArm ? 1.f - F.GripPoseWeight : 1.f;
	for (int i = 0; i < ReachIterations; i++)
	{
		if (F.HasRight)
		{
			reach(Ik.RightIkChain, F.RightTarget.c, 1.f);
		}

		if (F.HasLeft)
		{
			reach(Ik.LeftIkChain, left_goal, left_free);
		}
	}

	if (shift.square_magnitude() > EPS_S)
	{
		Fvector world_shift;
		m_transform.transform_dir(world_shift, shift);
		m_transform.c.add(world_shift);
		F.RightTarget.c.sub(shift);
		F.LeftTarget.c.sub(shift);
		F.AttachTarget.c.sub(shift);
		F.Delta.mulA_43(Fmatrix().translate(Fvector().invert(shift)));
	}
}

void player_hud::HandsIkSolve(SHandsIkFrame& F)
{
	attachable_hud_item* item = F.Item;
	if (!F.AncorInRightHand || !F.HasRight)
	{
		TransformBone(F.Model, F.Ancor, F.Delta);
	}

	if (F.HasRight)
	{
		SolveLimb(F.Model, Ik.RightIkChain, F.RightTarget, 1.f);
	}

	if (!F.HasLeft)
	{
		return;
	}

	if (F.GripArm)
	{
		HandsIkGripSolve(F);
		return;
	}

	const bool attach_pose = F.HasAttach && item->Rig.left_hand_attach_blend > 0.f && item->LeftHandAttachRefValid && F.AttachWeight > 0.f;
	const Fvector ElbowOffset = Fvector().mul(item->Rig.aim_left_elbow_offset, item->m_parent_hud_item->GetAimFactor());

	F.ArmBones = left_arm_subtree();
	const xr_vector<u16>& arm_bones = F.ArmBones;
	if (attach_pose && !arm_bones.empty() && item->LeftHandAttachPoseRef.size() == arm_bones.size())
	{
		const xr_vector<u16> upper_bones = left_arm_blend_bones();
		const float arm = hud_smooth(Ik.LeftHandAttachArmWeight);
		const bool retarget_arm = Ik.LeftHandAttachAnimatedArm && ArmRetargetReference(item, arm_bones);
		const Fmatrix current = F.Model->LL_GetTransform(arm_bones[0]);
		Fmatrix attach_root = item->LeftHandAttachArmRootRef;
		Fmatrix sprint_root_delta;
		if (F.SprintLayer > 0.f && SHudSprint::BoneDelta(m_model, F.Model->LL_GetData(arm_bones[0]).GetParentID(), sprint_root_delta))
		{
			attach_root.mulA_43(sprint_root_delta);
		}

		Fquaternion q_current, q_attach, q_arm, q_result;
		q_current.set(current);
		q_attach.set(attach_root);
		Fvector arm_pos = attach_root.c;
		float root_weight = F.AttachWeight * arm;
		if (retarget_arm)
		{
			Fquaternion q_retarget;
			q_retarget.set(Fmatrix().mul_43(Fmatrix().mul_43(Fmatrix().rotation(q_current), Fmatrix().invert(Fmatrix().rotation(Fquaternion().set(Ik.ArmRetargetRootRef)))), Fmatrix().rotation(q_attach)));
			q_arm.slerp(q_retarget, q_attach, arm);
			arm_pos.lerp(Fvector().add(attach_root.c, Fvector().sub(current.c, Ik.ArmRetargetRootRef.c)), attach_root.c, arm);
			root_weight = F.AttachWeight;
		}
		else
		{
			q_arm = q_attach;
		}

		q_result.slerp(q_current, q_arm, root_weight);

		Fmatrix result;
		result.rotation(q_result);
		result.c.lerp(current.c, arm_pos, root_weight);
		TransformBone(F.Model, arm_bones[0], Fmatrix().mul_43(result, Fmatrix().invert(current)));

		for (size_t i = 1; i < arm_bones.size(); ++i)
		{
			const u16 bone = arm_bones[i];

			if (F.FingerMark && std::find(Ik.FingerGripBones.begin(), Ik.FingerGripBones.end(), bone) != Ik.FingerGripBones.end())
			{
				continue;
			}

			const Fquaternion& target_pose = item->LeftHandAttachPoseRef[i];
			if (std::find(upper_bones.begin(), upper_bones.end(), bone) == upper_bones.end())
			{
				hud_blend_local(F.Model, bone, target_pose, F.AttachWeight, item->LeftHandAttachPosRef.size() == arm_bones.size() ? &item->LeftHandAttachPosRef[i] : nullptr);
			}
			else if (!retarget_arm)
			{
				hud_blend_local(F.Model, bone, target_pose, F.AttachWeight * arm);
			}
			else
			{
				const Fmatrix local = hud_bone_local(F.Model, bone);
				const Fmatrix offset = Fmatrix().mul_43(Fmatrix().rotation(target_pose), Fmatrix().invert(Fmatrix().rotation(Ik.ArmRetargetPose[i])));
				Fquaternion animated;
				animated.slerp(Fquaternion().set(Fmatrix().mul_43(offset, local)), target_pose, arm);
				hud_blend_local(F.Model, bone, animated, F.AttachWeight);
			}
		}

		Fmatrix target = F.LeftTarget;
		hud_blend_target(target, F.AttachTarget, F.TargetWeight);
		SolveLimb(F.Model, Ik.LeftIkChain, target, 1.f, ElbowOffset);
	}
	else
	{
		SolveLimb(F.Model, Ik.LeftIkChain, F.LeftTarget, 1.f, ElbowOffset);
		if (F.HasAttach && F.TargetWeight > 0.f)
		{
			SolveLimb(F.Model, Ik.LeftIkChain, F.AttachTarget, F.TargetWeight, ElbowOffset);
		}
	}
}

void player_hud::HandsIkGripSolve(SHandsIkFrame& F)
{
	Fmatrix Target = F.LeftTarget;
	hud_blend_target(Target, F.AttachTarget, F.TargetWeight);

	if (F.AttachWeight > 0.f)
	{
		const Fmatrix Current = F.Model->LL_GetTransform(F.GripRootBone);
		Fmatrix Placed = Current;
		hud_blend_target(Placed, F.GripRoot, F.GripPoseWeight);
		TransformBone(F.Model, F.GripRootBone, Fmatrix().mul_43(Placed, Fmatrix().invert(Current)));

		for (size_t i = 0; i < F.GripBones.size(); ++i)
		{
			const u16 Bone = F.GripBones[i];
			if (std::find(Ik.FingerGripBones.begin(), Ik.FingerGripBones.end(), Bone) == Ik.FingerGripBones.end())
			{
				const bool Limb = std::find(std::begin(Ik.LeftIkChain), std::end(Ik.LeftIkChain), Bone) != std::end(Ik.LeftIkChain);
				hud_blend_local(F.Model, Bone, Fquaternion().set(F.GripLocals[i]), Limb ? F.GripPoseWeight : F.AttachWeight);
			}
		}

		const Fvector Shoulder = F.Model->LL_GetTransform(Ik.LeftIkChain[0]).c;
		const Fvector Elbow = F.Model->LL_GetTransform(Ik.LeftIkChain[1]).c;
		const float Length = (Shoulder.distance_to(Elbow) + Elbow.distance_to(F.Model->LL_GetTransform(Ik.LeftIkChain[2]).c)) * ReachSlack;
		const Fvector Direction = Fvector().sub(Target.c, Shoulder);
		const float Distance = Direction.magnitude();
		if (Distance > Length)
		{
			TransformBone(F.Model, F.GripRootBone, Fmatrix().translate(Fvector().mul(Direction, (1.f - Length / Distance) * F.GripPoseWeight)));
		}
	}

	SolveLimb(F.Model, Ik.LeftIkChain, Target, 1.f);
}

void player_hud::HandsIkGripFingers(SHandsIkFrame& F)
{
	const float Marked = F.FingerMark ? lerp(F.AttachWeight, F.Finger.Weight, F.Finger.Hold) : F.AttachWeight;
	const float Weight = Marked * (1.f - F.GripFingerFree);
	if (Weight <= 0.f)
	{
		return;
	}

	const float Additive = F.GripRetarget ? hud_smooth(Ik.RetargetWeight) : 0.f;
	const u8 BaseMask = u8(~((1 << ADDITIVE_CHANNEL) | (1 << LAYER_ADDITIVE_CHANNEL)));
	for (size_t i = 0; i < F.GripBones.size(); ++i)
	{
		const u16 Bone = F.GripBones[i];
		if (std::find(Ik.FingerGripBones.begin(), Ik.FingerGripBones.end(), Bone) == Ik.FingerGripBones.end())
		{
			continue;
		}

		Fquaternion Target = Fquaternion().set(F.GripLocals[i]);
		Fmatrix BaseLocal, AnimLocal;
		if (Additive > 0.f && HudMaskedBoneLocal(m_model, F.Model, Bone, BaseMask, BaseLocal) && HudMaskedBoneLocal(m_model, F.Model, Bone, u8(-1), AnimLocal))
		{
			Fquaternion Delta;
			Delta.slerp(Fquaternion().identity(), Fquaternion().set(Fmatrix().mul_43(Fmatrix().invert(BaseLocal), AnimLocal)), Additive);
			Target.set(Fmatrix().mul_43(Fmatrix().rotation(Target), Fmatrix().rotation(Delta)));
		}

		hud_blend_local(F.Model, Bone, Target, Weight, &F.GripLocals[i].c);
	}
}

void player_hud::HandsIkFingerInertia(SHandsIkFrame& F)
{
	const size_t count = Ik.FingerGripBones.size();
	const float time = CCameraRig::HudInertialization();
	if (!F.HasLeft || count == 0 || time <= 0.f)
	{
		Ik.FingerPrevRot.clear();
		return;
	}

	const bool fresh = Ik.FingerPrevRot.size() != count || Device.dwFrame != Ik.FingerResidualFrame + 1;
	Ik.FingerResidualFrame = Device.dwFrame;
	if (fresh)
	{
		Ik.FingerPrevRot.assign(count, Fquaternion().identity());
		Ik.FingerPrevPos.assign(count, Fvector().set(0.f, 0.f, 0.f));
		Ik.FingerResidualRot.assign(count, Fquaternion().identity());
		Ik.FingerResidualPos.assign(count, Fvector().set(0.f, 0.f, 0.f));
	}

	const auto angle = [](const Fquaternion& q)
	{
		return 2.f * acosf(std::min(std::abs(q.w), 1.f));
	};

	const float jump_rot = std::max(FingerJumpAngle, FingerJumpAngleSpeed * Device.fTimeDelta);
	const float jump_pos = std::max(FingerJumpDistance, FingerJumpSpeed * Device.fTimeDelta);
	const float factor = HudBlend::Smooth(time / 3.f, Device.fTimeDelta);
	for (size_t i = 0; i < count; ++i)
	{
		const u16 bone = Ik.FingerGripBones[i];
		const Fmatrix local = hud_bone_local(F.Model, bone);
		const Fquaternion current = Fquaternion().set(local);
		const Fmatrix current_rot = Fmatrix().rotation(current);

		if (!fresh)
		{
			const Fmatrix step = Fmatrix().mul_43(Fmatrix().rotation(Ik.FingerPrevRot[i]), Fmatrix().invert(current_rot));
			const float jump = angle(Fquaternion().set(step));
			const Fvector step_pos = Fvector().sub(Ik.FingerPrevPos[i], local.c);
			if (jump > jump_rot || step_pos.magnitude() > jump_pos)
			{
				Ik.FingerResidualRot[i].set(Fmatrix().mul_43(Fmatrix().rotation(Ik.FingerResidualRot[i]), step));
				Ik.FingerResidualPos[i].add(step_pos);
			}

			Ik.FingerResidualRot[i].slerp(Fquaternion(Ik.FingerResidualRot[i]), Fquaternion().identity(), factor);
			Ik.FingerResidualPos[i].mul(1.f - factor);
		}

		Ik.FingerPrevRot[i] = current;
		Ik.FingerPrevPos[i] = local.c;

		const Fquaternion applied = Fquaternion().set(Fmatrix().mul_43(Fmatrix().rotation(Ik.FingerResidualRot[i]), current_rot));
		const Fvector applied_pos = Fvector().add(local.c, Ik.FingerResidualPos[i]);
		hud_blend_local(F.Model, bone, applied, 1.f, &applied_pos);
	}

}

void player_hud::HandsIkFingers(SHandsIkFrame& F)
{
	if (!F.HasLeft)
	{
		return;
	}

	if (F.GripArm)
	{
		HandsIkGripFingers(F);
		return;
	}

	attachable_hud_item* Item = F.Item;
	const xr_vector<u16>& ArmBones = F.ArmBones;
	const bool AttachRef = Item->LeftHandAttachRefValid && Item->LeftHandAttachPoseRef.size() == ArmBones.size();
	const bool IdleRef = (F.FingerHold || F.FingerSettle > 0.f) && !AttachRef && FingerGripReference(Item);
	const auto Apply = [&](float Weight)
	{
		for (size_t i = 0; i < Ik.FingerGripBones.size() && Weight > 0.f; ++i)
		{
			const u16 Bone = Ik.FingerGripBones[i];
			if (IdleRef)
			{
				hud_blend_local(F.Model, Bone, Item->FingerGripPose[i], Weight, Item->FingerGripPos.size() == Ik.FingerGripBones.size() ? &Item->FingerGripPos[i] : nullptr);
			}
			else if (const auto It = std::find(ArmBones.begin(), ArmBones.end(), Bone); AttachRef && It != ArmBones.end())
			{
				const size_t Index = It - ArmBones.begin();
				hud_blend_local(F.Model, Bone, Item->LeftHandAttachPoseRef[Index], Weight, Item->LeftHandAttachPosRef.size() == ArmBones.size() ? &Item->LeftHandAttachPosRef[Index] : nullptr);
			}
		}
	};

	if (F.FingerHold)
	{
		Apply(F.Finger.Weight * F.Finger.Hold * Item->Rig.left_hand_finger_grip);
	}

	if (F.FingerSettle > 0.f)
	{
		Apply(hud_smooth(F.FingerSettle));
	}
}

void player_hud::OnHudMotionStarted(const shared_str& motion)
{
	if (Ik.LeftHandAttachWeight > 0.f && m_model != nullptr && hud_is_idle(motion))
	{
		for (u16 bone : left_arm_subtree())
		{
			m_model->LL_SetInertializationBone(bone, false);
		}

		Ik.LeftHandAttachSnapFrame = Device.dwFrame;

		const attachable_hud_item* item = m_attached_items[0];
		const float arm_return = item != nullptr ? (1.f - Ik.LeftHandAttachArmWeight) * item->Rig.left_hand_attach_blend : 0.f;
		Ik.LeftHandAttachHold = CCameraRig::HudInertialization() > 0.f ? 0.f : std::max(std::max(item != nullptr ? item->Rig.idle_fade : 0.f, AttachHoldMin), arm_return) + AttachHoldPad;
	}
	else
	{
		Ik.LeftHandAttachHold = 0.f;
	}

	attachable_hud_item* item = m_attached_items[0];
	const EHudAttachMotion mode = item != nullptr && item->Rig.left_hand_attach_blend > 0.f && CCameraRig::Enabled() ? item->LeftHandAttachMotionMode(motion) : EHudAttachMotion::None;
	Ik.LeftHandAttachReaching = mode != EHudAttachMotion::None;
	Ik.LeftHandAttachAnimatedArm = mode == EHudAttachMotion::AnimatedArm || (mode == EHudAttachMotion::None && Ik.LeftHandAttachAnimatedArm && Ik.LeftHandAttachWeight > 0.f);

	if (item == nullptr || item->Rig.left_hand_attach_blend <= 0.f || !CCameraRig::Enabled() || m_model == nullptr)
	{
		return;
	}

	bool shown = Ik.LeftHandAttachWeight >= 1.f;
	if (!shown)
	{
		const player_hud_motion* anm = item->m_hand_motions.find_motion(item->LeftHandAttachTarget);
		shown = anm != nullptr && !anm->m_animations.empty() && hud_motion_amount(m_model, anm->m_animations[0].mid) >= AttachShownWeight;
	}

	if (Ik.LeftHandAttachReaching && shown)
	{
		Ik.LeftHandAttachWeight = 1.f;
	}
}

bool player_hud::FingerGripReference(attachable_hud_item* item)
{
	shared_str idle = "anm_idle";
	if (CHudItem* hud_item = item->m_parent_hud_item)
	{
		const shared_str current = hud_item->SetCurrentStateAnimation(hud_item->SetCurrentIdleAnimation());
		if (item->m_hand_motions.find_motion(current) != nullptr)
		{
			idle = current;
		}
	}

	if (item->FingerGripPoseMotion != idle)
	{
		item->FingerGripPoseMotion = idle;
		item->FingerGripPose.clear();

		const player_hud_motion* anm = item->m_hand_motions.find_motion(idle);
		if (m_model != nullptr && anm != nullptr && !anm->m_animations.empty())
		{
			hud_motion_local_pose(m_model, anm->m_animations[0].mid, 0.f, Ik.FingerGripBones, item->FingerGripPose, &item->FingerGripPos);
		}
	}

	return !item->FingerGripPose.empty() && item->FingerGripPose.size() == Ik.FingerGripBones.size();
}

bool player_hud::ArmRetargetReference(attachable_hud_item* item, const xr_vector<u16>& bones)
{
	const MotionID motion = hud_dominant_motion(m_model);
	if (!motion.valid() || !item->LeftHandAttachRefValid)
	{
		return false;
	}

	if (Ik.ArmRetargetMotion == motion)
	{
		return Ik.ArmRetargetPose.size() == bones.size();
	}

	Ik.ArmRetargetMotion = motion;
	Ik.ArmRetargetPose.clear();

	CMotion* root = m_model->LL_GetRootMotion(motion);
	if (root == nullptr)
	{
		return false;
	}

	const u16 ancor = m_ancors[item->m_attach_place_idx];
	const float length = root->GetLength();
	float best_time = 0.f;
	float best = flt_max;
	for (float time = 0.f; time <= length; time += SAMPLE_SPF)
	{
		Fmatrix ancor_ms;
		if (!m_model->LL_GetMotionBoneTransform(motion, time, ancor, ancor_ms))
		{
			return false;
		}

		const float deviation = hud_ancor_deviation(ancor_ms, item->LeftHandAttachAncorRef);
		if (deviation < best)
		{
			best = deviation;
			best_time = time;
		}
	}

	if (bones.empty() || !m_model->LL_GetMotionBoneTransform(motion, best_time, bones[0], Ik.ArmRetargetRootRef))
	{
		return false;
	}

	return hud_motion_local_pose(m_model, motion, best_time, bones, Ik.ArmRetargetPose) && Ik.ArmRetargetPose.size() == bones.size();
}

xr_vector<u16> player_hud::left_arm_subtree() const
{
	xr_vector<u16> bones = left_arm_blend_bones();
	if (bones.empty())
	{
		return bones;
	}

	bones.resize(1);
	const xr_vector<u16> children = hud_bone_descendants(m_model->dcast_PKinematics(), bones[0], BI_NONE);
	bones.insert(bones.end(), children.begin(), children.end());
	return bones;
}

void player_hud::OnShotAnimation(const attachable_hud_item* item)
{
	if (item == nullptr || !CCameraRig::Enabled())
	{
		return;
	}

	const float variation = item->Rig.shot_anim_variation;
	ShotRotScale.set(1.f + ::Random.randFs(variation), 1.f + ::Random.randFs(variation), 1.f + ::Random.randFs(variation));
	ShotPosScale.set(1.f + ::Random.randFs(variation), 1.f + ::Random.randFs(variation), 1.f + ::Random.randFs(variation));
	ShotTwist.set(::Random.randFs(item->Rig.shot_anim_twist), ::Random.randFs(item->Rig.shot_anim_twist));

	const SCameraRigParams& rig = CCameraRig::Params();
	++Ik.ShotFingers.BurstShots;
	const float base = rig.shot_fingers_chance;
	const float chance = base > 0.f ? std::min(base + rig.shot_fingers_burst_chance * float(Ik.ShotFingers.BurstShots - 1), std::max(rig.shot_fingers_max_chance, base)) : 0.f;
	Ik.ShotFingers.Pending = chance > 0.f && ::Random.randF() < chance;
	Ik.ShotFingers.SinceShot = 0.f;
	Ik.ShotFingers.Stopping = Ik.ShotFingers.Active;
}

static float hud_pose_track(SHudPoseTrack& track, IKinematicsAnimated* model, MotionID motion, MotionID reference, xr_vector<u16> bones)
{
	track = {};
	CMotion* root = motion.valid() ? model->LL_GetRootMotion(motion) : nullptr;
	if (root == nullptr || bones.empty() || !hud_motion_local_pose(model, reference.valid() ? reference : motion, 0.f, bones, track.Reference, &track.ReferencePos))
	{
		track = {};
		return 0.f;
	}

	CMotionDef* def = model->LL_GetMotionDef(motion);
	track.Model = model;
	track.Motion = motion;
	track.Speed = def == nullptr || def->Speed() <= EPS ? 1.f : def->Speed();
	track.Bones = std::move(bones);
	return root->GetLength() / track.Speed;
}

static void hud_pose_track_apply(const SHudPoseTrack& track, float time, float weight)
{
	CMotion* root = track.Model != nullptr ? track.Model->LL_GetRootMotion(track.Motion) : nullptr;
	xr_vector<Fquaternion> pose;
	xr_vector<Fvector> positions;
	if (weight <= 0.f || root == nullptr)
	{
		return;
	}

	time = std::min(time * track.Speed, std::max(float(root->get_count()) - 1.f, 0.f) * SAMPLE_SPF);
	if (!hud_motion_local_pose(track.Model, track.Motion, time, track.Bones, pose, &positions) || pose.size() != track.Reference.size() || positions.size() != track.ReferencePos.size())
	{
		return;
	}

	weight = std::min(weight, 1.f);
	IKinematics* kinematics = track.Model->dcast_PKinematics();
	for (size_t i = 0; i < track.Bones.size(); ++i)
	{
		const u16 bone = track.Bones[i];
		const Fmatrix parent = kinematics->LL_GetTransform(kinematics->LL_GetData(bone).GetParentID());
		const Fmatrix bone_ms = kinematics->LL_GetTransform(bone);
		const Fmatrix local = Fmatrix().mul_43(Fmatrix().invert(parent), bone_ms);
		Fmatrix reference, sample, moved_local;
		reference.rotation(track.Reference[i]);
		sample.rotation(pose[i]);
		moved_local.mul_43(local, hud_weighted_transform(Fmatrix().mul_43(Fmatrix().invert(reference), sample), weight));
		moved_local.c.mad(local.c, Fvector().sub(positions[i], track.ReferencePos[i]), weight);
		TransformBone(kinematics, bone, Fmatrix().mul_43(Fmatrix().mul_43(parent, moved_local), Fmatrix().invert(bone_ms)));
	}
}

static bool hud_item_zoomed(const attachable_hud_item* Item)
{
	const CWeapon* Weapon = Item->m_parent_hud_item->cast_weapon();
	return Weapon != nullptr && Weapon->IsZoomed();
}

void player_hud::StartShotFingers(attachable_hud_item* item)
{
	SHudShotFingers& S = Ik.ShotFingers;
	const SHudRetargetLayer* layer = nullptr;
	for (const auto& [alias, it] : item->RetargetLayers)
	{
		if (alias == "anm_idle")
		{
			layer = &it;
			break;
		}

		if (layer == nullptr && hud_is_idle(alias))
		{
			layer = &it;
		}
	}

	const MotionID motion = layer != nullptr && layer->Motion.size() != 0 ? m_model->ID_Cycle_Safe(layer->Motion) : MotionID();
	CMotionDef* def = motion.valid() ? m_model->LL_GetMotionDef(motion) : nullptr;
	if (def == nullptr)
	{
		return;
	}

	const xr_string prefix = pSettings->read_if_exists<str_c>("camera_rig", "shot_fingers_mark", "mm_shoot");
	const float speed = def->Speed() <= EPS ? 1.f : def->Speed();
	CMotion* root = m_model->LL_GetRootMotion(motion);
	const float length = root != nullptr ? root->GetLength() / speed : flt_max;

	xr_vector<std::pair<float, float>> intervals;
	for (const motion_marks& marks : def->marks)
	{
		const xr_string_view mark_name = marks.name.c_str();
		if (!mark_name.starts_with(prefix) || mark_name.size() != prefix.size() && mark_name[prefix.size()] != '_')
		{
			continue;
		}

		for (const motion_marks::interval& interval : marks.intervals)
		{
			intervals.emplace_back(interval.first, interval.second);
		}
	}

	std::sort(intervals.begin(), intervals.end());
	for (size_t i = 0; i < intervals.size(); ++i)
	{
		const float next = i + 1 < intervals.size() ? intervals[i + 1].first : length;
		intervals[i].second = std::min({ intervals[i].second, length, next });
	}

	std::erase_if(intervals, [](const std::pair<float, float>& it) { return it.second <= it.first + EPS_L; });
	if (intervals.empty())
	{
		return;
	}

	IKinematics* kinematics = m_model->dcast_PKinematics();
	S.Full = !hud_item_zoomed(item) && ::Random.randF() < CCameraRig::Params().shot_fingers_full_chance;
	if (S.Full)
	{
		S.Track.Bones = hud_bone_descendants(kinematics, kinematics->LL_GetBoneRoot(), BI_NONE);
	}
	else
	{
		S.Track.Bones.clear();
		const u16 ancor = m_ancors[item->m_attach_place_idx];
		for (const u16 wrist : { Ik.RightIkChain[2], Ik.LeftIkChain[2] })
		{
			if (wrist != BI_NONE)
			{
				const xr_vector<u16> fingers = hud_bone_descendants(kinematics, wrist, ancor);
				S.Track.Bones.insert(S.Track.Bones.end(), fingers.begin(), fingers.end());
			}
		}
	}

	const std::pair<float, float>& interval = intervals[::Random.randI(intervals.size())];
	S.Track.Model = m_model;
	S.Track.Speed = speed;
	S.First = interval.first;
	S.Second = interval.second;
	S.Track.Motion = motion;
	if (S.Track.Bones.empty() || !hud_motion_local_pose(m_model, motion, S.First * S.Track.Speed, S.Track.Bones, S.Track.Reference, &S.Track.ReferencePos))
	{
		return;
	}

	S.Time = 0.f;
	S.Fade = 1.f;
	S.Stopping = false;
	S.Active = true;
}

void player_hud::UpdateShotFingers(bool BeforeIk)
{
	SHudShotFingers& S = Ik.ShotFingers;
	attachable_hud_item* item = m_attached_items[0];
	if (item == nullptr || item->m_model_combined || m_model == nullptr || !CCameraRig::Enabled())
	{
		S = {};
		return;
	}

	if (!BeforeIk)
	{
		if (S.Active && !S.Full)
		{
			hud_pose_track_apply(S.Track, std::min(S.First + S.Time, S.Second), S.Weight);
		}

		return;
	}

	const float blend = CCameraRig::Params().shot_fingers_blend;
	const u32 state = item->m_parent_hud_item->GetState();
	const bool idle = state == CHUDState::eIdle;
	if (idle && S.PrevState != CHUDState::eIdle && S.PrevState != CHUDState::eHiding && S.PrevState != CHUDState::eHidden && S.BurstShots == 0 && !S.Pending)
	{
		const float chance = CCameraRig::Params().shot_fingers_chance;
		S.Pending = chance > 0.f && ::Random.randF() < chance;
		S.SinceShot = 0.f;
	}

	S.PrevState = state;
	if (idle)
	{
		S.BurstShots = 0;
	}
	else if (S.Active && S.BurstShots == 0)
	{
		S.Stopping = true;
	}

	if (S.Pending)
	{
		S.SinceShot += Device.fTimeDelta;
		if (!S.Active && idle && S.SinceShot >= CCameraRig::Params().shot_fingers_delay)
		{
			S.Pending = false;
			StartShotFingers(item);
		}
	}

	if (!S.Active)
	{
		return;
	}

	if (S.Full && hud_item_zoomed(item))
	{
		S.Stopping = true;
	}

	S.Time += Device.fTimeDelta;
	if (S.Stopping)
	{
		S.Fade = blend > EPS ? S.Fade - Device.fTimeDelta / blend : 0.f;
	}

	const float blend_out = CCameraRig::Params().shot_fingers_blend_out;
	const float time = S.First + S.Time;
	if (time >= S.Second + blend_out || S.Fade <= 0.f)
	{
		S.Active = false;
		return;
	}

	const float edge = std::min(blend, (S.Second - S.First) * 0.5f);
	S.Weight = hud_smooth(hud_mark_ramp(time - S.First, edge) * hud_mark_ramp(S.Second + blend_out - time, blend_out) * std::clamp(S.Fade, 0.f, 1.f));
	if (S.Full)
	{
		hud_pose_track_apply(S.Track, std::min(S.First + S.Time, S.Second), S.Weight);
	}
}

void player_hud::OnEmptyShot(attachable_hud_item* item)
{
	SHudEmptyShotFingers& S = Ik.EmptyShotFingers;
	const SCameraRigParams& rig = CCameraRig::Params();
	if (item == nullptr || item->m_model_combined || m_model == nullptr || !CCameraRig::Enabled() || (rig.empty_shot_fingers <= 0.f && rig.empty_shot_trigger <= 0.f))
	{
		return;
	}

	const player_hud_motion* anm = nullptr;
	if (hud_item_zoomed(item))
	{
		anm = item->m_hand_motions.find_motion("anm_shoot_aim");
	}

	if (anm == nullptr || anm->m_animations.empty())
	{
		anm = item->m_hand_motions.find_motion("anm_shoot");
	}

	if (anm == nullptr || anm->m_animations.empty())
	{
		return;
	}

	S = {};
	const motion_descr& hands = anm->m_animations[::Random.randI(anm->m_animations.size())];
	const player_hud_motion* idle = item->OwnIdle();

	if (rig.empty_shot_fingers > 0.f && Ik.RightIkChain[2] != BI_NONE)
	{
		const shared_str reference = item->AdditiveReference.size() != 0 ? item->AdditiveReference : idle != nullptr ? idle->m_base_name : shared_str();
		S.Length = hud_pose_track(S.Hands, m_model, hands.mid, reference.size() != 0 ? m_model->ID_Cycle_Safe(reference) : MotionID(),
			hud_bone_descendants(m_model->dcast_PKinematics(), Ik.RightIkChain[2], m_ancors[item->m_attach_place_idx]));
	}

	IKinematicsAnimated* weapon = item->m_model != nullptr ? item->m_model->dcast_PKinematicsAnimated() : nullptr;
	if (rig.empty_shot_trigger > 0.f && weapon != nullptr)
	{
		const xr_string def_bones = pSettings->read_if_exists<str_c>("camera_rig", "empty_shot_trigger_bones", "j_trigger");
		const xr_string names = pSettings->read_if_exists<str_c>(item->m_sect_name, "empty_shot_trigger_bones", def_bones.c_str());
		xr_vector<u16> bones;
		string128 name = {};
		for (int i = 0, count = _GetItemCount(names.c_str()); i < count; ++i)
		{
			const u16 bone = item->m_model->LL_BoneID(_GetItem(names.c_str(), i, name));
			if (bone != BI_NONE && bone != item->m_model->LL_GetBoneRoot())
			{
				bones.push_back(bone);
			}
		}

		const MotionID reference = idle != nullptr ? hud_item_motion(weapon, idle, idle->m_animations.front().name, false) : MotionID();
		S.Length = std::max(S.Length, hud_pose_track(S.Item, weapon, hud_item_motion(weapon, anm, hands.name, false), reference, std::move(bones)));
	}

	S.Active = S.Length > EPS_L;
}

void player_hud::UpdateEmptyShotFingers(bool BeforeIk)
{
	SHudEmptyShotFingers& S = Ik.EmptyShotFingers;
	attachable_hud_item* item = m_attached_items[0];
	if (!S.Active)
	{
		return;
	}

	if (item == nullptr || item->m_model_combined || m_model == nullptr || !CCameraRig::Enabled())
	{
		S = {};
		return;
	}

	const SCameraRigParams& rig = CCameraRig::Params();
	if (!BeforeIk)
	{
		hud_pose_track_apply(S.Hands, S.Time, S.Weight * rig.empty_shot_fingers);
		hud_pose_track_apply(S.Item, S.Time, S.Weight * rig.empty_shot_trigger);
		return;
	}

	const u32 state = item->m_parent_hud_item->GetState();
	if (state != CHUDState::eIdle && state != CWeapon::eFire && state != CWeapon::eFire2)
	{
		S.Stopping = true;
	}

	const float blend = rig.empty_shot_fingers_blend;
	S.Time += Device.fTimeDelta;
	if (S.Stopping)
	{
		S.Fade = blend > EPS ? S.Fade - Device.fTimeDelta / blend : 0.f;
	}

	if (S.Time >= S.Length || S.Fade <= 0.f)
	{
		S.Active = false;
		return;
	}

	const float edge = std::min(blend, S.Length * 0.5f);
	S.Weight = hud_smooth(hud_mark_ramp(S.Time, edge) * hud_mark_ramp(S.Length - S.Time, edge) * std::clamp(S.Fade, 0.f, 1.f));
}

void player_hud::SyncSprintBlend()
{
	CObject* entity = Level().CurrentEntity();
	CActor* actor = entity != nullptr ? entity->cast_actor() : nullptr;
	CHudItem* item = m_attached_items[0] != nullptr ? m_attached_items[0]->m_parent_hud_item : nullptr;

	bool sprint = false;
	bool aiming = false;
	if (actor != nullptr && item != nullptr && CCameraRig::Enabled())
	{
		const u32 state = item->GetState();
		const bool idle = state == CHUDState::eIdle || state == CHUDState::eSprintStart || state == CHUDState::eSprintEnd;
		CWeapon* weapon = item->cast_weapon();
		const bool sprint_action = weapon != nullptr && smart_cast<CWeaponPistol*>(weapon) == nullptr && (state == CWeapon::eReload || state == CWeapon::eSwitchMode || state == CWeapon::eSafemodeSwitch);
		const bool unpended = !item->IsPending() && state != CHUDState::eHiding && state != CHUDState::eHidden;
		const u32 movement = actor->GetMovementState(ACTOR_DEFS::EMovementStates::eReal);
		const bool airborne = (movement & (ACTOR_DEFS::EMoveCommand::mcJump | ACTOR_DEFS::EMoveCommand::mcFall)) != 0;
		aiming = weapon != nullptr && weapon->AimLayered();
		sprint = (idle || sprint_action || unpended) && (movement & ACTOR_DEFS::EMoveCommand::mcSprint) != 0 && !airborne && !aiming;
	}

	Sprint.Update(m_model, m_attached_items[0], sprint, aiming);
}

void player_hud::UpdateCarryPose(CActor* actor)
{
	attachable_hud_item* item = m_attached_items[0];
	CWeapon* weapon = item != nullptr && item->m_parent_hud_item != nullptr ? item->m_parent_hud_item->cast_weapon() : nullptr;
	if (!CCameraRig::Enabled() || actor == nullptr || weapon == nullptr)
	{
		CrouchPoseValue = 0.f;
		CrouchPoseVelocity = 0.f;
		WalkPoseValue = 0.f;
		WalkPoseVelocity = 0.f;
		WalkTime = 0.f;
		CrouchTime = 0.f;
		return;
	}

	const u32 state = actor->GetMovementState(ACTOR_DEFS::EMovementStates::eReal);
	const bool zoom = weapon->IsZoomed() || weapon->m_bIsAimStarted;
	const bool sprint = (state & ACTOR_DEFS::EMoveCommand::mcSprint) != 0;
	const bool crouch = (state & ACTOR_DEFS::EMoveCommand::mcCrouch) != 0 && !zoom;
	const bool walking = (state & ACTOR_DEFS::EMoveCommand::mcAnyMove) != 0 && !sprint && !zoom && (weapon->GetState() == CHUDState::eIdle || weapon->GetState() == CHUDState::eDeviceSwitch);

	WalkTime = walking ? WalkTime + Device.fTimeDelta : 0.f;
	const float walk_target = walking && WalkTime >= item->Rig.walk_pose_delay ? 1.f : 0.f;
	CrouchTime = crouch ? CrouchTime + Device.fTimeDelta : 0.f;
	const float crouch_target = crouch && CrouchTime >= item->Rig.crouch_pose_delay ? 1.f : 0.f;

	const float crouch_half_life = crouch_target < CrouchPoseValue && item->Rig.crouch_pose_inertia_out >= 0.f ? item->Rig.crouch_pose_inertia_out : item->Rig.crouch_pose_inertia;
	HudSpring::Step(CrouchPoseValue, CrouchPoseVelocity, crouch_target, crouch_half_life, item->Rig.carry_pose_damping, Device.fTimeDelta);
	HudSpring::Step(WalkPoseValue, WalkPoseVelocity, walk_target, walk_target < WalkPoseValue ? item->Rig.walk_pose_inertia_out : item->Rig.walk_pose_inertia, item->Rig.carry_pose_damping, Device.fTimeDelta);
}

void player_hud::TriggerScriptLayersInertia(float half_life)
{
	if (half_life <= 0.f)
	{
		return;
	}

	ScriptInertiaPending = true;
	ScriptInertiaHalfLife = half_life;
}

Fmatrix player_hud::CarryPoseOffset() const
{
	const attachable_hud_item* item = m_attached_items[0];
	if (item == nullptr || (fis_zero(CrouchPoseValue) && fis_zero(WalkPoseValue)))
	{
		return Fidentity;
	}

	Fvector rot = Fvector().set(0.f, 0.f, 0.f).mad(item->Rig.crouch_hud_offset_rot, CrouchPoseValue).mad(item->Rig.walk_hud_offset_rot, WalkPoseValue);
	rot.mul(PI / 180.f);
	Fmatrix offset;
	offset.setXYZ(rot);
	offset.translate_over(Fvector().set(0.f, 0.f, 0.f).mad(item->Rig.crouch_hud_offset_pos, CrouchPoseValue).mad(item->Rig.walk_hud_offset_pos, WalkPoseValue));
	return offset;
}

void player_hud::UpdateSprintPose()
{
	const attachable_hud_item* item = m_attached_items[0];
	const u16 ancor = item != nullptr && item->m_attach_place_idx < m_ancors.size() ? m_ancors[item->m_attach_place_idx] : BI_NONE;
	Sprint.UpdatePose(m_model, item, ancor);
}

void player_hud::CutSprintEnd()
{
	Sprint.CutEnd(m_model);
}

void player_hud::UpdateRetargetLayerWeight()
{
	const attachable_hud_item* item = m_attached_items[0];
	if (m_model == nullptr || item == nullptr || !item->RetargetLayerPlaying)
	{
		return;
	}

	m_model->LL_SetCyclePower(ADDITIVE_CHANNEL, item->RetargetMotion, std::max(1.f - hud_smooth(hud_channel_weight(m_model, LAYER_ADDITIVE_CHANNEL)) * Sprint.Fade, 0.001f));
}

void player_hud::ReloadRigParams()
{
	if (m_model != nullptr)
	{
		m_model->LL_SetInertialization(CCameraRig::HudInertialization());
		m_model->LL_SetSmoothBlend(CCameraRig::Enabled());
		m_model->LL_SetCubicInterpolation(CCameraRig::AnimCubic());
	}

	for (attachable_hud_item* item : m_pool)
	{
		item->LoadRigParams();
	}
}

void player_hud::LoadHandsIkChains(const shared_str& Sect)
{
	IKinematics* Kinematics = m_model->dcast_PKinematics();
	const auto LoadChain = [&](const char* Key, u16* Chain)
	{
		string128 Bone;
		const char* Names = pSettings->read_if_exists<str_c>(Sect, Key, pSettings->read_if_exists<str_c>("camera_rig", Key, nullptr));
		const bool Valid = Names != nullptr && _GetItemCount(Names) == 3;
		for (int i = 0; i < 3; i++)
		{
			Chain[i] = Valid ? Kinematics->LL_BoneID(_GetItem(Names, i, Bone)) : BI_NONE;
		}
	};

	LoadChain("left_hand_ik_chain", Ik.LeftIkChain);
	LoadChain("right_hand_ik_chain", Ik.RightIkChain);
}

void player_hud::ApplyLayersIk(const Fmatrix& Trans, const Fmatrix& TransRig, const Fmatrix& TransTurn, const Fvector& TurnShift, const Fmatrix& ScriptLayers, const Fmatrix& MovementLayers, const Fmatrix& CarryPose, CActor* actor, float IkShare)
{
	attachable_hud_item* Item = m_attached_items[0];
	Ik.LayersIk = IkShare > 0.f && actor != nullptr && Item != nullptr && !Item->m_model_combined && m_attached_items[1] == nullptr && m_animator_item == nullptr && Ik.RightIkChain[2] != BI_NONE;
	if (!Ik.LayersIk)
	{
		return;
	}

	const hud_item_measures& Measures = Item->m_measures;
	const Fvector& BasePos = Measures.m_hands_positions.hands_offsets_tune[EHudOffsetAxis::eAxisPos][EHudOffsetType::eDefault];
	const Fvector& BaseRot = Measures.m_hands_positions.hands_offsets_tune[EHudOffsetAxis::eAxisRot][EHudOffsetType::eDefault];

	const float OffsetShare = Item->IkEnabled ? IkShare : 0.f;
	Fquaternion RigidRotation;
	RigidRotation.slerp(HudRotation::FromEuler(attach_rot()), HudRotation::FromEuler(BaseRot), OffsetShare);
	Fmatrix RigidAttach;
	RigidAttach.rotation(RigidRotation);
	RigidAttach.c.lerp(attach_pos(), BasePos, OffsetShare);

	const float RigidShare = 1.f - IkShare;
	Fmatrix Rigid = TransTurn;
	Rigid.c.mad(TurnShift, -IkShare);
	Rigid.mulB_43(scale_layer_offset(Fmatrix().mul_43(Fmatrix().invert(TransTurn), TransRig), RigidShare));

	const Fmatrix CollisionInv = Fmatrix().invert(Item->CollisionXform);
	Fmatrix LookPre, Look;
	if (Item->m_parent_hud_item->GetHudLookInertia(LookPre, Look))
	{
		Rigid.mulB_43(Fmatrix().mul_43(Fmatrix().invert(TransRig), LookPre));
		Rigid.mulB_43(scale_layer_offset(Look, RigidShare));
		Rigid.mulB_43(Fmatrix().mul_43(Fmatrix().invert(Fmatrix().mul_43(LookPre, Look)), Trans).mulB_43(CollisionInv));
	}
	else
	{
		Rigid.mulB_43(Fmatrix().mul_43(Fmatrix().invert(TransRig), Trans).mulB_43(CollisionInv));
	}

	Rigid.mulB_43(scale_layer_offset(Item->CollisionXform, RigidShare));
	Rigid.mulB_43(RigidAttach);
	Rigid.mulB_43(scale_layer_offset(ScriptLayers, 1.f - IkShare));
	Rigid.mulB_43(scale_layer_offset(MovementLayers, 1.f - IkShare));
	Rigid.mulB_43(scale_layer_offset(CarryPose, 1.f - IkShare));

	Ik.LayersIkOffset.invert(Rigid).mulB_43(m_transform);
	m_transform.set(Rigid);

	m_transformL.set(Rigid);
}

static CCameraRig* hud_actor_rig()
{
	CObject* Entity = Level().CurrentControlEntity();
	CActor* Actor = Entity != nullptr ? Entity->cast_actor() : nullptr;
	return Actor != nullptr ? &Actor->Cameras().Rig() : nullptr;
}

static void hud_sprint_camera(const attachable_hud_item* Item, const char* Alias, float Phase, float Power)
{
	CCameraRig* Rig = hud_actor_rig();
	if (Rig == nullptr)
	{
		return;
	}

	const auto& Anims = Item->m_hand_motions.m_anims;
	const auto It = std::find_if(Anims.begin(), Anims.end(), [Alias](const player_hud_motion& M) { return M.m_alias_name == Alias; });
	const player_hud_motion* Motion = It != Anims.end() && It->m_base_name.size() != 0 ? &*It : nullptr;
	string_path Camera;
	xr_strconcat(Camera, "camera_effects\\weapon\\", Motion != nullptr ? Motion->m_base_name.c_str() : "", ".anm");
	if (Motion != nullptr && Rig->PlayAnim(Camera, crcSprint, CalcMotionSpeed(Alias) * Motion->m_anim_speed, false, { Power, Power, Power }, { Power, Power, Power }))
	{
		Rig->SeekChannel(crcSprint, Phase);
	}
	else
	{
		Rig->StopChannel(crcSprint);
	}
}

namespace PlayerHudIK
{
	const char* SHudSprint::StageAlias() const
	{
		switch (Stage)
		{
		case EHudSprintStage::Start:	return SprintStartAlias;
		case EHudSprintStage::Loop:		return SprintLoopAlias;
		case EHudSprintStage::End:		return SprintEndAlias;
		case EHudSprintStage::Aim:		return AimEnd ? SprintEndAlias : nullptr;
		default:						return nullptr;
		}
	}

	bool SHudSprint::BaseTransform(IKinematicsAnimated* Model, u16 Bone, Fmatrix& Result)
	{
		return Bone != BI_NONE && Model->LL_GetBoneTransformMasked(Bone, u8(~(1 << LAYER_ADDITIVE_CHANNEL)), Result);
	}

	bool SHudSprint::BoneDelta(IKinematicsAnimated* Model, u16 Bone, Fmatrix& Result)
	{
		Fmatrix Base;
		if (Bone == BI_NONE || !BaseTransform(Model, Bone, Base))
		{
			return false;
		}

		Result.mul_43(Model->dcast_PKinematics()->LL_GetTransform(Bone), Fmatrix().invert(Base));
		return true;
	}

	bool SHudSprint::Enabled(IKinematicsAnimated* Model, const attachable_hud_item* Current) const
	{
		return Model != nullptr && Current != nullptr && Current == Item && LoopMotion.valid();
	}

	void SHudSprint::Attach(IKinematicsAnimated* Model, const attachable_hud_item* Current)
	{
		Stop(Model, Current->SprintLayerBlend());
		Item = Current;
		Resolve(Model, Current);

		BaseMotion = MotionID();
		BaseResidual[0] = Fidentity;
		BaseResidual[1] = Fidentity;
	}

	void SHudSprint::Resolve(IKinematicsAnimated* Model, const attachable_hud_item* Current)
	{
		StartMotion = MotionID();
		LoopMotion = MotionID();
		EndMotion = MotionID();
		ReferenceMotion = MotionID();
		if (Model == nullptr || Current == nullptr || !Current->SprintLayered())
		{
			return;
		}

		StartMotion = Current->AliasMotion(SprintStartAlias);
		LoopMotion = Current->AliasMotion(SprintLoopAlias);
		EndMotion = Current->AliasMotion(SprintEndAlias);

		const shared_str Reference = Current->SprintLayerReference();
		if (Reference.size() != 0)
		{
			ReferenceMotion = Model->ID_Cycle_Safe(Reference);
		}
	}

	bool SHudSprint::Play(IKinematicsAnimated* Model, const attachable_hud_item* Current, MotionID Motion, bool Loop, float Phase, float Power, bool Inertialize)
	{
		if (Model == nullptr || !Motion.valid())
		{
			return false;
		}

		CMotionDef* Def = Model->LL_GetMotionDef(Motion);
		const float Rate = 1.f / Current->SprintLayerBlend();
		float Accrue = Rate;
		if (Motion == StartMotion)
		{
			float BlendIn = Current->Rig.sprint_blend_in > 0.f ? Current->Rig.sprint_blend_in : Current->SprintLayerBlend();
			if (CMotion* Root = Model->LL_GetRootMotion(Motion))
			{
				const float Speed = std::max(Def != nullptr ? Def->Speed() : 1.f, EPS);
				BlendIn = std::min(BlendIn, Root->GetLength() / Speed * (1.f - std::clamp(Phase, 0.f, 1.f)));
			}

			Accrue = 1.f / std::max(BlendIn, MinBlendTime);
		}

		const bool Crowded = hud_channel_blends(Model, LAYER_ADDITIVE_CHANNEL) > SprintMaxBlends;
		const bool Inertial = (Inertialize || Fade < 1.f || Crowded) && CCameraRig::HudInertialization() > 0.f;
		Fade = 1.f;
		for (u16 Part = 0, Count = Model->partitions().count(); Part < Count; ++Part)
		{
			if (Inertial)
			{
				LayerSeam = true;
				Model->LL_InertializePart(Part, Current->SprintLayerBlend(), LAYER_ADDITIVE_CHANNEL);
				Model->LL_CloseCycle(Part, 1 << LAYER_ADDITIVE_CHANNEL);
			}
			else if (Crowded)
			{
				Model->LL_CloseCycle(Part, 1 << LAYER_ADDITIVE_CHANNEL);
			}
			else
			{
				Model->LL_FadeCycle(Part, Rate, 1 << LAYER_ADDITIVE_CHANNEL);
			}

			CBlend* B = Model->LL_PlayCycle(Part, Motion, !Inertial, Accrue, Rate, Def != nullptr ? Def->Speed() : 1.f, !Loop, nullptr, nullptr, LAYER_ADDITIVE_CHANNEL);
			if (B != nullptr)
			{
				B->additive_ref = ReferenceMotion;
				B->fall_at_end = false;
				B->blendPower = std::clamp(Power, 0.05f, 1.f);
				B->timeCurrent = std::clamp(Phase, 0.f, 1.f) * std::max(B->timeTotal - END_EPS, 0.f);
			}
		}

		if (Motion != LoopMotion)
		{
			hud_sprint_camera(Current, Motion == StartMotion ? SprintStartAlias : SprintEndAlias, Phase, Power);
		}

		return true;
	}

	void SHudSprint::Stop(IKinematicsAnimated* Model, float Blend)
	{
		Stage = EHudSprintStage::None;
		if (CCameraRig* Rig = hud_actor_rig())
		{
			Rig->StopChannel(crcSprint);
		}

		if (Model == nullptr)
		{
			return;
		}

		for (u16 Part = 0, Count = Model->partitions().count(); Part < Count; ++Part)
		{
			Model->LL_FadeCycle(Part, 1.f / std::max(Blend, MinBlendTime), 1 << LAYER_ADDITIVE_CHANNEL);
		}
	}

	float SHudSprint::Progress(IKinematicsAnimated* Model, MotionID Motion) const
	{
		if (Model == nullptr || !Motion.valid())
		{
			return -1.f;
		}

		for (u16 Part = 0, Count = Model->partitions().count(); Part < Count; ++Part)
		{
			for (u32 i = 0, Blends = Model->LL_PartBlendsCount(Part); i < Blends; i++)
			{
				const CBlend* B = Model->LL_PartBlend(Part, i);
				if (B != nullptr && B->channel == LAYER_ADDITIVE_CHANNEL && B->motionID == Motion && B->blend_state() != CBlend::eFREE_SLOT && B->blend_state() != CBlend::eFalloff)
				{
					const float Length = B->timeTotal - END_EPS;
					return Length > EPS ? std::clamp(B->timeCurrent / Length, 0.f, 1.f) : 1.f;
				}
			}
		}

		return -1.f;
	}

	float SHudSprint::CancelPower(IKinematicsAnimated* Model, float Blend) const
	{
		const float Start = Progress(Model, StartMotion);
		const float Power = Start >= 0.f ? Start : 1.f;
		if (!EndMotion.valid() || Ancor == BI_NONE)
		{
			return Power;
		}

		CMotionDef* Def = Model->LL_GetMotionDef(EndMotion);
		CMotion* Root = Model->LL_GetRootMotion(EndMotion);
		if (Def == nullptr || Root == nullptr)
		{
			return Power;
		}

		const float Time = std::min(Blend * 0.5f * Def->Speed(), std::max(Root->GetLength() - END_EPS, 0.f));
		Fmatrix End, Reference;
		if (!Model->LL_GetMotionBoneTransform(EndMotion, Time, Ancor, End) || !Model->LL_GetMotionBoneTransform(ReferenceMotion, 0.f, Ancor, Reference))
		{
			return Power;
		}

		const float EndDeviation = DeltaDeviation(Fmatrix().mul_43(End, Fmatrix().invert(Reference)));
		if (EndDeviation <= EPS)
		{
			return Power;
		}

		const float Share = std::clamp(LayerDeviation(Model, Ancor) / EndDeviation, 0.f, 1.f);
		return std::min(Power, 0.5f - sinf(asinf(1.f - 2.f * Share) / 3.f));
	}

	bool SHudSprint::PlayEnd(IKinematicsAnimated* Model, const attachable_hud_item* Current, bool CancelStart)
	{
		Cancel.Active = false;
		EndPower = 1.f;
		float Weight = 0.f;
		float Rate = 0.f;
		float Speed = 0.f;
		if (CancelStart)
		{
			EndPower = CancelPower(Model, Current->SprintLayerBlend());
			for (u32 i = 0, Blends = Model->LL_PartBlendsCount(0); i < Blends; i++)
			{
				const CBlend* B = Model->LL_PartBlend(0, i);
				if (B != nullptr && B->channel == LAYER_ADDITIVE_CHANNEL && B->motionID == StartMotion && B->blend_state() == CBlend::eAccrue)
				{
					Weight = B->blendAmount;
					Rate = B->blendAmount < B->blendPower ? B->blendAccrue * B->blendPower : 0.f;
					Speed = B->speed;
				}
			}

			for (u16 Part = 0, Count = Model->partitions().count(); Part < Count; ++Part)
			{
				for (u32 i = 0, Blends = Model->LL_PartBlendsCount(Part); i < Blends; i++)
				{
					CBlend* B = Model->LL_PartBlend(Part, i);
					if (B != nullptr && B->channel == LAYER_ADDITIVE_CHANNEL && B->motionID == StartMotion && B->blend_state() == CBlend::eFalloff)
					{
						B->playing = false;
					}
				}
			}
		}

		const bool Cut = Fade < 1.f && CCameraRig::HudInertialization() > 0.f;
		if (!Play(Model, Current, EndMotion, false, 0.f, EndPower))
		{
			return false;
		}

		if (Cut || Weight <= 0.f)
		{
			return true;
		}

		Cancel.Active = true;
		Cancel.Time = 0.f;
		Cancel.Duration = std::max(Current->SprintLayerBlend(), MinBlendTime);
		Cancel.Weight = Weight;
		Cancel.Rate = Rate;
		Cancel.Speed = Speed;
		ApplyCancel(Model);
		return true;
	}

	void SHudSprint::ApplyCancel(IKinematicsAnimated* Model)
	{
		if (!Cancel.Active)
		{
			return;
		}

		if (Model == nullptr || (Stage != EHudSprintStage::End && Stage != EHudSprintStage::Aim && Cancel.Time > 0.f))
		{
			Cancel.Active = false;
			return;
		}

		const float X = std::clamp(Cancel.Time / Cancel.Duration, 0.f, 1.f);
		const bool Done = X >= 1.f;
		const float Share = hud_smooth(X);
		const float Momentum = Cancel.Rate * Cancel.Duration * X * _sqr(1.f - X);
		const float Total = std::clamp(Cancel.Weight + (EndPower - Cancel.Weight) * Share + Momentum, 0.f, 1.f);
		const float StartSpeed = Cancel.Speed * std::max(1.f - X * 2.f, 0.f);
		for (u16 Part = 0, Count = Model->partitions().count(); Part < Count; ++Part)
		{
			for (u32 i = 0, Blends = Model->LL_PartBlendsCount(Part); i < Blends; i++)
			{
				CBlend* B = Model->LL_PartBlend(Part, i);
				if (B == nullptr || B->channel != LAYER_ADDITIVE_CHANNEL)
				{
					continue;
				}

				const bool StartBlend = B->motionID == StartMotion && B->blend_state() == CBlend::eFalloff && B->playing;
				const bool EndBlend = B->motionID == EndMotion && B->blend_state() == CBlend::eAccrue;
				if (StartBlend)
				{
					B->SmoothWeight = false;
					B->speed = StartSpeed;
					B->blendFalloff = 0.f;
					B->blendAmount = Total * (1.f - Share);
					if (Done)
					{
						B->blendAmount = 0.f;
						B->blendFalloff = 1.f;
					}
				}
				else if (EndBlend)
				{
					B->SmoothWeight = false;
					B->blendAccrue = 0.f;
					B->blendPower = Done ? std::max(EndPower, EPS) : 1.f;
					B->blendAmount = Total * Share;
				}
			}
		}

		if (Done)
		{
			Cancel.Active = false;
			return;
		}

		Cancel.Time += Device.fTimeDelta;
	}

	void SHudSprint::BeginLeftCancel()
	{
		LeftCancel.Active = true;
		LeftCancel.Weight = 1.f;
		LeftCancel.Hold = 1.f;
		LeftCancel.Time = 0.f;
		LeftCancel.Relative = LeftWristLast;
	}

	void SHudSprint::Update(IKinematicsAnimated* Model, const attachable_hud_item* Current, bool Sprinting, bool Aiming)
	{
		if (Current != Item)
		{
			if (Stage != EHudSprintStage::None)
			{
				Stop(Model, Item != nullptr ? Item->SprintLayerBlend() : DefaultSprintBlend);
			}

			Item = Current;
		}

		Resolve(Model, Current);
		if (!Enabled(Model, Current))
		{
			if (Stage != EHudSprintStage::None)
			{
				Stop(Model, Current != nullptr ? Current->SprintLayerBlend() : DefaultSprintBlend);
			}

			return;
		}

		if (Sprinting)
		{
			if (Stage == EHudSprintStage::Start || Stage == EHudSprintStage::Loop)
			{
				return;
			}

			float Phase = 0.f;
			if (Stage == EHudSprintStage::End)
			{
				const float End = Progress(Model, EndMotion);
				Phase = End >= 0.f ? (1.f - End) * EndPower : 0.f;
			}

			if (Play(Model, Current, StartMotion, false, Phase))
			{
				Stage = EHudSprintStage::Start;
			}
			else if (Play(Model, Current, LoopMotion, true, 0.f))
			{
				Stage = EHudSprintStage::Loop;
			}
			else
			{
				Stop(Model, Current->SprintLayerBlend());
			}

			return;
		}

		CWeapon* EndWeapon = Current->m_parent_hud_item != nullptr ? Current->m_parent_hud_item->cast_weapon() : nullptr;
		const bool ToSafemode = EndWeapon != nullptr && EndWeapon->SprintEndsInSafemode();
		if (Aiming && !ToSafemode && EndWeapon != nullptr && Stage != EHudSprintStage::None && Stage != EHudSprintStage::Aim)
		{
			BeginAim(Model, Current, EndWeapon);
			return;
		}

		if (Stage == EHudSprintStage::None || Stage == EHudSprintStage::End || Stage == EHudSprintStage::Aim)
		{
			return;
		}

		const u32 State = Current->m_parent_hud_item != nullptr ? Current->m_parent_hud_item->GetState() : CHUDState::eHidden;
		const bool Leaving = State == CHUDState::eHiding || State == CHUDState::eHidden;

		LeftCancel.Active = false;
		const bool CancelStart = Stage == EHudSprintStage::Start;

		if (!Leaving && ToSafemode)
		{
			EndWeapon->OnSprintToSafemode();
		}

		if (!Leaving && !ToSafemode && PlayEnd(Model, Current, CancelStart))
		{
			Stage = EHudSprintStage::End;
			if (CancelStart && LeftFree && Current->Rig.sprint_left_grip_range > 0.f)
			{
				BeginLeftCancel();
			}
		}
		else
		{
			Stop(Model, Current->SprintLayerBlend());
		}
	}

	void SHudSprint::BeginAim(IKinematicsAnimated* Model, const attachable_hud_item* Current, CWeapon* Weapon)
	{
		const bool CancelStart = Stage == EHudSprintStage::Start;
		AimEnd = Stage == EHudSprintStage::End;
		if (!AimEnd)
		{
			LeftCancel.Active = false;
			AimEnd = PlayEnd(Model, Current, CancelStart);
			if (AimEnd && CancelStart && LeftFree && Current->Rig.sprint_left_grip_range > 0.f)
			{
				BeginLeftCancel();
			}
		}

		Stage = EHudSprintStage::Aim;
		AimEndFrom = AimEnd ? std::clamp(Progress(Model, EndMotion), 0.f, SprintAimMaxEndFrom) : 0.f;
		AimFrom = std::min(Weapon->AimAlign.TurnPhase, SprintAimMaxFrom);
		Weapon->AimAlign.PathFrom = AimFrom;
		Weapon->AimAlign.BeginPath(Pose);
		if (AimEnd)
		{
			return;
		}

		if (CCameraRig* Rig = hud_actor_rig())
		{
			Rig->StopChannel(crcSprint);
		}
	}

	void SHudSprint::UpdateFade(IKinematicsAnimated* Model, const attachable_hud_item* Current)
	{
		if (Model == nullptr)
		{
			return;
		}

		if (Stage == EHudSprintStage::Aim)
		{
			const CWeapon* Weapon = Current != nullptr && Current->m_parent_hud_item != nullptr ? Current->m_parent_hud_item->cast_weapon() : nullptr;
			if (AimEnd)
			{
				const float Phase = Progress(Model, EndMotion);
				Fade = Phase >= 0.f ? std::min(Fade, 1.f - hud_smooth(std::clamp((Phase - AimEndFrom) / (1.f - AimEndFrom), 0.f, 1.f))) : 0.f;
			}
			else if (Weapon != nullptr && Weapon->IsZoomed())
			{
				Fade = std::min(Fade, (1.f - Weapon->AimAlign.TurnPhase) / (1.f - AimFrom));
			}
			else
			{
				Fade = HudBlend::Ramp(Fade, false, Item != nullptr ? Item->SprintLayerBlend() : DefaultSprintBlend, Device.fTimeDelta);
			}

			if (Fade <= SprintFadeEnd)
			{
				Stage = EHudSprintStage::None;
				for (u16 Part = 0, Count = Model->partitions().count(); Part < Count; ++Part)
				{
					Model->LL_CloseCycle(Part, 1 << LAYER_ADDITIVE_CHANNEL);
				}
			}
		}

		if (Stage != EHudSprintStage::Aim && Fade < 1.f && hud_channel_weight(Model, LAYER_ADDITIVE_CHANNEL) <= 0.f)
		{
			Fade = 1.f;
		}

		Model->LL_SetChannelFactor(LAYER_ADDITIVE_CHANNEL, std::clamp(Fade, 0.f, 1.f));
	}

	void SHudSprint::StopInertial(IKinematicsAnimated* Model, float Blend)
	{
		if (Model == nullptr || CCameraRig::HudInertialization() <= 0.f)
		{
			Stop(Model, Blend);
			return;
		}

		Stage = EHudSprintStage::None;
		HandsCut = true;
		CutGlue = 1.f;
		CutTime = Blend * SprintCutStretch;
		if (CCameraRig* Rig = hud_actor_rig())
		{
			Rig->StopChannel(crcSprint);
		}

		for (u16 Part = 0, Count = Model->partitions().count(); Part < Count; ++Part)
		{
			Model->LL_InertializePart(Part, Blend, LAYER_ADDITIVE_CHANNEL);
			Model->LL_CloseCycle(Part, 1 << LAYER_ADDITIVE_CHANNEL);
		}
	}

	void SHudSprint::UpdateChain(IKinematicsAnimated* Model, const attachable_hud_item* Current)
	{
		ApplyCancel(Model);
		if (Stage == EHudSprintStage::None)
		{
			return;
		}

		const attachable_hud_item* Layered = Item;
		if (Layered == nullptr || !Enabled(Model, Current))
		{
			Stop(Model, Layered != nullptr ? Layered->SprintLayerBlend() : DefaultSprintBlend);
			return;
		}

		if (Stage == EHudSprintStage::Loop || Stage == EHudSprintStage::Aim)
		{
			return;
		}

		const bool Starting = Stage == EHudSprintStage::Start;
		const float Phase = Progress(Model, Starting ? StartMotion : EndMotion);
		if (Phase >= 0.f && Phase < 1.f)
		{
			return;
		}

		if (Starting && Play(Model, Layered, LoopMotion, true, 0.f, 1.f, false))
		{
			Stage = EHudSprintStage::Loop;
			return;
		}

		Stop(Model, Layered->SprintLayerBlend());
	}

	float SHudSprint::LayerDeviation(IKinematicsAnimated* Model, u16 Ancor)
	{
		Fmatrix Full, Base;
		if (Model == nullptr || Ancor == BI_NONE || !Model->LL_GetBoneTransformMasked(Ancor, u8(-1), Full) || !Model->LL_GetBoneTransformMasked(Ancor, u8(~(1 << LAYER_ADDITIVE_CHANNEL)), Base))
		{
			return 0.f;
		}

		return DeltaDeviation(Fmatrix().mul_43(Full, Fmatrix().invert(Base)));
	}

	float SHudSprint::DeltaDeviation(const Fmatrix& Delta)
	{
		Fquaternion Rotation;
		Rotation.set(Delta);
		const float Angle = 2.f * acosf(std::min(std::abs(Rotation.w), 1.f)) / AncorDeviationAngle;
		const float Distance = Delta.c.magnitude() / AncorDeviationDistance;
		return _sqrt(Angle * Angle + Distance * Distance);
	}

	float SHudSprint::PoseTarget(IKinematicsAnimated* Model, u16 Ancor)
	{
		if (Model == nullptr)
		{
			return 0.f;
		}

		const float Weight = hud_smooth(hud_channel_weight(Model, LAYER_ADDITIVE_CHANNEL)) * Fade;
		if (Stage == EHudSprintStage::Start || Stage == EHudSprintStage::Loop)
		{
			if (Stage == EHudSprintStage::Start)
			{
				const float Phase = Progress(Model, StartMotion);
				PoseShape = Phase >= 0.f ? hud_smooth(Phase) : PoseShape;
			}
			else
			{
				PoseShape = 1.f;
			}

			ExitDeviation.reset();
			return Weight * PoseShape;
		}

		if (Weight <= 0.f)
		{
			ExitDeviation.reset();
			return 0.f;
		}

		const float Deviation = LayerDeviation(Model, Ancor);
		if (!ExitDeviation)
		{
			ExitDeviation = Deviation;
			ExitPose = Target;
		}

		if (*ExitDeviation > 1e-3f)
		{
			return ExitPose * std::clamp(Deviation / *ExitDeviation, 0.f, 1.f);
		}

		if (Stage == EHudSprintStage::End)
		{
			const float Phase = Progress(Model, EndMotion);
			PoseShape = Phase >= 0.f ? 1.f - hud_smooth(Phase) : PoseShape;
		}

		return Weight * PoseShape;
	}

	void SHudSprint::UpdatePose(IKinematicsAnimated* Model, const attachable_hud_item* Current, u16 Ancor)
	{
		this->Ancor = Ancor;
		UpdateFade(Model, Current);
		Target = PoseTarget(Model, Ancor);

		const float HalfLife = Current != nullptr ? Current->Rig.sprint_pose_inertia : 0.f;
		const CWeapon* Weapon = Current != nullptr && Current->m_parent_hud_item != nullptr ? Current->m_parent_hud_item->cast_weapon() : nullptr;
		const float Damping = Weapon != nullptr ? Weapon->Safemode.SpringDamping() : CCameraRig::Params().safemode_damping;
		HudSpring::Step(Pose, PoseVelocity, Target, HalfLife, Damping, Device.fTimeDelta);
		Pose = std::clamp(Pose, -SprintPoseOvershoot, 1.f + SprintPoseOvershoot);

		if (Target <= 0.f && std::abs(Pose) < 1e-3f && std::abs(PoseVelocity) < 1e-2f)
		{
			Pose = 0.f;
			PoseVelocity = 0.f;
		}
	}

	void SHudSprint::CutEnd(IKinematicsAnimated* Model)
	{
		if (Stage == EHudSprintStage::End && Item != nullptr)
		{
			Stop(Model, Item->SprintLayerBlend());
		}
	}

	void SHudSprint::SmoothLayer(SHandsIkFrame& F)
	{
		const float Time = CCameraRig::HudInertialization() > 0.f ? F.Item->SprintLayerBlend() : 0.f;
		const bool Valid[2] = { F.SprintLayerRight, F.SprintLayerLeft };
		Fmatrix* Targets[2] = { &F.SprintRightLayer, &F.SprintLeftLayer };
		const bool Continuous = LayerFrame + 1 == Device.dwFrame;
		LayerFrame = Device.dwFrame;

		const float Factor = HudBlend::Smooth(Time / 3.f, Device.fTimeDelta);
		for (u32 i = 0; i < 2; ++i)
		{
			if (!Valid[i] || Time <= 0.f)
			{
				LayerResidual[i] = Fidentity;
				continue;
			}

			Fmatrix& Layer = *Targets[i];
			if (LayerSeam && Continuous)
			{
				LayerResidual[i].mul_43(LayerPrev[i], Fmatrix().invert(Layer));
			}
			else
			{
				LayerResidual[i] = hud_weighted_transform(LayerResidual[i], 1.f - Factor);
			}

			Layer.mulA_43(LayerResidual[i]);
			LayerPrev[i] = Layer;
		}

		LayerSeam = false;
	}

	void SHudSprint::SmoothBase(IKinematicsAnimated* Model, SHandsIkFrame& F)
	{
		const Fmatrix AncorFull = Fmatrix().mul_43(F.Delta, F.Model->LL_GetTransform(F.Ancor));
		const Fmatrix AncorInverse = Fmatrix().invert(AncorFull);
		const MotionID Dominant = F.SprintLayer > 0.f ? hud_dominant_motion(Model) : MotionID();
		const bool BaseChanged = Dominant.valid() && BaseMotion.valid() && (Dominant != BaseMotion || F.State != BaseState);
		BaseMotion = Dominant;
		BaseState = F.State;

		const bool Continuous = BaseFrame + 1 == Device.dwFrame;
		BaseFrame = Device.dwFrame;
		const bool Cut = HandsCut && Continuous;
		HandsCut = false;

		const float Factor = HudBlend::Smooth(F.Item->SprintLayerBlend() / 3.f, Device.fTimeDelta);
		const bool Hands[2] = { F.HasRight && !F.AncorInRightHand, F.HasLeft };
		Fmatrix* Targets[2] = { &F.RightTarget, &F.LeftTarget };
		for (u32 i = 0; i < 2; ++i)
		{
			if (!Hands[i] || !Continuous)
			{
				BaseResidual[i] = Fidentity;
			}

			if (!Hands[i])
			{
				continue;
			}

			const Fmatrix Relative = Fmatrix().mul_43(AncorInverse, *Targets[i]);
			if ((BaseChanged || Cut) && Continuous)
			{
				BaseResidual[i].mul_43(BasePrev[i], Fmatrix().invert(Relative));
			}
			else
			{
				BaseResidual[i] = hud_weighted_transform(BaseResidual[i], 1.f - Factor);
			}

			BasePrev[i].mul_43(BaseResidual[i], Relative);
			Targets[i]->mul_43(AncorFull, BasePrev[i]);
		}
	}

	bool SHudSprint::HandsSettling()
	{
		if (HandsCut || CutGlue > 0.f)
		{
			return true;
		}

		bool Active = false;
		for (Fmatrix& Residual : BaseResidual)
		{
			Fquaternion Rotation;
			Rotation.set(Residual);
			if (Residual.c.square_magnitude() < 1e-8f && std::abs(Rotation.w) > 1.f - 1e-6f)
			{
				Residual = Fidentity;
			}
			else
			{
				Active = true;
			}
		}

		return Active;
	}

	bool SHudAimReload::Wanted(const attachable_hud_item* Item)
	{
		return Item->Rig.aim_reload_motion < 1.f || Item->Rig.aim_reload_zoom_out > 0.f || !fis_zero(Item->Rig.aim_reload_hud_offset_pos.square_magnitude()) || !fis_zero(Item->Rig.aim_reload_hud_offset_rot.square_magnitude()) || !fis_zero(Item->Rig.aim_reload_hud_push_pos.square_magnitude());
	}

	void SHudAimReload::Update(const attachable_hud_item* Item, bool Active, bool Offset, bool Returning)
	{
		if (Active && Weight <= 0.f)
		{
			Release = 1.f;
		}

		Weight = HudBlend::Ramp(Weight, Active, CCameraRig::Params().aim_reload_blend, Device.fTimeDelta);
		const bool Hold = Offset && !Returning;
		const float Target = Hold ? Weight * hud_smooth(Release) : 0.f;
		const float HalfLife = Target < PoseValue ? Item->Rig.aim_reload_pose_inertia_out : Item->Rig.aim_reload_pose_inertia;
		HudSpring::Step(PoseValue, PoseVelocity, Target, HalfLife, 1.f, Device.fTimeDelta);
		const float PushTarget = Active && Hold && Release >= 1.f ? 1.f : 0.f;
		HudSpring::Step(PushValue, PushVelocity, PushTarget, Item->Rig.aim_reload_pose_inertia_out, 1.f, Device.fTimeDelta);
		const float DropTarget = Active && Hold && Release >= 1.f ? Weight : 0.f;
		HudSpring::Step(DropValue, DropVelocity, DropTarget, DropTarget < DropValue ? Item->Rig.aim_reload_pose_inertia_out : Item->Rig.aim_reload_pose_inertia, 1.f, Device.fTimeDelta);
	}

	void SHudAimReload::UpdateRelease(float Progress)
	{
		const float Tail = CCameraRig::Params().aim_reload_tail;
		if (Tail <= 0.f)
		{
			Release = 1.f;
		}
		else if (Progress >= 0.f)
		{
			Release = std::clamp((1.f - Progress) / Tail, 0.f, 1.f);
		}
	}
}
