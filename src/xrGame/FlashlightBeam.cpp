#include "StdAfx.h"
#include "FlashlightBeam.h"
#include "Actor.h"
#include "Inventory.h"
#include "HudItem.h"
#include "player_hud.h"
#include "CharacterPhysicsSupport.h"
#include "PHMovementControl.h"
#include "../xrEngine/CameraBase.h"

static float BeamSmooth(float TimeDelta, float Time)
{
	return Time > EPS ? 1.0f - std::exp(-TimeDelta / Time) : 1.0f;
}

static float BeamSmoothStep(float Edge0, float Edge1, float Value)
{
	const float T = clampr((Value - Edge0) / std::max(Edge1 - Edge0, EPS), 0.0f, 1.0f);
	return T * T * (3.0f - 2.0f * T);
}

static float BeamClampAngle(float Value, float Limit)
{
	return clampr(Value, -Limit, Limit);
}

void FlashlightBeam::ConfigureLight(IRender_Light& Light, const char* Section)
{
	LightBeamParams Beam;
	Beam.Enabled = pSettings->read_if_exists<bool>(Section, "beam_enabled", true);
	Beam.CoreSize = pSettings->read_if_exists<float>(Section, "beam_core_size", Beam.CoreSize);
	Beam.BeamSize = pSettings->read_if_exists<float>(Section, "beam_size", Beam.BeamSize);
	Beam.EdgeSoftness = pSettings->read_if_exists<float>(Section, "beam_edge_softness", Beam.EdgeSoftness);
	Beam.SpillLevel = pSettings->read_if_exists<float>(Section, "beam_spill", Beam.SpillLevel);
	Beam.CoreGain = pSettings->read_if_exists<float>(Section, "beam_core_gain", Beam.CoreGain);
	Beam.RingLevel = pSettings->read_if_exists<float>(Section, "beam_ring", Beam.RingLevel);
	Beam.Intensity = pSettings->read_if_exists<float>(Section, "beam_intensity", Beam.Intensity);
	Beam.EdgeWarmth = pSettings->read_if_exists<float>(Section, "beam_edge_warmth", Beam.EdgeWarmth);
	Beam.ReferenceDistance = pSettings->read_if_exists<float>(Section, "beam_reference_distance", Beam.ReferenceDistance);
	Beam.NearBoostMax = pSettings->read_if_exists<float>(Section, "beam_near_boost_max", Beam.NearBoostMax);
	Light.SetBeam(Beam);
}

void FlashlightBeam::LoadSway(const char* Section)
{
	SwayEnabled = pSettings->read_if_exists<bool>(Section, "sway_enabled", true);
	LagFrequency = pSettings->read_if_exists<float>(Section, "sway_lag_frequency", LagFrequency);
	LagMaxAngle = deg2rad(pSettings->read_if_exists<float>(Section, "sway_lag_max_angle", 5.0f));
	WalkSpeed = pSettings->read_if_exists<float>(Section, "sway_walk_speed", WalkSpeed);
	RunSpeed = pSettings->read_if_exists<float>(Section, "sway_run_speed", RunSpeed);
	WalkAmplitude = deg2rad(pSettings->read_if_exists<float>(Section, "sway_walk_amplitude", 0.5f));
	RunAmplitude = deg2rad(pSettings->read_if_exists<float>(Section, "sway_run_amplitude", 1.1f));
	WalkFrequency = pSettings->read_if_exists<float>(Section, "sway_walk_frequency", WalkFrequency);
	RunFrequency = pSettings->read_if_exists<float>(Section, "sway_run_frequency", RunFrequency);
	VerticalRatio = pSettings->read_if_exists<float>(Section, "sway_vertical_ratio", VerticalRatio);
	FadeTime = pSettings->read_if_exists<float>(Section, "sway_fade_time", FadeTime);
	HandsFactor = pSettings->read_if_exists<float>(Section, "sway_hands_factor", HandsFactor);
	HandsMaxAngle = deg2rad(pSettings->read_if_exists<float>(Section, "sway_hands_max_angle", 2.0f));
	HandsSmoothTime = pSettings->read_if_exists<float>(Section, "sway_hands_smooth_time", HandsSmoothTime);
	HandsBaselineTime = pSettings->read_if_exists<float>(Section, "sway_hands_baseline_time", HandsBaselineTime);
	AimDamping = pSettings->read_if_exists<float>(Section, "sway_aim_damping", AimDamping);

	RunSpeed = std::max(RunSpeed, WalkSpeed + 0.1f);
	Reset();
}

void FlashlightBeam::Reset()
{
	Initialized = false;
	AngularVelocity.set(0.0f, 0.0f);
	Amplitude = 0.0f;
	Frequency = WalkFrequency;
	HandsItem = nullptr;
	HandsOffset.set(0.0f, 0.0f);
}

void FlashlightBeam::StepLag(float& Angle, float& Velocity, float Target, float TimeDelta) const
{
	const float Offset = angle_normalize_signed(Angle - Target);
	const float Decay = std::exp(-LagFrequency * TimeDelta);
	const float Impulse = (Velocity + LagFrequency * Offset) * TimeDelta;

	Velocity = (Velocity - LagFrequency * Impulse) * Decay;
	float NewOffset = (Offset + Impulse) * Decay;

	if (std::abs(NewOffset) > LagMaxAngle)
	{
		NewOffset = BeamClampAngle(NewOffset, LagMaxAngle);
		Velocity = 0.0f;
	}

	Angle = angle_normalize_signed(Target + NewOffset);
}

void FlashlightBeam::UpdateWalk(CActor* Actor, float TimeDelta)
{
	float Speed = 0.0f;
	if (CCharacterPhysicsSupport* Support = Actor->character_physics_support())
	{
		if (CPHMovementControl* Movement = Support->movement())
		{
			const Fvector Velocity = Movement->GetVelocity();
			Speed = _sqrt(Velocity.x * Velocity.x + Velocity.z * Velocity.z);
		}
	}

	const float MoveWeight = BeamSmoothStep(0.2f, WalkSpeed * 0.6f, Speed);
	const float RunWeight = BeamSmoothStep(WalkSpeed, RunSpeed, Speed);
	const float TargetAmplitude = MoveWeight * (WalkAmplitude + (RunAmplitude - WalkAmplitude) * RunWeight);
	const float TargetFrequency = WalkFrequency + (RunFrequency - WalkFrequency) * RunWeight;
	const float Blend = BeamSmooth(TimeDelta, FadeTime);

	Amplitude += (TargetAmplitude - Amplitude) * Blend;
	Frequency += (TargetFrequency - Frequency) * Blend;
	Phase = std::fmod(Phase + PI_MUL_2 * Frequency * TimeDelta, PI_MUL_2);
}

void FlashlightBeam::UpdateHands(CActor* Actor, float TimeDelta)
{
	CHudItem* HudItem = nullptr;
	if (PIItem Item = Actor->inventory().ActiveItem())
	{
		HudItem = Item->cast_hud_item();
	}

	attachable_hud_item* Data = HudItem != nullptr && HudItem->GetHUDmode() ? HudItem->HudItemData() : nullptr;
	Fvector2 Target = { 0.0f, 0.0f };

	if (Data != nullptr && HandsFactor > 0.0f)
	{
		float ItemH = 0.0f, ItemP = 0.0f, CameraH = 0.0f, CameraP = 0.0f;
		Data->m_item_transform.k.getHP(ItemH, ItemP);
		Device.vCameraDirection.getHP(CameraH, CameraP);

		const Fvector2 Raw = { angle_normalize_signed(ItemH - CameraH), angle_normalize_signed(ItemP - CameraP) };

		if (HandsItem != Data)
		{
			HandsItem = Data;
			HandsBaseline = Raw;
		}

		const float BaselineBlend = BeamSmooth(TimeDelta, HandsBaselineTime);
		HandsBaseline.x += angle_normalize_signed(Raw.x - HandsBaseline.x) * BaselineBlend;
		HandsBaseline.y += angle_normalize_signed(Raw.y - HandsBaseline.y) * BaselineBlend;

		Target.x = BeamClampAngle(angle_normalize_signed(Raw.x - HandsBaseline.x), HandsMaxAngle);
		Target.y = BeamClampAngle(angle_normalize_signed(Raw.y - HandsBaseline.y), HandsMaxAngle);
	}
	else
	{
		HandsItem = nullptr;
	}

	const float Blend = BeamSmooth(TimeDelta, HandsSmoothTime);
	HandsOffset.x += (Target.x - HandsOffset.x) * Blend;
	HandsOffset.y += (Target.y - HandsOffset.y) * Blend;
}

float FlashlightBeam::GetAimFactor(CActor* Actor) const
{
	PIItem Item = Actor->inventory().ActiveItem();
	CHudItem* HudItem = Item != nullptr ? Item->cast_hud_item() : nullptr;
	return HudItem != nullptr ? clampr(HudItem->GetAimFactor(), 0.0f, 1.0f) : 0.0f;
}

Fvector2 FlashlightBeam::UpdateDirection(CActor* Actor, float TimeDelta)
{
	CCameraBase* Camera = Actor->cam_Active();
	const Fvector2 Target = { -Camera->yaw, -Camera->pitch };

	if (!Initialized)
	{
		Initialized = true;
		Angles = Target;
		AngularVelocity.set(0.0f, 0.0f);
	}

	const float Step = clampr(TimeDelta, 0.0f, 0.05f);
	if (Step > 0.0f)
	{
		StepLag(Angles.x, AngularVelocity.x, Target.x, Step);
		StepLag(Angles.y, AngularVelocity.y, Target.y, Step);
		UpdateWalk(Actor, Step);
		UpdateHands(Actor, Step);
	}

	const float Damping = 1.0f - clampr(AimDamping, 0.0f, 1.0f) * GetAimFactor(Actor);

	Fvector2 Offset;
	Offset.x = Amplitude * std::sin(Phase) + HandsOffset.x * HandsFactor;
	Offset.y = Amplitude * VerticalRatio * std::sin(2.0f * Phase) + HandsOffset.y * HandsFactor;
	Offset.mul(Damping);

	return { Angles.x + Offset.x, Angles.y + Offset.y };
}
