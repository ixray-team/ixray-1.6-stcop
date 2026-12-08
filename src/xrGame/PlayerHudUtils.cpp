#include "StdAfx.h"
#include "PlayerHudUtils.h"
#include "CameraRig.h"
#include "../xrEngine/ObjectAnimator.h"

void SHudAimAlign::UpdateRestLayer(const shared_str& Name, float Power)
{
	if (RestLayerName == Name && fsimilar(RestLayerPower, Power))
	{
		return;
	}

	RestLayerName = Name;
	RestLayerPower = Power;
	RestLayer.identity();
	RestTravel = 0.f;
	RestTime = 0.f;
	if (Name.size() == 0)
	{
		return;
	}

	CObjectAnimator Animator;
	Animator.Load(Name.c_str());
	Animator.Play(false);
	const auto Sample = [&](float Time)
	{
		Animator.SetTime(Time);
		Animator.Update(0.f);
		return scale_layer_offset(Animator.XFORM(), Power);
	};

	constexpr float SampleStep = 1.f / 60.f;
	constexpr float Arrived = 0.9f;
	const float Begin = Animator.anim_param().min_t;
	const float End = Animator.anim_param().max_t;
	RestLayer = Sample(End);
	RestTravel = RestLayer.c.square_magnitude();
	if (LayerProgress(RestLayer) > 0.f)
	{
		float Time = Begin;
		while (Time < End && LayerProgress(Sample(Time)) < Arrived)
		{
			Time += SampleStep;
		}

		RestTime = std::min(Time, End) - Begin;
	}
}

void SHudAimAlign::UpdateIdleLayer(const shared_str& Name, float Power)
{
	if (IdleLayerName == Name && fsimilar(IdleLayerPower, Power))
	{
		return;
	}

	IdleLayerName = Name;
	IdleLayerPower = Power;

	// shortcut: the first frame is the ADS reference, revisit if an idle clip has no neutral pose there.
	CObjectAnimator Animator;
	Animator.Load(Name.c_str());
	Animator.Play(true);
	Animator.Update(0.f);
	IdleLayer = scale_layer_offset(Animator.XFORM(), Power);
}

float SHudAimAlign::LayerProgress(const Fmatrix& Layer) const
{
	constexpr float MinTravel = 0.01f;
	return RestTravel > MinTravel * MinTravel ? Layer.c.dotproduct(RestLayer.c) / RestTravel : 0.f;
}

void SHudAimAlign::UpdateTurn(bool Aiming, float Time, float Delta)
{
	constexpr float RampShare = 0.9f;
	constexpr float SmoothShare = 0.15f;
	TurnRamp = HudBlend::Ramp(TurnRamp, Aiming, Time * RampShare, Delta);
	HudSpring::Step(TurnPhase, TurnVelocity, TurnRamp, Time * SmoothShare, 1.f, Delta);
	TurnPhase = std::clamp(TurnPhase, 0.f, 1.f);
}

void SHudAimAlign::BeginPath(float Weight)
{
	PathWeight = std::clamp(Weight, 0.f, 1.f);
	PathPhase = 0.f;
}

void SHudAimAlign::ApplyPath(Fmatrix& Layer, float Scale) const
{
	if (PathWeight <= 0.f || LayerProgress(RestLayer) <= 0.f)
	{
		return;
	}

	const float Progress = LayerProgress(Layer);
	const float Travelled = lerp(Progress, PathPhase * Scale, PathWeight);
	const Fmatrix Was = scale_layer_offset(RestLayer, Progress);
	const Fmatrix Now = scale_layer_offset(RestLayer, Travelled);
	const Fvector Position = Fvector().add(Layer.c, Fvector().sub(Now.c, Was.c));

	Fmatrix TurnStep = Fmatrix().mul_43(Now, Fmatrix().invert(Was));
	TurnStep.c.set(0.f, 0.f, 0.f);
	Layer.c.set(0.f, 0.f, 0.f);
	Layer.mulA_43(TurnStep);
	Layer.c = Position;
}

void SHudAimAlign::Apply(Fmatrix& Offset) const
{
	if (Weight <= 0.f && Turn <= 0.f)
	{
		return;
	}

	const Fvector Config = Offset.c;
	Fquaternion Blend;
	Blend.slerp(Fquaternion().set(Offset), Rotation, Turn);

	Fmatrix TurnPart, TurnFull;
	TurnPart.rotation(Fquaternion().slerp(Fquaternion().identity(), Rotation, Turn));
	TurnFull.rotation(Rotation);

	const Fvector Point = Fvector().lerp(HipPoint, AimPoint, Travel);
	Fvector PointTurned, AimTurned;
	TurnPart.transform_dir(PointTurned, Point);
	TurnFull.transform_dir(AimTurned, AimPoint);

	Offset.rotation(Blend);
	Offset.c.lerp(Config, Fvector(Position).add(AimTurned).sub(AimPoint), Weight);
	Offset.c.add(Point).sub(PointTurned);
	Offset.c.z = Config.z;
}

float SHudSafemode::SpringDamping() const
{
	return Damping >= 0.f ? Damping : CCameraRig::Params().safemode_damping;
}

void SHudSafemode::Spring(const Fvector& CurrentPos, Fvector& SavedPos, const Fvector& CurrentRot, Fvector& SavedRot, float HalfLife)
{
	const float Zeta = SpringDamping();
	const auto Settle = [&](float Error, float& Velocity)
	{
		HudSpring::Step(Error, Velocity, 0.f, HalfLife, Zeta, Device.fTimeDelta);
		return Error;
	};

	for (int i = 0; i < 3; ++i)
	{
		SavedPos[i] = CurrentPos[i] + Settle(SavedPos[i] - CurrentPos[i], VelocityPos[i]);
		SavedRot[i] = angle_normalize_signed(CurrentRot[i] + Settle(-angle_difference_signed(CurrentRot[i], SavedRot[i]), VelocityRot[i]));
	}
}
