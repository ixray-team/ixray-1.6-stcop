#pragma once

#include "../../xrEngine/Effector.h"

class CActor;

class ActorWoundResponse
{
public:
	ActorWoundResponse();

	ActorWoundResponse(const ActorWoundResponse&) = delete;
	ActorWoundResponse& operator=(const ActorWoundResponse&) = delete;

	bool IsEnabled() const;
	void Update(CActor& Actor, float DeltaTime);
	void Reset();
	void Dump() const;

	float GetSeverity() const;
	float GetAdrenaline() const;
	float GetPulsePhase() const;
	float GetSpeedFactor(bool Accelerated, bool Sprint) const;
	float GetSprintPowerFactor() const;
	float GetBleedingFactor() const;
	bool IsSprintBlocked() const;
	void ApplyAimKick(SCamEffectorInfo& Info, bool Zoom) const;

private:
	void Load();
	float CalculateTarget(float Bleeding) const;
	float GetPenalty() const;
	float GetBeat() const;
	void UpdateAdrenaline(float Bleeding, float DeltaTime);

	bool Enabled = false;

	float BleedingStart = 0.02f;
	float BleedingFull = 0.8f;
	float CurvePower = 1.f;
	float Attack = 2.f;
	float Release = 0.7f;

	Fvector2 HeartRate{ 1.f, 2.f };
	float ExertionHeart = 0.f;
	float AdrenalineHeart = 0.f;
	float ExertionAttack = 1.f;
	float ExertionRelease = 0.35f;

	float AdrenalineThreshold = 0.03f;
	float AdrenalineHold = 3.5f;
	float AdrenalineFade = 2.5f;
	float AdrenalineCooldown = 25.f;
	float AdrenalineSpeed = 0.f;

	float RunPenalty = 0.f;
	float SprintPenalty = 0.f;
	float MinSpeedFactor = 0.5f;
	float SprintPower = 0.f;
	float SprintBleeding = 0.f;
	float SprintBlock = 0.f;
	float SprintBlockHysteresis = 0.1f;

	float AimKick = 0.f;
	float AimKickYaw = 0.f;
	float AimKickZoom = 1.f;

	float Severity = 0.f;
	float Exertion = 0.f;
	float Adrenaline = 0.f;
	float AdrenalineTimer = 0.f;
	float AdrenalineCooldownTimer = 0.f;
	float PreviousBleeding = -1.f;
	float PulsePhase = 0.f;
	float KickSide = 0.f;
	bool SprintBlocked = false;
};

class ActorWoundAimEffector final : public CEffectorCam
{
public:
	ActorWoundAimEffector(const CActor& Actor, const ActorWoundResponse& Response);

	bool ProcessCam(SCamEffectorInfo& Info) override;

private:
	const CActor& Actor;
	const ActorWoundResponse& Response;
};
