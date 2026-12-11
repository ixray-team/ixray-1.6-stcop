#pragma once

class CActor;

class FlashlightBeam
{
public:
	static void ConfigureLight(IRender_Light& Light, const char* Section);
	void LoadSway(const char* Section);
	bool IsSwayEnabled() const { return SwayEnabled; }
	void Reset();
	Fvector2 UpdateDirection(CActor* Actor, float TimeDelta);

private:
	void StepLag(float& Angle, float& Velocity, float Target, float TimeDelta) const;
	void UpdateWalk(CActor* Actor, float TimeDelta);
	void UpdateHands(CActor* Actor, float TimeDelta);
	float GetAimFactor(CActor* Actor) const;

	bool SwayEnabled = false;
	float LagFrequency = 10.0f;
	float LagMaxAngle = 0.0f;
	float WalkSpeed = 1.5f;
	float RunSpeed = 5.0f;
	float WalkAmplitude = 0.0f;
	float RunAmplitude = 0.0f;
	float WalkFrequency = 0.9f;
	float RunFrequency = 1.25f;
	float VerticalRatio = 0.5f;
	float FadeTime = 0.35f;
	float HandsFactor = 0.35f;
	float HandsMaxAngle = 0.0f;
	float HandsSmoothTime = 0.12f;
	float HandsBaselineTime = 0.8f;
	float AimDamping = 0.7f;

	bool Initialized = false;
	Fvector2 Angles = { 0.0f, 0.0f };
	Fvector2 AngularVelocity = { 0.0f, 0.0f };
	float Phase = 0.0f;
	float Amplitude = 0.0f;
	float Frequency = 0.0f;
	const void* HandsItem = nullptr;
	Fvector2 HandsBaseline = { 0.0f, 0.0f };
	Fvector2 HandsOffset = { 0.0f, 0.0f };
};
