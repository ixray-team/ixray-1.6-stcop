#pragma once

#include "../../../xrCore/Template/ScalarTypes.h"
#include <algorithm>
#include <cmath>

namespace CarVisualInterpolation
{
	inline float Approach(float Current, float Target, float Rate, float DeltaSeconds)
	{
		return std::lerp(Current, Target, -std::expm1(-std::max(0.f, Rate) * std::max(0.f, DeltaSeconds)));
	}
}

// Samples come from completed physics steps, never from bone callbacks.
// Limited steering angles are linear coordinates, not wrapped wheel rotations.
class CarSteeringHistory
{
public:
	void Reset(float Value, u64 Step, float StepSeconds)
	{
		Previous = Current = Value;
		LastStep = Step;
		LastStepSeconds = StepSeconds;
		Ready = true;
	}

	void Push(float Value, u64 Step, float StepSeconds)
	{
		if (!Ready || StepSeconds != LastStepSeconds || (Step != LastStep && Step != LastStep + 1))
		{
			Reset(Value, Step, StepSeconds);
			return;
		}
		if (Step != LastStep)
		{
			Previous = Current;
		}
		Current = Value;
		LastStep = Step;
	}

	float Evaluate(float Factor) const
	{
		return std::lerp(Previous, Current, std::clamp(Factor, 0.f, 1.f));
	}

private:
	float Previous = 0.f;
	float Current = 0.f;
	float LastStepSeconds = 0.f;
	u64 LastStep = 0;
	bool Ready = false;
};
