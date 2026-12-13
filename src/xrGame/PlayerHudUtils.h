#pragma once

float CalcMotionSpeed(const shared_str& anim_name);
void ResetHudRetargetSources();

namespace HudRotation
{
	inline Fquaternion FromEuler(const Fvector& degrees)
	{
		Fmatrix rotation;
		rotation.setHPB(deg2rad(degrees.x), deg2rad(degrees.y), deg2rad(degrees.z));
		return Fquaternion().set(rotation);
	}

	inline Fvector ToEuler(const Fquaternion& rotation)
	{
		Fvector hpb;
		Fmatrix().rotation(rotation).getHPB(hpb);
		return hpb.mul(180.f / PI);
	}

	inline Fvector Delta(const Fquaternion& from, const Fquaternion& to)
	{
		Fquaternion delta;
		delta.mul(to, Fquaternion().inverse(from));
		if (delta.w < 0.f)
		{
			delta.set(-delta.w, -delta.x, -delta.y, -delta.z);
		}

		Fvector axis;
		float angle;
		if (!delta.get_axis_angle(axis, angle))
		{
			return zero_vel;
		}

		return axis.mul(angle * 180.f / PI);
	}

	inline Fquaternion Apply(const Fvector& degrees, const Fquaternion& rotation)
	{
		const float angle = degrees.magnitude();
		if (angle <= EPS_S)
		{
			return rotation;
		}

		Fvector axis = Fvector().div(degrees, angle);
		Fquaternion step;
		step.rotation(axis, deg2rad(angle));
		return Fquaternion().mul(step, rotation);
	}
}
inline float hud_smooth(float t)
{
	return t * t * (3.f - 2.f * t);
}

inline float hud_snap(float t)
{
	const float rest = 1.f - t;
	return 1.f - rest * rest * rest;
}

inline float hud_snap_out(float t)
{
	return t * t * t;
}

inline bool hud_motion_listed(const xr_vector<shared_str>& list, const shared_str& motion)
{
	for (const shared_str& name : list)
	{
		const size_t length = name.size();
		if (length > 0 && name.c_str()[length - 1] == '*' ? strncmp(motion.c_str(), name.c_str(), length - 1) == 0 : motion == name)
		{
			return true;
		}
	}

	return false;
}

inline Fmatrix scale_layer_offset(const Fmatrix& offset, float factor)
{
	Fvector rotation;
	offset.getXYZ(rotation);
	rotation.mul(factor);

	Fmatrix result;
	result.setXYZ(rotation);
	result.translate_over(Fvector().mul(offset.c, factor));
	return result;
}

namespace HudSpring
{
	inline void Solve(float& value, float& velocity, float goal, float omega, float damping, float dt)
	{
		if (omega <= 0.f || dt <= 0.f)
		{
			return;
		}

		const float offset = value - goal;
		const float speed = velocity;
		const float zeta = std::max(damping, 0.f);

		if (std::abs(zeta - 1.f) < 1e-3f)
		{
			const float decay = std::exp(-omega * dt);
			const float slope = speed + omega * offset;
			value = goal + (offset + slope * dt) * decay;
			velocity = (speed - omega * slope * dt) * decay;
		}
		else if (zeta < 1.f)
		{
			const float damped = omega * std::sqrt(1.f - zeta * zeta);
			const float decay = std::exp(-zeta * omega * dt);
			const float cosine = std::cos(damped * dt);
			const float sine = std::sin(damped * dt);
			const float b = (speed + zeta * omega * offset) / damped;
			value = goal + decay * (offset * cosine + b * sine);
			velocity = decay * (speed * cosine - (offset * damped + zeta * omega * b) * sine);
		}
		else
		{
			const float root = omega * std::sqrt(zeta * zeta - 1.f);
			const float r1 = -zeta * omega + root;
			const float r2 = -zeta * omega - root;
			const float c2 = (speed - r1 * offset) / (r2 - r1);
			const float c1 = offset - c2;
			const float e1 = std::exp(r1 * dt);
			const float e2 = std::exp(r2 * dt);
			value = goal + c1 * e1 + c2 * e2;
			velocity = c1 * r1 * e1 + c2 * r2 * e2;
		}
	}

	inline void Step(Fvector& value, Fvector& velocity, const Fvector& goal, float omega, float damping, float dt)
	{
		Solve(value.x, velocity.x, goal.x, omega, damping, dt);
		Solve(value.y, velocity.y, goal.y, omega, damping, dt);
		Solve(value.z, velocity.z, goal.z, omega, damping, dt);
	}

	inline void Follow(Fvector& value, Fvector& velocity, const Fvector& goal, float half_life, float damping, float dt)
	{
		if (half_life <= 0.f)
		{
			value = goal;
			velocity.set(0.f, 0.f, 0.f);
			return;
		}

		Step(value, velocity, goal, 2.f * 0.69314718f / half_life, damping, dt);
	}

	inline void Step(float& value, float& velocity, float goal, float half_life, float damping, float dt)
	{
		if (half_life <= 0.f)
		{
			value = goal;
			velocity = 0.f;
			return;
		}

		Solve(value, velocity, goal, 2.f * 0.69314718f / half_life, damping, dt);
	}
}

namespace HudBlend
{
	inline float Ramp(float weight, bool on, float time_in, float time_out, float dt)
	{
		const float time = on ? time_in : time_out;
		if (time <= 0.f)
		{
			return on ? 1.f : 0.f;
		}

		return std::clamp(weight + (on ? dt : -dt) / time, 0.f, 1.f);
	}

	inline float Ramp(float weight, bool on, float time, float dt)
	{
		return Ramp(weight, on, time, time, dt);
	}

	inline float Smooth(float time, float dt)
	{
		return time > 0.f ? 1.f - expf(-dt / time) : 1.f;
	}
}

struct SHudAimAlign
{
	Fquaternion Rotation;
	Fvector Position = {};
	Fvector HipPoint = {};
	Fvector AimPoint = {};
	Fmatrix RestLayer = Fidentity;
	shared_str RestLayerName;
	float RestLayerPower = 0.f;
	float RestTravel = 0.f;
	float RestTime = 0.f;
	Fmatrix IdleLayer = Fidentity;
	shared_str IdleLayerName;
	float IdleLayerPower = 0.f;
	shared_str RestMotion;
	xr_hash_map<const void*, Fmatrix> RestLocals;
	float Gate = 0.f;
	float Weight = 0.f;
	float Travel = 0.f;
	float Turn = 0.f;
	float TurnRamp = 0.f;
	float TurnPhase = 0.f;
	float TurnVelocity = 0.f;
	float PathWeight = 0.f;
	float PathFrom = 0.f;
	float PathPhase = 0.f;
	float AimZ = 0.f;
	bool Valid = false;
	bool UseTurnProgress = false;

	SHudAimAlign() { Rotation.identity(); }

	void UpdateRestLayer(const shared_str& Name, float Power);
	void UpdateIdleLayer(const shared_str& Name, float Power);
	float LayerProgress(const Fmatrix& Layer) const;
	void UpdateTurn(bool Aiming, float Time, float Delta);
	void BeginPath(float Weight);
	void ApplyPath(Fmatrix& Layer, float Scale) const;
	void Apply(Fmatrix& Offset) const;
};

struct SHudSafemode
{
	Fvector VelocityPos = {};
	Fvector VelocityRot = {};
	float Damping = -1.f;
	bool FeedbackPending = false;
	bool FeedbackFrom = false;
	bool TogglePending = false;

	void ResetVelocity()
	{
		VelocityPos.set(0.f, 0.f, 0.f);
		VelocityRot.set(0.f, 0.f, 0.f);
	}

	float SpringDamping() const;
	void Spring(const Fvector& CurrentPos, Fvector& SavedPos, const Fvector& CurrentRot, Fvector& SavedRot, float HalfLife);
};
