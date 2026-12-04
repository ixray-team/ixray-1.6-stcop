#include "StdAfx.h"
#include "ActorWoundResponse.h"

#include "../Actor.h"
#include "../ActorCondition.h"
#include "../actor_defs.h"
#include "../CameraEffector.h"

ActorWoundResponse::ActorWoundResponse()
{
	Load();
}

void ActorWoundResponse::Load()
{
	constexpr const char* Section = "actor_wound_response";
	if (!pSettings->section_exist(Section))
	{
		return;
	}

	Enabled = READ_IF_EXISTS(pSettings, r_bool, Section, "enabled", false);
	if (!Enabled)
	{
		return;
	}

	BleedingStart = READ_IF_EXISTS(pSettings, r_float, Section, "bleeding_start", BleedingStart);
	BleedingFull = READ_IF_EXISTS(pSettings, r_float, Section, "bleeding_full", BleedingFull);
	CurvePower = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "curve_power", CurvePower), EPS_L);
	Attack = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "attack", Attack), 0.f);
	Release = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "release", Release), 0.f);

	HeartRate = READ_IF_EXISTS(pSettings, r_fvector2, Section, "heart_rate", HeartRate);
	HeartRate.x = std::max(HeartRate.x, 0.f);
	HeartRate.y = std::max(HeartRate.y, 0.f);
	ExertionHeart = READ_IF_EXISTS(pSettings, r_float, Section, "exertion_heart", ExertionHeart);
	AdrenalineHeart = READ_IF_EXISTS(pSettings, r_float, Section, "adrenaline_heart", AdrenalineHeart);
	ExertionAttack = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "exertion_attack", ExertionAttack), 0.f);
	ExertionRelease = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "exertion_release", ExertionRelease), 0.f);

	AdrenalineThreshold = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "adrenaline_threshold", AdrenalineThreshold), 0.f);
	AdrenalineHold = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "adrenaline_hold", AdrenalineHold), 0.f);
	AdrenalineFade = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "adrenaline_fade", AdrenalineFade), EPS_L);
	AdrenalineCooldown = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "adrenaline_cooldown", AdrenalineCooldown), 0.f);
	AdrenalineSpeed = READ_IF_EXISTS(pSettings, r_float, Section, "adrenaline_speed", AdrenalineSpeed);

	RunPenalty = READ_IF_EXISTS(pSettings, r_float, Section, "run_penalty", RunPenalty);
	SprintPenalty = READ_IF_EXISTS(pSettings, r_float, Section, "sprint_penalty", SprintPenalty);
	MinSpeedFactor = clampr(READ_IF_EXISTS(pSettings, r_float, Section, "min_speed_factor", MinSpeedFactor), 0.f, 1.f);
	SprintPower = READ_IF_EXISTS(pSettings, r_float, Section, "sprint_power", SprintPower);
	SprintBleeding = READ_IF_EXISTS(pSettings, r_float, Section, "sprint_bleeding", SprintBleeding);
	SprintBlock = READ_IF_EXISTS(pSettings, r_float, Section, "sprint_block", SprintBlock);
	SprintBlockHysteresis = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "sprint_block_hysteresis", SprintBlockHysteresis), 0.f);

	AimKick = READ_IF_EXISTS(pSettings, r_float, Section, "aim_kick", AimKick);
	AimKickYaw = READ_IF_EXISTS(pSettings, r_float, Section, "aim_kick_yaw", AimKickYaw);
	AimKickZoom = READ_IF_EXISTS(pSettings, r_float, Section, "aim_kick_zoom", AimKickZoom);
}

bool ActorWoundResponse::IsEnabled() const
{
	return Enabled;
}

float ActorWoundResponse::CalculateTarget(float Bleeding) const
{
	const float Range = BleedingFull - BleedingStart;
	float Factor = std::abs(Range) > EPS_L ? clampr((Bleeding - BleedingStart) / Range, 0.f, 1.f) : (Bleeding >= BleedingStart ? 1.f : 0.f);
	if (!fsimilar(CurvePower, 1.f))
	{
		Factor = std::pow(Factor, CurvePower);
	}
	return Factor;
}

void ActorWoundResponse::Update(CActor& Actor, float DeltaTime)
{
	if (!Enabled)
	{
		return;
	}

	if (!Actor.g_Alive())
	{
		Reset();
		return;
	}

	const float Bleeding = clampr(Actor.conditions().BleedingSpeed(), 0.f, 1.f);
	const float Target = CalculateTarget(Bleeding);
	const float Rate = Target > Severity ? Attack : Release;
	if (Rate <= 0.f)
	{
		Severity = Target;
	}
	else
	{
		const float Step = Rate * DeltaTime;
		Severity = Target > Severity ? std::min(Severity + Step, Target) : std::max(Severity - Step, Target);
	}

	const bool Sprinting = (Actor.mstate_real & mcSprint) != 0;
	const float ExertionRate = Sprinting ? ExertionAttack : ExertionRelease;
	Exertion = Sprinting ? std::min(Exertion + ExertionRate * DeltaTime, 1.f) : std::max(Exertion - ExertionRate * DeltaTime, 0.f);

	UpdateAdrenaline(Bleeding, DeltaTime);

	if (SprintBlock > 0.f)
	{
		const float Penalty = GetPenalty();
		SprintBlocked = SprintBlocked ? Penalty > SprintBlock - SprintBlockHysteresis : Penalty > SprintBlock;
	}

	const float BaseRate = HeartRate.x + (HeartRate.y - HeartRate.x) * Severity;
	const float BeatRate = BaseRate * (1.f + ExertionHeart * Exertion * Severity + AdrenalineHeart * Adrenaline);
	const float PreviousPhase = PulsePhase;
	PulsePhase += BeatRate * DeltaTime;
	PulsePhase -= std::floor(PulsePhase);
	if (PulsePhase < PreviousPhase)
	{
		KickSide = ::Random.randF(-1.f, 1.f);
	}
}

void ActorWoundResponse::UpdateAdrenaline(float Bleeding, float DeltaTime)
{
	AdrenalineCooldownTimer = std::max(AdrenalineCooldownTimer - DeltaTime, 0.f);

	if (PreviousBleeding >= 0.f && Bleeding - PreviousBleeding > AdrenalineThreshold && AdrenalineCooldownTimer <= 0.f && AdrenalineHold > 0.f)
	{
		Adrenaline = 1.f;
		AdrenalineTimer = AdrenalineHold;
		AdrenalineCooldownTimer = AdrenalineCooldown;
	}
	PreviousBleeding = Bleeding;

	if (AdrenalineTimer > 0.f)
	{
		AdrenalineTimer = std::max(AdrenalineTimer - DeltaTime, 0.f);
	}
	else
	{
		Adrenaline = std::max(Adrenaline - DeltaTime / AdrenalineFade, 0.f);
	}
}

void ActorWoundResponse::Reset()
{
	Severity = 0.f;
	Exertion = 0.f;
	Adrenaline = 0.f;
	AdrenalineTimer = 0.f;
	AdrenalineCooldownTimer = 0.f;
	PreviousBleeding = -1.f;
	PulsePhase = 0.f;
	KickSide = 0.f;
	SprintBlocked = false;
}

void ActorWoundResponse::Dump() const
{
	Msg("* [ActorWoundResponse] enabled=%d bleeding=%.3f severity=%.3f adrenaline=%.3f exertion=%.3f pulse=%.3f speed(run)=%.3f speed(sprint)=%.3f sprint_blocked=%d sprint_power=%.3f bleeding_factor=%.3f",
		Enabled ? 1 : 0, PreviousBleeding, Severity, Adrenaline, Exertion, PulsePhase, GetSpeedFactor(true, false), GetSpeedFactor(true, true), IsSprintBlocked() ? 1 : 0, GetSprintPowerFactor(), GetBleedingFactor());
}

float ActorWoundResponse::GetSeverity() const
{
	return Enabled ? Severity : 0.f;
}

float ActorWoundResponse::GetAdrenaline() const
{
	return Enabled ? Adrenaline : 0.f;
}

float ActorWoundResponse::GetPulsePhase() const
{
	return PulsePhase;
}

float ActorWoundResponse::GetPenalty() const
{
	return Severity * (1.f - Adrenaline);
}

float ActorWoundResponse::GetSpeedFactor(bool Accelerated, bool Sprint) const
{
	if (!Enabled)
	{
		return 1.f;
	}

	float Penalty = 0.f;
	if (Accelerated)
	{
		Penalty += RunPenalty;
	}
	if (Sprint)
	{
		Penalty += SprintPenalty;
	}

	const float Factor = 1.f + AdrenalineSpeed * Adrenaline - Penalty * GetPenalty();
	return std::max(Factor, MinSpeedFactor);
}

float ActorWoundResponse::GetSprintPowerFactor() const
{
	return Enabled ? 1.f + SprintPower * GetPenalty() : 1.f;
}

float ActorWoundResponse::GetBleedingFactor() const
{
	return Enabled ? 1.f + SprintBleeding * Exertion : 1.f;
}

bool ActorWoundResponse::IsSprintBlocked() const
{
	return Enabled && SprintBlocked;
}

float ActorWoundResponse::GetBeat() const
{
	const float Lub = (PulsePhase - 0.04f) / 0.045f;
	const float LubWrap = (PulsePhase - 1.04f) / 0.045f;
	const float Dub = (PulsePhase - 0.30f) / 0.065f;
	return clampr(std::exp(-Lub * Lub) + std::exp(-LubWrap * LubWrap) + std::exp(-Dub * Dub) * 0.6f, 0.f, 1.f);
}

void ActorWoundResponse::ApplyAimKick(SCamEffectorInfo& Info, bool Zoom) const
{
	if (!Enabled || AimKick <= 0.f)
	{
		return;
	}

	const float Strength = GetPenalty();
	if (Strength < EPS_L)
	{
		return;
	}

	const float Angle = deg2rad(AimKick) * GetBeat() * Strength * (Zoom ? AimKickZoom : 1.f);
	if (Angle < EPS_S)
	{
		return;
	}

	Fmatrix Basis;
	Basis.identity();
	Basis.j.set(Info.n);
	Basis.k.set(Info.d);
	Basis.i.crossproduct(Info.n, Info.d);

	Fmatrix Rotation;
	Rotation.setHPB(Angle * AimKickYaw * KickSide, Angle, 0.f);

	Fmatrix Result;
	Result.mul(Basis, Rotation);
	Info.d.set(Result.k);
	Info.n.set(Result.j);
}

ActorWoundAimEffector::ActorWoundAimEffector(const CActor& Actor, const ActorWoundResponse& Response)
	: CEffectorCam(eCEActorWound, 100000.f), Actor(Actor), Response(Response)
{
}

bool ActorWoundAimEffector::ProcessCam(SCamEffectorInfo& Info)
{
	if (Actor.g_Alive())
	{
		Response.ApplyAimKick(Info, Actor.IsZoomAimingMode());
	}
	return true;
}
