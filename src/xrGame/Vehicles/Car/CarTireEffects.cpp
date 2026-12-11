#include "StdAfx.h"
#include "Vehicles/Car/Car.h"
#include "../xrEngine/GameMtlLib.h"
#include "Level.h"
#include "../xrPhysics/IPHWorld.h"
#include "../Include/xrRender/Kinematics.h"

collide::rq_result GetPickResult(Fvector pos, Fvector dir, float range, CObject* ignore);

namespace
{
	constexpr u32 WaterParticleInterval = 100;
	constexpr u32 WaterParticleIntervalJitter = 50;
	constexpr float WaterParticleMinSpeed = 0.2f;
	constexpr float WaterParticleMinImmersion = 0.02f;
	constexpr float WaterParticleMaxDistance = 70.f;
	// At this car speed the grass under the collision footprint is pressed
	// immediately; below it the visible press blends in linearly.
	constexpr float TrampleInstantSpeedKmH = 100.f;

	bool TireSoundFileExists(const char* Name)
	{
		// Match the mixer's level override and optional .ogg extension. A
		// missing wet sample must select the dry source, not $no_sound.ogg.
		string_path BaseName, Path;
		xr_strcpy(BaseName, Name);
		xr_strlwr(BaseName);
		if (char* Extension = strext(BaseName))
		{
			*Extension = '\0';
		}
		return (FS.path_exist("$level$") && FS.exist(Path, "$level$", BaseName, ".ogg"))
			|| FS.exist(Path, _game_sounds_, BaseName, ".ogg");
	}
}

void CCar::LoadTireEffects()
{
	// The stock IXRAY material pairs have no collide marks for
	// objects\car_wheel, so the Cars-Ext tire trails use their own
	// surface-specific wallmark arrays instead of relying on gamemtl.xr.
	if (pSettings->read_if_exists<bool>(cNameSect_str(), "tire_trails", true)
		&& m_tire_wallmarks_ground->empty())
	{
		m_tire_wallmarks_ground->AppendMark(pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_trail_wallmark_name", "wm\\wm_tire_trail_1"));
		m_tire_wallmarks_dirt->AppendMark(pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_trail_wallmark_name_dirt", "wm\\wm_tire_trail_dirt_1"));
		m_tire_wallmarks_grass->AppendMark(pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_trail_wallmark_name_grass", "wm\\wm_tire_trail_grass_1"));
	}

	// Tire slip particles are configured per surface. A missing surface key
	// falls back to tire_particle_name; if that is empty too, SWheel::Play()
	// keeps the material pair particles and the generic dust fallback.
	const char* TireParticle = pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_particle_name", "");
	m_tire_particle_ground = TireParticle;
	m_tire_particle_dirt = pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_particle_name_dirt", TireParticle);
	m_tire_particle_grass = pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_particle_name_grass", TireParticle);
	m_tire_particle_water = pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_particle_name_water", TireParticle);

	// Wheel sounds are configured in vehicles.ltx and are opt-in: the engine
	// default for tire_sounds is false. Stock gamemtl.xr uses human footsteps
	// for objects\car_wheel, so configs that enable the sounds get the
	// dedicated LA wheel loops and skid sounds instead.
	if (pSettings->read_if_exists<bool>(cNameSect_str(), "tire_sounds", false))
	{
		auto LoadTireSound = [this](ref_sound& Sound, const char* Key, const char* DefaultName = nullptr)
		{
			if (Sound._p)
			{
				return;
			}
			const char* Name = pSettings->read_if_exists<str_c>(cNameSect_str(), Key, DefaultName);
			if (Name && *Name && (DefaultName || TireSoundFileExists(Name)))
			{
				Sound.create(Name, st_Effect, sg_SourceType);
			}
		};

		LoadTireSound(m_tire_sound_road, "tire_sound_road", "car\\wheel_road");
		LoadTireSound(TireSoundRoadWet, "tire_sound_road_wet");
		LoadTireSound(m_tire_sound_dirt, "tire_sound_dirt", "car\\wheel_dirt");
		LoadTireSound(m_tire_sound_grass, "tire_sound_grass", "car\\wheel_grass");
		LoadTireSound(m_tire_sound_water, "tire_sound_water", "car\\wheel_water");
		LoadTireSound(m_tire_skid_sound_road, "tire_skid_sound_road", "car\\handbrake");
		LoadTireSound(TireSkidSoundRoadWet, "tire_skid_sound_road_wet");
		LoadTireSound(m_tire_skid_sound_dirt, "tire_skid_sound_dirt", "car\\dirt_skid");
		LoadTireSound(m_tire_skid_sound_grass, "tire_skid_sound_grass", "car\\dirt_skid");
		LoadTireSound(m_tire_skid_sound_water, "tire_skid_sound_water", "car\\dirt_skid");

		// Broken-wheel audio uses the dedicated LA defaults; a mod can disable
		// either sound by setting the key to an empty value.
		LoadTireSound(m_tire_sound_damaged, "tire_sound_damaged", "car\\wheel_damaged");
		LoadTireSound(m_tire_sound_pop, "tire_sound_pop", "car\\wheel_pop");
	}
}

CCar::ETireSurface CCar::GetTireSurface(u16 m1_id, u16 m2_id)
{
	const SGameMtl* material1 = GMLib.GetMaterialByID(m1_id);
	const SGameMtl* material2 = GMLib.GetMaterialByID(m2_id);
	const SGameMtl* ground = material1;

	const bool material1_is_wheel = material1 && strstr(*material1->m_Name, "car_wheel");
	const bool material2_is_wheel = material2 && strstr(*material2->m_Name, "car_wheel");
	if (material1_is_wheel && !material2_is_wheel)
		ground = material2;
	else if (!material1_is_wheel && material2_is_wheel)
		ground = material1;

	if (ground)
	{
		LPCSTR name = *ground->m_Name;
		if (strstr(name, "water"))
			return TireSurfaceWater;
		if (strstr(name, "grass") || strstr(name, "bush"))
			return TireSurfaceGrass;
		if (strstr(name, "earth") || strstr(name, "dirt") || strstr(name, "sand") || strstr(name, "gravel"))
			return TireSurfaceDirt;
	}

	return RoadIsWet ? TireSurfaceWetRoad : TireSurfaceRoad;
}

IWallMarkArray* CCar::GetTireWallmarks(ETireSurface Surface)
{
	if (m_tire_wallmarks_ground->empty())
		return nullptr;

	switch (Surface)
	{
		case TireSurfaceGrass:	return &*m_tire_wallmarks_grass;
		case TireSurfaceDirt:	return &*m_tire_wallmarks_dirt;
		case TireSurfaceWater:	return nullptr;
		default:				return &*m_tire_wallmarks_ground;
	}
}

const char* CCar::GetTireParticle(ETireSurface Surface)
{
	switch (Surface)
	{
		case TireSurfaceGrass:	return m_tire_particle_grass.c_str();
		case TireSurfaceDirt:	return m_tire_particle_dirt.c_str();
		case TireSurfaceWater:	return m_tire_particle_water.c_str();
		default:				return m_tire_particle_ground.c_str();
	}
}

ref_sound* CCar::GetTireSound(ETireSurface Surface)
{
	switch (Surface)
	{
		case TireSurfaceDirt:	return &m_tire_sound_dirt;
		case TireSurfaceGrass:	return &m_tire_sound_grass;
		case TireSurfaceWater:	return &m_tire_sound_water;
		case TireSurfaceWetRoad: return TireSoundRoadWet._p ? &TireSoundRoadWet : &m_tire_sound_road;
		default:				return &m_tire_sound_road;
	}
}

ref_sound* CCar::GetTireSkidSound(ETireSurface Surface)
{
	switch (Surface)
	{
		case TireSurfaceDirt:	return &m_tire_skid_sound_dirt;
		case TireSurfaceGrass:	return &m_tire_skid_sound_grass;
		case TireSurfaceWater:	return &m_tire_skid_sound_water;
		case TireSurfaceWetRoad: return TireSkidSoundRoadWet._p ? &TireSkidSoundRoadWet : &m_tire_skid_sound_road;
		default:				return &m_tire_skid_sound_road;
	}
}

bool CCar::AreWheelsSpinningForSplash()
{
	for (auto& WheelEntry : m_wheels_map)
	{
		SWheel& Wheel = WheelEntry.second;
		if (!Wheel.joint || !Wheel.joint->bActive)
			continue;

		const float Radius = Wheel.radius > 0.f ? Wheel.radius : 0.3f;
		if (std::abs(Wheel.GetDriveAngleRate()) * Radius > WaterParticleMinSpeed)
		{
			return true;
		}
	}
	return false;
}

void CCar::UpdateWheelWaterSplash(SWheel& Wheel, CPhysicsElement* Element, const Fvector& Center, float Radius,
	float WaterY, u16 WaterMaterialIdx, float Immersion, float Speed, IKinematics* Kinematics)
{
	// A physics contact with the water surface only exists while a wheel
	// crosses it, so a car driving in water would otherwise splash only
	// on entry. Keep spawning the wheel/water collision effect while the
	// wheel is submerged and either the car or the wheel is moving.
	const float WheelSurfaceSpeed = std::abs(Wheel.GetDriveAngleRate()) * Radius;
	if ((Speed > WaterParticleMinSpeed || WheelSurfaceSpeed > WaterParticleMinSpeed)
		&& Immersion > WaterParticleMinImmersion
		&& Device.dwTimeGlobal >= Wheel.WaterParticleTime)
	{
		Wheel.WaterParticleTime = Device.dwTimeGlobal + WaterParticleInterval + ::Random.randI(0, WaterParticleIntervalJitter);

		const float DistanceSqr = Device.vCameraPosition.distance_to_sqr(Center);
		if (Kinematics && DistanceSqr < _sqr(WaterParticleMaxDistance))
		{
			const u16 WheelMaterialIdx = Kinematics->LL_GetData(Wheel.bone_id).game_mtl_idx;
			if (WheelMaterialIdx < GMLib.GetMaterials().size())
			{
				SGameMtlPair* MaterialPair = GMLib.GetMaterialPair(WheelMaterialIdx, WaterMaterialIdx);
				if (MaterialPair && !MaterialPair->CollideParticles.empty())
				{
					Fvector Velocity;
					Element->get_LinearVel(Velocity);

					Fmatrix ParticleXform = Element->XFORM();
					if (Velocity.magnitude() > EPS_L)
						ParticleXform.k = Fvector(Velocity).normalize().invert();

					ParticleXform.c.set(Center.x, WaterY, Center.z);

					const float EffectSpeed = std::max(Speed, WheelSurfaceSpeed);
					const float ParticleScale = 0.7f + 0.3f * std::min(EffectSpeed / 10.f, 1.f);
					ParticleXform.i.mul(ParticleScale);
					ParticleXform.j.mul(ParticleScale);
					ParticleXform.k.mul(ParticleScale);

					const shared_str& ParticleName = MaterialPair->CollideParticles[::Random.randI(0, MaterialPair->CollideParticles.size())];
					Level().ph_commander().add_call(new CPHOnesCondition(), new CCarParticlesPlayCall(ParticleXform, Velocity, *ParticleName));
				}
			}
		}
	}
}

void CCar::StampGrassTrample()
{
	if (m_pPhysicsShell == nullptr || !::Render->detail_trample_enabled())
		return;

	constexpr u32 ContactTimeout = 100;

	if (m_pPhysicsShell->isEnabled() && Device.dwTimeGlobal - m_last_contact_time > ContactTimeout)
		return;

	const Fvector Position = XFORM().c;
	Fvector Forward = XFORM().k;
	Forward.y = 0.f;
	const float ForwardLength = Forward.magnitude();
	if (ForwardLength <= EPS)
		return;
	Forward.mul(1.f / ForwardLength);

	constexpr float TurnCosThreshold = 0.995f;
	constexpr u32 RefreshInterval = 1000;

	float InstantPress = GetSpeedKmH() / TrampleInstantSpeedKmH;
	clamp(InstantPress, 0.f, 1.f);

	const float MoveThreshold = 0.5f - 0.25f * InstantPress;
	const bool Moved = m_grass_trample_position.distance_to_sqr(Position) >= MoveThreshold * MoveThreshold;
	const bool Turned = m_grass_trample_forward.dotproduct(Forward) < TurnCosThreshold;
	const bool Refresh = Device.dwTimeGlobal - m_grass_trample_time >= RefreshInterval;
	if (!Moved && !Turned && !Refresh)
		return;

	auto CommitTrample = [&]()
	{
		m_grass_trample_position = Position;
		m_grass_trample_forward = Forward;
		m_grass_trample_time = Device.dwTimeGlobal;
	};

	Fvector Right = XFORM().i;
	Right.y = 0.f;
	const float RightLength = Right.magnitude();
	if (RightLength <= EPS)
		return;
	Right.mul(1.f / RightLength);

	const u64 CurrentStep = physics_world()->StepsNum();
	float MinAlong = flt_max;
	float MaxAlong = -flt_max;
	float MinAcross = flt_max;
	float MaxAcross = -flt_max;
	Fvector ContactSum;
	ContactSum.set(0.f, 0.f, 0.f);
	float WheelMargin = 0.f;
	u32 Contacts = 0;

	for (auto& WheelEntry : m_wheels_map)
	{
		SWheel& Wheel = WheelEntry.second;
		if (!Wheel.inited || !Wheel.joint || !Wheel.joint->bActive)
			continue;

		const SWheel::SWheelCollisionParams& Params = Wheel.collision_params;
		if (Device.dwTimeGlobal - Params.last_contact_time > ContactTimeout)
			continue;
		if (Params.contact_count == 0 || Params.contact_step + 2 < CurrentStep)
			continue;

		Fvector Contact = Params.contact_position;
		Contact.mul(1.f / float(Params.contact_count));
		if (!std::isfinite(Contact.x) || !std::isfinite(Contact.y) || !std::isfinite(Contact.z))
			continue;
		if (Contact.distance_to_sqr(Position) > 10.f * 10.f)
			continue;

		const float Along = Contact.dotproduct(Forward);
		const float Across = Contact.dotproduct(Right);
		MinAlong = std::min(MinAlong, Along);
		MaxAlong = std::max(MaxAlong, Along);
		MinAcross = std::min(MinAcross, Across);
		MaxAcross = std::max(MaxAcross, Across);
		ContactSum.add(Contact);
		WheelMargin = std::max(WheelMargin, Wheel.radius);
		++Contacts;
	}

	if (Contacts > 0)
	{
		Fvector Center = ContactSum;
		Center.mul(1.f / float(Contacts));

		const float Margin = std::max(0.15f, WheelMargin * 0.35f);
		const float HalfWidth = (MaxAcross - MinAcross) * 0.5f + Margin;
		const float HalfLength = (MaxAlong - MinAlong) * 0.5f + Margin;
		if (std::isfinite(HalfWidth) && std::isfinite(HalfLength) && HalfWidth > EPS && HalfLength > EPS)
		{
			::Render->detail_trample_mark_box(Center.x, Center.y, Center.z,
				Forward.x, Forward.z, HalfWidth, HalfLength, 1.f, InstantPress);
			CommitTrample();
		}
		return;
	}

	if (m_pPhysicsShell->isEnabled())
		return;

	Fbox Bounds = BoundingBox();
	if (!Bounds.is_valid())
	{
		CommitTrample();
		return;
	}

	Fvector Size;
	Fvector LocalCenter;
	Bounds.getsize(Size);
	Bounds.getcenter(LocalCenter);

	Fvector Center;
	XFORM().transform_tiny(Center, LocalCenter);

	const float ProbeRange = std::max(1.f, Size.y * 0.5f + 0.5f);
	const collide::rq_result Ground = GetPickResult(Center, Fvector().set(0.f, -1.f, 0.f), ProbeRange, this);
	if (Ground.element < 0 || !Ground.IsStatic())
	{
		CommitTrample();
		return;
	}

	Center.y -= Ground.range;
	if (Size.x > EPS && Size.z > EPS)
	{
		::Render->detail_trample_mark_box(Center.x, Center.y, Center.z,
			Forward.x, Forward.z, Size.x * 0.5f, Size.z * 0.5f, 1.f, InstantPress);
	}
	CommitTrample();
}

void CCar::StopTireSounds()
{
	// Both tire loops belong to the wheel and must die with the car. The
	// damaged loop is restarted from Play()/UpdateSounds() and would
	// otherwise outlive the explosion as an endless screech.
	for (auto& Wheel : m_wheels_map)
	{
		if (Wheel.second.tire_drive._p)
			Wheel.second.tire_drive.destroy();
		if (Wheel.second.tire_drive_damaged._p)
			Wheel.second.tire_drive_damaged.destroy();
	}
}
