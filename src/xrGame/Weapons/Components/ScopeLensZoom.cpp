#include "StdAfx.h"
#include "ScopeLensZoom.h"
#include "../../Weapon.h"
#include "../../SaveObjectHelpers.h"

void TScopeLensZoom::BeginComponent(IComponentOwner* O)
{
	Load(smart_cast<CGameObject*>(O)->cNameSect());
	target_position = 1.0f;
	last_gyro_snd_time = Device.dwTimeGlobal;
}

void TScopeLensZoom::Load(const shared_str& Section)
{
	factor_min = pSettings->read_if_exists<float>(Section, "min_lens_factor", 1.0f);
	factor_max = pSettings->read_if_exists<float>(Section, "max_lens_factor", 1.0f);
	need_lens_frame = pSettings->read_if_exists<bool>(Section, "need_lens_frame", false);
	AffectsSensitivity = pSettings->read_if_exists<bool>(Section, "lens_frame_affects_on_sensitivity", true);
	speed = pSettings->read_if_exists<float>(Section, "lens_speed", 0.0f);
	gyro_period = pSettings->read_if_exists<float>(Section, "lens_gyro_sound_period", 0.0f);
	lens_factor_levels_count = pSettings->read_if_exists<float>(Section, "lens_factor_levels_count", 5.0f);
	delta = 1.0f / lens_factor_levels_count;
	force_zoom_sound = pSettings->read_if_exists<bool>(Section, "force_zoom_sound", false);
}

bool TScopeLensZoom::Step(float Delta)
{
	const float Old = target_position;
	target_position += Delta;
	Clamp();

	return target_position != Old && (force_zoom_sound || factor_min != factor_max) && abs(Old - target_position) > 0.0001f;
}

bool TScopeLensZoom::Update(u32 TimeDelta)
{
	const float Needed = target_position - real_position;
	if (speed < EPS)
	{
		real_position = target_position;
		Clamp();
		return false;
	}

	if (abs(Needed) <= EPS)
	{
		return false;
	}

	float Speed = speed;
	if (gyro_period > EPS)
	{
		const float SoundRemains = gyro_period - Device.GetTimeDeltaSafe(last_gyro_snd_time) / 1000.0f;
		if (SoundRemains > abs(Needed) / speed && SoundRemains > 0.0f)
		{
			Speed = abs(Needed) / SoundRemains;
		}
	}

	bool Gyro = false;
	if (TimeDelta * Speed / 1000.0f < abs(Needed))
	{
		if (gyro_period > EPS && Device.GetTimeDeltaSafe(last_gyro_snd_time) / 1000.0f > gyro_period)
		{
			last_gyro_snd_time = Device.dwTimeGlobal;
			Gyro = true;
		}

		real_position += copysign(TimeDelta * Speed / 1000.0f, Needed);
	}
	else
	{
		real_position = target_position;
	}

	Clamp();
	return Gyro;
}

float TScopeLensZoom::GetFOV() const
{
	const float Factor = factor_min + (factor_max - factor_min) * real_position;
	return 2.0f * atan(tan((g_fov / 2.0f) * PI / 180.0f) / Factor) * 180.0f / PI;
}

void TScopeLensZoom::Clamp()
{
	if (factor_max < factor_min)
	{
		std::swap(factor_min, factor_max);
	}

	clamp(target_position, 0.0f, 1.0f);
	clamp(real_position, 0.0f, 1.0f);
}

void TScopeLensZoom::Serialize(ISaveObject& Object)
{
	BEGIN_CHUNK(Object, "TScopeLensZoom")
	{
		Object << target_position;
	}
}
