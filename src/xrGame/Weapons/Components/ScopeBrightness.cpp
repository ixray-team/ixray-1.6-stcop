#include "StdAfx.h"
#include "ScopeBrightness.h"
#include "../../Weapon.h"
#include "../../SaveObjectHelpers.h"

void TScopeBrightness::BeginComponent(IComponentOwner* O)
{
	Load(smart_cast<CGameObject*>(O)->cNameSect(), {});
}

void TScopeBrightness::Load(const shared_str& Section, const xr_vector<shared_str>& Upgrades)
{
	const TScopeBrightness Last = *this;

	max_value = pSettings->read_if_exists<float>(Section, "max_night_brightness", 1.0f) / 3.0f;
	min_value = pSettings->read_if_exists<float>(Section, "min_night_brightness", 1.0f) / 3.0f;
	steps = pSettings->read_if_exists<u32>(Section, "steps_brightness", 0);
	jitter = pSettings->read_if_exists<float>(Section, "jitter_brightness", 1.0f);
	min_factor = pSettings->read_if_exists<float>(Section, "scope_nightvision_min_factor", 0.0f);

	u32 DefaultStep = pSettings->read_if_exists<u32>(Section, "default_brightness_step", steps);
	for (const shared_str& Upgrade : Upgrades)
	{
		const shared_str Parameters = pSettings->r_string(Upgrade, "section");
		max_value = pSettings->read_if_exists<float>(Parameters, "max_night_brightness", max_value * 3.0f) / 3.0f;
		min_value = pSettings->read_if_exists<float>(Parameters, "min_night_brightness", min_value * 3.0f) / 3.0f;
		if (pSettings->line_exist(Parameters, "steps_brightness"))
		{
			DefaultStep = steps = pSettings->r_s32(Parameters, "steps_brightness");
		}
		DefaultStep = pSettings->read_if_exists<u32>(Parameters, "default_brightness_step", DefaultStep);
		jitter = pSettings->read_if_exists<float>(Parameters, "jitter_brightness", jitter);
		min_factor = pSettings->read_if_exists<float>(Parameters, "scope_nightvision_min_factor", min_factor);
	}

	if (!LightingModeIsDynamic() && max_value > 1.0f)
	{
		max_value = 1.0f;
	}

	if (abs(max_value - Last.max_value) > EPS || fabs(min_value - Last.min_value) > EPS || steps != Last.steps)
	{
		if (saved_step >= 0 && steps > 0)
		{
			cur_step = saved_step;
			saved_step = -1;
		}
		else
		{
			cur_step = DefaultStep;
		}

		SetStep(cur_step);
	}
}

void TScopeBrightness::SetStep(int Step)
{
	cur_step = std::clamp(Step, 0, steps);
	cur_value = steps > 0 ? min_value + (max_value - min_value) * cur_step / steps : min_value;
}

float TScopeBrightness::GetPPEFactor() const
{
	const float Factor = std::clamp(min_factor, 0.0f, 1.0f);
	return Factor + (1.0f - Factor) * (steps > 0 ? cur_step / static_cast<float>(steps) : 1.0f);
}

void TScopeBrightness::Serialize(ISaveObject& Object)
{
	BEGIN_CHUNK(Object, "TScopeBrightness")
	{
		Object << cur_step;

		if (!Object.IsSave())
		{
			saved_step = cur_step;
			SetStep(cur_step);
		}
	}
}
