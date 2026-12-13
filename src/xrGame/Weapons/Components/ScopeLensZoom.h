#pragma once

class ISaveObject;

struct TScopeLensZoom final
{
	float delta = 0.0f;
	float target_position = 0.0f;
	float speed = 0.0f;
	float factor_min = 0.0f;
	float factor_max = 0.0f;
	float gyro_period = 0.0f;
	float real_position = 0.0f;
	float lens_factor_levels_count = 5.0f;
	u32   last_gyro_snd_time = 0;
	bool  need_lens_frame = false;
	bool  AffectsSensitivity = true;
	bool  force_zoom_sound = false;

	void BeginComponent(IECSOwner* O);
	void Load(const shared_str& Section);
	bool Step(float Delta);
	bool Update(u32 TimeDelta);
	float GetFOV() const;
	void Serialize(ISaveObject& Object);
	void Clamp();

private:
	ECS_COMPONENT(TScopeLensZoom)
		ECS_VALUE(target_position, "Target Position");
		ECS_VALUE(real_position, "Real Position");
		ECS_VALUE(factor_min, "Factor Min");
		ECS_VALUE(factor_max, "Factor Max");
	ECS_END
};
