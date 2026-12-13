#pragma once

class ISaveObject;

XREFLECT(Component)
struct TScopeLensZoom final
{
	float delta = 0.0f;
	XPROPERTY(Debug, Name="Target Position")
	float target_position = 0.0f;
	float speed = 0.0f;
	XPROPERTY(Debug, Name="Factor Min")
	float factor_min = 0.0f;
	XPROPERTY(Debug, Name="Factor Max")
	float factor_max = 0.0f;
	float gyro_period = 0.0f;
	XPROPERTY(Debug, Name="Real Position")
	float real_position = 0.0f;
	float lens_factor_levels_count = 5.0f;
	u32   last_gyro_snd_time = 0;
	bool  need_lens_frame = false;
	bool  AffectsSensitivity = true;
	bool  force_zoom_sound = false;

	void BeginComponent(IComponentOwner* O);
	void Load(const shared_str& Section);
	bool Step(float Delta);
	bool Update(u32 TimeDelta);
	float GetFOV() const;
	void Serialize(ISaveObject& Object);
	void Clamp();

private:
	XCOMPONENT_BODY(TScopeLensZoom)
};
