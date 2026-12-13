#pragma once

class ISaveObject;

struct TScopeBrightness final
{
	float max_value = 1.0f;
	float min_value = 0.0f;
	float cur_value = 0.5f;
	int cur_step = 1;
	int steps = 2;
	float jitter = 0.1f;
	float min_factor = 0.0f;
	s32 saved_step = -1;

	void BeginComponent(IECSOwner* O);
	void Load(const shared_str& Section, const xr_vector<shared_str>& Upgrades);
	void SetStep(int Step);
	float GetPPEFactor() const;
	void Serialize(ISaveObject& Object);

private:
	ECS_COMPONENT(TScopeBrightness)
		ECS_VALUE(cur_step, "Step");
		ECS_VALUE(steps, "Steps");
		ECS_VALUE(cur_value, "Value");
	ECS_END
};
