#pragma once

class ISaveObject;

XREFLECT(Component)
struct TScopeBrightness final
{
	float max_value = 1.0f;
	float min_value = 0.0f;
	XPROPERTY(Debug, Name="Value")
	float cur_value = 0.5f;
	XPROPERTY(Debug, Name="Step")
	int cur_step = 1;
	XPROPERTY(Debug, Name="Steps")
	int steps = 2;
	float jitter = 0.1f;
	float min_factor = 0.0f;
	s32 saved_step = -1;

	void BeginComponent(IComponentOwner* O);
	void Load(const shared_str& Section, const xr_vector<shared_str>& Upgrades);
	void SetStep(int Step);
	float GetPPEFactor() const;
	void Serialize(ISaveObject& Object);

private:
	XCOMPONENT_BODY(TScopeBrightness)
};
