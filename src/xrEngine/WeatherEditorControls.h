#pragma once

class CEnvironment;
class CEnvDescriptor;

class ENGINE_API CWeatherEditorControls
{
public:
	CWeatherEditorControls();
	~CWeatherEditorControls();
	CWeatherEditorControls(const CWeatherEditorControls&) = delete;
	CWeatherEditorControls& operator=(const CWeatherEditorControls&) = delete;

	bool DrawDescriptor(CEnvironment& environment, CEnvDescriptor& descriptor);
	void Reset();

private:
	struct SState
	{
		const CEnvDescriptor* Descriptor = nullptr;
		float SunAltitude = 0.f;
		float SunLongitude = 0.f;
		xr_vector<xr_string> TextureFiles;
		xr_string SelectedTexture;
		char TextureFilter[128] = {};
	};
	xr_unique_ptr<SState> State;

	bool DrawTextureSelector(const char* label, shared_str& texture);
	void RefreshTextures();
};
