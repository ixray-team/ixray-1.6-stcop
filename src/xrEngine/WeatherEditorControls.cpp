#include "stdafx.h"
#include "WeatherEditorControls.h"
#include "Environment.h"
#include "EngineAPI.h"
#include "thunderbolt.h"
#include "xr_efflensflare.h"
#include <imgui.h>

CWeatherEditorControls::CWeatherEditorControls() : State(xr_make_unique<SState>())
{
}

CWeatherEditorControls::~CWeatherEditorControls() = default;

void CWeatherEditorControls::Reset()
{
	State->Descriptor = nullptr;
	State->TextureFiles.clear();
	State->SelectedTexture.clear();
	State->TextureFilter[0] = 0;
}

void CWeatherEditorControls::RefreshTextures()
{
	State->TextureFiles.clear();
	FS_FileSet files;
	FS.file_list(files, _game_textures_, FS_ListFiles, "*.dds");
	State->TextureFiles.reserve(files.size());
	for (const FS_File& file : files)
		State->TextureFiles.emplace_back(file.name.c_str());
	std::sort(State->TextureFiles.begin(), State->TextureFiles.end(), [](const xr_string& left, const xr_string& right)
	{
		return _stricmp(left.c_str(), right.c_str()) < 0;
	});
}

bool CWeatherEditorControls::DrawTextureSelector(const char* label, shared_str& texture)
{
	bool changed = false;
	ImGui::PushID(label);
	string_path value;
	xr_strcpy(value, texture.c_str());
	if (ImGui::InputText("##Texture", value, sizeof(value)))
	{
		texture = value;
		changed = true;
	}
	ImGui::SameLine();
	if (ImGui::Button("Select..."))
	{
		if (State->TextureFiles.empty())
			RefreshTextures();
		State->SelectedTexture = texture.c_str();
		ImGui::OpenPopup("Select texture");
	}
	ImGui::SameLine();
	ImGui::TextUnformatted(label);
	ImGui::SetNextWindowSize(ImVec2(520.f, 480.f), ImGuiCond_FirstUseEver);
	if (ImGui::BeginPopupModal("Select texture", nullptr, 0))
	{
		ImGui::InputTextWithHint("Filter", "name or folder", State->TextureFilter, sizeof(State->TextureFilter));
		ImGui::SameLine();
		if (ImGui::Button("Refresh"))
			RefreshTextures();
		if (ImGui::BeginChild("TextureFiles", ImVec2(0.f, 360.f), true))
		{
			for (const xr_string& file : State->TextureFiles)
			{
				if (State->TextureFilter[0] != 0 && strstr(file.c_str(), State->TextureFilter) == nullptr)
					continue;
				ImGui::PushID(file.c_str());
				if (ImGui::Selectable(file.c_str(), State->SelectedTexture == file))
					State->SelectedTexture = file;
				ImGui::PopID();
			}
		}
		ImGui::EndChild();
		ImGui::TextWrapped("Selected: %s", State->SelectedTexture.c_str());
		if (ImGui::Button("OK", ImVec2(120.f, 0.f)))
		{
			texture = State->SelectedTexture.c_str();
			changed = true;
			ImGui::CloseCurrentPopup();
		}
		ImGui::SameLine();
		if (ImGui::Button("Cancel", ImVec2(120.f, 0.f)))
			ImGui::CloseCurrentPopup();
		ImGui::EndPopup();
	}
	ImGui::PopID();
	return changed;
}

bool CWeatherEditorControls::DrawDescriptor(CEnvironment& environment, CEnvDescriptor& descriptor)
{
	if (State->Descriptor != &descriptor)
	{
		State->Descriptor = &descriptor;
		State->SunAltitude = rad2deg(descriptor.sun_dir.getP());
		State->SunLongitude = rad2deg(descriptor.sun_dir.getH());
	}

	bool changed = false;
	if (ImGui::CollapsingHeader("Atmosphere", ImGuiTreeNodeFlags_DefaultOpen))
	{
		const char* ambientName = descriptor.env_ambient != nullptr ? descriptor.env_ambient->name().c_str() : "<none>";
		if (ImGui::BeginCombo("ambient", ambientName))
		{
			for (const shared_str& section : environment.m_ambients_sections)
			{
				if (ImGui::Selectable(section.c_str(), descriptor.env_ambient != nullptr && descriptor.env_ambient->name() == section))
				{
					descriptor.env_ambient = environment.AppendEnvAmb(section, environment.m_ambients_config ? nullptr : pSettings);
					changed = true;
				}
			}
			ImGui::EndCombo();
		}
		changed |= ImGui::ColorEdit3("ambient_color", &descriptor.ambient.x);
		changed |= ImGui::ColorEdit4("clouds_color", &descriptor.clouds_color.x, ImGuiColorEditFlags_AlphaBar);
		if (DrawTextureSelector("clouds_texture", descriptor.clouds_texture_name))
		{
			descriptor.on_device_create();
			changed = true;
		}
		changed |= ImGui::SliderFloat("far_plane", &descriptor.far_plane, 0.01f, 2000.f);
		changed |= ImGui::SliderFloat("fog_distance", &descriptor.fog_distance, 0.f, 2000.f);
		changed |= ImGui::SliderFloat("fog_density", &descriptor.fog_density, 0.f, 1.f);
		changed |= ImGui::ColorEdit3("fog_color", &descriptor.fog_color.x);
		changed |= ImGui::ColorEdit4("hemisphere_color", &descriptor.hemi_color.x, ImGuiColorEditFlags_AlphaBar);
		changed |= ImGui::ColorEdit3("sky_color", &descriptor.sky_color.x);
		changed |= ImGui::SliderFloat("sky_rotation", &descriptor.sky_rotation, -360.f, 360.f);
		if (DrawTextureSelector("sky_texture", descriptor.sky_texture_name))
		{
			xr_string sky = descriptor.sky_texture_name.c_str();
			if (char* extension = strext(sky.data()); extension != nullptr && _stricmp(extension, ".dds") == 0)
				sky.resize(size_t(extension - sky.data()));
			descriptor.sky_texture_name = sky.c_str();
			descriptor.sky_texture_env_name = (sky + "#small").c_str();
			descriptor.on_device_create();
			changed = true;
		}
	}

	if (ImGui::CollapsingHeader("Rain", ImGuiTreeNodeFlags_DefaultOpen))
	{
		static constexpr const char* RainTypes[] = {"default", "drizzle", "dense", "spherical"};
		if (ImGui::BeginCombo("rain_type", descriptor.rain_type.c_str()))
		{
			for (const char* type : RainTypes)
			{
				if (ImGui::Selectable(type, descriptor.rain_type == type))
				{
					if (environment.CurrentEnv != nullptr)
						environment.CurrentEnv->rain_type = type;
					descriptor.rain_type = type;
					changed = true;
				}
			}
			ImGui::EndCombo();
		}
		changed |= ImGui::SliderFloat("rain_density", &descriptor.rain_density, 0.f, 5.f);
		changed |= ImGui::ColorEdit3("rain_color", &descriptor.rain_color.x);
		changed |= ImGui::SliderFloat("rain_angle", &descriptor.rain_angle, -30.f, 30.f);
		changed |= ImGui::SliderFloat("rain_length", &descriptor.rain_length, 0.f, 10.f);
		changed |= ImGui::SliderFloat("rain_width", &descriptor.rain_width, 0.f, 1.f);
		changed |= ImGui::SliderFloat("rain_speed_min", &descriptor.rain_speed_min, 20.f, 50.f);
		changed |= ImGui::SliderFloat("rain_speed_max", &descriptor.rain_speed_max, 50.f, 100.f);
		if (descriptor.rain_speed_min > descriptor.rain_speed_max)
			std::swap(descriptor.rain_speed_min, descriptor.rain_speed_max);
		changed |= ImGui::SliderFloat("rain_angle_rotation", &descriptor.rain_angle_rotation, 0.f, 360.f);
		ImGui::TextDisabled("Density above zero activates drops outdoors. The current mixed value is shown above these settings in the viewer.");
	}

	if (ImGui::CollapsingHeader("Sun and thunderbolt"))
	{
		CInifile* sunsConfig = environment.m_suns_config != nullptr ? environment.m_suns_config : pSettings;
		if (ImGui::BeginCombo("sun", descriptor.lens_flare_id.c_str()))
		{
			for (const shared_str& section : environment.m_flares_sections)
			{
				if (ImGui::Selectable(section.c_str(), descriptor.lens_flare_id == section))
				{
					descriptor.lens_flare_id = environment.eff_LensFlare->AppendDef(environment, sunsConfig, section.c_str());
					environment.eff_LensFlare->Invalidate();
					changed = true;
				}
			}
			ImGui::EndCombo();
		}
		changed |= ImGui::ColorEdit3("sun_color", &descriptor.sun_color.x);
		const bool readSunConfig = EngineExternal()[EEngineExternalEnvironment::ReadSunConfig];
		ImGui::BeginDisabled(!readSunConfig);
		if (ImGui::SliderFloat("sun_altitude", &State->SunAltitude, -360.f, 360.f))
		{
			descriptor.sun_dir.setHP(deg2rad(State->SunLongitude), deg2rad(State->SunAltitude));
			changed = true;
		}
		ImGui::SameLine();
		if (ImGui::Button("update##sun_altitude"))
			State->SunAltitude = rad2deg(descriptor.sun_dir.getP());
		if (ImGui::SliderFloat("sun_longitude", &State->SunLongitude, -360.f, 360.f))
		{
			descriptor.sun_dir.setHP(deg2rad(State->SunLongitude), deg2rad(State->SunAltitude));
			changed = true;
		}
		ImGui::SameLine();
		if (ImGui::Button("update##sun_longitude"))
			State->SunLongitude = rad2deg(descriptor.sun_dir.getH());
		ImGui::EndDisabled();
		changed |= ImGui::SliderFloat("sun_shafts_intensity", &descriptor.m_fSunShaftsIntensity, 0.f, 1.f);

		CInifile* collections = environment.m_thunderbolt_collections_config != nullptr ? environment.m_thunderbolt_collections_config : pSettings;
		CInifile* thunderbolts = environment.m_thunderbolts_config != nullptr ? environment.m_thunderbolts_config : pSettings;
		if (ImGui::BeginCombo("thunderbolt_collection", descriptor.tb_id.c_str()))
		{
			for (const shared_str& section : environment.m_thunderbolts_sections)
			{
				if (ImGui::Selectable(section.c_str(), descriptor.tb_id == section))
				{
					descriptor.tb_id = environment.eff_Thunderbolt->AppendDef(environment, collections, thunderbolts, section.c_str());
					changed = true;
				}
			}
			ImGui::EndCombo();
		}
		changed |= ImGui::SliderFloat("thunderbolt_duration", &descriptor.bolt_duration, 0.f, 2.f);
		changed |= ImGui::SliderFloat("thunderbolt_period", &descriptor.bolt_period, 0.f, 10.f);
	}

	if (ImGui::CollapsingHeader("Wind and water"))
	{
		changed |= ImGui::SliderFloat("water_intensity", &descriptor.m_fWaterIntensity, 0.f, 1.f);
		changed |= ImGui::SliderFloat("wind_velocity", &descriptor.wind_velocity, 0.f, 1000.f);
		changed |= ImGui::SliderFloat("wind_direction", &descriptor.wind_direction, -360.f, 360.f);
		changed |= ImGui::SliderFloat("tree_amplitude_intensity", &descriptor.trees_amplitude, 0.01f, 0.25f);
	}
	return changed;
}
