#include "../xrEngine/stdafx.h"
#include "../xrEngine/Environment.h"
#include "../xrEngine/IGame_Persistent.h"
#include "../xrEngine/IGame_Level.h"
#include "../xrEngine/thunderbolt.h"
#include "../xrEngine/xr_efflensflare.h"
#include "../xrEngine/WeatherEditorControls.h"
#include <imgui.h>
#include "../xrEngine/IGame_Actor.h"

namespace
{
	xr_set<shared_str> ModifiedWeathers;

	void SaveWeather(shared_str name, const xr_vector<CEnvDescriptor*>& environment)
	{
		CInifile file(nullptr, false, false, false);
		for (const CEnvDescriptor* descriptor : environment)
		{
			if (descriptor->env_ambient != nullptr)
				file.w_string(descriptor->m_identifier.c_str(), "ambient", descriptor->env_ambient->name().c_str());
			file.w_fvector3(descriptor->m_identifier.c_str(), "ambient_color", descriptor->ambient);
			file.w_fvector4(descriptor->m_identifier.c_str(), "clouds_color", descriptor->clouds_color);
			file.w_string(descriptor->m_identifier.c_str(), "clouds_texture", descriptor->clouds_texture_name.c_str());
			file.w_float(descriptor->m_identifier.c_str(), "far_plane", descriptor->far_plane);
			file.w_float(descriptor->m_identifier.c_str(), "fog_distance", descriptor->fog_distance);
			file.w_float(descriptor->m_identifier.c_str(), "fog_density", descriptor->fog_density);
			file.w_fvector3(descriptor->m_identifier.c_str(), "fog_color", descriptor->fog_color);
			file.w_fvector3(descriptor->m_identifier.c_str(), "rain_color", descriptor->rain_color);
			file.w_string(descriptor->m_identifier.c_str(), "rain_type", descriptor->rain_type.c_str());
			file.w_float(descriptor->m_identifier.c_str(), "rain_density", descriptor->rain_density);
			file.w_float(descriptor->m_identifier.c_str(), "rain_angle", descriptor->rain_angle);
			file.w_float(descriptor->m_identifier.c_str(), "rain_length", descriptor->rain_length);
			file.w_float(descriptor->m_identifier.c_str(), "rain_width", descriptor->rain_width);
			file.w_float(descriptor->m_identifier.c_str(), "rain_speed_min", descriptor->rain_speed_min);
			file.w_float(descriptor->m_identifier.c_str(), "rain_speed_max", descriptor->rain_speed_max);
			file.w_float(descriptor->m_identifier.c_str(), "rain_angle_rotation", descriptor->rain_angle_rotation);
			file.w_fvector3(descriptor->m_identifier.c_str(), "sky_color", descriptor->sky_color);
			file.w_float(descriptor->m_identifier.c_str(), "sky_rotation", rad2deg(descriptor->sky_rotation));
			file.w_string(descriptor->m_identifier.c_str(), "sky_texture", descriptor->sky_texture_name.c_str());
			file.w_fvector3(descriptor->m_identifier.c_str(), "sun_color", descriptor->sun_color);
			file.w_float(descriptor->m_identifier.c_str(), "sun_shafts_intensity", descriptor->m_fSunShaftsIntensity);
			file.w_string(descriptor->m_identifier.c_str(), "sun", descriptor->lens_flare_id.c_str());
			file.w_string(descriptor->m_identifier.c_str(), "thunderbolt_collection", descriptor->tb_id.c_str());
			file.w_float(descriptor->m_identifier.c_str(), "thunderbolt_duration", descriptor->bolt_duration);
			file.w_float(descriptor->m_identifier.c_str(), "thunderbolt_period", descriptor->bolt_period);
			file.w_float(descriptor->m_identifier.c_str(), "water_intensity", descriptor->m_fWaterIntensity);
			file.w_float(descriptor->m_identifier.c_str(), "wind_direction", rad2deg(descriptor->wind_direction));
			file.w_float(descriptor->m_identifier.c_str(), "wind_velocity", descriptor->wind_velocity);
			file.w_fvector4(descriptor->m_identifier.c_str(), "hemisphere_color", descriptor->hemi_color);
			file.w_float(descriptor->m_identifier.c_str(), "sun_altitude", rad2deg(descriptor->sun_dir.getH()));
			file.w_float(descriptor->m_identifier.c_str(), "sun_longitude", rad2deg(descriptor->sun_dir.getP()));
			file.w_float(descriptor->m_identifier.c_str(), "tree_amplitude_intensity", descriptor->trees_amplitude);
		}
		string_path fileName;
		FS.update_path(fileName, "$game_weathers$", name.c_str());
		xr_strcat(fileName, ".ltx");
		file.save_as(fileName);
	}
}

void RenderUIWeather()
{
	if (!Engine.External.EditorStates[static_cast<std::uint8_t>(EditorUI::Weather)])
		return;
	if (GActorInterface == nullptr || g_pGameLevel == nullptr || !g_pGameLevel->bReady)
		return;

	const char* title = ModifiedWeathers.empty() ? "Weather###Weather" : "Weather*###Weather";
	if (!ImGui::Begin(title, &Engine.External.EditorStates[static_cast<std::uint8_t>(EditorUI::Weather)]))
	{
		ImGui::End();
		return;
	}

	CEnvironment& environment = g_pGamePersistent->Environment();
	CEnvDescriptor* current = environment.Current[0];
	if (current == nullptr || environment.CurrentWeather == nullptr)
	{
		ImGui::TextDisabled("The current level has no editable weather descriptor.");
		ImGui::End();
		return;
	}
	static CWeatherEditorControls controls;

	u64 time = g_pGameLevel->GetEnvironmentGameTime() / 1000;
	ImGui::Text("Time: %02d:%02d:%02d", int(time / 3600 % 24), int(time / 60 % 60), int(time % 60));
	float timeFactor = g_pGameLevel->GetEnvironmentTimeFactor();
	if (ImGui::SliderFloat("Time factor", &timeFactor, 0.f, 1000.f))
		g_pGameLevel->SetEnvironmentTimeFactor(timeFactor);
	ImGui::SameLine();
	if (ImGui::Button("Default"))
		g_pGameLevel->SetEnvironmentTimeFactor(10.f);

	if (ImGui::BeginCombo("Weather cycle", environment.CurrentWeatherName.c_str()))
	{
		for (const auto& [name, descriptors] : environment.WeatherCycles)
		{
			if (ImGui::Selectable(name.c_str(), name == environment.CurrentWeatherName))
				environment.SetWeather(name, true);
		}
		ImGui::EndCombo();
	}

	if (ImGui::BeginCombo("Current section", current->m_identifier.c_str()))
	{
		for (const CEnvDescriptor* descriptor : *environment.CurrentWeather)
		{
			if (!ImGui::Selectable(descriptor->m_identifier.c_str(), descriptor->m_identifier == current->m_identifier))
				continue;
			environment.SetGameTime(descriptor->exec_time + 0.5f, timeFactor);
			u64 sectionTime = time / 86400 * 86400 * 1000;
			sectionTime += u64(descriptor->exec_time * 1000.f + 500.f);
			g_pGameLevel->SetEnvironmentGameTimeFactor(sectionTime, timeFactor);
			environment.SetWeather(environment.CurrentWeatherName, true);
		}
		ImGui::EndCombo();
	}

	static int gameTime[3] = {};
	if (ImGui::DragInt3("Game time", gameTime, 1.f, 0, 60))
		gameTime[0] = std::min(gameTime[0], 24);
	ImGui::SameLine();
	if (ImGui::Button("Apply"))
	{
		xr_string command = "set_game_time ";
		command += command.ToString(gameTime[0]);
		command += " ";
		command += command.ToString(gameTime[1]);
		command += " ";
		command += command.ToString(gameTime[2]);
		g_pEventManager->Event.Defer("KERNEL:console", size_t(xr_strdup(command.c_str())));
	}
	ImGui::SameLine();
	if (ImGui::Button("Sync"))
	{
		gameTime[0] = int(time / 3600 % 24);
		gameTime[1] = int(time / 60 % 60);
		gameTime[2] = int(time % 60);
	}

	ImGui::Separator();
	if (controls.DrawDescriptor(environment, *current))
		ModifiedWeathers.insert(environment.CurrentWeatherName);

	if (ImGui::Button("Save", ImVec2(100.f, 50.f)))
	{
		for (const shared_str& name : ModifiedWeathers)
		{
			const auto cycle = environment.WeatherCycles.find(name);
			if (cycle != environment.WeatherCycles.end())
				SaveWeather(name, cycle->second);
		}
		ModifiedWeathers.clear();
	}
	ImGui::BeginDisabled(ModifiedWeathers.empty());
	ImGui::SameLine();
	if (ImGui::Button("Reset", ImVec2(100.f, 50.f)))
	{
		const shared_str currentCycle = environment.CurrentWeatherName;
		environment.WeatherCycles.clear();
		environment.load();
		environment.SetWeather(currentCycle, true);
		controls.Reset();
		ModifiedWeathers.clear();
	}
	ImGui::EndDisabled();
	ImGui::End();
}
