#include "../xrEngine/stdafx.h"
#include "../xrEngine/Environment.h"
#include "../xrEngine/IGame_Persistent.h"
#include "../xrEngine/IGame_Level.h"
#include "../xrEngine/thunderbolt.h"
#include "../xrEngine/xr_efflensflare.h"
#include <imgui.h>
#include <luabind/luabind.hpp>
#include "../xrEngine/IGame_Actor.h"

Fvector convert(const Fvector& v)
{
	Fvector result;
	result.set(v.z, v.y, v.x);
	return result;
}

Fvector4 convert(const Fvector4& v)
{
	Fvector4 result;
	result.set(v.z, v.y, v.x, v.w);
	return result;
}

bool enumCycle(void* data, int idx, const char** item)
{
	xr_vector<shared_str>* cycles = (xr_vector<shared_str>*)data;
	*item = (*cycles)[idx].c_str();
	return true;
}

bool enumWeather(void* data, int idx, const char** item)
{
	xr_vector<CEnvDescriptor*>* envs = (xr_vector<CEnvDescriptor*>*)data;
	*item = (*envs)[idx]->m_identifier.c_str();
	return true;
}

bool enumShared(void* data, int idx, const char** item)
{
	shared_str* vec = (shared_str*)data;
	*item = vec[idx].c_str();
	return true;
}

const char* empty = "";
bool enumIniWithEmpty(void* data, int idx, const char** item)
{
	if (idx == 0)
		*item = empty;
	else {
		CInifile* ini = (CInifile*)data;
		*item = ini->sections()[idx - 1].Name.c_str();
	}
	return true;
}

bool enumIni(void* data, int idx, const char** item)
{
	CInifile* ini = (CInifile*)data;
	*item = ini->sections()[idx].Name.c_str();
	return true;
}

#if 0
bool getScriptWeather()
{
	luabind::object benchmark = ai().script_engine().name_space("benchmark");
	return luabind::type(benchmark["weather"]) == LUA_TBOOLEAN ? !luabind::object_cast<bool>(benchmark["weather"]) : true;
}

void setScriptWeather(bool b)
{
	luabind::object benchmark = ai().script_engine().name_space("benchmark");
	benchmark["weather"] = !b;
}
#endif

xr_set<shared_str> modifiedWeathers;

void saveWeather(shared_str name, const xr_vector<CEnvDescriptor*>& env)
{
	CInifile f(nullptr, false, false, false);
	for (auto el : env) {
		if (el->env_ambient) {
			f.w_string(el->m_identifier.c_str(), "ambient", el->env_ambient->name().c_str());
		}

		f.w_fvector3(el->m_identifier.c_str(), "ambient_color", el->ambient);
		f.w_fvector4(el->m_identifier.c_str(), "clouds_color", el->clouds_color);
		f.w_string(el->m_identifier.c_str(), "clouds_texture", el->clouds_texture_name.c_str());
		f.w_float(el->m_identifier.c_str(), "far_plane", el->far_plane);
		f.w_float(el->m_identifier.c_str(), "fog_distance", el->fog_distance);
		f.w_float(el->m_identifier.c_str(), "fog_density", el->fog_density);
		f.w_fvector3(el->m_identifier.c_str(), "fog_color", el->fog_color);
		f.w_fvector3(el->m_identifier.c_str(), "rain_color", el->rain_color);
		f.w_string(el->m_identifier.c_str(), "rain_type", el->rain_type.c_str());
		f.w_float(el->m_identifier.c_str(), "rain_density", el->rain_density);
		f.w_float(el->m_identifier.c_str(), "rain_angle", el->rain_angle);
		f.w_float(el->m_identifier.c_str(), "rain_length", el->rain_length);
		f.w_float(el->m_identifier.c_str(), "rain_width", el->rain_width);
		f.w_float(el->m_identifier.c_str(), "rain_speed_min", el->rain_speed_min);
		f.w_float(el->m_identifier.c_str(), "rain_speed_max", el->rain_speed_max);
		f.w_float(el->m_identifier.c_str(), "rain_angle_rotation", el->rain_angle_rotation);
		f.w_fvector3(el->m_identifier.c_str(), "sky_color", el->sky_color);
		f.w_float(el->m_identifier.c_str(), "sky_rotation", rad2deg(el->sky_rotation));
		f.w_string(el->m_identifier.c_str(), "sky_texture", el->sky_texture_name.c_str());
		f.w_fvector3(el->m_identifier.c_str(), "sun_color", el->sun_color);
		f.w_float(el->m_identifier.c_str(), "sun_shafts_intensity", el->m_fSunShaftsIntensity);
		f.w_string(el->m_identifier.c_str(), "sun", el->lens_flare_id.c_str());
		f.w_string(el->m_identifier.c_str(), "thunderbolt_collection", el->tb_id.c_str());
		f.w_float(el->m_identifier.c_str(), "thunderbolt_duration", el->bolt_duration);
		f.w_float(el->m_identifier.c_str(), "thunderbolt_period", el->bolt_period);
		f.w_float(el->m_identifier.c_str(), "water_intensity", el->m_fWaterIntensity);
		f.w_float(el->m_identifier.c_str(), "ambient_scale", el->m_fAmbientScale);
		f.w_float(el->m_identifier.c_str(), "wind_direction", rad2deg(el->wind_direction));
		f.w_float(el->m_identifier.c_str(), "wind_velocity", el->wind_velocity);
		f.w_float(el->m_identifier.c_str(), "wind_intensity", el->wind_intensity);
		f.w_float(el->m_identifier.c_str(), "wind_debris", el->wind_debris);
		f.w_float(el->m_identifier.c_str(), "wind_gusts", el->WindGusts);
		f.w_float(el->m_identifier.c_str(), "wind_tree_sway", el->WindTreeSway);
		f.w_float(el->m_identifier.c_str(), "wind_leaves", el->WindLeaves);
		f.w_float(el->m_identifier.c_str(), "wind_dust", el->WindDust);
		f.w_float(el->m_identifier.c_str(), "wind_dust_opacity", el->WindDustOpacity);
		f.w_fvector4(el->m_identifier.c_str(), "hemisphere_color", el->hemi_color);
		f.w_float(el->m_identifier.c_str(), "sun_altitude", rad2deg(el->sun_dir.getH()));
		f.w_float(el->m_identifier.c_str(), "sun_longitude", rad2deg(el->sun_dir.getP()));
		f.w_float(el->m_identifier.c_str(), "tree_amplitude_intensity", el->trees_amplitude);
	}
	string_path fileName;
	FS.update_path(fileName, "$game_weathers$", name.c_str());
	xr_strconcat(fileName, fileName, ".ltx");
	f.save_as(fileName);
}

void nextTexture(char* tex, int texSize, int offset)
{
	string_path dir, fn;
	_splitpath(tex, nullptr, dir, fn, nullptr);
	xr_strconcat(fn, fn, ".dds");
	xr_vector<char*>* files = FS.file_list_open(_game_textures_, dir, FS_ListFiles);
	if (!files)
		return;
	size_t index = 0;
	for (size_t i = 0; i != files->size(); i++)
		if (strcmp((*files)[i], fn) == 0) {
			index = i;
			break;
		}
	size_t newIndex = index;
	while (true) {
		newIndex = (newIndex + offset + files->size()) % files->size();
		if (strstr((*files)[newIndex], "#small") == nullptr && strstr((*files)[newIndex], ".thm") == nullptr)
			break;
	}
	string_path newFn;
	_splitpath((*files)[newIndex], nullptr, nullptr, newFn, nullptr);
	string256 temp;
	xr_strconcat(temp, dir, newFn);
	tex = xr_strdup(temp);
	FS.file_list_close(files);
}

bool ImGui_ListBox(const char* label, int* current_item, bool(*items_getter)(void*, int, const char**), void* data,
	int items_count, const ImVec2& size_arg = ImVec2(0, 0));

////////////////////////////////////////////////////////////////////////////////////////////////////
// from https://www.strchr.com/natural_sorting
////////////////////////////////////////////////////////////////////////////////////////////////////

int count_digits(const char* s)
{
	const char* p = s;
	while (isdigit(*p))
		p++;
	return (int)(p - s);
}

int compare_naturally(const void* a_ptr, const void* b_ptr)
{
	const char* a = (const char*)a_ptr;
	const char* b = (const char*)b_ptr;

	for (;;) {
		if (isdigit(*a) && isdigit(*b)) {
			int a_count = count_digits(a);
			int diff = a_count - count_digits(b);
			if (diff)
				return diff;
			diff = memcmp(a, b, a_count);
			if (diff)
				return diff;
			a += a_count;
			b += a_count;
		}
		if (*a != *b)
			return *a - *b;
		if (*a == '\0')
			return 0;
		a++, b++;
	}
}

////////////////////////////////////////////////////////////////////////////////////////////////////
struct FileNode {
	std::map<xr_string, FileNode> children;
	bool isFile = false;
};
void AddPathToTree(FileNode& root, const xr_path& path) {
	auto* node = &root;
	for (const xr_path& part : path) {
		node = &node->children[part.xstring()];
	}
	node->isFile = true;
}

void DrawFileTree(FileNode& node, bool&changed, const xr_string& label, shared_str& selectedPath, const shared_str& currentPath = "") {
	string_path fullPath;// = currentPath + "\\" + label;
	sprintf(fullPath, "%s\\%s", currentPath.c_str(), label.c_str());

	if (node.isFile) {
		if (ImGui::Selectable(label.c_str(), selectedPath == fullPath, ImGuiSelectableFlags_DontClosePopups)) {
			selectedPath = fullPath;

			//if (selectedPath.size()>0 && selectedPath[0] == '\\')
			if (selectedPath.size()>0 && selectedPath.c_str()[0] == '\\') {
				selectedPath = selectedPath.c_str() + 1;
			}

			changed = true;
		}
	}
	else {
		ImGuiTreeNodeFlags flags = ImGuiTreeNodeFlags_OpenOnArrow;
		bool open = ImGui::TreeNodeEx(label.c_str(), flags);
		if (open) {
			for (auto& [name, child] : node.children) {
				DrawFileTree(child, changed, name, selectedPath, fullPath);
			}
			ImGui::TreePop();
		}
	}
}


bool editTexture(const char* label, shared_str& texName)
{
	static FileNode root;
	static bool initialized = false;

	char tex[100];
	strncpy(tex, texName.c_str(), 100);
	bool changed = false;
	static shared_str prevValue;
	ImGui::PushID(label);
	if (ImGui::InputText("", tex, 100)) {
		texName = tex;
		changed = true;
	}
	ImGui::SameLine();
	if (ImGui::Button("...")) {
		ImGui::OpenPopup("Choose texture");
		prevValue = texName;
	}
	ImGui::SameLine();
	ImGui::Text(label);
	ImGui::SetNextWindowSize(ImVec2(250, 400), ImGuiCond_FirstUseEver);
	if (ImGui::BeginPopupModal("Choose texture", nullptr, 0)) {

		if (!initialized) {

			xr_vector<char*>* files = FS.file_list_open(_game_textures_, FS_ListFiles);
			xr_vector<xr_string> filtered;

			if (files)
			{
				filtered.resize(files->size());
				auto e = std::copy_if(files->begin(), files->end(), filtered.begin(),
					[](auto x) { return strstr(x, "#small") == nullptr && strstr(x, ".dds") != nullptr; });
				filtered.resize(e - filtered.begin());
				std::sort(filtered.begin(), filtered.end(),
					[](auto a, auto b) { return compare_naturally(a.c_str(), b.c_str()) < 0; });
			}
			for (const auto& file : filtered) {
				AddPathToTree(root, xr_path(file));
			}
			initialized = true;
		}

		if (ImGui::BeginChild("##files", { -1,ImGui::GetContentRegionAvail().y - 55 }))
		{
			for (auto& [name, child] : root.children) {
				DrawFileTree(child, changed, name, texName);
			}
			ImGui::EndChild();
		}
		ImGui::Separator();
		ImGui::Text("Selected: %s", texName.c_str());
		if (ImGui::Button("OK", ImVec2(120, 0))) {
			ImGui::CloseCurrentPopup();
			//changed = true;
		}
		ImGui::SameLine();
		if (ImGui::Button("Cancel", ImVec2(120, 0))) {
			ImGui::CloseCurrentPopup();
			//string_path newFn;
			//_splitpath(prevValue.c_str(), nullptr, nullptr, newFn, nullptr);
			//xr_strconcat(tex, dir, newFn);
			texName = prevValue;
			changed = true;
		}
		ImGui::EndPopup();
	}
	ImGui::PopID();
	return changed;
}

static bool DrawWindAndDust(CEnvDescriptor& Weather)
{
	if (!ImGui::CollapsingHeader("Wind and dust", ImGuiTreeNodeFlags_DefaultOpen))
	{
		return false;
	}

	bool Changed = ImGui::SliderFloat("Wind speed", &Weather.wind_velocity, 0.0f, 40.0f, "%.1f m/s", ImGuiSliderFlags_AlwaysClamp);
	float Heading = rad2deg(Weather.wind_direction);
	if (ImGui::SliderFloat("Wind direction", &Heading, 0.0f, 360.0f, "%.0f deg", ImGuiSliderFlags_AlwaysClamp))
	{
		Weather.wind_direction = deg2rad(Heading);
		Changed = true;
	}

	Changed |= ImGui::SliderFloat("Wind intensity", &Weather.wind_intensity, 0.0f, 32.0f, "%.2fx", ImGuiSliderFlags_Logarithmic | ImGuiSliderFlags_AlwaysClamp);
	Changed |= ImGui::SliderFloat("Gusts", &Weather.WindGusts, 0.0f, CEnvDescriptor::MaxWindEffectScale, "%.2fx", ImGuiSliderFlags_AlwaysClamp);
	Changed |= ImGui::SliderFloat("Tree sway", &Weather.WindTreeSway, 0.0f, CEnvDescriptor::MaxWindEffectScale, "%.2fx", ImGuiSliderFlags_AlwaysClamp);
	Changed |= ImGui::SliderFloat("Tree sway amplitude", &Weather.trees_amplitude, 0.01f, 0.250f);
	Changed |= ImGui::SliderFloat("Wind debris", &Weather.wind_debris, 0.0f, 4.0f, "%.2fx", ImGuiSliderFlags_AlwaysClamp);
	Changed |= ImGui::SliderFloat("Leaves", &Weather.WindLeaves, 0.0f, CEnvDescriptor::MaxWindEffectScale, "%.2fx", ImGuiSliderFlags_AlwaysClamp);
	Changed |= ImGui::SliderFloat("Dust amount", &Weather.WindDust, 0.0f, CEnvDescriptor::MaxWindEffectScale, "%.2fx", ImGuiSliderFlags_AlwaysClamp);
	Changed |= ImGui::SliderFloat("Dust opacity", &Weather.WindDustOpacity, 0.0f, CEnvDescriptor::MaxWindEffectScale, "%.2fx", ImGuiSliderFlags_AlwaysClamp);
	return Changed;
}

void RenderUIWeather() {
	if (!Engine.External.EditorStates[static_cast<std::uint8_t>(EditorUI::Weather)]) {
		return;
	}

	if (GActorInterface == nullptr) {
		return;
	}

	if (g_pGameLevel == nullptr) {
		return;
	}

	if (!g_pGameLevel->bReady) {
		return;
	}

	ImGui::SetNextWindowSize(ImVec2(560.0f, 720.0f), ImGuiCond_FirstUseEver);
	if (!ImGui::Begin(modifiedWeathers.empty() ? "Weather###WeatherEditor" : "Weather*###WeatherEditor", &Engine.External.EditorStates[static_cast<std::uint8_t>(EditorUI::Weather)])) {
		ImGui::End();
		return;
	}

	CEnvironment& env = g_pGamePersistent->Environment();
	const static bool isReadSunConfig = EngineExternal()[EEngineExternalEnvironment::ReadSunConfig];
	static bool update_itudes = true;

	u64 time = g_pGameLevel->GetEnvironmentGameTime() / 1000;
	ImGui::Text("Time: %02d:%02d:%02d", int(time / (60 * 60) % 24), int(time / 60 % 60), int(time % 60));

	float tf = g_pGameLevel->GetEnvironmentTimeFactor();

	if (ImGui::SliderFloat("Time factor", &tf, 0.0f, 1000.0f)) {
		g_pGameLevel->SetEnvironmentTimeFactor(tf);
	}
	ImGui::SameLine();
	if (ImGui::Button("Default"))
	{
		g_pGameLevel->SetEnvironmentTimeFactor(10.f);
	}

	xr_vector<shared_str> cycles;
	int iCycle = -1;
	for (const auto& el : env.WeatherCycles)
	{
		cycles.push_back(el.first);
		if (el.first == env.CurrentWeatherName)
			iCycle = (int)cycles.size() - 1;
	}

	if (ImGui::Combo("Weather cycle", &iCycle, enumCycle, &cycles, (int)env.WeatherCycles.size())) {
		env.SetWeather(cycles[iCycle], true);
		update_itudes = true;
	}

	CEnvDescriptor* cur = env.Current[0];
	int sel = -1;
	for (int i = 0; i != env.CurrentWeather->size(); i++)
	{
		if (cur->m_identifier == env.CurrentWeather->at(i)->m_identifier)
			sel = i;
	}

	if (ImGui::Combo("Current section", &sel, enumWeather, env.CurrentWeather, (int)env.CurrentWeather->size()))
	{
		env.SetGameTime(env.CurrentWeather->at(sel)->exec_time + 0.5f, tf);
		time = time / (24 * 60 * 60) * 24 * 60 * 60 * 1000;
		time += u64(env.CurrentWeather->at(sel)->exec_time * 1000 + 0.5f);
		g_pGameLevel->SetEnvironmentGameTimeFactor(time, tf);
		env.SetWeather(cycles[iCycle], true);
		cur = env.Current[0];
		update_itudes = true;
	}

#if 0 //v 1
	static int tTime[3] = { -1,0,0 };
	static bool refreshTime = false;

	if (refreshTime)
	{
		tTime[0] = int(time / (60 * 60) % 24);
		tTime[1] = int(time / 60 % 60);
		tTime[2] = int(time % 60);
	}
	
	if (tTime[0] == -1)
	{
		refreshTime = true;
		ImGui::Text("...");
	}
	else
	{
		ImGui::BeginGroup();

		if (ImGui::DragInt3("Game time", tTime, 1.0, 0, 60))
		{
			if (tTime[0] > 24) tTime[0] = 24;
		}
		ImGui::SameLine();
		if (ImGui::Button("Apply")) 
		{
			xr_string cmd;
			cmd = "set_game_time ";
			cmd += cmd.ToString(tTime[0]);
			cmd += " ";
			cmd += cmd.ToString(tTime[1]);
			cmd += " ";
			cmd += cmd.ToString(tTime[2]);

			g_pEventManager->Event.Defer("KERNEL:console", size_t(xr_strdup(cmd.c_str())));
		}
		ImGui::EndGroup();

		refreshTime = !ImGui::IsItemHovered();
	}
#else //v 2
	static int tTime[3] = { 0,0,0 };

	if (ImGui::DragInt3("Game time", tTime, 1.0, 0, 60))
	{
		if (tTime[0] > 24) tTime[0] = 24;
	}
	ImGui::SameLine();
	if (ImGui::Button("Apply"))
	{
		xr_string cmd;
		cmd = "set_game_time ";
		cmd += cmd.ToString(tTime[0]);
		cmd += " ";
		cmd += cmd.ToString(tTime[1]);
		cmd += " ";
		cmd += cmd.ToString(tTime[2]);

		g_pEventManager->Event.Defer("KERNEL:console", size_t(xr_strdup(cmd.c_str())));
	}
	ImGui::SameLine();
	if (ImGui::Button("Sync"))
	{
		tTime[0] = int(time / (60 * 60) % 24);
		tTime[1] = int(time / 60 % 60);
		tTime[2] = int(time % 60);
	}

#endif

	bool changed = DrawWindAndDust(*cur);
	ImGui::Separator();
	sel = -1;

	for (int i = 0; i != env.m_ambients_sections.size(); i++)
	{
		if (cur->env_ambient && cur->env_ambient->name() == env.m_ambients_sections[i]) 
		{
			sel = i;
		}
	}

	if (ImGui::Combo("ambient", &sel, enumShared, env.m_ambients_sections.data(), (int)env.m_ambients_sections.size())) 
	{
		cur->env_ambient = env.AppendEnvAmb(env.m_ambients_sections[sel], env.m_ambients_config ? nullptr : pSettings);
		changed = true;
	}

	if (ImGui::ColorEdit4("ambient_color", (float*)&cur->ambient, ImGuiColorEditFlags_AlphaBar)) {
		changed = true;
	}
	if (ImGui::ColorEdit4("clouds_color", (float*)&cur->clouds_color, ImGuiColorEditFlags_AlphaBar)) {
		changed = true;
	}

	char buf[100];

	if (cur->clouds_texture_name && editTexture("clouds_texture", cur->clouds_texture_name)) {
		cur->on_device_create();
		changed = true;
	}

	if (ImGui::SliderFloat("far_plane", &cur->far_plane, 0.01f, 2000.0f)) {
		changed = true;
	}
	if (ImGui::SliderFloat("fog_distance", &cur->fog_distance, 0.0f, 2000.0f)) {
		changed = true;
	}
	if (ImGui::SliderFloat("fog_density", &cur->fog_density, 0.0f, 1.0f)) {
		changed = true;
	}
	if (ImGui::ColorEdit4("fog_color", (float*)&cur->fog_color, ImGuiColorEditFlags_AlphaBar)) {
		changed = true;
	}
	if (ImGui::ColorEdit4("hemisphere_color", (float*)&cur->hemi_color, ImGuiColorEditFlags_AlphaBar)) {
		changed = true;
	}

	static xr_vector<const char*> rain_types =
	{
		"default", 
		"drizzle",
		"dense", 
		"spherical" 
	};
	
	static int curr_idx = 0;

	if (ImGui::Combo("rain_type", &curr_idx, &rain_types[0], rain_types.size()))
	{
		if(env.CurrentEnv)
			env.CurrentEnv->rain_type = rain_types[curr_idx];
		cur->rain_type = rain_types[curr_idx];
	}
	else
	{
		auto it = std::find_if(rain_types.begin(), rain_types.end(), [cur](const char* type) { return xr_strcmp(cur->rain_type, type) == 0; });
		if (it != rain_types.end())
			curr_idx = it - rain_types.begin();
	}

	if (ImGui::SliderFloat("rain_density", &cur->rain_density, 0.0f, 5.0f)) {
		changed = true;
	}
	if (ImGui::ColorEdit3("rain_color", (float*)&cur->rain_color)) {
		changed = true;
	}

	if (ImGui::SliderFloat("rain_angle", &cur->rain_angle, -30.0f, 30.0f))
		changed = true;
	if (ImGui::SliderFloat("rain_length", &cur->rain_length, 0.0f, 10.0f))
		changed = true;
	if (ImGui::SliderFloat("rain_width", &cur->rain_width, 0.0f, 1.0f))
		changed = true;
	if (ImGui::SliderFloat("rain_speed_min", &cur->rain_speed_min, 20.0f, 50.0f))
		changed = true;
	if (ImGui::SliderFloat("rain_speed_max", &cur->rain_speed_max, 50.0f, 100.0f))
		changed = true;

	if (cur->rain_speed_min > cur->rain_speed_max) {
		std::swap(cur->rain_speed_min, cur->rain_speed_max);
	}

	if (ImGui::SliderFloat("rain_angle_rotation", &cur->rain_angle_rotation, 0.0f, 360.0f))
		changed = true;

	if (ImGui::ColorEdit4("sky_color", (float*)&cur->sky_color, ImGuiColorEditFlags_AlphaBar)) {
		changed = true;
	}

	if (ImGui::SliderFloat("sky_rotation", &cur->sky_rotation, -360.0f, 360.0f)) {
		changed = true;
	}

	if (cur->sky_texture_name && editTexture("sky_texture", cur->sky_texture_name))
	{
		cur->sky_texture_name = xr_string(cur->sky_texture_name.c_str(), 
			cur->sky_texture_name.size() - 4).c_str(); // .dds

		xr_strconcat(buf, cur->sky_texture_name.c_str(), "#small");
		cur->sky_texture_env_name = buf;
		cur->on_device_create();
		changed = true;
	}

	sel = -1;

	CInifile* sunsConfig = env.m_suns_config;
	if (!sunsConfig)
		sunsConfig = pSettings;
	for (int i = 0; i != env.m_flares_sections.size(); i++)
	{
		if (cur->lens_flare_id == env.m_flares_sections[i])
		{
			sel = i;
		}
	}

	if (ImGui::Combo("sun", &sel, enumShared, env.m_flares_sections.data(), (int)env.m_flares_sections.size()))
	{
		cur->lens_flare_id
			= env.eff_LensFlare->AppendDef(env, sunsConfig, env.m_flares_sections[sel].c_str());
		env.eff_LensFlare->Invalidate();
		changed = true;
	}

	if (ImGui::ColorEdit4("sun_color", (float*)&cur->sun_color, ImGuiColorEditFlags_AlphaBar)) 
	{
		changed = true;
	}
	static float editor_altitude = 0.f;
	static float editor_longitude = 0.f;

	ImGui::BeginDisabled(!isReadSunConfig);

	if (update_itudes)
	{
		update_itudes = false;
		cur->sun_dir.getHP(editor_longitude, editor_altitude);
	}

	if (ImGui::SliderFloat("sun_altitude", &editor_altitude, -360.0f, 360.0f)) {
		changed = true;
		cur->sun_dir.setHP(deg2rad(editor_longitude), deg2rad(editor_altitude));
	}
	ImGui::SameLine();
	if (ImGui::Button("update##sun_altitude"))
	{
		editor_altitude = cur->sun_dir.getP();
	}

	if (ImGui::SliderFloat("sun_longitude", &editor_longitude, -360.0f, 360.0f)) 
	{
		changed = true;
		cur->sun_dir.setHP(deg2rad(editor_longitude), deg2rad(editor_altitude));
	}
	ImGui::SameLine();
	if (ImGui::Button("update##sun_longitude"))
	{
		editor_longitude = cur->sun_dir.getH();
	}
	ImGui::EndDisabled();

	if (ImGui::SliderFloat("sun_shafts_intensity", &cur->m_fSunShaftsIntensity, 0.0f, 1.0f)) 
	{
		changed = true;
	}

	sel = -1;

	CInifile* thunderboltCollectionsConfig = env.m_thunderbolt_collections_config;
	if (!thunderboltCollectionsConfig)
		thunderboltCollectionsConfig = pSettings;

	for (int i = 0; i != env.m_thunderbolts_sections.size(); i++)
	{
		if (cur->tb_id == env.m_thunderbolts_sections[i])
		{
			sel = i;
		}
	}

	CInifile* thunderboltsConfig = env.m_thunderbolts_config;
	if (!thunderboltsConfig)
		thunderboltsConfig = pSettings;

	if (ImGui::Combo("thunderbolt_collection", &sel, enumShared, env.m_thunderbolts_sections.data(), (int)env.m_thunderbolts_sections.size()))
	{
		cur->tb_id = env.eff_Thunderbolt->AppendDef(env, thunderboltCollectionsConfig, thunderboltsConfig, env.m_thunderbolts_sections[sel].c_str());
		changed = true;
	}

	if (ImGui::SliderFloat("thunderbolt_duration", &cur->bolt_duration, 0.0f, 2.0f)) {
		changed = true;
	}
		
	if (ImGui::SliderFloat("thunderbolt_period", &cur->bolt_period, 0.0f, 10.0f)) {
		changed = true;
	}
	if (ImGui::SliderFloat("water_intensity", &cur->m_fWaterIntensity, 0.0f, 1.0f)) {
		changed = true;
	}
	if (ImGui::SliderFloat("ambient_scale", &cur->m_fAmbientScale, 0.0f, 4.0f)) {
		changed = true;
	}

	if (changed) {
		modifiedWeathers.insert(env.CurrentWeatherName);
	}

	if (ImGui::Button("Save", ImVec2(100,50)))
	{
		for (auto name : modifiedWeathers) {
			saveWeather(name, env.WeatherCycles[name]);
		}
		modifiedWeathers.clear();
	}
	ImGui::BeginDisabled(modifiedWeathers.empty());
	ImGui::SameLine();
	if (ImGui::Button("Reset", ImVec2(100, 50)))
	{
		env.WeatherCycles.clear();
		env.load();
		env.SetWeather(cycles[iCycle], true);

		modifiedWeathers.clear();
	}
	ImGui::EndDisabled();


	ImGui::End();
}
