#include <utility>
#include <imgui.h>

#include "../../../xrCore/xrCore.h"
#include "CompilersUI.h"
#include "../Common/cl_log.h"
#include "GameLevelsRegistry.h"
#include <timeapi.h>
#include <algorithm>

#include "xrLevel.h"

const char* texture_formats[] =
	{
		"RGBA (No compression)",
		"BC7 (DX11 Only)",
		"BC5 (Original)"
};

// Ex: 25, 200, 50, 255 -> 0.0980392, 0.784314, 0.196078, 1
#define RGBAColor(r, g, b, a) r / (float)255, g / (float)255, b / (float)255, a / (float)255
extern size_t GetHeapMemory();

bool ShowMainUI = true;
bool ShowLightPreview = false;

extern CompilersMode gCompilerMode;

static xrCriticalSection LightPreviewCS;
static xr_vector<Fvector> LightPreviewVertices;
static xr_vector<u32> LightPreviewIndices;
static Fvector LightPreviewCenter;
static float LightPreviewRadius = 1.f;
static u32 LightPreviewSceneGeneration = 0;
static xr_vector<u8> LightPreviewColors;
static u32 LightPreviewColorGeneration = 0;
static xr_vector<float> LightPreviewUv;
static xr_vector<u32> LightPreviewLayerId;
static xr_vector<LightPreviewMap> LightPreviewMaps;
static u32 LightPreviewMapGeneration = 0;
static u32 LightPreviewResetGeneration = 0;

struct LightPreviewLock
{
	LightPreviewLock()
	{
		LightPreviewCS.Enter();
	}

	~LightPreviewLock()
	{
		LightPreviewCS.Leave();
	}
};

static bool HasNewGeneration(u32 Current, u32 Known)
{
	return Current != 0 && Current != Known;
}

void PublishLightPreviewScene(const xr_vector<Fvector>& Vertices, const xr_vector<u32>& Indices, const Fvector& Center, float Radius)
{
	LightPreviewLock Lock;
	LightPreviewVertices = Vertices;
	LightPreviewIndices = Indices;
	LightPreviewCenter = Center;
	LightPreviewRadius = Radius > 1.f ? Radius : 1.f;
	LightPreviewSceneGeneration++;
}

bool TakeLightPreviewScene(u32 KnownGeneration, u32& Generation, xr_vector<Fvector>& Vertices, xr_vector<u32>& Indices, Fvector& Center, float& Radius)
{
	LightPreviewLock Lock;
	if (!HasNewGeneration(LightPreviewSceneGeneration, KnownGeneration))
	{
		return false;
	}

	Vertices = LightPreviewVertices;
	Indices = LightPreviewIndices;
	Center = LightPreviewCenter;
	Radius = LightPreviewRadius;
	Generation = LightPreviewSceneGeneration;
	return true;
}

void PublishLightPreviewColors(const xr_vector<u8>& CornerRgb)
{
	LightPreviewLock Lock;
	LightPreviewColors = CornerRgb;
	LightPreviewColorGeneration++;
}

bool TakeLightPreviewColors(u32 KnownGeneration, u32& Generation, xr_vector<u8>& CornerRgb)
{
	LightPreviewLock Lock;
	if (!HasNewGeneration(LightPreviewColorGeneration, KnownGeneration))
	{
		return false;
	}

	CornerRgb = LightPreviewColors;
	Generation = LightPreviewColorGeneration;
	return true;
}

void PublishLightPreviewMaps(const xr_vector<float>& Uv, const xr_vector<u32>& Layers, const xr_vector<LightPreviewMap>& Maps)
{
	LightPreviewLock Lock;
	LightPreviewUv = Uv;
	LightPreviewLayerId = Layers;
	LightPreviewMaps = Maps;
	LightPreviewMapGeneration++;
}

bool TakeLightPreviewMaps(u32 KnownGeneration, u32& Generation, xr_vector<float>& Uv, xr_vector<u32>& Layers, xr_vector<LightPreviewMap>& Maps)
{
	LightPreviewLock Lock;
	if (!HasNewGeneration(LightPreviewMapGeneration, KnownGeneration))
	{
		return false;
	}

	Uv = LightPreviewUv;
	Layers = LightPreviewLayerId;
	Maps = LightPreviewMaps;
	Generation = LightPreviewMapGeneration;
	return true;
}

void ResetLightPreview()
{
	LightPreviewLock Lock;
	LightPreviewVertices.clear();
	LightPreviewIndices.clear();
	LightPreviewCenter.set(0.f, 0.f, 0.f);
	LightPreviewRadius = 1.f;
	LightPreviewColors.clear();
	LightPreviewUv.clear();
	LightPreviewLayerId.clear();
	LightPreviewMaps.clear();
	LightPreviewResetGeneration++;
}

bool TakeLightPreviewReset(u32 KnownGeneration, u32& Generation)
{
	LightPreviewLock Lock;
	if (!HasNewGeneration(LightPreviewResetGeneration, KnownGeneration))
	{
		return false;
	}

	Generation = LightPreviewResetGeneration;
	return true;
}

void InitializeUIData()
{
	string_path LevelsDir = {};
	FS.update_path(LevelsDir, "$game_levels$", "");

	for (const xr_path& Dir : std::filesystem::directory_iterator{LevelsDir})
	{
		if (!std::filesystem::is_directory(Dir) || !xr_path::exists(Dir / xr_path("build.prj")))
		{
			continue;
		}

		auto& LevelInfo = gCompilerMode.Files.emplace_back();
		LevelInfo.Name = Dir.xfilename();
	}
}

int current_format = 0;
static bool autoScroll = true;
static bool hideLogSection = false;

void DrawCompilerConfig();
void DrawAIConfig();
void DrawDOConfig();
void DrawLCConfig();

void DrawDownUI()
{
	ImGui::Separator();

	ImGui::Checkbox("SwitchUI", &ShowMainUI);
	ImGui::SetItemTooltip("Switch between the settings and the build progress screens.");
	ImGui::SameLine();
	ImGui::Checkbox("Preview", &ShowLightPreview);
	ImGui::SetItemTooltip("Show the lighting preview of the level being built.");
	ImGui::SameLine();
	ImGui::Checkbox("auto-scroll", &autoScroll);
	ImGui::SetItemTooltip("Keep the progress table and the log scrolled to the latest entry.");
	ImGui::SameLine();
	ImGui::SameLine();
	ImGui::TextColored(ImVec4{0, 0.9, 0, 1}, "Memory: %u mb", GetHeapMemory() / 1024 / 1024);
}

bool LevelFileData::HasBuildFile(const char* File) const
{
	string_path Path;
	FS.update_path(Path, "$game_levels$", (Name + "\\" + File).c_str());
	return std::filesystem::exists(Path);
}

static bool CanSkipMissingDetails()
{
	if (!gCompilerMode.LC || !gCompilerMode.AI || !gCompilerMode.DO)
	{
		return false;
	}

	// Projects without an AI map cannot participate in a full AI map build.
	for (const LevelFileData& Level : gCompilerMode.Files)
	{
		if (!Level.Select && (!gCompilerMode.AI_BuildLevel || Level.HasBuildFile("build.aimap")))
		{
			return false;
		}
	}
	return true;
}

static xr_vector<const char*> GetRequiredBuildFiles()
{
	xr_vector<const char*> Files;
	auto Require = [&Files](const char* Name)
	{
		if (std::find(Files.begin(), Files.end(), Name) == Files.end())
		{
			Files.push_back(Name);
		}
	};

	if (gCompilerMode.LC)
	{
		Require("build.prj");
	}

	if (gCompilerMode.AI)
	{
		if (gCompilerMode.AI_BuildLevel)
		{
			Require("build.prj");
			Require("build.aimap");
		}
		else if (gCompilerMode.AI_Verify || gCompilerMode.AI_BuildSpawn)
		{
			Require("level.ai");
		}

		if (gCompilerMode.AI_BuildSpawn)
		{
			Require("level.spawn");
		}
	}

	if (gCompilerMode.DO)
	{
		Require("build.prj");
		if (!CanSkipMissingDetails())
		{
			Require("build.details");
		}

		if (!gCompilerMode.LC)
		{
			Require("build.lights");
		}
	}

	return Files;
}

static bool ValidateBuildFiles()
{
	const xr_vector<const char*> Required = GetRequiredBuildFiles();

	xr_string Report;
	for (const LevelFileData& Level : gCompilerMode.Files)
	{
		if (!Level.Select)
		{
			continue;
		}

		xr_string Missing;
		for (const char* File : Required)
		{
			if (Level.HasBuildFile(File))
			{
				continue;
			}

			if (!Missing.empty())
			{
				Missing += ", ";
			}
			Missing += File;
		}

		if (!Missing.empty())
		{
			Msg("! [%s] Missing build files: %s", Level.Name.c_str(), Missing.c_str());
			Report += Level.Name + ": " + Missing + "\n";
		}
	}

	if (Report.empty())
	{
		return true;
	}

	const xr_string Text = "Selected levels are missing files required by the enabled compilers:\n\n" + Report;
	SDL_ShowSimpleMessageBox(SDL_MESSAGEBOX_ERROR, "Missing build files", Platform::ANSI_TO_UTF8(Text).c_str(), nullptr);
	return false;
}

static bool PrepareSpawnLevels()
{
	if (!gCompilerMode.AI || !gCompilerMode.AI_BuildSpawn)
	{
		return true;
	}

	xr_vector<xr_string> Selected;
	for (const LevelFileData& Level : gCompilerMode.Files)
	{
		if (Level.Select)
		{
			Selected.push_back(Level.Name);
		}
	}

	const xr_vector<xr_string> Unregistered = GameLevelsRegistry::FindUnregistered(Selected);
	if (Unregistered.empty())
	{
		return true;
	}

	if (gCompilerMode.AI_AutoRegisterLevels)
	{
		if (GameLevelsRegistry::Register(Unregistered))
		{
			return true;
		}

		SDL_ShowSimpleMessageBox(SDL_MESSAGEBOX_ERROR, "Error!", "Not all levels were registered in game_levels.ltx. See log for details.", nullptr);
		return false;
	}

	xr_string Text = "These levels are not registered in game_levels.ltx:\n\n";
	for (const xr_string& Name : Unregistered)
	{
		Text += Name + "\n";
	}
	Text += "\nThe spawn builder skips them. Register them manually or enable \"Auto Register Levels\".";

	SDL_ShowSimpleMessageBox(SDL_MESSAGEBOX_WARNING, "Warning!", Platform::ANSI_TO_UTF8(Text).c_str(), nullptr);
	return false;
}

static const ImVec4 FrameOutlineColor = ImVec4(0.42f, 0.42f, 0.42f, 1.f);

static void DrawCompilerHeader(int Column, bool& Enabled, const char* Tooltip)
{
	ImGui::TableSetColumnIndex(Column);
	ImGui::PushID(Column);

	ImGui::PushStyleVar(ImGuiStyleVar_FramePadding, ImVec2(0, 0));
	ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize, 1.f);
	ImGui::PushStyleColor(ImGuiCol_Border, FrameOutlineColor);
	ImGui::PushStyleColor(ImGuiCol_FrameBg, ImVec4(0.22f, 0.22f, 0.24f, 1.f));
	ImGui::Checkbox("##Enabled", &Enabled);
	ImGui::PopStyleColor(2);
	ImGui::PopStyleVar(2);
	ImGui::SetItemTooltip("%s", Tooltip);

	ImGui::SameLine(0.f, ImGui::GetStyle().ItemInnerSpacing.x);
	ImGui::TableHeader(ImGui::TableGetColumnName(Column));
	if (ImGui::IsItemClicked())
	{
		Enabled = !Enabled;
	}
	ImGui::SetItemTooltip("%s", Tooltip);

	ImGui::PopID();
}

static void DrawLevelsTableHeader()
{
	ImGui::TableNextRow(ImGuiTableRowFlags_Headers);

	for (int Column = 0; Column < 2; ++Column)
	{
		ImGui::TableSetColumnIndex(Column);
		ImGui::TableHeader(ImGui::TableGetColumnName(Column));
	}

	DrawCompilerHeader(2, gCompilerMode.LC, "Lighting Compiler: compile game level (collision, lighting).");
	DrawCompilerHeader(3, gCompilerMode.AI, "AI Compiler: compile AI-map and spawn.");
	DrawCompilerHeader(4, gCompilerMode.DO, "Details Compiler: compile detail objects.");
}

void RenderMainUI()
{
	// Считаем выбранные уровни для счётчика в тулбаре.
	auto CountSelected = []() -> int
	{
		int n = 0;
		for (auto& [Name, Sel] : gCompilerMode.Files)
		{
			if (Sel)
			{
				++n;
			}
		}
		return n;
	};

	// Действия над списком уровней — используются и в кнопках, и в горячих клавишах.
	auto SelectAll = []()
	{
		for (auto& [Name, Sel] : gCompilerMode.Files)
		{
			Sel = true;
		}
	};

	auto SelectNone = []()
	{
		for (auto& [Name, Sel] : gCompilerMode.Files)
		{
			Sel = false;
		}
	};

	auto SelectInvert = []()
	{
		for (auto& [Name, Sel] : gCompilerMode.Files)
		{
			Sel = !Sel;
		}
	};

	int Size[2] = {};
	if (Size[0] != 1100 || Size[1] != 700)
	{
		SDL_SetWindowSize(g_AppInfo.Window, 1100, 700);
	}
	SDL_GetWindowSize(g_AppInfo.Window, &Size[0], &Size[1]);

	ImGui::SetNextWindowPos({0, 0});
	ImGui::SetNextWindowSize({(float)Size[0], (float)Size[1]});

	if (ShowLightPreview)
	{
		ImGui::SetNextWindowPos({0, 0});
		ImGui::SetNextWindowSize({(float)Size[0], (float)Size[1]});
		ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(8, 8));
		if (ImGui::Begin("LightPreview", nullptr, ImGuiWindowFlags_NoDecoration | ImGuiWindowFlags_NoMove | ImGuiWindowFlags_NoResize | ImGuiWindowFlags_NoSavedSettings | ImGuiWindowFlags_NoNavFocus))
		{
			const float Bar = ImGui::GetFrameHeightWithSpacing() + 6.f;
			DrawLightPreview((float)Size[0] - 16.f, (float)Size[1] - 16.f - Bar);
			DrawDownUI();
		}
		ImGui::End();
		ImGui::PopStyleVar();
		return;
	}

	if (!ShowMainUI)
	{
		RenderCompilerUI(Size[0], Size[1]);
		return;
	}

	if (ImGui::Begin("MainForm", nullptr, ImGuiWindowFlags_NoDecoration | ImGuiWindowFlags_NoMove | ImGuiWindowFlags_NoResize | ImGuiWindowFlags_NoSavedSettings | ImGuiWindowFlags_NoNavFocus))
	{
		ImVec2 ListBoxSize = {float(Size[0] - 20), float(Size[1] - 115)};
		if (ImGui::BeginTable("##Levels", 5, ImGuiTableFlags_SizingFixedFit | ImGuiTableFlags_Borders, ListBoxSize))
		{
			// >>> FIX: фиксируем ширину первой колонки.
			//     Без этого счётчик "N / M" внутри тулбара растягивал
			//     ячейку до всей ширины окна и выдавливал остальные колонки вправо.
			ImGui::TableSetupColumn("Levels", ImGuiTableColumnFlags_WidthFixed, 260.f);
			ImGui::TableSetupColumn("Settings");
			ImGui::TableSetupColumn("xrLC");
			ImGui::TableSetupColumn("xrAI");
			ImGui::TableSetupColumn("xrDO");

			DrawLevelsTableHeader();

			ImGui::TableNextRow();
			ImGui::TableNextColumn();

			// >>> SELECT-TOOLBAR
			{
				const float spacing = ImGui::GetStyle().ItemSpacing.x;

				if (ImGui::SmallButton("All"))
				{
					SelectAll();
				}
				if (ImGui::IsItemHovered())
				{
					ImGui::SetTooltip("Select all levels (Ctrl+A)");
				}

				ImGui::SameLine(0.f, spacing);
				if (ImGui::SmallButton("None"))
				{
					SelectNone();
				}
				if (ImGui::IsItemHovered())
				{
					ImGui::SetTooltip("Deselect all levels (Ctrl+D)");
				}

				ImGui::SameLine(0.f, spacing);
				if (ImGui::SmallButton("Invert"))
				{
					SelectInvert();
				}
				if (ImGui::IsItemHovered())
				{
					ImGui::SetTooltip("Invert selection (Ctrl+I)");
				}

				// Счётчик справа — теперь точно внутри 260px-колонки.
				{
					char counter[64];
					snprintf(counter, sizeof(counter), "%d / %d", CountSelected(), (int)gCompilerMode.Files.size());

					ImVec2 tsz = ImGui::CalcTextSize(counter);
					float avail = ImGui::GetContentRegionAvail().x;
					if (avail > tsz.x + 8.f)
					{
						ImGui::SameLine();
						ImGui::SetCursorPosX(ImGui::GetCursorPosX() + avail - tsz.x);
						ImGui::TextColored(ImVec4(0.66f, 0.66f, 0.66f, 1.f), "%s", counter);
					}
				}
			}
			// <<< SELECT-TOOLBAR

			// Тулбар отъел по высоте — уменьшаем таблицу ровно на его размер.
			const float toolbarH = ImGui::GetFrameHeightWithSpacing();

			ImVec2 ListBoxSize2 = {250, float(Size[1] - 155) - toolbarH};
			if (ImGui::BeginTable("##LevelsList", 2, ImGuiTableFlags_SizingFixedFit | ImGuiTableFlags_Borders | ImGuiTableFlags_ScrollY, ListBoxSize2))
			{
				ImGui::TableSetupColumn("Name", ImGuiTableColumnFlags_WidthFixed, 195);
				ImGui::TableSetupColumn("Prop");

				size_t Iter = 1;
				for (auto& [File, Selected] : gCompilerMode.Files)
				{
					ImGui::TableNextColumn();
					xr_string U8Str = Platform::ANSI_TO_UTF8(File);

					// Клик по имени — тоже переключает выбор.
					if (ImGui::Selectable(U8Str.c_str(), Selected))
					{
						Selected = !Selected;
					}

					ImGui::TableNextColumn();
					ImGui::Checkbox(("##check" + File).c_str(), &Selected);
					Iter++;

					if (Iter < gCompilerMode.Files.size())
					{
						ImGui::TableNextRow();
					}
				}
				ImGui::EndTable();
			}

			ImGui::TableNextColumn();
			DrawCompilerConfig();

			ImGui::TableNextColumn();
			DrawLCConfig();

			ImGui::TableNextColumn();
			DrawAIConfig();

			ImGui::TableNextColumn();
			DrawDOConfig();

			ImGui::EndTable();
		}

		// >>> HOTKEYS: Ctrl+A / Ctrl+D / Ctrl+I
		if (ImGui::IsWindowFocused(ImGuiFocusedFlags_RootAndChildWindows) && !ImGui::GetIO().WantTextInput)
		{
			const bool ctrl = ImGui::GetIO().KeyCtrl;

			if (ctrl && ImGui::IsKeyPressed(ImGuiKey_A, false))
			{
				SelectAll();
			}

			if (ctrl && ImGui::IsKeyPressed(ImGuiKey_D, false))
			{
				SelectNone();
			}

			if (ctrl && ImGui::IsKeyPressed(ImGuiKey_I, false))
			{
				SelectInvert();
			}
		}
		// <<< HOTKEYS
	}

	auto BSize = ImGui::GetContentRegionAvail();

	static bool AutoStart = strstr(Core.Params, "-cs_batch") != nullptr;
	const bool RunBatch = std::exchange(AutoStart, false);
	if (ImGui::Button("Run Compiler", {BSize.x, 50}) || RunBatch)
	{
		GetIterationData().clear();

		bool isReady = false;
		if (gCompilerMode.LC || gCompilerMode.DO)
		{
			isReady = true;
		}

		if (gCompilerMode.AI)
		{
			if (gCompilerMode.AI_BuildLevel)
			{
				isReady = true;
			}

			if (gCompilerMode.AI_BuildSpawn)
			{
				isReady = true;
			}
		}

		if (isReady)
		{
			// >>> FIX: убрано static — иначе второй запуск без выбранных
			//          уровней не показывал предупреждение.
			bool levelsEmpty = true;
			for (auto& FILE : gCompilerMode.Files)
			{
				if (FILE.Select)
				{
					levelsEmpty = false;
					Msg("Level For Building : %s", FILE.Name.c_str());
					break;
				}
			}

			extern void StartCompile();
			if (levelsEmpty)
			{
				SDL_ShowSimpleMessageBox(SDL_MESSAGEBOX_WARNING, "Warning!", "No levels selected.", nullptr);
			}
			else if (ValidateBuildFiles() && PrepareSpawnLevels())
			{
				ShowMainUI = false;
				ClearLogVector();
				StartCompile();
			}
		}
	}

	DrawDownUI();
	ImGui::End();
}

int item_current_lightmap = 2;
int item_current_cform = 0;
int item_current_geom = 0;
int item_current_jitter = 2;
int item_current_jitter_mu = 6;

// Index Add (changed list)
int max_resolution = 5;
const char* lightmap_resolution[] = {"1024", "2048", "4096", "8192", "16384"};

const char* cform_types[] = {
	magic_enum::enum_name<CFormVersions>(CFormVersions::Vanilla).data(),
	magic_enum::enum_name<CFormVersions>(CFormVersions::VanillaChunked).data()
};
constexpr int cform_types_num = sizeof(cform_types) / sizeof(cform_types[0]);

const char* geom_types[] = {
	magic_enum::enum_name<GeomVanillaType>(GeomVanillaType::Vanilla).data(),
	magic_enum::enum_name<GeomVanillaType>(GeomVanillaType::Chunked).data()
};
constexpr int geom_types_num = sizeof(geom_types) / sizeof(geom_types[0]);

// Jitters
const char* itemsJitter[] = {"1", "4", "9"};
const char* itemsJitterMU[] = {"0", "1", "2", "3", "4", "5", "6"};

static void SegmentButton(const char* Label, bool& Enabled, float Width, const char* Tooltip)
{
	const ImVec2 TextSize = ImGui::CalcTextSize(Label);
	const ImVec2 Size = {Width, ImGui::GetFrameHeight()};

	ImGui::PushID(Label);
	if (ImGui::InvisibleButton("##Segment", Size))
	{
		Enabled = !Enabled;
	}
	ImGui::PopID();
	ImGui::SetItemTooltip("%s", Tooltip);

	const bool Held = ImGui::IsItemActive();
	const bool Hovered = ImGui::IsItemHovered();
	const ImVec4 OnColor = Held ? ImVec4(0.16f, 0.40f, 0.21f, 1.f) : Hovered ? ImVec4(0.24f, 0.56f, 0.30f, 1.f) : ImVec4(0.20f, 0.48f, 0.25f, 1.f);
	const ImVec4 OffColor = Held ? ImVec4(0.22f, 0.22f, 0.23f, 1.f) : Hovered ? ImVec4(0.33f, 0.33f, 0.34f, 1.f) : ImVec4(0.27f, 0.27f, 0.28f, 1.f);

	const ImVec2 Min = ImGui::GetItemRectMin();
	const ImVec2 Max = ImGui::GetItemRectMax();
	ImDrawList* DrawList = ImGui::GetWindowDrawList();
	DrawList->AddRectFilled(Min, Max, ImGui::GetColorU32(Enabled ? OnColor : OffColor));
	DrawList->AddRect(Min, Max, ImGui::GetColorU32(ImVec4(0.6f, 0.6f, 0.6f, 1.f)));

	const ImVec2 TextPos = {Min.x + (Size.x - TextSize.x) * 0.5f, Min.y + (Size.y - TextSize.y) * 0.5f};
	DrawList->AddText(TextPos, ImGui::GetColorU32(Enabled ? ImGuiCol_Text : ImGuiCol_TextDisabled), Label);
}

struct SegmentItem
{
	const char* Label;
	bool* Value;
	const char* Tooltip;
};

static void DrawSegmentRow(const char* Title, std::initializer_list<SegmentItem> Items)
{
	ImGui::Dummy({0, 0});
	ImGui::TextUnformatted(Title);

	const float Padding = ImGui::GetStyle().FramePadding.x * 2.f;

	float TextWidth = 0.f;
	for (const SegmentItem& Item : Items)
	{
		TextWidth += ImGui::CalcTextSize(Item.Label).x + Padding;
	}

	const float RowWidth = ImGui::GetContentRegionAvail().x;
	const float Extra = (RowWidth - TextWidth) / Items.size();

	float UsedWidth = 0.f;
	size_t Index = 0;
	for (const SegmentItem& Item : Items)
	{
		const bool IsFirst = Index == 0;
		const bool IsLast = Index + 1 == Items.size();
		const float Width = IsLast ? RowWidth - UsedWidth : std::floor(ImGui::CalcTextSize(Item.Label).x + Padding + Extra);

		if (!IsFirst)
		{
			ImGui::SameLine(0.f, 0.f);
		}

		SegmentButton(Item.Label, *Item.Value, Width, Item.Tooltip);
		UsedWidth += Width;
		++Index;
	}
}

static void DrawBakeLayers()
{
	bool BakeStatic = !gCompilerMode.LC_SkipStaticMap;
	bool BakeSun = !gCompilerMode.LC_NoSun;
	bool BakeHemi = !gCompilerMode.LC_NoHemi;

	DrawSegmentRow("Lighting Pipeline:", {
		{"Static LMap", &BakeStatic, "Bake static lights into the lightmap color."},
		{"Sun", &BakeSun, "Bake sunlight."},
		{"Hemi", &BakeHemi, "Bake sky (hemi) lighting."},
	});

	gCompilerMode.LC_SkipStaticMap = !BakeStatic;
	gCompilerMode.LC_NoSun = !BakeSun;
	gCompilerMode.LC_NoHemi = !BakeHemi;
}

void DrawLCConfig()
{
	{
		ImGui::PushID("xrLC");
		ImGui::BeginDisabled(!gCompilerMode.LC);
		ImGui::Checkbox("No Smooth Group", &gCompilerMode.LC_NoSMG);
		ImGui::SetItemTooltip("Ignore smoothing groups set in the Level Editor.");

		ImGui::Checkbox("Tessellation", &gCompilerMode.LC_Tess);
		ImGui::SetItemTooltip("Tessellate vertex-lit faces for smoother lighting (Adaptive HT).");

		ImGui::Checkbox("Skip Invalid Faces", &gCompilerMode.LC_SkipInvalidFaces);
		ImGui::SetItemTooltip("Report invalid faces in the log instead of aborting the build.");

		ImGui::Checkbox("Skip Welding", &gCompilerMode.LC_skipWeld);
		ImGui::SetItemTooltip("Skip welding adjacent vertices.");

		ImGui::Separator();

		DrawSegmentRow("OGF Optimize:", {
			{"Tangents", &gCompilerMode.LC_OGF_TANGENT, "Calculate tangents and binormals for normal mapping."},
			{"Progressive", &gCompilerMode.LC_OGF_PROGRESSIVE, "Build progressive meshes (sliding window LOD) for level visuals."},
			{"Stripify", &gCompilerMode.LC_OGF_STRIPTIFY, "Reorder vertices and indices for the GPU vertex cache."},
		});
		ImGui::Separator();

		ImGui::PushID("geom");
		ImGui::Text("Geom format:");
		ImGui::SetNextItemWidth(180);
		if (ImGui::Combo("##geom", &item_current_geom, geom_types, geom_types_num))
		{
			auto type = magic_enum::enum_cast<GeomVanillaType>(geom_types[item_current_geom]);
			VERIFY(type.has_value());
			gCompilerMode.LC_GeomType = type.value();
		}
		ImGui::SetItemTooltip("level.geom format. Vanilla: one block. Chunked: split into parts of the given size.");

		ImGui::BeginDisabled(gCompilerMode.LC_GeomType != GeomVanillaType::Chunked);
		ImGui::SetNextItemWidth(100);
		ImGui::InputInt("Chunk size (MB)", &gCompilerMode.LC_GeomChunkSize);
		ImGui::SetItemTooltip("Size of one level.geom part. Smaller geometry is saved as Vanilla.");
		gCompilerMode.LC_GeomChunkSize = std::max(gCompilerMode.LC_GeomChunkSize, 1);
		ImGui::EndDisabled();
		ImGui::PopID();

		ImGui::Separator();

		ImGui::PushID("CForm");
		ImGui::Text("CForm format:");
		ImGui::SetNextItemWidth(180);
		if (ImGui::Combo("##cform", &item_current_cform, cform_types, cform_types_num))
		{
			auto type = magic_enum::enum_cast<CFormVersions>(cform_types[item_current_cform]);
			VERIFY(type.has_value());
			gCompilerMode.LC_CformType = type.value();
		}
		ImGui::SetItemTooltip("level.cform format. Vanilla: one block. VanillaChunked: split into parts of the given size.");

		ImGui::BeginDisabled(gCompilerMode.LC_CformType != CFormVersions::VanillaChunked);
		ImGui::SetNextItemWidth(100);
		ImGui::InputInt("Chunk size (MB)", &gCompilerMode.LC_CFormChunkSize);
		ImGui::SetItemTooltip("Size of one level.cform part. Smaller collision is saved as Vanilla.");
		gCompilerMode.LC_CFormChunkSize = std::max(gCompilerMode.LC_CFormChunkSize, 1);
		ImGui::EndDisabled();
		ImGui::PopID();

		ImGui::Separator();

		ImGui::Spacing();
		ImGui::TextColored(ImVec4(1.0f, 0.8f, 0.0f, 1.0f), "Lightmaps");
		ImGui::Spacing();

		ImGui::Text("Border:");
		ImGui::SameLine(0, 20);
		ImGui::InputInt("##LM-Border", &gCompilerMode.LC_BORDER, 1, 1);
		ImGui::SetItemTooltip("Padding in texels around each lightmap island. Prevents seams from texture filtering.");

		ImGui::Text("Size:");
		ImGui::SameLine(0, 35);
		ImGui::SetNextItemWidth(135);
		if (ImGui::Combo("##lmaps", &item_current_lightmap, lightmap_resolution, max_resolution))
		{
			gCompilerMode.LC_sizeLmaps = atoi(lightmap_resolution[item_current_lightmap]);
		}
		ImGui::SetItemTooltip("Maximum size of one lightmap texture. Larger size gives fewer lightmaps.");

		ImGui::Text("Format:");
		ImGui::SameLine(0, 20);
		ImGui::SetNextItemWidth(135);
		if (ImGui::Combo("##Texture Format", &current_format, texture_formats, IM_ARRAYSIZE(texture_formats)))
		{
			gCompilerMode.LmapsFormat = static_cast<LCLightmapFormat>(current_format);
		}
		ImGui::SetItemTooltip("Lightmap texture compression.");

		ImGui::Checkbox("Fast LMaps", &gCompilerMode.LC_fast_way);
		ImGui::SetItemTooltip("Pack lightmaps with a fast row placer. Faster, but uses more lightmap space.");
		ImGui::Checkbox("SoC LMaps", &gCompilerMode.LC_legacyLM);
		ImGui::SetItemTooltip("Shadow of Chernobyl hemi lightmap layout: hemi in RGB, sun in alpha.");
		DrawBakeLayers();

		ImGui::EndDisabled();

		ImGui::PopID();
		// ImGui::EndChild();
	}
}

void DrawDOConfig()
{
	ImGui::PushID("xrDO");
	ImGui::BeginDisabled(!gCompilerMode.DO);
	ImGui::Checkbox("No Sun", &gCompilerMode.LC_NoSun);
	ImGui::SetItemTooltip("Disable sunlight calculation.");
	ImGui::EndDisabled();

	ImGui::PopID();
}

void DrawAIConfig()
{
	ImGui::BeginDisabled(!gCompilerMode.AI);

	ImGui::Checkbox("AI Compiler ai.level", &gCompilerMode.AI_BuildLevel);
	ImGui::SetItemTooltip("Build level.ai for the selected levels.");
	ImGui::BeginDisabled(!gCompilerMode.AI_BuildLevel);

	ImGui::Checkbox("Draft AI-Map", &gCompilerMode.AI_Draft);
	ImGui::SetItemTooltip("Skip level geometry loading and cover calculation. For quick tests.");
	ImGui::Checkbox("Pure Covers", &gCompilerMode.AI_PureCovers);
	ImGui::SetItemTooltip("Calculate covers for every node and smooth them, instead of only cover nodes.");
	ImGui::Checkbox("Verify", &gCompilerMode.AI_Verify);
	ImGui::SetItemTooltip("Check the built AI-map for errors.");
	ImGui::Checkbox("Verbose", &gCompilerMode.AI_Verbose);
	ImGui::SetItemTooltip("Print detailed verification messages.");

	ImGui::EndDisabled();
	ImGui::Separator();

	ImGui::Checkbox("AI Compiler all.spawn", &gCompilerMode.AI_BuildSpawn);
	ImGui::SetItemTooltip("Build the game spawn from the selected levels.");
	ImGui::BeginDisabled(!gCompilerMode.AI_BuildSpawn);

	ImGui::Checkbox("Auto Register Levels", &gCompilerMode.AI_AutoRegisterLevels);
	ImGui::SetItemTooltip("Register selected levels missing from game_levels.ltx \r\nin configs\\mod_game_levels_autoreg.ltx before building the spawn.");

	ImGui::Checkbox("No Separator Check", &gCompilerMode.AI_NoSeparatorCheck);
	ImGui::SetItemTooltip("Skip the space restrictor connectivity check.");

	ImGui::Checkbox("FreeMP Build", &gCompilerMode.AI_FreeMPBuild);
	ImGui::SetItemTooltip("Save alife.spawn into the actor level folder for FreeMP.");

	ImGui::BeginDisabled(gCompilerMode.AI_FreeMPBuild);
	ImGui::Text("Name all.spawn :");
	ImGui::InputText("#1", gCompilerMode.AI_spawn_name, sizeof(gCompilerMode.AI_spawn_name));
	ImGui::SetItemTooltip("Output spawn file name without extension. Empty: new.spawn.");
	ImGui::Text("Name level start:");
	ImGui::InputText("#2", gCompilerMode.AI_StartActor, sizeof(gCompilerMode.AI_StartActor));
	ImGui::SetItemTooltip("Level to move the actor to. Empty: the level the actor is placed on.");
	ImGui::EndDisabled();

	ImGui::EndDisabled();
	ImGui::EndDisabled();
}

extern bool SaveCForm;

enum class ELightBackend
{
	Embree,
	CUDA,
	Vulkan
};

namespace LightBackendIcons
{
	// CPU chip: body, die and pins on every side
	void DrawCpu(ImDrawList* List, ImVec2 C, float S, ImU32 Color)
	{
		const float H = S * 0.30f;
		const float T = std::max(1.5f, S * 0.05f);
		List->AddRect(ImVec2(C.x - H, C.y - H), ImVec2(C.x + H, C.y + H), Color, S * 0.06f, 0, T);
		List->AddRectFilled(ImVec2(C.x - H * 0.45f, C.y - H * 0.45f), ImVec2(C.x + H * 0.45f, C.y + H * 0.45f), Color, S * 0.03f);
		for (int Pin = -1; Pin <= 1; Pin++)
		{
			const float O = Pin * H * 0.55f;
			const float L = S * 0.13f;
			List->AddLine(ImVec2(C.x + O, C.y - H), ImVec2(C.x + O, C.y - H - L), Color, T);
			List->AddLine(ImVec2(C.x + O, C.y + H), ImVec2(C.x + O, C.y + H + L), Color, T);
			List->AddLine(ImVec2(C.x - H, C.y + O), ImVec2(C.x - H - L, C.y + O), Color, T);
			List->AddLine(ImVec2(C.x + H, C.y + O), ImVec2(C.x + H + L, C.y + O), Color, T);
		}
	}

	// Graphics card: board, two fans and the PCIe connector
	void DrawGpu(ImDrawList* List, ImVec2 C, float S, ImU32 Color)
	{
		const float W = S * 0.44f;
		const float H = S * 0.24f;
		const float T = std::max(1.5f, S * 0.05f);
		List->AddRect(ImVec2(C.x - W, C.y - H), ImVec2(C.x + W, C.y + H), Color, S * 0.05f, 0, T);
		List->AddRectFilled(ImVec2(C.x - W * 0.55f, C.y + H), ImVec2(C.x + W * 0.25f, C.y + H + S * 0.08f), Color);
		for (int Fan = -1; Fan <= 1; Fan += 2)
		{
			const ImVec2 FanCenter(C.x + Fan * W * 0.48f, C.y);
			const float R = H * 0.72f;
			List->AddCircle(FanCenter, R, Color, 20, T);
			for (int Blade = 0; Blade < 3; Blade++)
			{
				const float Angle = Blade * 2.0944f + 0.4f;
				List->AddLine(FanCenter, ImVec2(FanCenter.x + cosf(Angle) * R * 0.8f, FanCenter.y + sinf(Angle) * R * 0.8f), Color, T);
			}
		}
	}

	// Ray query: a ray hitting a triangle
	void DrawRay(ImDrawList* List, ImVec2 C, float S, ImU32 Color)
	{
		const float T = std::max(1.5f, S * 0.05f);
		const ImVec2 A(C.x + S * 0.05f, C.y - S * 0.38f);
		const ImVec2 B(C.x + S * 0.42f, C.y + S * 0.30f);
		const ImVec2 D(C.x - S * 0.22f, C.y + S * 0.34f);
		List->AddTriangle(A, B, D, Color, T);

		const ImVec2 Hit(C.x + S * 0.08f, C.y + S * 0.08f);
		const ImVec2 Origin(C.x - S * 0.44f, C.y - S * 0.30f);
		List->AddLine(Origin, Hit, Color, T);
		List->AddCircleFilled(Hit, S * 0.07f, Color, 12);
		List->AddCircleFilled(Origin, S * 0.05f, Color, 12);
	}
}

// One tile per ray tracing backend; backends missing from this build are shown disabled
static void DrawLightBackendSwitcher()
{
	struct BackendTile
	{
		ELightBackend Backend;
		const char* Label;
		const char* Tooltip;
		bool Available;
		void (*DrawIcon)(ImDrawList*, ImVec2, float, ImU32);
	};

#ifdef LCCUDA_BUILD
	extern bool IsCudaAvailable();
	const bool HasCuda = IsCudaAvailable();
	const char* CudaTooltip = HasCuda ? "Trace light rays on the GPU with Nvidia CUDA + OptiX." : "No NVIDIA driver found.";
#else
	constexpr bool HasCuda = false;
	const char* CudaTooltip = "Not built: enable IXRAY_UTILS_OPTIX.";
#endif
#ifdef LCVULKAN_BUILD
	constexpr bool HasVulkan = true;
#else
	constexpr bool HasVulkan = false;
#endif

	const BackendTile Tiles[] =
	{
		{ ELightBackend::Embree, "Embree", "Trace light rays on the CPU with Intel Embree.", true, &LightBackendIcons::DrawCpu },
		{ ELightBackend::CUDA, "CUDA", CudaTooltip, HasCuda, &LightBackendIcons::DrawGpu },
		{ ELightBackend::Vulkan, "Vulkan", HasVulkan ? "Trace light rays on any GPU with VK_KHR_ray_query (NVIDIA RTX, AMD RDNA2+, Intel Arc)." : "Not built: enable IXRAY_UTILS_VULKAN.", HasVulkan, &LightBackendIcons::DrawRay },
	};

	ELightBackend Current = ELightBackend::Embree;
	if (HasCuda && gCompilerMode.CUDA)
	{
		Current = ELightBackend::CUDA;
	}
	else if (HasVulkan && gCompilerMode.Vulkan)
	{
		Current = ELightBackend::Vulkan;
	}

	const ImGuiStyle& Style = ImGui::GetStyle();
	const float TileCount = (float)std::size(Tiles);
	const float TileWidth = std::max(48.0f, (ImGui::GetContentRegionAvail().x - Style.ItemSpacing.x * (TileCount - 1)) / TileCount);
	const float TileHeight = 34.0f + ImGui::GetTextLineHeight() + Style.FramePadding.y * 3;
	const float IconSize = 30.0f;

	ImDrawList* List = ImGui::GetWindowDrawList();
	for (const BackendTile& Tile : Tiles)
	{
		if (&Tile != Tiles)
		{
			ImGui::SameLine();
		}

		ImGui::PushID(Tile.Label);
		ImGui::BeginDisabled(!Tile.Available);

		const bool Selected = Tile.Backend == Current;
		const ImVec2 Min = ImGui::GetCursorScreenPos();
		const ImVec2 Max(Min.x + TileWidth, Min.y + TileHeight);

		if (ImGui::InvisibleButton("##Backend", ImVec2(TileWidth, TileHeight)))
		{
			Current = Tile.Backend;
		}
		const bool Hovered = ImGui::IsItemHovered();

		ImU32 Background = ImGui::GetColorU32(Selected ? ImGuiCol_ButtonActive : Hovered ? ImGuiCol_ButtonHovered : ImGuiCol_FrameBg);
		ImU32 Foreground = ImGui::GetColorU32(Selected ? ImGuiCol_Text : ImGuiCol_TextDisabled);
		if (!Tile.Available)
		{
			Background = ImGui::GetColorU32(ImGuiCol_FrameBg, 0.5f);
			Foreground = ImGui::GetColorU32(ImGuiCol_TextDisabled, 0.5f);
		}

		List->AddRectFilled(Min, Max, Background, Style.FrameRounding + 2.0f);
		if (Selected)
		{
			List->AddRect(Min, Max, ImGui::GetColorU32(ImGuiCol_CheckMark), Style.FrameRounding + 2.0f, 0, 2.0f);
		}

		const ImVec2 IconCenter(Min.x + TileWidth * 0.5f, Min.y + Style.FramePadding.y + IconSize * 0.5f + 2.0f);
		Tile.DrawIcon(List, IconCenter, IconSize, Foreground);

		const ImVec2 LabelSize = ImGui::CalcTextSize(Tile.Label);
		List->AddText(ImVec2(Min.x + (TileWidth - LabelSize.x) * 0.5f, Max.y - LabelSize.y - Style.FramePadding.y), Foreground, Tile.Label);

		ImGui::EndDisabled();
		ImGui::SetItemTooltip("%s", Tile.Tooltip);
		ImGui::PopID();
	}

	gCompilerMode.Embree = Current == ELightBackend::Embree;
	gCompilerMode.CUDA = Current == ELightBackend::CUDA;
	gCompilerMode.Vulkan = Current == ELightBackend::Vulkan;
}

void DrawCompilerConfig()
{
	DrawLightBackendSwitcher();
	ImGui::Separator();


	ImGui::BeginDisabled(!gCompilerMode.Embree);
	ImGui::Checkbox("Embree Compacted", &gCompilerMode.EmbreeBVHCompact);
	ImGui::SetItemTooltip("Build a compact BVH. Uses less memory, slows down BVH traversal.");
	ImGui::Checkbox("Embree Robust", &gCompilerMode.EmbreeBVHRobust);
	ImGui::SetItemTooltip("Build a robust BVH. Fewer missed rays on thin geometry, slows down BVH traversal.");
	ImGui::Checkbox("Embree Instaces MU", &gCompilerMode.EmbreeInstaces);
	ImGui::SetItemTooltip("Add MU models as instances instead of copying their faces. Uses less memory, slows down BVH traversal.");
	ImGui::Checkbox("Embree RayPack8", &gCompilerMode.EmbreeRays8);
	ImGui::SetItemTooltip("AVX2 Batch Ray Tracing. Speeds up BVH traversal by approximately a factor of 2.");

	ImGui::EndDisabled();

	ImGui::Separator();

	ImGui::Checkbox("Clear Temporary Files", &gCompilerMode.ClearTemp);
	ImGui::SetItemTooltip("Not used by the compilers yet.");
	ImGui::Checkbox("Save CForm to obj", &SaveCForm);
	ImGui::SetItemTooltip("Not used: the CForm optimizer that writes cform_source.obj is disabled.");

	ImGui::Separator();
	ImGui::Text("Threads Max");
	ImGui::SetItemTooltip("Maximum number of threads.");

	if (ImGui::InputInt("##Threads Max", &gCompilerMode.ThreadsPerWork))
	{
		gCompilerMode.ThreadsPerWork = std::min((u32)gCompilerMode.ThreadsPerWork, CPU::ID().n_threads);
	}
	ImGui::SetItemTooltip("Maximum number of threads.");

	ImGui::Separator();
	ImGui::Checkbox("Overload Prebuild", &gCompilerMode.IsOverloadedSettings);
	ImGui::SetItemTooltip("Overrides the settings specified in the Level Editor.");

	ImGui::BeginDisabled(!gCompilerMode.IsOverloadedSettings);

	ImGui::SetNextItemWidth(100);
	ImGui::Combo("JitterMU", &item_current_jitter_mu, itemsJitterMU, 7);
	ImGui::SetItemTooltip("Jitter samples for MU model vertex lighting. Higher is smoother and slower.");

	ImGui::SetNextItemWidth(100);
	ImGui::Combo("Jitter", &item_current_jitter, itemsJitter, 3);
	ImGui::SetItemTooltip("Samples per lightmap texel. Higher gives smoother shadows and slower builds.");

	ImGui::SetNextItemWidth(100);
	ImGui::InputFloat("Pixels", &gCompilerMode.LC_Pixels);
	ImGui::SetItemTooltip("Pixels per meter of the lightmap.");

	ImGui::SetNextItemWidth(100);
	ImGui::InputFloat("Welding Distance", &gCompilerMode.WeldDistance);
	ImGui::SetItemTooltip("Vertices welding distance.");

	gCompilerMode.LC_JSample = atoi(itemsJitter[item_current_jitter]);
	gCompilerMode.LC_JSampleMU = atoi(itemsJitterMU[item_current_jitter_mu]);

	ImGui::EndDisabled();
}

void getStatusInfo(IterationStatus status, xr_string& text, ImVec4& textCol, char& icon)
{
	switch (status)
	{
		case Complete:
			text = "Complete";
			textCol = {0.42f, 0.85f, 0.5f, 1.f};
			icon = 'C';
			break;
		case InProgress:
			text = "In Progress";
			textCol = {0.97f, 0.85f, 0.38f, 1.f};
			icon = 'B';
			break;
		case Pending:
			text = "Pending";
			textCol = {0.65f, 0.65f, 0.65f, 0.85f};
			icon = 'A';
			break;
		case Skip:
			text = "Skip";
			textCol = {0.55f, 0.55f, 0.55f, 0.6f};
			icon = 'D';
			break;
		default:
			text = "";
			textCol = {1, 1, 1, 1};
			icon = 'A';
			break;
	}
}

// =========================================================================
// >>> PRETTY: палитра лога + контекстные правила
// =========================================================================
const ImVec4 getLogColor(char* text)
{
	if (text == nullptr || xr_strlen(text) == 0)
	{
		return ImVec4(RGBAColor(230, 230, 230, 255));
	}

	xr_string TextEx = text;
	TextEx = TextEx.RemoveWhitespaces();
	size_t Pos = TextEx.find('|');

	while (Pos != xr_string::npos)
	{
		TextEx.erase(Pos, 1);
		Pos = TextEx.find('|');
	}

	if (TextEx.empty())
	{
		return ImVec4(RGBAColor(230, 230, 230, 255));
	}

	char Word = TextEx[0];

	switch (Word)
	{
		case '~':
			return ImVec4(RGBAColor(248, 248, 49, 255));
		case '!':
			return ImVec4(RGBAColor(235, 100, 100, 255));
		case '@':
			return ImVec4(RGBAColor(160, 160, 255, 255));
		case '#':
			return ImVec4(RGBAColor(0, 222, 205, 235));
		case '%':
			return ImVec4(RGBAColor(202, 85, 219, 235));
		case '$':
			return ImVec4(RGBAColor(172, 172, 255, 255));
		case '*':
			return ImVec4(RGBAColor(248, 216, 96, 255));
		case '^':
			return ImVec4(RGBAColor(100, 246, 121, 255));
		case '&':
			return ImVec4(RGBAColor(255, 255, 0, 255));
		case '-':
			return ImVec4(RGBAColor(120, 220, 120, 255));
		case '+':
			return ImVec4(RGBAColor(84, 255, 255, 255));
		case '=':
			return ImVec4(RGBAColor(205, 205, 105, 255));
		case '/':
			return ImVec4(RGBAColor(146, 146, 252, 255));
	}

	// Контекстная подсветка для строк без спец-префикса
	if (TextEx.find("New phase started") != xr_string::npos)
	{
		return ImVec4(RGBAColor(122, 168, 232, 255));
	}

	if (TextEx.find("Compilation is Ended") != xr_string::npos)
	{
		return ImVec4(RGBAColor(100, 246, 121, 255));
	}

	if (TextEx.find("Validate errors") != xr_string::npos)
	{
		return ImVec4(RGBAColor(248, 216, 96, 255));
	}

	return ImVec4(RGBAColor(230, 230, 230, 255));
}
// <<< PRETTY
// =========================================================================

void DrawGpuGraph(const float* values, int count, float maxValue = 100.0f)
{
	if (count == 0)
	{
		return;
	}

	ImVec2 size = ImVec2(500, 100);
	ImVec2 p = ImGui::GetCursorScreenPos();
	ImDrawList* draw = ImGui::GetWindowDrawList();

	// background
	draw->AddRectFilled(p, ImVec2(p.x + size.x, p.y + size.y), IM_COL32(20, 20, 20, 255));

	// grid
	for (int i = 0; i < 5; i++)
	{
		float y = p.y + (size.y / 4) * i;
		draw->AddLine(ImVec2(p.x, y), ImVec2(p.x + size.x, y), IM_COL32(50, 50, 50, 120));
	}

	// graph line
	float step = size.x / (float)(count - 1);
	for (int i = 1; i < count; i++)
	{
		float v0 = values[i - 1] / maxValue;
		float v1 = values[i] / maxValue;

		ImVec2 a = ImVec2(
			p.x + step * (i - 1),
			p.y + size.y - (v0 * size.y)
		);

		ImVec2 b = ImVec2(
			p.x + step * i,
			p.y + size.y - (v1 * size.y)
		);

		draw->AddLine(a, b, IM_COL32(0, 200, 255, 255), 2.0f);
	}

	// fill (like MSI Afterburner)
	for (int i = 1; i < count; i++)
	{
		float v0 = values[i - 1] / maxValue;
		float v1 = values[i] / maxValue;

		ImVec2 a = ImVec2(p.x + step * (i - 1), p.y + size.y);
		ImVec2 b = ImVec2(p.x + step * (i - 1), p.y + size.y - (v0 * size.y));
		ImVec2 c = ImVec2(p.x + step * i, p.y + size.y - (v1 * size.y));
		ImVec2 d = ImVec2(p.x + step * i, p.y + size.y);

		draw->AddQuadFilled(a, b, c, d, IM_COL32(0, 120, 255, 40));
	}

	ImGui::Dummy(size);
}


// =========================================================================
// >>> PRETTY: хелперы для отрисовки строк таблицы
// =========================================================================

namespace UITheme
{
const ImVec4 Text = ImVec4(RGBAColor(230, 230, 230, 255));
const ImVec4 TextDim = ImVec4(RGBAColor(170, 170, 170, 220));
const ImVec4 Accent = ImVec4(RGBAColor(239, 88, 88, 255));
const ImVec4 Green = ImVec4(RGBAColor(104, 210, 122, 255));
const ImVec4 Yellow = ImVec4(RGBAColor(248, 216, 96, 255));
const ImVec4 Red = ImVec4(RGBAColor(228, 96, 96, 255));
const ImVec4 Gray = ImVec4(RGBAColor(150, 150, 150, 200));
const ImVec4 RowBg = ImVec4(RGBAColor(30, 30, 34, 120));
const ImVec4 PhaseText = ImVec4(RGBAColor(200, 200, 210, 235));
} // namespace UITheme

// Маленькое цветное «поло» + текст — быстро сканируется взглядом
static void DrawStatusBadge(const char* status, const ImVec4& color)
{
	const float h = ImGui::GetTextLineHeight();
	ImVec2 p = ImGui::GetCursorScreenPos();

	ImGui::GetWindowDrawList()->AddCircleFilled(
		ImVec2(p.x + 5.f, p.y + h * 0.5f), 4.f, ImGui::ColorConvertFloat4ToU32(color), 16
	);

	ImGui::Dummy({14.f, h});
	ImGui::SameLine(0.f, 0.f);
	ImGui::TextColored(color, "%s", status);
}

// Компактный прогресс-бар с процентом поверх
static void DrawPhaseProgressBar(float percent, const ImVec4& color, ImVec2 size)
{
	percent = std::clamp(percent, 0.f, 1.f);

	char overlay[16];
	if (percent >= 0.999f)
	{
		snprintf(overlay, sizeof(overlay), "done");
	}
	else
	{
		snprintf(overlay, sizeof(overlay), "%d%%", (int)(percent * 100.f));
	}

	ImGui::PushStyleColor(ImGuiCol_PlotHistogram, color);
	ImGui::PushStyleColor(ImGuiCol_FrameBg, UITheme::RowBg);
	ImGui::PushStyleVar(ImGuiStyleVar_FrameRounding, 3.f);
	ImGui::ProgressBar(percent, size, overlay);
	ImGui::PopStyleVar();
	ImGui::PopStyleColor(2);
}

// <<< PRETTY
// =========================================================================


void RenderCompilerUI(int X, int Y)
{
	ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(8, 8));

	ImGui::Begin("Compile Split Screen", nullptr, ImGuiWindowFlags_NoDecoration | ImGuiWindowFlags_NoMove | ImGuiWindowFlags_NoResize | ImGuiWindowFlags_NoSavedSettings | ImGuiWindowFlags_NoNavFocus);

	// Calculate sizes for the top and bottom parts
	ImVec2 windowSize = ImGui::GetContentRegionAvail();
	float topHeight = hideLogSection ? windowSize.y - 58.f : windowSize.y * 0.5f;

	// Top section
	ImGui::BeginChild("TopSection", ImVec2(windowSize.x, topHeight), true);

	// >>> PRETTY: заголовок с акцентом
	{
		xr_string Levels;
		for (auto& [Name, Selected] : gCompilerMode.Files)
		{
			if (Selected)
			{
				Levels += (!Levels.empty() ? ", " : "") + Name;
			}
		}
		ImGui::TextColored(UITheme::Accent, "Building:");
		ImGui::SameLine();
		ImGui::TextUnformatted(Levels.empty() ? "<none>" : Levels.c_str());
	}
	// <<< PRETTY
	ImGui::Separator();

	ImVec4 phaseTextCol = UITheme::PhaseText;

	int Flags = ImGuiTableFlags_ScrollY | ImGuiTableFlags_Borders | ImGuiTableFlags_RowBg | ImGuiTableFlags_Resizable | ImGuiTableFlags_SizingFixedSame;

	// Table
	if (ImGui::BeginTable("IterationsTable", 8, Flags))
	{
		ImGui::TableSetupColumn(" ", ImGuiTableColumnFlags_WidthFixed, 20.0f);
		ImGui::TableSetupColumn("Task", ImGuiTableColumnFlags_WidthFixed, 50.f);
		ImGui::TableSetupColumn("Phase", ImGuiTableColumnFlags_WidthStretch);
		ImGui::TableSetupColumn("Phase %", ImGuiTableColumnFlags_WidthFixed, 100.f);
		ImGui::TableSetupColumn("Elapsed Time", ImGuiTableColumnFlags_WidthFixed, 80.0f);
		ImGui::TableSetupColumn("Status", ImGuiTableColumnFlags_WidthFixed, 110.f);
		ImGui::TableSetupColumn("Memory", ImGuiTableColumnFlags_WidthFixed, 70.f);
		ImGui::TableSetupColumn("Info", ImGuiTableColumnFlags_WidthFixed, 350.0f);

		ImGui::TableHeadersRow();

		for (auto& row : GetIterationData())
		{
			xr_string rowStatus;
			ImVec4 rowStatusColor;
			char rowIcon;
			getStatusInfo(row.status, rowStatus, rowStatusColor, rowIcon);

			ImGui::TableNextRow(0, ImGui::GetTextLineHeight() + 8.f);

			// Иконка статуса
			ImGui::TableSetColumnIndex(0);
			ImGui::PushFont(gCompilerMode.CompilerIconsFont);
			ImGui::TextColored(rowStatusColor, "%c", rowIcon);
			ImGui::PopFont();

			// Название итерации
			ImGui::TableSetColumnIndex(1);
			ImGui::TextColored(UITheme::Text, "%s", row.iterationName.c_str());

			// Прогресс итерации (%)
			ImGui::TableSetColumnIndex(3);
			{
				float p = std::clamp(row.Persent, 0.f, 1.f);
				DrawPhaseProgressBar(p, rowStatusColor, ImVec2(-1.f, ImGui::GetTextLineHeight() * 0.85f));
			}

			// Общий статус
			ImGui::TableSetColumnIndex(5);
			DrawStatusBadge(rowStatus.c_str(), rowStatusColor);
			// <<< PRETTY

			for (auto& phase : row.phases)
			{
				xr_string status;
				ImVec4 statusColor;
				char phaseIcon;
				getStatusInfo(phase.status, status, statusColor, phaseIcon);
				ImGui::TableNextRow();

				// Иконка фазы
				ImGui::TableSetColumnIndex(1);
				ImGui::PushFont(gCompilerMode.CompilerIconsFont);
				float column_width = ImGui::GetColumnWidth();
				float text_size = ImGui::CalcTextSize("A").x;
				ImGui::SetCursorPosX(ImGui::GetCursorPosX() + column_width - text_size - 6.f);
				ImGui::TextColored(statusColor, "%c", phaseIcon);
				ImGui::PopFont();

				// Название фазы
				ImGui::TableSetColumnIndex(2);
				ImGui::TextColored(phaseTextCol, "%s", phase.PhaseName.c_str());

				// Обновляем таймеры активной фазы
				auto PerS = phase.PhasePersent;

				if (phase.status != Complete)
				{
					u32 dwCurrentTime = timeGetTime();
					u32 dwTimeDiff = dwCurrentTime - GetPhaseStartTime();
					u32 secElapsed = dwTimeDiff / 1000;
					u32 secRemain = u32(float(secElapsed) / PerS) - secElapsed;

					phase.elapsed_time = secElapsed;
					if (PerS > 0.005f)
					{
						phase.remain_time = secRemain;
					}
				}

				if (phase.status == Complete)
				{
					PerS = 1;
				}
				else
				{
					PerS = std::clamp(PerS, 0.f, 1.f);
				}

				// >>> PRETTY: прогресс-бар вместо текста
				ImGui::TableSetColumnIndex(3);
				DrawPhaseProgressBar(PerS, statusColor, ImVec2(-1.f, ImGui::GetTextLineHeight() * 1.1f));

				// Время
				ImGui::TableSetColumnIndex(4);
				ImGui::TextColored(phaseTextCol, "%s", make_time(phase.elapsed_time).c_str());

				// Статус
				ImGui::TableSetColumnIndex(5);
				ImGui::TextColored(statusColor, "%s", status.c_str());

				// Память
				ImGui::TableSetColumnIndex(6);
				ImGui::TextColored(UITheme::TextDim, "%u MB", u32(size_t(phase.used_memory / 1024 / 1024)));

				// Доп. данные
				ImGui::TableSetColumnIndex(7);
				ImGui::TextColored(UITheme::TextDim, "%s", phase.AdditionalData.c_str());
			}
		}

		if (autoScroll)
		{
			ImGui::SetScrollY(ImGui::GetScrollMaxY());
		}
		ImGui::EndTable();


		ImGui::EndChild();
	}

	ImGui::Separator();

	// Окно лога
	{
		ImGui::TextColored(UITheme::Accent, "Log");
		ImGui::SameLine();

		const char* buttonText = (hideLogSection) ? "+" : "-";
		ImVec2 textSize = ImGui::CalcTextSize(buttonText);
		ImVec2 buttonSize = ImVec2(textSize.x + ImGui::GetStyle().FramePadding.x * 2, textSize.y + ImGui::GetStyle().FramePadding.y * 2);

		auto ZSize = ImGui::GetContentRegionAvail();

		ImGui::SetCursorPosX(ImGui::GetCursorPosX() + ZSize.x - buttonSize.x);

		if (ImGui::Button(buttonText))
		{
			hideLogSection = !hideLogSection;
		}

		u32 nSize = windowSize.x / 4;

		if (!hideLogSection)
		{
#ifdef LCCUDA_BUILD
			extern bool IsCudaAvailable();
			const bool ShowGpuUsage = IsCudaAvailable();
#else
			constexpr bool ShowGpuUsage = false;
#endif
			if (ImGui::BeginChild("LogSection", ImVec2(ShowGpuUsage ? nSize * 3 : windowSize.x, windowSize.y - topHeight - (buttonSize.y * 2) - 30), true))
			{
				ImGuiListClipper clipper;

				xrCriticalSectionGuard LogGuard(&csLog);

				clipper.Begin(GetLogVector().size());

				while (clipper.Step())
				{
					for (int i = clipper.DisplayStart; i < clipper.DisplayEnd; ++i)
					{
						auto& line = GetLogVector()[i];
						ImGui::TextColored(getLogColor((char*)line.c_str()), "%s", Platform::UTF8_to_CP1251(line.c_str()).c_str());
					}
				}

				if (autoScroll)
				{
					ImGui::SetScrollY(ImGui::GetScrollMaxY());
				}

				ImGui::EndChild();
			}

#ifdef LCCUDA_BUILD
			if (ShowGpuUsage)
			{
				ImGui::SameLine();
			}

			if (ShowGpuUsage &&ImGui::BeginChild("GPU USAGE", ImVec2(nSize, windowSize.y - topHeight - (buttonSize.y * 2) - 30), ImGuiWindowFlags_NoScrollWithMouse | ImGuiWindowFlags_NoScrollbar))
			{
				extern void CudaUsage(unsigned int& UsageCuda, unsigned int& UsageMemory);
				extern void CudaStatisticThread();
				extern xr_vector<float> get_cuda_usage();
				extern xr_vector<float> get_mem_usage();

				static bool isGpuStarted = false;
				if (!isGpuStarted)
				{
					isGpuStarted = true;
					CudaStatisticThread();
				}

				unsigned int UsageCuda = 0, UsageMemory = 0;
				CudaUsage(UsageCuda, UsageMemory);

				ImGui::Text("GPU Usage: %u", UsageCuda);
				auto data = get_cuda_usage();
				DrawGpuGraph(data.data(), data.size(), 100.0f);

				ImGui::Separator();


				ImGui::Text("VRAM Usage: %u", UsageMemory);
				auto data_mem = get_mem_usage();
				DrawGpuGraph(data_mem.data(), data_mem.size(), 100.0f);

				ImGui::EndChild();
			}
#endif
		}
	}

	DrawDownUI();

	ImGui::End();
	ImGui::PopStyleVar();
}
