#include "stdafx.h"
#include "../../xrServerEntities/xrServer_Objects.h"
#include "Coder/UICoderForm.h"
#include "../../xrEUI/imgui_IconMenuItem.h"

#include "../Nodes/UINodesEditorForm.h"
#include "../ParticleEditor/UI_ParticleTools.h"
#include "../ParticleEditor/UIParticleEditorForm.h"
#include "../ShaderEditor/UIShaderEditorForm.h"
#include "../ActorEditor/ActorEditor.h"
#include "../Editor/Utils/ReferenceReplacer.h"
#include "../Editor/Utils/GitIntegration.h"
#include "UIGitWindow.h"
#include "../Editor/Utils/McpPresence.h"

#include "../../xrEUI/xrUITheme.h"
#include "../../xrEUI/Windows/Help.h"
#include "../../xrECore/Editor/EThumbnail.h"

#include "../xrECore/Editor/imgui_EditorEx.h"

#include "Plugins/PluginManager.h"
#include "Plugins/PluginsUIRun.h"

#include "../../xrEUI/ModernUI.h"
#include "UIWidgetsTest.h"


#include "IconsFontAwesome7.h"

UIMainMenuForm::UIMainMenuForm()
{
	PlugPy = DEV->_CreateTexture("ed\\plugins\\python");
	PlugLua = DEV->_CreateTexture("ed\\plugins\\lua");
}

UIMainMenuForm::~UIMainMenuForm()
{
}

shared_str UIMainMenuForm::GetCommandShortcat(int CommandID) const
{
	ECommandVec& CommandVec = GetEditorCommands();

	if (CommandVec[CommandID] == nullptr)
		return {};

	ESubCommandVec& SubCommandVec = CommandVec[CommandID]->sub_commands;

	if (SubCommandVec.empty())
		return {};

	const xr_shortcut& Cat = SubCommandVec[0]->shortcut;

	xr_string txt;
	if (Cat.key == 0)
	{
		return {};
	}

	if (Cat.ext.test(xr_shortcut::flCtrl))
	{
		txt.append("Ctrl+");
	}
	if (Cat.ext.test(xr_shortcut::flShift))
	{
		txt.append("Shift+");
	}
	if (Cat.ext.test(xr_shortcut::flAlt))
	{
		txt.append("Alt+");
	}

	txt += SDL_GetScancodeName((SDL_Scancode)Cat.key);


	return txt.c_str();
}

void UIMainMenuForm::DrawMenuItem(const char* label, int command, const xr_string& param, int flag)
{
	if (ImGui::MenuItem(label, *GetCommandShortcat(command)))
	{
		ExecCommand(command, param, flag);
	}
}

bool UIMainMenuForm::DrawMenuItem(const char* label, int command, int param, int flag)
{
	if (ImGui::MenuItem(label, *GetCommandShortcat(command)))
	{
		ExecCommand(command, param, flag);
		return true;
	}

	return false;
}

void UIMainMenuForm::DrawMenuItemI(const char* label, const char* icon, int command, const xr_string& param, int flag)
{
	if (ImGui::MenuItemI(label, icon, *GetCommandShortcat(command)))
	{
		ExecCommand(command, param, flag);
	}
}

void UIMainMenuForm::DrawMenuItemI(const char* label, const char* icon, int command, int param, int flag)
{
	if (ImGui::MenuItemI(label, icon, *GetCommandShortcat(command)))
	{
		ExecCommand(command, param, flag);
	}
}

void UIMainMenuForm::Draw()
{
	ImGui::PushStyleColor(ImGuiCol_Button, XRay::ImGui::GetEditorColor(XRay::ImGui::EEditorColors::BackgroundTint).Value);
	ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, ImVec2(0, 0));
	//ImGui::PushStyleVar(ImGuiStyleVar_FramePadding, ImVec2(0.f, 8.f));

	if (IXBeginMainMenuBar())
	{
		ImVec2 cp;
		if (ImGui::BeginMenu("File")){
			DrawMenuItemI("Clear", ICON_FA_FILE, COMMAND_CLEAR);
			if (CParticleTool* Particles = UIParticleEditorForm::GetActiveTool())
			{
				if (ImGui::MenuItemI("Open", ICON_FA_FILE_IMPORT, *GetCommandShortcat(COMMAND_LOAD)))
				{
					Particles->LoadXR();
				}
				if (ImGui::MenuItemI("Save", ICON_FA_FLOPPY_DISK, *GetCommandShortcat(COMMAND_SAVE)))
				{
					Particles->SaveCurrent();
				}
				if (ImGui::MenuItemI("Save All", ICON_FA_FLOPPY_DISK, ""))
				{
					Particles->Save(false);
				}
				if (ImGui::MenuItemI("Save .xr", ICON_FA_FLOPPY_DISK, ""))
				{
					Particles->Save(true);
				}
				if (ImGui::MenuItemI("Save .xr (original format)", ICON_FA_FLOPPY_DISK, ""))
				{
					Particles->Save(true, true);
				}
				ImGui::SetItemTooltip("Writes particles.xr for the original engine. Binders, animators and anim curves are dropped.");
			}
			else if (UIShaderEditorForm::IsActive())
			{
				if (ImGui::MenuItemI("Reload", ICON_FA_ARROWS_ROTATE, *GetCommandShortcat(COMMAND_LOAD)))
				{
					UIShaderEditorForm::ReloadCurrent();
				}
				if (ImGui::MenuItemI("Save", ICON_FA_FLOPPY_DISK, *GetCommandShortcat(COMMAND_SAVE)))
				{
					UIShaderEditorForm::SaveAll();
				}
			}
			else if (CActorTools* Actor = UIActorEditorForm::GetActiveTool())
			{
				DrawMenuItemI("Open", ICON_FA_FILE_IMPORT, COMMAND_LOAD);
				if (ImGui::MenuItemI("Save", ICON_FA_FLOPPY_DISK, *GetCommandShortcat(COMMAND_SAVE)))
				{
					Actor->CommandSave(CCommandVar(), CCommandVar());
				}
				if (ImGui::MenuItemI("Save As...", ICON_FA_FLOPPY_DISK, ""))
				{
					Actor->CommandSave(CCommandVar(), 1);
				}
			}
			else
			{
				DrawMenuItemI("Open", ICON_FA_FILE_IMPORT, COMMAND_LOAD);
				DrawMenuItemI("Save", ICON_FA_FLOPPY_DISK, COMMAND_SAVE, LTools->m_LastFileName);
				DrawMenuItemI("Save As...", ICON_FA_FLOPPY_DISK, COMMAND_SAVE, 0, 1);
			}
			ImGui::Separator();

			DrawMenuItemI("Open Selection", ICON_FA_FILE_IMPORT, COMMAND_LOAD_SELECTION);
			DrawMenuItemI("Save Selection", ICON_FA_FLOPPY_DISK, COMMAND_SAVE_SELECTION);
			ImGui::Separator();

			if (CActorTools* Actor = UIActorEditorForm::GetActiveTool())
			{
				AStringVec& RecentFiles = static_cast<CLevelPreferences*>(EPrefs)->ActorRecentFiles;
				if (ImGui::BeginMenu("Open Recent"))
				{
					for (const xr_string& File : RecentFiles)
					{
						if (ImGui::MenuItem(File.c_str(), ""))
						{
							Actor->CommandLoad(Platform::UTF8_to_CP1251(File), CCommandVar());
							break;
						}
					}

					if (!RecentFiles.empty())
					{
						ImGui::Separator();
						if (ImGui::MenuItem("Clear List", ""))
						{
							RecentFiles.clear();
						}
					}
					ImGui::EndMenu();
				}
			}
			else if (ImGui::BeginMenu("Open Recent", *GetCommandShortcat(COMMAND_LOAD)))
			{
				for (auto& str : EPrefs->scene_recent_list)
				{
					if (ImGui::MenuItem(str.c_str(), ""))
					{
						ExecCommand(COMMAND_LOAD, str);
					}
				}

				if (!EPrefs->scene_recent_list.empty())
				{
					ImGui::Separator();
					if (ImGui::MenuItem("Clear List", ""))
					{
						EPrefs->scene_recent_list.clear();
					}
				}
				ImGui::EndMenu();
			}
			ImGui::Separator();

			DrawMenuItemI("Quit", ICON_FA_POWER_OFF, COMMAND_QUIT);
			ImGui::EndMenu();
		}

		UIActorEditorForm::DrawMainMenu();
		

		if (ImGui::BeginMenu("Scene")){
			{
				bool selected = !MainForm->GetWorldPropertiesFrom()->IsClosed();
				if (ImGui::MenuItemI("World Properties", ICON_FA_EARTH_EUROPE, "", &selected))
				{
					if (selected)
						MainForm->GetWorldPropertiesFrom()->Open();
					else
						MainForm->GetWorldPropertiesFrom()->Close();
				}

				bool PartitionOpen = UIWorldPartition::IsOpen();
				if (ImGui::MenuItemI("World Partition", ICON_FA_TABLE_CELLS, "", &PartitionOpen))
				{
					if (PartitionOpen)
						UIWorldPartition::Show();
					else
						UIWorldPartition::Close();
				}

				if (ImGui::MenuItemI("Export as archive", ICON_FA_FILE_ZIPPER))
				{
					ExportLevelAsArchive();
				}
			}
			ImGui::Separator();

			if (CParticleTool* Particles = UIParticleEditorForm::GetActiveTool())
			{
				if (ImGui::MenuItemI("Reload", ICON_FA_ARROWS_ROTATE, ""))
				{
					if (Particles->IfModified())
					{
						Particles->Reload();
					}
				}
				if (ImGui::MenuItemI("Compact", ICON_FA_COMPRESS, ""))
				{
					Particles->Compact(0, 0);
				}
			}

			if (ImGui::BeginMenuI("Validate##list", ICON_FA_CIRCLE_CHECK))
			{
				if (CParticleTool* Particles = UIParticleEditorForm::GetActiveTool())
				{
					if (ImGui::MenuItemI("Validate", ICON_FA_CIRCLE_CHECK, ""))
					{
						Particles->Validate(true);
					}
				}
				else
				{
					DrawMenuItemI("Validate", ICON_FA_CIRCLE_CHECK, COMMAND_VALIDATE_SCENE);
				}
				ImGui::Separator();
				if (ImGui::BeginMenuI("Make Missing LODs", ICON_FA_IMAGES, !EPrefs->UseMULODs))
				{
					auto MakeMissingLODs = [](bool HighQuality)
					{
						EContext.UI->CommandList[TUI::ECommandListID::NextFrame].push_back
						(
							[HighQuality]()
							{
								ESceneObjectTool* ObjectTool = static_cast<ESceneObjectTool*>(Scene->GetTool(OBJCLASS_SCENEOBJECT));
								ObjectTool->MakeMissingLODs(HighQuality);
							}
						);
					};

					if (ImGui::MenuItem("High Quality"))
					{
						MakeMissingLODs(true);
					}

					if (ImGui::MenuItem("Low Quality"))
					{
						MakeMissingLODs(false);
					}

					ImGui::EndMenu();
				}
				ImGui::Separator();
				ImGui::Checkbox("Validate at make", &Scene->IsValidateAtMake);
				ImGui::Checkbox("Validate LODs", &Scene->IsValidateLODs);
				ImGui::Checkbox("Validate Dublicate Names", &Scene->IsValidateDublicateNames);
				ImGui::EndMenu();
			}
			ImGui::Separator();
			if (ImGui::MenuItem("Summary Info", "")) 
			{
				ExecCommand(COMMAND_CLEAR_SCENE_SUMMARY);
				ExecCommand(COMMAND_COLLECT_SCENE_SUMMARY);
				ExecCommand(COMMAND_SHOW_SCENE_SUMMARY);
			}

			if (DrawMenuItem("Highlight Texture", COMMAND_SCENE_HIGHLIGHT_TEXTURE))
			{
				IsChooseFormDraw = true;
			}

			ImGui::Separator();

			DrawMenuItem("Clear Debug Draw", COMMAND_CLEAR_DEBUG_DRAW);
			ImGui::Separator();
			if (ImGui::MenuItemI("Export entire Scene as Obj", ICON_FA_FILE_EXPORT, ""))
			{
				Scene->ExportObj(false);
			}
			if (ImGui::MenuItemI("Export selection as Obj", ICON_FA_FILE_EXPORT, ""))
			{
				Scene->ExportObj(true);
			}
			ImGui::EndMenu();
		}

		if (ImGui::BeginMenu("Compile")) {
			if (ImGui::BeginMenuI("Make", ICON_FA_WRENCH))
			{
				DrawMenuItem("Make All", COMMAND_BUILD);
				ImGui::Checkbox("Compile AI Map as Legacy", &Scene->IsAIMapDefaultLegacy);
				if (Scene->SpawnTarget >= SpawnWrite::TargetCount)
				{
					Scene->SpawnTarget = 0;
				}
				ImGui::Text("Spawn format:");
				ImGui::SetNextItemWidth(220.0f);
				if (ImGui::BeginCombo("##SpawnFormat", SpawnWrite::Targets[Scene->SpawnTarget].Name))
				{
					for (u32 Index = 0; Index < SpawnWrite::TargetCount; ++Index)
					{
						if (ImGui::Selectable(SpawnWrite::Targets[Index].Name, Index == Scene->SpawnTarget))
						{
							Scene->SpawnTarget = Index;
						}
					}
					ImGui::EndCombo();
				}
				ImGui::SetItemTooltip("Format of level.spawn written by Make Game. Use an older format for compilers of older engines.");
				ImGui::Separator();
				DrawMenuItem("Make Game", COMMAND_MAKE_GAME);
				DrawMenuItem("Make Puddles", COMMAND_MAKE_PUDDLES);
				DrawMenuItem("Make Planars", COMMAND_MAKE_PLANARS);
				DrawMenuItem("Make Details", COMMAND_MAKE_DETAILS);
				DrawMenuItem("Make Hom", COMMAND_MAKE_HOM);
				DrawMenuItem("Make SOM", COMMAND_MAKE_SOM);
				DrawMenuItem("Make AI-Map (25 bit)", COMMAND_MAKE_AIMAP);
				DrawMenuItem("Make AI-Map (Legacy)", COMMAND_MAKE_AIMAP_LEGACY);
				ImGui::EndMenu();
			}
			bool bDisable = false;
			if (LTools->IsCompilerRunning() || LTools->IsGameRunning())
			{
				ImGui::BeginDisabled();
				bDisable = true;
			}
			if (ImGui::BeginMenuI("Compile", ICON_FA_TROWEL_BRICKS))
			{
				if (ImGui::MenuItem("Geometry & Light", ""))
				{
					LTools->RunXrLC();
				}
				if (ImGui::MenuItem("Detail Object Light", ""))
				{
					LTools->RunXrDO();
				}
				if (ImGui::BeginMenu("AI-Map"))
				{
					if (ImGui::MenuItem("High", ""))
					{
						LTools->RunXrAI_AIMap(false);
					}
					if (ImGui::MenuItem("Low", ""))
					{
						LTools->RunXrAI_AIMap(true);
					}
					if (ImGui::MenuItem("Verify", ""))
					{
						LTools->RunXrAI_Verify();
					}
					ImGui::EndMenu();
				}
				if (ImGui::BeginMenu("Spawn"))
				{
					if (ImGui::MenuItem("Only current level", ""))
					{
						LTools->RunXrAI_Spawn(true);
					}
					if (ImGui::MenuItem("All levels", ""))
					{
						LTools->RunXrAI_Spawn(false);
					}
					ImGui::EndMenu();
				}

				ImGui::EndMenu();
			}
			if (bDisable)
			{
				ImGui::EndDisabled();
			}
			ImGui::Separator();

			DrawMenuItemI("Import Error List", ICON_FA_FILE_IMPORT, COMMAND_IMPORT_COMPILER_ERROR);
			DrawMenuItemI("Import xrAI Error List", ICON_FA_FILE_IMPORT, COMMAND_IMPORT_AICOMPILER_ERROR);
			DrawMenuItemI("Export Error List", ICON_FA_FILE_EXPORT, COMMAND_EXPORT_COMPILER_ERROR);
			DrawMenuItemI("Clear Error List", ICON_FA_ERASER, COMMAND_CLEAR_DEBUG_DRAW);
			ImGui::EndMenu();
		}

		if (ImGui::BeginMenu("Objects"))
		{
			DrawMenuItem("Shared Materials Editor", COMMAND_SHARED_MATERIALS_EDITOR);
			ImGui::Separator();
			DrawMenuItem("Clip Editor", COMMAND_SHOW_CLIP_EDITOR);
			DrawMenuItem("Multi Rename", COMMAND_MULTI_RENAME_OBJECTS);

			if (ImGui::MenuItem("Multi Replace")) 
			{ 
				UIReferenceReplacer* RefUI = new UIReferenceReplacer;
				RefUI->UpdateReferences();

				EContext.UI->Push(RefUI);
			}
			DrawMenuItemI("Reload", ICON_FA_ARROWS_ROTATE, COMMAND_RELOAD_OBJECTS);
			ImGui::EndMenu();
		}

		if (ImGui::BeginMenu("Images"))
		{
			DrawMenuItemI("Image Editor", ICON_FA_IMAGE, COMMAND_IMAGE_EDITOR);
			ImGui::Separator();

			DrawMenuItemI("Reload Textures", ICON_FA_ARROWS_ROTATE, COMMAND_RELOAD_TEXTURES);
			ImGui::Separator();

			DrawMenuItemI("Synchronize Textures", ICON_FA_REPEAT, COMMAND_REFRESH_TEXTURES);
			DrawMenuItemI("Check New Textures", ICON_FA_CHECK, COMMAND_CHECK_TEXTURES);
			ImGui::Separator();

			DrawMenuItemI("Edit minimap", ICON_FA_MAP, COMMAND_MINIMAP_EDITOR);
			if (ImGui::MenuItemI("Sync THM", ICON_FA_REPEAT, ""))
			{
				FS_FileSet      files;
				FS.file_list(files, _textures_, FS_ListFiles, "*.thm");
				FS_FileSet::iterator I = files.begin();
				FS_FileSet::iterator E = files.end();

				for (; I != E; ++I)
				{
					ETextureThumbnail* TH = new ETextureThumbnail(I->name.c_str(), false);
					TH->Load(I->name.c_str(), _textures_);
					TH->Save();
					xr_delete(TH);
				}
			}
			ImGui::EndMenu();
		}

		if (ImGui::BeginMenu("Sounds"))
		{
			DrawMenuItemI("Sound Editor", ICON_FA_MUSIC, COMMAND_SOUND_EDITOR, "");
			ImGui::Separator();

			DrawMenuItemI("Synchronize Sounds (Soft)", ICON_FA_REPEAT, COMMAND_SYNC_SOUNDS);
			DrawMenuItemI("Synchronize Sounds (Hard)", ICON_FA_REPEAT, COMMAND_SYNC_SOUNDS_HARD);
			ImGui::Separator();

			DrawMenuItemI("Refresh Environment Library", ICON_FA_ARROWS_ROTATE, COMMAND_REFRESH_SOUND_ENVS);
			DrawMenuItemI("Refresh Environment Geometry", ICON_FA_ARROWS_ROTATE, COMMAND_REFRESH_SOUND_ENV_GEOMETRY);
			ImGui::EndMenu();
		}

		if (ImGui::BeginMenu("Options"))
		{
			// The scripts of Play In Editor own the Lua state
			const bool BakeLocked = Scene->IsPlayInEditor();
			ImGui::BeginDisabled(BakeLocked);
			if (ImGui::MenuItemI("Bake Lua API", ICON_FA_DATABASE, ""))
			{
				UICoderForm::RequestBake();
			}
			ImGui::EndDisabled();
			if (BakeLocked)
			{
				ImGui::SetItemTooltip("Stop Play In Editor to bake the Lua API");
			}
			else
			{
				ImGui::SetItemTooltip("Writes $app_data_root$\\lua_api.txt and ltx_schema.txt for the code completion (Ctrl+Space)");
			}
			ImGui::Separator();
			if (ImGui::BeginMenu("Render"))
			{
				EditorRenderMenu::DrawItems();
				ImGui::EndMenu();
			}
			{
				bool selected = psDeviceFlags.test(rsDrawGrid);
				if (ImGui::MenuItemI("Draw Grid", ICON_FA_TABLE_CELLS, "", &selected))
				{
					psDeviceFlags.set(rsDrawGrid, selected);
					EContext.UI->RedrawScene();
				}
			}
			{
				if (ImGui::BeginMenu("Coordinate Axes"))
				{
					bool disabled = psDeviceFlags.test(rsDisableAxisCube);

					if (ImGui::MenuItem("None", "", &disabled))
					{
						psDeviceFlags.set(rsDisableAxisCube, disabled);
					}

					ImGui::BeginDisabled(disabled);

					bool selected_a = false;
					bool selected_c = false;

					(!psDeviceFlags.test(rsDrawAxis) ? selected_c : selected_a) = true;

					if (ImGui::MenuItem("Axis", "", &selected_a))
					{
						psDeviceFlags.set(rsDrawAxis, true);
					}
					if (ImGui::MenuItem("Cube", "", &selected_c))
					{
						psDeviceFlags.set(rsDrawAxis, false);
					}

					ImGui::EndDisabled();
					ImGui::EndMenu();
				}
			}
			ImGui::Separator();
			{
				bool selected = psDeviceFlags.test(rsFog);
				if (ImGui::MenuItemI("Fog", ICON_FA_CLOUD, "", &selected))
				{
					psDeviceFlags.set(rsFog, selected);
					EContext.UI->RedrawScene();
				}
			}
            // Погода
			{
				if (ImGui::BeginMenuI("Environment", ICON_FA_CLOUD_SUN))
				{
                    {
                        if (ImGui::Button("Lighting"))
                        {
                            ExecCommand(COMMAND_WEATHER_PROPERTIES);
                        }
                        if (ImGui::IsItemHovered())
                        {
	                        ImGui::SetMouseCursor(ImGuiMouseCursor_Hand);
                        }
                    }
					bool selected = !psDeviceFlags.test(rsEnvironment);
					if (ImGui::MenuItem("None", "", &selected))
					{
						psDeviceFlags.set(rsEnvironment, false);
						EContext.UI->RedrawScene();
					}
                    if (ImGui::IsItemHovered())
                    {
	                    ImGui::SetMouseCursor(ImGuiMouseCursor_Hand);
                    }
					ImGui::Separator();
					for (auto& i : g_pGamePersistent->Environment().WeatherCycles)
					{
						selected = psDeviceFlags.test(rsEnvironment) && i.first == g_pGamePersistent->Environment().CurrentCycleName;
						if (ImGui::MenuItem(i.first.c_str(), "", &selected))
						{
							psDeviceFlags.set(rsEnvironment, true);
							g_pGamePersistent->Environment().SetWeather(i.first.c_str(), true);
							EContext.UI->RedrawScene();
						}
                        if (ImGui::IsItemHovered())
                        {
	                        ImGui::SetMouseCursor(ImGuiMouseCursor_Hand);
                        }
					}

					ImGui::EndMenu();
				}
			}
			ImGui::Separator();
			{
				bool selected = psDeviceFlags.test(rsMuteSounds);
				if (ImGui::MenuItemI("Mute Sounds", ICON_FA_VOLUME_XMARK, "", &selected))
				{
					psDeviceFlags.set(rsMuteSounds, selected);
				}
			}
			{
				bool selected = psDeviceFlags.test(rsRenderRealTime);
				if (ImGui::MenuItemI("Real Time", ICON_FA_HOURGLASS_HALF, "", &selected))
				{
					psDeviceFlags.set(rsRenderRealTime, selected);
				}
			}
			ImGui::Separator();
			{
				bool selected = psDeviceFlags.test(rsStatistic);
				if (ImGui::MenuItem("Stats", "", &selected))
				{
					psDeviceFlags.set(rsStatistic, selected);
					EContext.UI->RedrawScene();
				}
			}
			ImGui::EndMenu();
		}

		if (ImGui::BeginMenu("Windows"))
		{
			if (ImGui::MenuItemI("Macro Editor", ICON_FA_SQUARE_SHARE_NODES, ""))
			{
				UINodesEditorForm::Activate(ENodesMode::Macros);
			}

			if (ImGui::MenuItemI("Particle Editor", ICON_FA_FIRE, ""))
			{
				UIParticleEditorForm::Open();
			}

			if (ImGui::MenuItemI("Actor Editor", ICON_FA_PERSON, ""))
			{
				UIActorEditorForm::Open();
			}

			if (ImGui::MenuItemI("Shader Editor", ICON_FA_PALETTE, ""))
			{
				UIShaderEditorForm::Open();
			}

			ImGui::Separator();

			{
				bool selected = MainForm->GetLeftBarForm()->IsShowSnapList();
				if (ImGui::MenuItem("Snap List", "", &selected))
				{
					MainForm->GetLeftBarForm()->ShowSnapList(selected);
				}
			}
			{
				bool selected = !MainForm->GetPropertiesForm()->IsClosed();
				if (ImGui::MenuItemI("Properties", ICON_FA_GEAR, "", &selected))
				{
					if (selected)
					{
						MainForm->GetPropertiesForm()->Open();
					}
					else
					{
						MainForm->GetPropertiesForm()->Close();
					}
				}
			}
			{
				bool selected = AllowLogCommands();

				if (ImGui::MenuItem("Log", *GetCommandShortcat(COMMAND_LOG_COMMANDS), &selected))
				{
					ExecCommand(COMMAND_LOG_COMMANDS, ELog.IsVisible());
				}

				CUIThemeManager& ThemeInstance = CUIThemeManager::Get();
				bool selected2 = !ThemeInstance.IsClosed();
				if (ImGui::MenuItemI("Theme", ICON_FA_PAINT_ROLLER, "", &selected2))
				{
					if (selected2)
					{
						if (!EContext.UI->HasWindow<CUIThemeManager>())
						{
							EContext.UI->Push(&ThemeInstance);
						}
						ThemeInstance.Show(true);
					}
					else
					{
						ThemeInstance.Show(false);
					}
				}
			}

			ImGui::Separator();

			{
				if (ImGui::MenuItemI("UI Widgets Test", ICON_FA_FLASK, ""))
				{
					auto& W = CUIWidgetsTest::Instance();

					if (!EContext.UI->HasWindow<CUIWidgetsTest>())
					{
						EContext.UI->Push(&W, false); // false = не удалять UI менеджером
					}

					W.Show(true);
				}

			}
			ImGui::EndMenu();
		}

#if defined(IXRAY_PROFILER)
		// The viewport stops redrawing while the cursor is outside the window: capturing from
		// here keeps the frames of the editor itself in the capture
		if (ImGui::BeginMenu("Profiler"))
		{
			static bool Capturing = false;
			if (ImGui::MenuItem("Optick Start Capture", nullptr, false, !Capturing))
			{
				PROF_START_CAPTURE();
				Capturing = true;
			}

			if (ImGui::MenuItem("Optick Stop Capture", nullptr, false, Capturing))
			{
				PROF_STOP_CAPTURE();
				Capturing = false;

				string256 CurrentDate{};
				string256 CurrentTime{};

				Time Now{};
				xr_strconcat(CurrentDate, Now.GetYearString().c_str(), ".", Now.GetMonthString().c_str(), ".", Now.GetDayString().c_str());
				xr_strconcat(CurrentTime, Now.GetHoursString().c_str(), ".", Now.GetMinutesString().c_str(), ".", Now.GetSecondsString().c_str());
				string_path FileName{};
				xr_strconcat(FileName, "ixray-editor-optick-", CurrentDate, "-", CurrentTime, ".opt");

				PROF_SAVE_CAPTURE(FileName);
				Msg("* Optick capture saved: %s", FileName);
			}
			ImGui::EndMenu();
		}
#endif

		if (ImGui::BeginMenu("Help"))
		{
			if (ImGui::MenuItem("Wiki", ""))
			{

			}
			ImGui::Separator();
			if (ImGui::MenuItem("About...", ""))
			{
				CUIHelp::Instance().Show();
				EContext.UI->Push(&CUIHelp::Instance(), false);
			}

			ImGui::EndMenu();
		}

		if (ImGui::BeginMenu("Plugins", ""))
		{
			CPluginsManagers& PlugMngr = CPluginsManagers::Instance();

			bool NeedReinit = false;
			if (ImGui::MenuItem("Reinit"))
			{
				PlugMngr.Reinit();
			}

			PlugPy->Load();
			PlugLua->Load();

			for (IPluginBase* Plug : PlugMngr.Plugins)
			{
				if (Plug->Type == EPluginType::Lua)
				{
					ImGui::Image(PlugLua->get_SRView()->GetRawSRV(), { 15, 15 });
				}
				else
				{
					ImGui::Image(PlugPy->get_SRView()->GetRawSRV(), { 15, 15 });
				}
				ImGui::SameLine();
				if (ImGui::MenuItem(Plug->Name.c_str(), ""))
				{
					if (Plug->IsSimple())
					{
						Plug->Run();
					}
					else
					{
						EContext.UI->Push(new CPluginUIRun(Plug));
					}
				}

				if (ImGui::IsItemHovered())
				{
					ImGui::SetTooltip(Plug->Desc.c_str());
				}
			}
			ImGui::EndMenu();
		}

		{
			bool selected = UIObjectList::IsOpen();
			ImGui::SetCursorPosY((EContext.UI->GetMenuBarButtonHeight() - ImGui::GetFontSize()) / 2.f - ImGui::GetStyle().FramePadding.y);

			if (ImGui::Checkbox("Outliner", &selected))
			{
				if (UIObjectList::IsOpen())
				{
					UIObjectList::Close();
				}
				else
				{
					UIObjectList::Show();
				}
			}


			ImGui::SameLine();
			
			// Git icon button
			if (Git && Git->IsRepository)
			{
				ImGui::SetCursorPosY((EContext.UI->GetMenuBarButtonHeight() - ImGui::GetFontSize()) / 2.f - ImGui::GetStyle().FramePadding.y);
				if (ImGui::Button(ICON_FA_CODE_BRANCH "##GitButton"))
				{
					UIGitWindow::Show();
				}
				if (ImGui::IsItemHovered())
				{
					ImGui::SetTooltip("Git Integration");
				}
				ImGui::SameLine();
			}

			// SDK MCP server indicator
			McpPresence::Update();
			if (McpPresence::IsConnected())
			{
				ImGui::SetCursorPosY((EContext.UI->GetMenuBarButtonHeight() - ImGui::GetFontSize()) / 2.f - ImGui::GetStyle().FramePadding.y);
				ImGui::PushStyleColor(ImGuiCol_Text, ImVec4(0.35f, 0.85f, 0.45f, 1.f));
				const bool LogClicked = ImGui::Button(ICON_FA_ROBOT "##McpButton");
				ImGui::PopStyleColor();
				if (LogClicked)
				{
					McpPresence::ToggleLog();
				}
				if (ImGui::IsItemHovered())
				{
					ImGui::BeginTooltip();
					ImGui::TextUnformatted("SDK MCP server connected");
					for (const McpPresence::SServerInfo& Server : McpPresence::Servers())
					{
						ImGui::Separator();
						ImGui::Text("PID: %u", Server.Pid);
						ImGui::Text("fs.ltx: %s", Server.FsLtx.c_str());
						ImGui::Text("Macros: %s", Server.Macros.c_str());
					}
					ImGui::TextDisabled("Left-click: activity log   Right-click: stop");
					ImGui::EndTooltip();
				}
				if (ImGui::BeginPopupContextItem("##McpContext"))
				{
					// Copy the list: Stop erases entries while the menu iterates.
					const xr_vector<McpPresence::SServerInfo> Servers = McpPresence::Servers();
					for (const McpPresence::SServerInfo& Server : Servers)
					{
						const xr_string Label = "Stop MCP server (PID " + xr_string::ToString(Server.Pid) + ")";
						if (ImGui::MenuItem(Label.c_str()))
						{
							if (!McpPresence::Stop(Server.Pid))
							{
								Msg("! Failed to stop SDK MCP server (PID %u)", Server.Pid);
							}
						}
					}
					ImGui::EndPopup();
				}
			}
		}
		
		ImGui::SameLine();
		ImGui::SetCursorPosX(ImGui::GetWindowWidth() - 405);
		ImGui::SetCursorPosY(4);

		if (EContext.UI->IsLoading)
		{
			ImGui::SetNextWindowBgAlpha(0);
			if (ImGui::BeginChild("##renderloader", {255, 22}, true))
			{
				ImGui::ProgressBar(EContext.UI->ProgressStatus / 100.f, {250, 22});
				ImGui::SameLine();

				const float TextSize = ImGui::CalcTextSize(EContext.UI->ProgressStatusName.c_str()).x;
				ImGui::SetCursorPosX(ImGui::GetCursorPosX() - 255 + (125 - (TextSize / 2)));
				ImGui::Text(EContext.UI->ProgressStatusName.c_str());
			}
			ImGui::EndChild();
		}

		IXEndMainMenuBar();
	}

	ImGui::PopStyleColor();
	ImGui::PopStyleVar(1);

	McpPresence::DrawLog();

	if (IsChooseFormDraw)
	{
		xr_string TextureName;
		bool Change = false;
		if (UIChooseForm::GetResult(Change, TextureName))
		{
			Scene->HighlightTexture(TextureName.c_str(), false, 0, 0, false);
			IsChooseFormDraw = false;
		}

		UIChooseForm::Update();
	}
}

void UIMainMenuForm::ExportLevelAsArchive()
{
	if (!std::filesystem::exists("export"))
	{
		std::filesystem::create_directory("export");
	}

	if (LTools->m_LastFileName.empty())
	{
		Msg("! Scene is empty!");
		return;
	}

	xr_path File = LTools->m_LastFileName;
	const xr_string LevelName = File.xfilename();

	xr_string FullPath = "export\\" + LevelName;
	if (std::filesystem::exists(FullPath.data()))
	{
		std::filesystem::remove_all(FullPath.data());
	}
	std::filesystem::create_directory(FullPath.data());

	ObjectIt _F = Scene->FirstObj(OBJCLASS_SCENEOBJECT);
	ObjectIt _E = Scene->LastObj(OBJCLASS_SCENEOBJECT);

	xr_path RawPath = (FullPath + "\\rawdata").data();
	xr_path GamePath = (FullPath + "\\gamedata").data();
	xr_path RawObjectPath = (RawPath.xstring() + "\\objects").data();
	xr_path RawGroupPath = (RawPath.xstring() + "\\groups").data();
	xr_path LevelPath = (RawPath.xstring() + "\\levels").data();
	xr_path TexturesObjectPath = (GamePath.xstring() + "\\textures").data();
	xr_path TextureLodsObjectPath = (TexturesObjectPath.xstring() + "\\lods").data();


	std::filesystem::create_directory(RawPath);
	std::filesystem::create_directory(RawObjectPath);
	std::filesystem::create_directory(RawGroupPath);
	std::filesystem::create_directory(LevelPath);
	std::filesystem::create_directory(GamePath);
	std::filesystem::create_directory(TexturesObjectPath);
	std::filesystem::create_directory(TextureLodsObjectPath);

	string_path GameTextures = {};
	FS.update_path(GameTextures, "$game_textures$", "");
	string_path Rawdata = {};
	FS.update_path(Rawdata, "$server_data_root$", "");

	auto ParseBumpFromTexture = [&](const xr_string& InFileThm)
	{
		ETextureThumbnail* pThmTexture = (ETextureThumbnail*)CreateThumbnail(InFileThm.c_str(), ECustomThumbnail::ETTexture, false);
		if (pThmTexture != nullptr)
		{
			pThmTexture->Load(InFileThm.c_str(), "");
			shared_str Temp = *pThmTexture->_Format().bump_name;

			if (Temp.size() > 0)
			{
				xr_string BumpTextureIn = xr_string(GameTextures) + *Temp + ".dds";
				xr_string BumpTextureOut = TexturesObjectPath.xstring() + "\\" + *Temp + ".dds";
				FS.file_copy(BumpTextureIn.c_str(), BumpTextureOut.c_str());

				BumpTextureIn = xr_string(GameTextures) + *Temp + "#.dds";
				BumpTextureOut = TexturesObjectPath.xstring() + "\\" + *Temp + "#.dds";
				FS.file_copy(BumpTextureIn.c_str(), BumpTextureOut.c_str());
			}
		}
	};
	
	auto ParseObject = [&](auto Obj, xr_path FilePath, xr_path DirFilePath)
	{
		auto Dirs = FilePath.xstring().Split('\\');
		for (size_t Iter = 0; Iter < Dirs.size() - 1; Iter++)
		{
			DirFilePath += ("\\" + Dirs[Iter]).data();
			if (!std::filesystem::exists(DirFilePath))
			{
				std::filesystem::create_directories(DirFilePath);
			}
		}

		xr_string InFile = xr_string(Rawdata) + "objects\\" + FilePath.xstring() + ".object";
		xr_string OutFile = DirFilePath.xstring() + "\\" + Dirs[Dirs.size() - 1] + ".object";
		FS.file_copy(InFile.c_str(), OutFile.c_str());

		// Parse textures
		for (CSurface* Surface : Obj->m_Surfaces)
		{
			DirFilePath = TexturesObjectPath;
			xr_string TextureName = Surface->_Texture();
			TextureName += ".dds";

			auto Dirs = TextureName.Split('\\');

			for (size_t Iter = 0; Iter < Dirs.size() - 1; Iter++)
			{
				DirFilePath += ("\\" + Dirs[Iter]).data();
				if (!std::filesystem::exists(DirFilePath))
				{
					std::filesystem::create_directories(DirFilePath);
				}
			}

			InFile = GameTextures + TextureName;
			OutFile = DirFilePath.xstring() + "\\" + Dirs[Dirs.size() - 1];
			xr_string BaseFileName = DirFilePath.xstring() + "\\" + Dirs[Dirs.size() - 1];
			xr_string OutFileThm = BaseFileName.substr(0, BaseFileName.size() - 3) + "thm";
			xr_string InFileThm = InFile.substr(0, InFile.size() - 3) + "thm";
			FS.file_copy(InFile.c_str(), OutFile.c_str());
			FS.file_copy(InFileThm.c_str(), OutFileThm.c_str());

			// Parse bumps
			ParseBumpFromTexture(InFileThm);
		}
	};
	
	// LOD's
	auto CopyLodTexture = [&TextureLodsObjectPath](const xr_string& InputFile)
	{
		string_path LodTexturePath = {};
		FS.update_path(LodTexturePath, _game_textures_, (InputFile + ".dds").data());
		string_path LodTexturePathThm = {};
		FS.update_path(LodTexturePathThm, _game_textures_, (InputFile + ".thm").data());

		if (std::filesystem::exists(LodTexturePath))
		{
			xr_string OutLodTexture = TextureLodsObjectPath;
			OutLodTexture += "\\" + xr_path(InputFile).xfilename() + ".dds";

			std::filesystem::copy(LodTexturePath, OutLodTexture.data(), std::filesystem::copy_options::skip_existing);
		}

		if (!std::filesystem::exists(LodTexturePathThm))
			return;

		xr_string OutLodTextureThm = TextureLodsObjectPath;
		OutLodTextureThm += "\\" + xr_path(InputFile).xfilename() + ".thm";

		std::filesystem::copy(LodTexturePathThm, OutLodTextureThm.data(), std::filesystem::copy_options::skip_existing);
	};

	// Parse objects
	for (; _F != _E; _F++)
	{
		CSceneObject* Obj = (CSceneObject *)*_F;
		ParseObject(Obj, Obj->GetReference()->m_LibName.c_str(), RawObjectPath);
		
		const xr_string& LodTexture = Obj->GetReference()->GetLODTextureName();

		if (LodTexture.empty())
		{
			continue;
		}

		CopyLodTexture(LodTexture);
		CopyLodTexture(LodTexture + "_nm");
	}

	// Parse levels
	FS.file_copy(File.xstring().c_str(), (LevelPath / LevelName).xstring().c_str());

	xr_path LevelDir = File.xstring().substr(0, File.xstring().size() - xr_strlen(".level")).c_str();
	xr_path OutLevelDir = LevelPath / File.xfilename().substr(0, File.xfilename().size() - xr_strlen(".level")).c_str();
	std::filesystem::copy(LevelDir, OutLevelDir, std::filesystem::copy_options::update_existing | std::filesystem::copy_options::recursive);

	// Parse details 
	EDetailManager* pDetTool = (EDetailManager*)Scene->GetTool(OBJCLASS_DO);

	if (pDetTool->m_Base.name.size() > 0)
	{

		xr_string TexturePath = GameTextures;
		TexturePath += *pDetTool->m_Base.name;
		TexturePath += ".dds";

		xr_string TexturePathOut = TexturesObjectPath;
		TexturePathOut += "\\";
		TexturePathOut += *pDetTool->m_Base.name;
		TexturePathOut += ".dds";

		xr_path TextureMask = TexturePathOut;
		TextureMask = TextureMask.parent_path();

		if (!std::filesystem::exists(TextureMask))
		{
			std::filesystem::create_directories(TextureMask);
		}

		std::filesystem::copy(TexturePath.data(), TexturePathOut.data(), std::filesystem::copy_options::update_existing);
	}

	for (CDetail* DetObjPtr : pDetTool->objects)
	{
		EDetail* NormalPtr = (EDetail*)DetObjPtr;
		ParseObject(NormalPtr->m_pRefs, NormalPtr->m_pRefs->m_LibName.c_str(), RawObjectPath);
	}
}

