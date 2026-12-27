#include "StdAfx.h"
#include "SandboxLevelBuilder.h"
#include "../xrEngine/xr_ioc_cmd.h"
#include <filesystem>

namespace Sandbox
{
	namespace ConsoleCommands
	{
		class CCC_SandboxBuild : public IConsole_Command
		{
		private:
				EmbeddedLevelRegistration Registration;

			public:
				CCC_SandboxBuild(const char* name) : IConsole_Command(name) {}

			void Execute(const char* args) override
			{
				if (args == nullptr || args[0] == 0)
				{
					Msg("! sandbox_build <flat|sine|slope|crater|steps|prebuilt:<level>> [resources_mask]");
					return;
				}

				string64 preset;
				_GetItem(args, 0, preset, ' ');
				STerrainParams terrain;
				string64 folder;
				if (0 == xr_strcmp(preset, "flat"))
				{
					terrain.Kind = ETerrainKind::Flat;
					xr_strcpy(folder, "viewer_flat");
				}
				else if (0 == strncmp(preset, "prebuilt:", 9) && preset[9])
				{
					terrain.Kind = ETerrainKind::PrebuiltLevel;
					terrain.PrebuiltLevel = preset + 9;
					xr_sprintf(folder, "viewer_prebuilt_%s", preset + 9);
				}
				else if (AnalyticPresetFromString(preset, terrain.Analytic) && terrain.Analytic != EAnalyticPreset::Plane)
				{
					terrain.Kind = ETerrainKind::Analytic;
					xr_sprintf(folder, "viewer_%s", preset);
				}
				else
				{
					Msg("! sandbox_build: unknown preset '%s'", preset);
					return;
				}

				Flags32 mask;
				const char* maskBegin = strchr(args, ' ');
				if (maskBegin && maskBegin[1])
				{
					if (!LevelResourceMaskFromString(maskBegin + 1, mask))
					{
						Msg("! sandbox_build: bad resources mask '%s'", maskBegin + 1);
						return;
					}
				}
				else
				{
					mask.zero();
					mask.set(u32(ELevelResource::Collision) | u32(ELevelResource::AiMap) | u32(ELevelResource::PatrolPaths), true);
				}

				SLevelDesc desc;
				desc.Resources = mask;
				const Flags32 effective = desc.Validate();
				if (!BuildLevel(terrain, folder, effective, Registration))
				{
					Msg("! sandbox_build: build failed");
					return;
				}

				Msg("* sandbox_build: wrote level '%s' with resources [%s]:", folder, LevelResourceMaskToString(effective).c_str());
				const xr_string levelDirectory = LevelDirectory(folder);
				string_path levelDir;
				xr_strcpy(levelDir, levelDirectory.c_str());
				std::error_code error;
				for (const std::filesystem::directory_entry& entry : std::filesystem::directory_iterator(levelDir, error))
					Msg("*   %s", entry.path().filename().string().c_str());
			}

			void Info(TInfo& info) override
			{
				xr_strcpy(info, "<flat|sine|slope|crater|steps|prebuilt:<level>> [resources_mask] - build a sandbox level bundle");
			}
		};

		class CCC_SandboxRemove : public IConsole_Command
		{
		public:
			CCC_SandboxRemove(const char* name) : IConsole_Command(name) {}

			void Execute(const char* args) override
			{
				string64 folder;
				_GetItem(args, 0, folder, ' ');
				if (folder[0] == 0)
				{
					Msg("! sandbox_remove <foldername>");
					return;
				}
				RemoveLevel(folder);
				Msg("* sandbox_remove: removed '%s'", folder);
			}

			void Info(TInfo& info) override
			{
				xr_strcpy(info, "<foldername> - remove a generated sandbox level");
			}
		};
	}

	void RegisterConsoleCommands()
	{
		using namespace ConsoleCommands;
		CMD1(CCC_SandboxBuild, "sandbox_build");
		CMD1(CCC_SandboxRemove, "sandbox_remove");
	}
}
