#include "xrCore.h"
#include "Insights.h"
#include "IconsFontAwesome7.h"
#include "font/fa7.h"
#include "misc/freetype/imgui_freetype.h"

#include <algorithm>
#include <cmath>

#include <SDL3/SDL_main.h>
#include <imgui.h>
#include <imgui_user.h>

#include "../../Editors/xrEUI/imgui_impl_sdl3.h"
#include "../xrLevelBuilder/UI/imgui_impl_sdlrenderer3.h"

// xrInsights [capture.ixtrace | folder]
int main(int argc, char* argv[])
{
	Debug._initialize(false);
	Core._initialize("xrInsights", nullptr, false);

	if (!SDL_Init(SDL_INIT_VIDEO | SDL_INIT_EVENTS))
	{
		Msg("! xrInsights: SDL_Init failed: %s", SDL_GetError());
		Core._destroy();
		return 1;
	}

	SDL_Window* Window = SDL_CreateWindow("IX-Ray Insights", 1600, 900, SDL_WINDOW_RESIZABLE | SDL_WINDOW_HIGH_PIXEL_DENSITY | SDL_WINDOW_HIDDEN);
	SDL_Renderer* Renderer = Window != nullptr ? SDL_CreateRenderer(Window, nullptr) : nullptr;
	if (Renderer == nullptr)
	{
		Msg("! xrInsights: cannot create the window: %s", SDL_GetError());
		SDL_Quit();
		Core._destroy();
		return 1;
	}

	SDL_SetRenderVSync(Renderer, 1);
	SDL_SetWindowPosition(Window, SDL_WINDOWPOS_CENTERED, SDL_WINDOWPOS_CENTERED);
	SDL_ShowWindow(Window);

	ImGui::CreateContext();
	ImGuiIO& Io = ImGui::GetIO();
	Io.ConfigFlags |= ImGuiConfigFlags_NavEnableKeyboard | ImGuiConfigFlags_DockingEnable;
	Io.IniFilename = "xrInsights.ini";
	XRay::ImGui::MakeEditorTheme();
	{
		// A readable system UI font scaled by the display (the built-in pixel font is tiny on large screens),
		// with Font Awesome icons merged in (the same solid set as the editors).
		const float DisplayScale = std::max(SDL_GetDisplayContentScale(SDL_GetDisplayForWindow(Window)), 1.0f);
		const float FontSize = std::round(15.0f * DisplayScale);
		// Roboto Mono (the editors' font) is copied next to the program at build time; system fonts are fallbacks.
		string_path BundledFont = {};
		xr_sprintf(BundledFont, "%srobotomono.ttf", SDL_GetBasePath() != nullptr ? SDL_GetBasePath() : "");
		const char* FontPaths[] = {
			BundledFont,
			"C:/Windows/Fonts/segoeui.ttf",
			"/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf",
			"/usr/share/fonts/TTF/DejaVuSans.ttf",
			"/usr/share/fonts/dejavu/DejaVuSans.ttf",
			"/System/Library/Fonts/Supplemental/Arial.ttf",
			"/Library/Fonts/Arial.ttf",
		};
		// FreeType with light (vertical-only) hinting keeps stems on the pixel grid, so text stays sharp at any size.
		Io.Fonts->SetFontLoader(ImGuiFreeType::GetFontLoader());
		Io.Fonts->FontLoaderFlags = ImGuiFreeTypeLoaderFlags_LightHinting;
		ImFontConfig UiConfig = {};
		UiConfig.PixelSnapH = true;
		ImFont* UiFont = nullptr;
		const char* FontPathUsed = nullptr;
		for (const char* Path : FontPaths)
		{
			if (SDL_GetPathInfo(Path, nullptr))
			{
				UiFont = Io.Fonts->AddFontFromFileTTF(Path, FontSize, &UiConfig, Io.Fonts->GetGlyphRangesCyrillic());
				if (UiFont != nullptr)
				{
					FontPathUsed = Path;
					break;
				}
			}
		}
		float IconSize = FontSize * 0.8f;
		if (UiFont == nullptr)
		{
			ImFontConfig DefaultConfig = {};
			DefaultConfig.SizePixels = std::round(13.0f * DisplayScale);
			Io.Fonts->AddFontDefault(&DefaultConfig);
			IconSize = DefaultConfig.SizePixels * 0.85f;
		}
		static const ImWchar IconRanges[] = { ICON_MIN_FA, ICON_MAX_FA, 0 };
		ImFontConfig IconConfig = {};
		IconConfig.MergeMode = true;
		IconConfig.PixelSnapH = true;
		IconConfig.GlyphMinAdvanceX = IconSize * 1.2f;
		Io.Fonts->AddFontFromMemoryCompressedTTF(FontAwesome_compressed_data, FontAwesome_compressed_size, IconSize, &IconConfig, IconRanges);

		// The SDL renderer backend bakes the atlas once, so a larger size must be its own font: scaling the
		// regular one stretches its bitmap and blurs it.
		if (UiFont != nullptr)
		{
			const float TitleSize = std::round(FontSize * 1.75f);
			Insights::g_TitleFont = Io.Fonts->AddFontFromFileTTF(FontPathUsed, TitleSize, &UiConfig, Io.Fonts->GetGlyphRangesCyrillic());
			ImFontConfig TitleIcons = IconConfig;
			TitleIcons.GlyphMinAdvanceX = TitleSize;
			Io.Fonts->AddFontFromMemoryCompressedTTF(FontAwesome_compressed_data, FontAwesome_compressed_size, TitleSize * 0.8f, &TitleIcons, IconRanges);
		}
		ImGui::GetStyle().ScaleAllSizes(DisplayScale);
	}
	ImGui_ImplSDL3_InitForSDLRenderer(Window, Renderer);
	ImGui_ImplSDLRenderer3_Init(Renderer);

	{
		Insights::InsightsApp App(Window);
		if (argc > 1)
		{
			App.RequestOpen(argv[1]);
		}

		bool Done = false;
		while (!Done && !App.QuitRequested())
		{
			SDL_Event Event;
			while (SDL_PollEvent(&Event))
			{
				ImGui_ImplSDL3_ProcessEvent(&Event);
				if (Event.type == SDL_EVENT_QUIT || (Event.type == SDL_EVENT_WINDOW_CLOSE_REQUESTED && Event.window.windowID == SDL_GetWindowID(Window)))
				{
					Done = true;
				}
				else if (Event.type == SDL_EVENT_DROP_FILE && Event.drop.data != nullptr)
				{
					App.RequestOpen(Event.drop.data);
				}
			}

			if (SDL_GetWindowFlags(Window) & SDL_WINDOW_MINIMIZED)
			{
				SDL_Delay(50);
				continue;
			}

			ImGui_ImplSDLRenderer3_NewFrame();
			ImGui_ImplSDL3_NewFrame();
			ImGui::NewFrame();
			App.Frame();
			ImGui::Render();

			SDL_SetRenderDrawColor(Renderer, 18, 18, 22, 255);
			SDL_RenderClear(Renderer);
			ImGui_ImplSDLRenderer3_RenderDrawData(ImGui::GetDrawData());
			SDL_RenderPresent(Renderer);
		}
	}

	ImGui_ImplSDLRenderer3_Shutdown();
	ImGui_ImplSDL3_Shutdown();
	ImGui::DestroyContext();
	SDL_DestroyRenderer(Renderer);
	SDL_DestroyWindow(Window);
	SDL_Quit();
	Core._destroy();
	return 0;
}
