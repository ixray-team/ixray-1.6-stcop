#include "SteamOverlay.h"

#include "../xrEngine/stdafx.h"

// Steamworks has no Android build: the overlay stays inactive there.
#ifndef IXR_ANDROID
#	include <steam/steam_api.h>
#endif

CSteamOverlay::CSteamOverlay() = default;

void CSteamOverlay::BeginPlay()
{
#ifdef IXR_ANDROID
	return;
#else
	bool HasEntryFile = std::filesystem::exists("steam_appid.txt");
	if (!HasEntryFile)
	{
		// FX: Если нет `steam_appid.txt` - не запускаем стим
		return;
	}

	Created = SteamAPI_Init();

	if (Created)
	{
		Msg("Started steamworks mode!");
		auto AppID = SteamUtils()->GetAppID();

		CurrentAppID = (ESteamAppID)AppID;
	}
#endif
}

void CSteamOverlay::EndPlay()
{
#ifndef IXR_ANDROID
	if (Created)
	{
		SteamAPI_Shutdown();
		Created = false;
	}
#endif
}

CSteamOverlay::~CSteamOverlay()
{
	EndPlay();
}
