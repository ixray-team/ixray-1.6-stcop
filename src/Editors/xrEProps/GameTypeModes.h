#pragma once

#include "../../xrServerEntities/gametype_chooser.h"

namespace GameTypeEditor
{
	struct GameMode
	{
		u16 Id;
		const char* Name;
	};

	inline constexpr GameMode Modes[] =
	{
		{ eGameIDSingle, "Single" },
		{ eGameIDDeathmatch, "DM" },
		{ eGameIDTeamDeathmatch, "TDM" },
		{ eGameIDArtefactHunt, "AH" },
		{ eGameIDCaptureTheArtefact, "CTA" },
		{ eGameIDDominationZone, "DZ" },
		{ eGameIDCapturePoints, "CP" },
		{ eGameIDFreeMP, "FMP" },
	};
}
