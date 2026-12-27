#pragma once

#include "SandboxTerrain.h"
#include "EmbeddedLevelResources.h"
#include "../xrEngine/LevelResources.h"

// Procedural sandbox level builder.
// Writes a level bundle in the isolated appdata profile and registers its bytes
// under the stock level paths without modifying installed game data.
namespace Sandbox
{
	// Writes the bundle under $appdata$/levels/<folderName>/ and registers its bytes
	// under the stock level paths while registration is alive.
	//   always:      level.ltx
	//   Collision:   level.cform
	//   AiMap:       level.ai
	//   PatrolPaths: level.game
	bool	BuildLevel(const STerrainParams& terrain, const char* folderName, const Flags32& resourceMask, EmbeddedLevelRegistration& registration);
	xr_string LevelDirectory(const char* folderName);
	// Best-effort delete of the generated folder.
	void	RemoveLevel(const char* folderName);
	void	RegisterConsoleCommands();

	// Writes level.ai (XRAI_LARGE_VERSION: hdrNODES + raw LevelGraph::CVertex
	// array) for the regular node grid derived from the terrain params.
	// Exposed for the self-tests; BuildLevel uses it internally.
	bool	WriteLevelAi(const STerrainParams& terrain, const char* outputPath);
	// Writes level.game (patrol paths, CPatrolPathStorage::load_raw format)
	// into an arbitrary writer. Exposed for the self-tests.
	void	WriteLevelGame(IWriter& writer, const STerrainParams& terrain);
}
