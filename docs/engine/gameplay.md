# Gameplay

`xrFactory_Create` (`src/xrGame/xrGame.cpp`) → `object_factory().client_object(clsid)`. Server half is `CSE_*` in `src/xrServerEntities`. Client half is `C*` in `src/xrGame`. Saves write the server object. Per-frame behavior is the client class.

| Object | Lifetime | Owns |
| --- | --- | --- |
| `CGamePersistent` | application (stage 5 to shutdown) | menu, `CEnvironment`, ambient FX, intro, DOF. `OnFrame` runs on the menu |
| `CLevel` (`g_pGameLevel`) | one map | objects, in-process `xrServer`, net queue, bullets, map, AI link |

`IGame_Persistent::Start` splits `spawn/game_type/alife/new_or_load` on `/`. Single-player ALife: `alife` + `single`.

## Level load

`CLevel::net_Start` pushes `g_loading_events`. One step per `on_idle`. Failure sets `net_start_result_total = false`; connection-dependent steps skip their work, while `net_start6` still clears/loads the bullet manager and calls `LoadEnd`.

| Step | Work |
| --- | --- |
| `net_start1` | `xrServer` if single, else `xrGameSpyServer`. Resolve level id |
| `net_start2` | `Server->Connect`, `SLS_Default` |
| `net_start3` | port, password, cdkey onto client options |
| `net_start4` | pop self, queue `net_start_client1`…`6`, return false |
| `net_start5` | `M_CLIENTREADY` |
| `net_start6` | bullet manager, `pApp->LoadEnd` |

Client steps load geometry, AI, connection state, and objects in `Level_network_start_client.cpp`.

## `CLevel::OnFrame`

Primary thread, `seqFrame`, `src/xrGame/Level.cpp`:

1. Feel-touch, `BulletManager`
2. On disconnect: `Event.Defer("kernel:disconnect")`, return
3. `ClientReceive`, `ProcessGameEvents`, correction if `m_bNeed_CrPr`
4. `seqParallel` ← `CMapManager::Update` (clients)
5. inherited `OnFrame` and environment game time
6. Queue `CLevelSoundManager::Update` and `CLevel::script_gc` in `seqParallel`; `GameThread` runs them. `script_gc` updates the level script process, physics commanders, and Lua GC. Electronics updates run after queuing those delegates.

`CPHWorld::OnFrame` steps ODE. Game code uses `CPHShell` / `IPHWorld`. Sub-rate work: `ISheduled` on `Engine.Sheduler` (`GameThread`).

## AI

`ai()` lazily creates `CAI_Space` (`ai_space_inline.h`). `CAI_Space::load` / `unload` replace level graph/door data and clear cover data; the service itself is not recreated for each map.

| Accessor | Data |
| --- | --- |
| `game_graph` | locations across levels |
| `level_graph` | walk nodes |
| `cross_table` | level vertex → game vertex and distance |
| `cover_manager` | cover |
| `patrol_paths` | patrols |
| `ef_storage` | planner evaluators |
| `alife` | `CALifeSimulator` if this session is ALife |
| `moving_objects`, `doors` | path blockers |
| `script_engine` | Lua |

Stalkers: `CActionPlanner` + `stalker_*` (movement, combat, objects, sound memory, visual memory). Monster behavior uses state managers in `ai/monsters`. Path and cover queries go through `ai()`.

ALife: offline = `CSE_*` only, online = client entity. `CALifeUpdateManager` spends a per-frame budget. Switch distance is on the simulator, not `CLevel::OnFrame`.

### ALife online transitions during play

After loading in local single-player, the ALife switch manager admits one queued unit per device frame. For ordinary squads, the first member switches on the squad's admission frame and the remaining members follow in order. Each admitted creature spawns its entire inventory in native parent-before-child order. `CGamePersistent::OnFrameMT` services the queue after the Framework hook. [Switch manager](../../src/xrGame/alife_switch_manager.cpp) · [Game thread hook](../../src/xrGame/GamePersistent.cpp) · [Inventory transition](../../src/xrGame/alife_trader_abstract.cpp)

The squad goes online as a server entity before all members go online. Server membership and IDs are available synchronously. Server callers can inspect each member's `online` flag. Client code requires a successful client object lookup. Native position updates follow a materialized living member and preserve the squad's last position if none is available. The logical commander ID still follows native roster order. [Online/offline group](../../src/xrGame/alife_online_offline_group.cpp) · [Legacy group](../../src/xrGame/alife_group_abstract.cpp)

The default classifier keeps story-linked and scripted squads together. A supported local SGM session can enable the quest-readiness contract through `alife():set_quest_squad_staging_enabled(true)`. Once enabled, Lua story aliases and plain route lists allow member pacing. Native story identities, executable routes, death effects, forced transitions, direct member registration, startup and precaching retain their synchronous paths. [Switch manager](../../src/xrGame/alife_switch_manager.cpp) · [Forced transition](../../src/xrGame/alife_dynamic_object.cpp) · [Level startup](../../src/xrGame/Level_start.cpp)

The object registry keeps an indexed runtime queue. Each grouped admission checks current membership and the squad's native offline conditions. Switching offline or removing a group cancels its pending members. Saving preserves the native squad roster and member state. A fresh registry after loading allows the next ALife scan to reconstruct eligible transitions. [Object registry](../../src/xrGame/alife_object_registry_inline.h) · [Save loading](../../src/xrGame/alife_storage_manager.cpp)

`alife():squad_client_state(id)` reports `ready`, `pending`, `offline` or `missing`. Only the outer client packet drain confirms readiness. A queued group, a member still in flight, and a failed expected client spawn remain pending. Quest scripts may use the member query and packet progress signal to deliver effects to available clients. Runtime readiness is rebuilt from ALife after loading. [Switch manager](../../src/xrGame/alife_switch_manager.cpp) · [Client packet drain](../../src/xrGame/Level.cpp)

## Damage compatibility

`[gameplay] BalanceMode` in `engine_external.ltx` selects `auto`, `soc`, `cs`, or `cop` at startup. In `auto`, condition and artifact formulas follow `Platform`, actor armor retains configuration-based detection, and NPC armor retains the `hit_fraction_npc` / `game_materials` selection. An explicit mode selects the corresponding actor and NPC armor formula as well. On `Platform = soc` with `BalanceMode = cop`, belt artifacts contribute `1 - immunity` from their configured damage multipliers to the CoP formula. Switching balance modes can require rebalancing item, weapon and immunity settings.

SoC belt artifact hit immunities are summed as multipliers; the resulting factor is clamped to zero, so stacked artifacts cannot turn a hit into healing. Booster immunity bonuses are clamped the same way, and the two-hits-death rescue never raises health above its pre-hit value. CS subtracts configured artifact absorption and clamps the result to zero without condition scaling. In both modes the original continuous artifact effects are independent of condition. For direct radiation hits, SoC and CS add the post-equipment hit to radiation without applying the actor's radiation immunity. SoC psychic hits apply the immunity twice to psy health without directly reducing health or power; chemical hits create wounds without direct health loss. CS chemical and both games' strike hits can create wounds. Damage preview for the Lua hit callback does not wear equipment in any mode; the actual hit applies wear once. Without an outfit, movement power loss is not halved.

Numerical regression examples and balance mode parsing are in `src/test/LegacyHitBalanceTests.cpp` (`IXRAY_TESTS`). Modder reference: [English](../docs/main/en/main/engine-extension-configuration.md) / [Russian](../docs/main/ru/main/engine-extension-configuration.md).

## Lua

`CScriptEngine` (`src/xrScripts/script_engine.h`): one LuaJIT state, `CScriptProcess` list. `CLevel::OnFrame` queues `CLevel::script_gc`; it updates the level process on `GameThread`.

Export: `DECLARE_SCRIPT_REGISTER_FUNCTION` plus `*_script.cpp`. Common scripts: `gamedata/scripts`. Addon init: `AddonInfo::ScriptInit`. Mod callbacks: `[callbacks]` in `game_global.ltx`. IXR framework frame hook: `IGame_Persistent::ixr_framework_onframe`.

Luabind allocations use `Memory` in game mode; the Lua VM is created with `luaL_newstate()`. Level GC is `lua_gc(..., LUA_GCSTEP, psLUA_GCSTEP)` in `CLevel::script_gc` on `GameThread`. `IXRAY_LDEBUG` sets `LUABIND_DEBUG_SCRIPTS`; LuaPanda is loaded in `lua_ext.cpp` when `socket.lua` loads successfully.

## PDA statistics

Modder reference: [PDA statistics](../docs/main/ru/gameplay/general/pda-statistics.md). This applies to the common `gamedata` scripts; the CoC, CS and SoC script sets have separate implementations.

`xr_statistic.set_best_weapon` groups positive hit callback amounts by full item section, with one optional `parent_section` redirect. The guard uses the native `game_object:is_weapon()` predicate (firearms, melee weapons and hand grenades), independent of Lua class tables initialized by a startup callback. Attribution still uses the actor's active item at impact. The stock death callbacks also contribute a synthetic hit of amount `1`.

`CUIRankingWnd` reads the favorite icon's `use_3d` XML attribute, defaulting to `Enable3DIcons`. The 3D model path does not require upgrade icon coordinates. Missing or unsuitable models fall back to the 2D upgrade atlas when all four coordinates are available; stale models are released before that fallback.

`set_best_monster` stores the exact ALife section and stock fallback artwork profile. `misc/pda_statistics.ltx` optionally overrides the comparison rank and each UI texture independently. Missing texture keys select the stock fallback; empty keys disable that layer in `CUIRankingWnd`. Overrides do not alter the creature's ALife rank or retroactively recompute saved statistics.

`CGrenade::Throw` records the thrower as the explosion initiator. `CGrenade::Destroy` preserves it; `CExplosive::Initiator` falls back to the explosive's own ID when no initiator exists. Explosion event packets and blast hits carry that initiator, allowing the death callback to credit player kills. This does not resolve the separate favorite-weapon attribution limitation.

Both `save`/`load` and `Serialize` persist the section, comparison rank, fallback profile and weapon counters. The legacy weapon count uses `u16`. Earlier statistics save layouts are unsupported; start a new game.

## Files

| Area | Path under `src/xrGame` |
| --- | --- |
| Player | `Actor.*`, `actor_script.cpp` |
| HUD weapons | `HudItem.*`, `player_hud.*` |
| Weapons | `Weapon.*`, `WeaponMagazined.*` |
| Inventory | `inventory*.*`, `InventoryOwner.*` |
| Items | `InventoryItem.*`, `GameObject.*` |
| Stalkers | `ai/stalker/`, `Legacy/StalkerPlanner/`, `stalker_*.cpp` |
| Zones | `*Zone.*` |
| Dialogs, tasks | `PhraseDialog*`, `GameTask*` |
| UI | `ui/` (widgets in `src/xrUI`) |
| Saves | `alife_storage_manager.*`, `saved_game_wrapper.*`, `autosave_manager.*` |

Spawnable class: `CSE_*`, client class, `CLASS_ID`, factory registration, script export. Helper types used only by the actor skip the factory.

## Multiplayer

`IXRAY_MP`: `xrServer` exe, `xrServerCLI`, `xrGameSpy`, `xrRender_DS0`. `net_start1` creates `xrGameSpyServer` for non-single server options; `CLevel::OnFrame` sets `rsDisableObjectsAsCrows` when `GameID() != eGameIDSingle`. Modes: `game_cl_*` / `game_sv_*`.

Single-player `xrServer` is compiled into `xrGame` and builds without `IXRAY_MP` (when `IXR_TEST_CI` includes `xrGame`). Missing `xrGameSpy.dll` is ignored.

Sources: [level tick and Lua GC](../../src/xrGame/Level.cpp), [level loading](../../src/xrGame/Level_start.cpp), [client loading](../../src/xrGame/Level_network_start_client.cpp), [save storage](../../src/xrGame/alife_storage_manager.cpp), [AI cross-table](../../src/xrEngine/AI/game_level_cross_table.h).
