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

## Third-person weapon animations

`animation_slot` selects the legacy weapon pose. Stalkers index `animations/collections/weapon_names.json` (stock slots 0–10) and `weapon_action_names.json`. The actor uses `SActorState::m_torso`. Keep the legacy slot when adding a profile through `actor_animation_slot`, `actor_animation_slot_reload` or the launcher overrides. These optional profiles are resolved by `WorldTorso` when `[world_torso]` is enabled.

The numeric suffix of a reload clip identifies its stage. The table shows how a three-stage reload uses the available clips in each standing or crouched bank when no profile overrides them.

| Available suffixes | Begin | Insert | End |
| --- | --- | --- | --- |
| 0, 1, 2 | 0 | 1 | 2 |
| 0, 2 | 0 | 0 | 2 |
| 0, 1 | 0 | 1 | 0 |
| 0 | 0 | 0 | 0 |
| None | Weapon pose | Weapon pose | Weapon pose |

A paired profile clip or an exact profile stage can supply a missing legacy stage. If neither bank has a reload, the stalker falls back to its normal weapon pose, then to an unarmed pose. The weapon state machine still controls cartridge insertion and completion. Draw and holster keep dense lists for random selection.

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

`CUIRankingWnd` reads the favorite icon's `use_3d` XML attribute, defaulting to `Enable3DIcons`. An explicit `3d_static_enabled` in the weapon section overrides both settings. The 3D model path does not require upgrade icon coordinates. Missing or unsuitable models fall back to the 2D upgrade atlas when all four coordinates are available; stale models are released before that fallback.

`set_best_monster` stores the exact ALife section and stock fallback artwork profile. `misc/pda_statistics.ltx` optionally overrides the comparison rank and each UI texture independently. Missing texture keys select the stock fallback; empty keys disable that layer in `CUIRankingWnd`. Overrides do not alter the creature's ALife rank or retroactively recompute saved statistics.

`CGrenade::Throw` records the thrower as the explosion initiator. `CGrenade::Destroy` preserves it; `CExplosive::Initiator` falls back to the explosive's own ID when no initiator exists. Explosion event packets and blast hits carry that initiator, allowing the death callback to credit player kills. This does not resolve the separate favorite-weapon attribution limitation.

Both `save`/`load` and `Serialize` persist the section, comparison rank, fallback profile and weapon counters. The legacy weapon count uses `u16`. Earlier statistics save layouts are unsupported; start a new game.

## Living entity weapon modifiers

`CEntityAlive::WeaponModifierCoefficients` stores nine coefficients in `WeaponModifiers::WpnModifierType`, a `FixedVector<float, WeaponModifier::eWpnModifierTypeMax>`. `WeaponModifier` uses `u32` as its underlying type, so coefficients are indexed directly without casts. The constructor sets the vector size and initializes every coefficient to `1.0`; subsequent changes persist until they are explicitly replaced or loaded from an entity save. Lua reads them through `actor:get_weapon_modifier(modifier)` and assigns them through `actor:set_weapon_modifier(modifier, value)`, with a `wpn_modifiers.*` constant as `modifier`; the getter and setter bind `CScriptGameObject::GetWeaponModifier` and `SetWeaponModifier`. String lookup is not exposed. See the [modder guide](../docs/main/en/weapon-system/actor-weapon-modifiers.md) for all constants and examples.

`CEntityAlive::save(NET_Packet&)` writes all nine coefficients directly with `w_float` after `conditions().save`. `CEntityAlive::load(IReader&)` reads them directly with `r_float` after `conditions().load`. The fixed layout is nine consecutive floats (36 bytes) in `WeaponModifier` order, with no signature, count or legacy-format detection. The actor does not serialize a second copy. Changing the owner class, enum order or count changes the save format. Earlier actor-only saves and saves without these values are incompatible; start a new game.

`CGameObject::net_Save` serializes the entity before `CScriptBinder::save`; `net_Load` restores it before `CScriptBinder::load`. The loader assigns stored values directly. `CEntityAlive::SetWeaponModifier` clamps the incoming value once with `clamp(Value, 0.001f, FLT_MAX)` and assigns it by enum index. Lua validates the `CEntityAlive` receiver and enum ID. The standard clamp does not normalize NaN.

`CWeapon::OnH_A_Chield` caches the living owner and binds the shooting object's coefficient pointer directly to that owner's public storage. Detachment, destruction and owner release clear the cached owner and restore a shared neutral set. Bullet creation, base dispersion and shot intervals dereference the coefficient pointer without owner lookup or type checks. Camera recoil reads `weapon->Owner()->WeaponModifierCoefficients` through a const reference to the live container and directly multiplies each pattern offset by `eRecoilCoeff`. Crosshair inertion also multiplies its base value directly by the cached owner's coefficient. Damage, impulse, bullet speed and base dispersion use direct multiplication at their call sites; only `ApplyRecoilKick` remains as an `ICF` helper for accumulated recoil and angle limits.

Sources: [entity save/load and initialization](../../src/xrGame/entity_alive.cpp), [entity accessors](../../src/xrGame/entity_alive.h), [coefficient definitions](../../src/xrGame/WeaponsModifiers.h), [owner binding](../../src/xrGame/Weapon.cpp), [Lua constants](../../src/xrGame/script_game_object_script.cpp), [Lua methods](../../src/xrGame/script_game_object_script3.cpp), [binder serialization order](../../src/xrGame/GameObject.cpp).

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
