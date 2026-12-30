# AGENTS.md

C++23 X-Ray 1.6 fork. Engine internals: [docs/engine](docs/engine/README.md). Style: [docs/engine/style.md](docs/engine/style.md), [doc/code-style-cpp.md](doc/code-style-cpp.md). Modder wiki: [ixray-team.github.io](https://github.com/ixray-team/ixray-team.github.io), a separate repository.

`xrEngine.exe` is `src/xrPlay`. `xrEngineCore.dll` is `src/xrEngine`. Startup project: `xrEngine`.

| Path | Binary | Owns |
| --- | --- | --- |
| `src/xrPlay` | `xrEngine.exe` | `CApplication::Run`, SDL window |
| `src/xrCrashDumpHelper` | `xrCrashDumpHelper.exe` | Crash dump helper process (Windows, no engine/profiler dependencies) |
| `src/xrCore` | `xrCore.dll` | `Memory`, `FS`, `CInifile`, log, `xrDebug`, addons |
| `src/xrEngine` | `xrEngineCore.dll` | `Device`, loop, input, console, scheduler, `CEngineAPI` |
| `src/xrRHI` | `xrRHI.dll` | D3D9 and D3D11 backends (`D3D9/`, `D3D11/`); Linux uses DXVK Native |
| `src/Layers/xrRenderPC_R1` | `xrRender_R1.dll` | D3D9 static lighting (`renderer_r1`) |
| `src/Layers/xrRenderPC_R2` | `xrRender_R2.dll` | D3D9 dynamic lighting (`renderer_r2`) |
| `src/Layers/xrRenderPC_R4` | `xrRender_R4.dll` | D3D11 dynamic lighting (`renderer_r4`) |
| `src/Layers/xrRender`, `xrRenderDX9`, `xrRenderDX10` | Shared renderer sources | Common scene, resources, blenders, and DX9/DX11 code compiled into renderer DLLs |
| `src/Layers/xrRenderDS_R0` | `xrRender_DS0.dll` | Dedicated server (`IXRAY_MP`) |
| `src/xrGame` | `xrGame.dll` | Level, actor, AI, ALife, weapons, `*_script.cpp` |
| `src/xrScripts` | `xrScripts.dll` | LuaJIT + luabind. `ai().script_engine()` |
| `src/xrPhysics` | `xrPhysics.dll` | ODE via `CPHWorld` / `CPHShell` |
| `src/xrSound` | `xrSound.dll` | OpenAL audio, Ogg/Vorbis |
| `src/xrUI` | `xrUI.dll` | XML widgets |
| `src/xrNetServer` | `xrNetServer.dll` | Packets |
| `src/xrServer`, `src/xrGameSpy` | exe / dll | `IXRAY_MP` only |

Keep dependencies downward. Do not add game or renderer implementation dependencies to `xrCore`; existing collision code uses shared render interfaces from `src/Include/xrRender`.

Coordinate system: left-handed (LH), with +Y pointing up.

## Frame

`CApplication::Run` → `BeginPlay` → `InitEngine` → `MigrateToGameWindow` → `EngineLoopAndDestroy` → `Device.Run` → `message_loop` (SDL, then `on_idle`).

`on_idle` (`src/xrEngine/device.cpp`): if `g_loading_events` is non-empty, run one functor and `LoadDraw`. Else launch `PreRenderThread` (`seqParallelRender`, rain, particles), run `FrameMove` (`seqFrame`) on the primary thread, launch `GameThread` (scheduler, `seqFrameMT`, `seqParallel` including level scripts/GC, sound events), and process `seqRender` on the primary thread. Wait for secondary tasks before `EndRender`.

`NEW_INSTANCE(clsid)` → `xrFactory_Create` in `xrGame`.

## Edit map

| Change | File |
| --- | --- |
| Boot, console, input, dt | `src/xrEngine/x_ray.cpp`, `device.cpp`, `XR_IOConsole.cpp` |
| Render passes | `src/Layers/xrRenderPC_R1/FStaticRender.cpp`, `src/Layers/xrRenderPC_R2/r2_R_render.cpp`, `src/Layers/xrRenderPC_R4/r4_R_render.cpp` |
| Renderer selection / API | `src/xrEngine/EngineAPI.cpp`, `xr_ioc_cmd.cpp`, `Device_create_render.cpp` |
| Shared render resources / blenders | `src/Layers/xrRender`, `src/Layers/xrRenderDX9` |
| GPU | `src/xrRHI` |
| Actor, inventory, weapons | `Actor.*`, `inventory*.*`, `Weapon*` |
| Stalker AI | `src/xrGame/ai/stalker`, `Legacy/StalkerPlanner`, `stalker_*`, `cover_manager.*`, `ai_space.*` |
| ALife | `alife_*` |
| Level tick / net | `Level.cpp`, `Level_start.cpp` |
| Lua binding | `src/xrScripts`, matching `*_script.cpp` |
| Physics | `PHWorld.*`, `PHShell.*` |
| Files, ltx, DLTX, addons | `LocatorAPI.*`, `xr_ini.*`, `xrAddons.*` |

## ImGui editors and utilities

In-game ImGui tools live in `src/xrGame/ImUtils` (editors, panels, picking, gizmo) plus `src/xrGame/LevelInspector.*`; shell-level tools are in `src/xrPlay/UI*.cpp`. They are opened from **Game → Editors** and require `DEBUG_DRAW`; `Alt` toggles mouse capture. The manager removes only its own `NoInputs` blocks before drawing when capture is restored, preserving intentional input-free overlays.

Documentation is part of the change:

- Before changing an in-game ImGui editor or utility, read its document in `docs/engine/` (index: [docs/engine/README.md](docs/engine/README.md)) and start the research there instead of re-deriving behavior from the sources. Existing examples: [docs/engine/ai-grid-editor.md](docs/engine/ai-grid-editor.md), [docs/engine/cinema-film-maker-editor.md](docs/engine/cinema-film-maker-editor.md).
- Every change to such an editor must update its document in the same change: what the tool does, its controls, data sources (ltx/configs), limitations, and the post-build check list. The document is written for people who use the tool (modders), so keep it behaviour-level: no class names, function names or engine internals — those stay in the sources.
- If the document does not exist yet, create `docs/engine/<tool>.md` and add it to the [docs/engine/README.md](docs/engine/README.md) table, so later work on that tree, on new features, or on new ImGui utilities starts from the written contract.

## Parallel viewers

Viewer sessions in `src/xrGame/ImUtils/Viewer` are created on the first menu/console request, not at DLL initialization. The main level and a viewer run on the primary thread through scoped context lending; worker threads must not observe borrowed global services. Each session owns its level, AI/script, physics, HUD, inspector and R4 scene state, with synchronized shared assets. This is not process isolation. GameThread's SEH logger and stack walk are `IXR_WINDOWS`-only; other platforms call `GameThreadBody()` directly. R4's null-shader stack capture is also Windows-only. Non-Windows R4 uses no-op DLSS/FSR fallbacks rather than requiring vendor SDKs. `ViewerRenderer.cpp` is excluded from unity builds so native D3D11 headers can precede the platform compatibility layer on non-Windows.

Lua processes/threads retain their owning engine; debug hooks, error reporting, and log-buffer writes use that owning engine/storage, not the active viewer or a null global pointer. Primary callbacks and editor context lending restore the level's actor, AI, script, physics, HUD/UI, spatial databases, environment, renderer and HUD flags through `SLevelServices`, not borrowed viewer globals. Keep asynchronous primary ALife loading on its worker with its own VM instead of serializing it through the viewer. Primary single-player level workers must not enter ALife's Lua VM: script-bound upgrade/electronics managers are created by `OnAlifeSimulatorLoaded` on the ALife thread after its script work, while geometry and AI preload remain asynchronous. Failed asynchronous server connection is reported and joined before level teardown. Collision group ids and their masks remain valid for the process lifetime: creating another physics world must not reset the allocator. `physics_group_lifetime` covers existing-shell registration and concurrent allocation. `physics_list_membership` covers shared indices across active, frozen and recently-disabled lists; removal also clears the corresponding frozen registration so resuming a world cannot retain a destroyed object.

Resource masks distinguish ready, not-loaded, missing and failed resources. Missing optional geometry, AI-map, graph, waypoints or HUD degrades the relevant feature without a fatal load. Spawn/client-data versions select object-ID widths; legacy looped-sound data is accepted only after validating its following marker. Sound-geometry swaps synchronize with audio/game queries using the geometry lock and per-thread colliders. NPC path/death recovery uses the entity's own graph position and actor cast, never a foreign player or an absent client owner. Keep upstream asynchronous level loading and AI preload; a viewer pumps equivalent stages under its owner instead of replacing the primary path. Cylinder/ray intersection rejects degenerate or nonfinite inputs before normalization, with `cylinder_degenerate_intersections` covering those cases and an ordinary wall hit.

Use `docs/engine/level-viewer.md` for controls, memory/history and checks. Missing smart-cover Lua descriptions, transitions and actions are checked before iteration; `smart_cover_missing_data` covers the no-table path, while the stock lifetime fixture remains CoP-only. Lifecycle/UI probes cover all viewers, save/load and Zaton-Jupiter-Pripyat transitions. In CoP and Clear Sky, each viewer uses its session API to enable Zones/Restrictors/Smart terrains while the explicitly captured primary inspector renders the same overlays, then checks opposite-direction toggles and state restoration; a non-UI inspector destructor must not unregister the primary inspector window. R1/R2 and full campaign completion are not guaranteed. Patrol paths have one shared ownership chain from storage through script parameters/actions to client and ALife movement managers; legacy raw setters only resolve existing registry owners and never adopt raw pointers. `viewer_patrol_soak_test` verifies this ownership, all Zaton smart terrains and stock snork storage/offline/death teardown while the sandbox remains active. `simulation_stress_test` adds accelerated virtual-time and real-time endurance runs with actual ALife/Lua/switch counters, mandatory job/combat checks and rotating save checkpoints; accelerated time is not a frame-accurate replay or a crash-free guarantee. ALife target selection rejects objects without the complete Lua target contract and uses the squad as the safe fallback. Smart-cover activation clears a stale destination only while the NPC is outside a cover. Creature death state is updated before killer attribution, and stale killer metadata on a living creature is canonicalized during load/save; `simulation_target_contract`, `reach_task_missing_commander` and `killer_assignment_lifecycle` cover these regressions, including both soldier fallbacks when a commander is offline or dead. Offline patrol navigation terminates safely for missing/empty paths, invalid start vertices, absent game graphs and terminal vertices without outgoing edges; `alife_patrol_degenerate_paths` covers these cases. Scripted-job probes preserve and restore the selected NPC's invulnerability and offline-switch permission; only the probe NPC is kept alive and online during its temporary job. The temporary job resumes only for the first checkpoint round-trip, then the original job follows ordinary ALife rules including surges and death. Initial probe deaths restore metadata without reactivating dead logic and permit at most three replacements. Stalker animation descriptors are shared with NPCs rather than owned by the registry alone; registry clear must preserve them and copied motion-slot signatures until the NPC releases them. Missing head animations disable only that channel. Native-owned Lua binder wrappers retain their Lua self until `net_Destroy`; the save/load probe forces full garbage collection, resolves that reference and runs the real update with a live NPC, then verifies the animation lifetime with the owning primary ALife context rather than the viewer VM. Skeleton configuration has shared ownership across model pools; releasing the primary scene before a viewer cannot leave a dangling configuration pointer. Viewer HUDs use their own actor's camera for crosshair ray queries and execute the full stock HUD frame, not only the MT half. Font output is flushed inside every HUD render pass and again at each scene boundary, including debug text queued after the HUD, so pending NPC text cannot cross into the next viewport. The lifecycle probe uses real NPC targets in both sessions, validates ray-query ownership and independent player HUD/UI pointers, and requires an empty shared-font queue after rendering. It never treats an actor as an NPC; if the primary game has no live NPC, an existing offline ALife NPC is brought online through the normal switch, while the viewer can use a checked stock non-player section instead of a duplicate player. Autotests finish through the ordinary `quit`/engine teardown, and the in-game HUD is destroyed before the main menu's shared button hints. Quickload preserves world teardown through ALife restart, preventing unregister callbacks from dereferencing destroyed client objects. Map locations and game tasks switch to local fallback storage before clearing simulator initialization and destroying the ALife registry; HUD takes `ui_lock` before `UpdateCS`, matching `CUIZoneMap::Render`; task/minimap updates and registry teardown share `UpdateCS`. Storage pointers are published atomically, loading does not take that lock while the Lua VM may be held, and script-bound managers are released after registry teardown and the initialized flag reset, outside that lock. `map_registry_fallback` covers the local storage fallback without requiring an application or level. Empty level-alias restoration uses retired path storage rather than freeing strings under asynchronous texture workers; `fs_alias_lifetime` covers the replacement and restored path. Procedural terrain uses zero baked vertex-light RGB rather than an extra white lighting term.

Parallel HUD managers must not register their `world_prims` in the global Level Inspector window: their inspector stays session-local and streaming, so it cannot replace or unregister the primary subscription. Live resource checkboxes show the requested mask and a separate factual state. Read that mask with `Resources.test(u32(resource))`; `ResourceStateIndex` is only for request serialization. Procedural `render_scene` controls the runtime terrain rather than attempting to open a nonexistent compiled `level`. Streaming CFORM passes its context to triangle callbacks and tolerates a missing static model. Its lifecycle probe renders without collision, restores collision under the active overlay, and requires real primary/viewer triangle callbacks. The AI-map uses the Level Editor's 90%-cell quads, normal offset, two-sided arrows and transform path. Terrain replacement clears cached object-sector links and marks them `INVALIDSECTOR` under the scheduler lock before deleting the old sector; new runtime terrain also invalidates empty cached sectors. Static projection skips its receiver query while no sectors exist. The resource test waits for the actor's restored sector, not only a successful mesh upload. `ReleaseSessionRender` runs before deleting the session's spatial databases; sector invalidation must never query freed storage. The UI driver toggles all 16 resources and 46 inspector options through actual ImGui input and verifies restoration, not merely window visibility. Spatial-tree traversal holds the database read lock, tolerates an absent actor or uninitialized database, and uses the current level's entity rather than a foreign session's actor; the UI driver requires submitted tree nodes, including a no-actor OGF preview. Fallback probes focus the actual control's window rather than defaulting to the viewer window.

## Autotest

`xrEngine.exe -autotest … -autotest_cmd <cmds>`. `-autotest_cmd` must be last. Flags, exit code, and the renderer selection and motion-vector shader option: [docs/engine/lifecycle.md](docs/engine/lifecycle.md). Long-running drivers with their own checks finish through `Autotest::Complete(passed)` so the process verdict follows the driver and logged errors rather than a fixed frame target. Mouse-driven game tests must run one process at a time because they warp the real SDL pointer and change window focus; do not run two UI drivers concurrently.

Set `IXRAY_UNIT_TEST=ON` to compile in-engine self-tests, real ImGui input/window probes, lifecycle/save/load checks and simulation stress drivers in Debug/RelWithDebInfo. It is independent of `IXRAY_TESTS` (standalone test targets). Test commands, Lua/ALife coverage and `viewer_autorun.ltx` are disabled without `IXRAY_UNIT_TEST`; production sandbox commands remain available. Lifecycle checks run every viewer and top-bar tool with the main game. `menu_only` checks all viewers from the menu and verifies configuration/debug tools plus Cinema Editor's **Load a level** window; tools requiring primary-level data are explicitly skipped there and remain mandatory in-game. Spatial UI assertions distinguish the inspector group as well as the numeric flag, which may overlap between groups. CoP additionally checks Zaton/Jupiter/Pripyat and stock gameplay; other platforms use their own saves/content and skip those CoP-specific probes. A platform without a separate first-person motion model skips only the OMF motion selector after its prerequisite wait, not the remaining tools. The self-test registry applies the same platform rule to CoP-only Lua fixtures and counts them as skipped. Texture Editor checks wait for its real asynchronous scan to finish before closing each viewer, not just for its window to render. Require the logged driver verdict, not merely a process that stayed open.

Use the retail `fsgame.ltx` with `-overlaypath` for isolated profiles; an absolute `-fsltx` changes the filesystem root. Never modify an installed game's `fsgame.ltx` or other retail data for test setup. The overlay rebases appdata, logs, saves, screenshots and downloads, so controlled saves stay in the overlay. Missing stock font/particle aliases fall back to their standard `$game_data$` directories. Viewer coverage must include the default static R4 path without `-r4`, starting from the menu before any primary level loads, as well as dynamic `-r4`. Debug lifecycle requires a completed static-lighting frame in every viewer. A configuration without `DEBUG_DRAW` does not register Viewer tools; use Debug/RelWithDebInfo with `DEBUG_DRAW` for the Viewer matrix and verify ordinary startup separately in Release. Run these menu-first cases for Clear Sky and SoC.

## Implementation and verification order

- Focus on the requested behavior first. Implement it and validate the real game/test scenario on Visual Studio 2022 in the user's current configuration (Debug unless another configuration is requested). Do not spend the investigation on a broad compiler matrix before the feature and its functional tests pass there.
- After the behavior passes on Visual Studio 2022, run the required remaining configurations and WSL GCC/Clang checks. Those checks verify portability; they do not replace the functional tests or excuse unfinished behavior.

## Build

Never build the project unless the user explicitly requests a build. This includes individual targets and test executables. When the user requests a build, start with their current build configuration unless they specify another one. Do not relink a DLL while the game is using it.

CMake ≥ 3.30, x64, output `build/bin/<Config>/`. Details: [docs/engine/build.md](docs/engine/build.md). `IXRAY_OFFLINE=ON` must fail on missing local headers/SDK archives before `file(DOWNLOAD)`; populate dependencies from existing caches rather than allowing network access.

Run the full shared-engine build matrix only when the user explicitly requests it. Before handing off shared engine changes, all six required configurations must pass (and do not relink a DLL while its game is running):

```bat
cmake --build build/x64/Engine-Windows --config Release --target xrEngine
cmake --build build/x64/Engine-Windows --config RelWithDebInfo --target xrEngine
cmake --build build/x64/Engine-Windows --config Debug --target xrEngine
cmake --build build/x64/Engine-NonUnity --config Debug --target xrEngine
cmake --build build/x64/Editors-Windows --config Debug --target LevelEditor
cmake --build build/x64/Utilities-Windows --config RelWithDebInfo --target xrLevelBuilder
```

Before handing off shared-engine changes, also build `xrEngine`, `xrGame`, and `xrRender_R4` in WSL with both GCC and Clang using the CI flags and `IXRAY_UNIT_TEST=ON`; successful Windows or DXVK-only builds are not substitutes.

A successful utility link is not a functional test. Run a real compressor pack/unpack round-trip, including a no-`-header` `.pack_#` archive that the VFS mounts and whose extracted payload matches byte-for-byte. A missing `$game_data$` root must produce an empty-decompression diagnostic, not a null-list crash. In a RelWithDebInfo `IXRAY_UNIT_TEST` build, run `xrLevelBuilder -compiler_smoke_spawn=<level>` with an isolated appdata profile; require `COMPILER_SMOKE: PASS` and zero Lua/FATAL errors. Test actual level geometry/light compilation from a valid `build.prj` when source data is available; do not claim it from a spawn-only check or missing source fixtures. Do not claim cross-platform compatibility from Windows alone.

`IXRAY_USE_R1` and `IXRAY_USE_R2` default on; R4 is added when `IXR_TEST_CI` is true (see `src/CMakeLists.txt`). `IXRAY_UNITYBUILD` defaults on for `xrGame` (batch 32). `IXRAY_MP` adds the dedicated renderer; `xrServer` / `xrServerCLI` / `xrGameSpy` also require `IXR_TEST_CI`. `IXRAY_EDITORS`, `IXRAY_UTILS`, `IXRAY_PLUGINS`, `IXRAY_TESTS` default off. `IXRAY_ASAN` requires a full rebuild. `IXRAY_PROFILER` (Optick) defaults on.

## Code rules

- Unix style: code must be cross-platform across Windows, Linux, and macOS and must build with Clang. Use portable types (`u32`, `s32`, `u64`, `size_t`, `char`, ...), never WinAPI types (`DWORD`, `WORD`, `BOOL`, `HANDLE`, `LPCSTR`, `UINT`, ...). No WinAPI calls in shared code; if WinAPI is required, keep it under `#ifdef _WIN32` (or in `Platform` code) and write a cross-platform equivalent for Linux and macOS. No MSVC-only extensions.
- Compile-time arithmetic must use `constexpr` values such as `PI`, not non-`constexpr` globals such as `PI_DIV_2`. Use forward slashes and exact filename casing in `#include` paths on every platform.
- Types: `u32`, `xr_vector`, `xr_string`, `xr_string_view`, `xr_hash_map`, `xr_hash_set`, `xr_unique_ptr`, `shared_str`. `#pragma once`. `std::` only when no IXR alias exists, or before `Memory._initialize`.
- Locks: `xrCriticalSection` + `xrCriticalSectionGuard`, or `xrSRWLock` + `xrSRWLockGuard` (`shared = true` for readers). No `std::mutex`, `std::shared_mutex`, or `std::lock_guard`.
- RAII for memory, files, threads, mutexes, OS handles, SDL, and GPU objects. A one-off resource in the whole engine can be acquired and released by hand.
- Stateless helpers go in a `namespace`. State, resources, and services go in a `class`. One interface for alternate implementations. Platform headers and APIs stay in `Platform` code.
- New names: PascalCase for types, namespaces, functions, variables, fields, and constants (no `_` or `m_` field prefix). `g_` globals, `I` interfaces, `UPPER_CASE` macros. Keep existing public names. Checked by `.clang-tidy`.
- Formatting: `.clang-format` (tabs, Allman braces, braces always, no column limit, includes are not sorted).
- UTF-8, CRLF, one trailing empty line. Comments in English. Hacks: `// HACK:`.
- The current game startup requires `xrRender_R4`; R1/R2 remain separate legacy implementations. `renderer_r4_static` and `renderer_r4` select static and dynamic lighting through `ELightingMode` before the renderer is loaded. `GetAPI()` returns D3D11. `CreateRendererList` checks R4 library presence and emits both tokens. Static R4 scenes lazily own and release all lighting components, including procedural viewers opened before a compiled level is loaded. Test that path without `-r4`; a dynamic `-r4` run does not cover it.
- `VERIFY` is enabled only with `DEBUG`. `R_ASSERT` is stripped with `SHIPPING_BUILD`; checks that must survive Shipping need explicit control flow (or `CHECK_OR_EXIT` for fatal errors).
- Swapchain and Lua stay off `PreRenderThread`. `GRHI` draws stay on the primary thread.

## graphify

This project has a knowledge graph at graphify-out/ with god nodes, community structure, and cross-file relationships.

When the user types `/graphify`, use the installed graphify skill or instructions before doing anything else.

Rules:
- When graphify-out/graph.json exists, run `graphify query "<question>"` before your first grep, search or source-file read for a codebase question, and put this rule in every subagent prompt that explores code. Read raw files only for lines the graph or an earlier read already located. Use `graphify path "<A>" "<B>"` for relationships and `graphify explain "<concept>"` for focused concepts. These return a scoped subgraph, usually much smaller than GRAPH_REPORT.md or raw grep output.
- Dirty graphify-out/ files are expected after hooks or incremental updates; dirty graph files are not a reason to skip graphify. Only skip graphify if the task is about stale or incorrect graph output, or the user explicitly says not to use it.
- If graphify-out/wiki/index.md exists, use it for broad navigation instead of raw source browsing.
- Read graphify-out/GRAPH_REPORT.md only for broad architecture review or when query/path/explain do not surface enough context.
- After modifying code, run `graphify update .` to keep the graph current (AST-only, no API cost).
- A committed graphify-out/graph.json is rewritten whole on every build, so a large diff to it in a pull request is expected. Do not flag it as churn or suggest skipping the graph rebuild or its hooks.
