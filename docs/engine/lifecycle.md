# Startup and frame

Entry: `CApplication::Run` in `src/xrPlay/Application.cpp`.

```text
BeginPlay
InitEngine
MigrateToGameWindow
EngineLoopAndDestroy в†’ Device.Run
EndPlay в†’ Core._destroy
```

After `BeginPlay`, `Run` starts the splash thread unless `-autotest` is active, then calls `SteamWorks.BeginPlay()`. Non-`DEBUG_DRAW` Windows builds take a single-instance mutex.

## BeginPlay

1. `SDL_Init` (audio, video, gamepad, events)
2. `Debug._initialize`
3. `EnumerateDisplayModes` (fallback 1024Г—768)
4. `g_AppInfo.Window`: `SDL_WINDOW_HIDDEN` on Windows; the flag is replaced by `SDL_WINDOW_VULKAN` off Windows
5. `EngineLoadStage1(CommandLine)`

## InitEngine

Stages 1вЂ“5 are in `src/xrEngine/x_ray.cpp`. Stages between them are in `CApplication::InitEngine`. `Device.Run` is `EngineLoopAndDestroy`, after stage 5 returns.

| Order | Call | Effect |
| --- | --- | --- |
| 1 | `EngineLoadStage1` | `Core._initialize("IXRay")`, `InitSettings` |
| 2 | `EngineLoadStage2` | `Device`, `Engine.Initialize`, `CInput`, string table |
| 2b | `CreateRendererList` | tokens `renderer_r1`, `renderer_r2`, `renderer_r4` for present renderer libraries |
| 2c | `new CConsole` | before user script |
| 3 | `EngineLoadStage3` | `Console->Initialize`; select config filename (`user.ltx`, `user_dedicated.ltx`, or `-ltx`) |
| 3b | `ConfigureRenderer` | `-r4`, `-r2`, or config renderer applied before DLL load |
| 3c | `Engine.External.Initialize` | selected renderer DLL (R4/R2/R1; DS0 for dedicated) + `xrGame` |
| 4 | `EngineLoadStage4` | see below |
| 4b | `LoadCustomSettings` | execute `ixray_settings/default_settings*.ltx` |
| 5 | `EngineLoadStage5` | `pApp`, `g_pGamePersistent`, spatial DBs |

`InitSettings`: `$game_config$/system.ltx` в†’ `pSettings`, `game.ltx` в†’ `pGameIni`. Missing file aborts. FS root: `-fsltx` or `fsgame.ltx`.

Stage 4 order: `InitSound1` (`-nosound`) в†’ `execUserScript` (`default_controls`, config file) в†’ `InitSound2` в†’ `-start` / `-load` в†’ `CFontManager` в†’ `Device.InitRenderDevice(Engine.External.GetAPI())` (creates `GRHI`; D3D11 for R4, D3D9 otherwise) в†’ `Device.Create`.

R4 uses Reversed-Z for scene depth by default. It checks D32F/S8 support at device creation and falls back to conventional D24/S8 depth if needed. Start with `-r4_forward_z` to force conventional depth for comparison. Shadow maps keep their own depth convention.

Stage 5:

```text
pApp = new CEngineApp
g_pGamePersistent = NEW_INSTANCE(CLSID_GAME_PERSISTANT)
g_SpatialSpace / g_SpatialSpacePhysic = new ISpatial_DB
Device.m_pRender->PostCreate()
```

## Loop

`Device.Run`: reset timers, `seqAppStart`, `message_loop`, `seqAppEnd`.

```text
while !quiting:
    GRHI->BeginFrame()
    SDL_PollEvent в†’ on_event   # sets quiting on close
    on_idle()
```

`on_idle` (`device.cpp`):

| Condition | Body |
| --- | --- |
| `!b_is_Ready` | sleep 100 ms |
| `g_loading_events` non-empty | run front; pop if it returns true; `pApp->LoadDraw()`; return |
| else | particles, `ModelDefferClear`, due `m_time_callbacks`, `UpdatePlayerHud` |
| | primary `FrameMove()` processes `seqFrame`, starts `PreRenderThread` from `CEngineApp::OnFrame`, and queues R4 static capture when the camera is applied |
| | active client: `Begin`, dispatch render preparation and game work independently, `seqRender`, `End` |
| | join secondary tasks and any dispatched preparation, publish poses, `EndRender` |
| | R4 publishes completed camera queues without waiting for static geometry |

`FrameMove`: `dwFrame++`, smooth `fTimeDelta` (clamp `EPS_S`вЂ¦`0.1`), `seqFrame`. Paused: `fTimeDelta = 0` then still clamped. Dedicated server ignores `Pause`.

`g_loading_events` consumers include `CLevel::net_start1`вЂ¦`net_start6`. `net_start4` pops itself, `push_front`s `net_start_client1`вЂ¦`6`, returns false so `on_idle` does not pop the new front that frame.

## Optional new-game camera

A mod can add this section to a DLTX file such as `configs/mod_system_intro_camera.ltx`. All three switches default to false. Only a single-player new game on the specified level uses them.

```ini
[intro_camera]
level = my_level
effector_id = 210408
warmup_route = true
preload_resources = true
compensate_time = true
absolute = camera_effects\intro\arrival.anm, camera_effects\intro\street.anm
relative = camera_effects\intro\wake_up.anm
sounds = music\intro, characters_voice\scenario\intro\line
```

- `warmup_route` samples absolute world poses during the existing 60 precache frames. Up to 40 frames cover the route. The rest turn around the player. Relative animations have no independent world position.
- `preload_resources` retains the animators until their first use, opens sound sources and reads up to 1 MiB from each Ogg file. Playback still streams through the sound engine.
- `compensate_time` samples non-looping script cameras against `Device.dwTimeGlobal`. Clip boundaries use cumulative animation lengths, so a slow frame across a cut shortens the next shot by the overshoot. A stall can skip poses. It cannot be rendered retroactively.

List the exact paths passed to Lua camera functions in playback order, absolute clips first and then relative clips. List sound paths relative to `$game_sounds$` without extensions. Use a single effector ID for the sequence. The mod should start its music and camera together once `device().precache_frame == 0`. The engine mutes sound during precaching.

## Threads

`src/xrEngine/EngineThreading.cpp`.

| Thread | Work |
| --- | --- |
| Primary | SDL, `FrameMove`, `seqRender`, swapchain |
| `PreRenderThread` | Discord update, `seqParallelRender`, rain items, `UpdateParticles` (menu closed) |
| `GameThread` | HUD `OnFrameMT`, level sound events, `Sheduler.Update`, `seqParallel` (including `CLevel::script_gc`), `seqFrameMT` (sound if `mtSound`, physics if `mtPhysics`), persistent `OnFrameMT` (framework callback) |
| `X-Ray Render Preparation` | Run R4 bone preparation concurrently with game updates and primary rendering |
| `X-Ray Static Geometry` | Prepare HOM depth, traverse portals into private frustums, cull static world visuals, and populate CPU draw queues |

`seqFrame`: `CEngineApp` handles deferred events before starting `PreRenderThread`. It skips the task when those events queue loading work or request shutdown. `CGamePersistent` updates weather, DOF, and intros. `CLevel` handles networking and bullets and queues scripts and GC for `GameThread`. Physics and sound use `seqFrameMT` when `mtPhysics` / `mtSound` are enabled, otherwise `seqFrame`. Order within each list is registrator priority.

R4 queues static capture from `CCameraManager::ApplyDevice` after the world and HUD matrices are updated. The frame loop checks the final camera before starting `GameThread` for frames that skipped camera application or changed the camera again. The worker replaces an outdated capture with the newest request. It prepares the current frame's Z-fill, deferred, and forward queues while the main thread uses the previous frame's queues.

The worker keeps separate portal traversal and HOM rasterization state. The render thread uses the current camera for dynamic objects, lighting, and portal fades. It takes the worker's HOM depth if it is ready for that camera and rasterizes its own depth otherwise. It recomputes distance keys for sorted static items before merging them into the active queues.

The worker registers its thread with the profiler. `Render.StaticScene.BuildGraph` marks graph construction on the worker and carries the device frame number in Optick. `Render.StaticScene.Adopt` carries the adopted graph's frame number. `Render.StaticScene.Draw` marks static draw submission on the primary thread.

R4 queues sun and rain views before drawing the main scene. The main scene supplies local lights. On `X-Ray Static Geometry`, `Render.Subspace.CollectStatic` traverses portals, saves sector frustums and builds static shadow queues. Modes 0 and 1 publish a completed batch before the game task starts.

In `r4_world_bones_prepare 2`, the primary thread resolves current camera visibility and sector caches in `Render.Camera.QueryObjects`. It stages a sealed static batch only if all its static jobs have finished. The renderer continues using the displayed batch. Static traversal can fill a third batch during this frame. Staging adds one frame before new static views become visible.

The message loop owns one persistent `X-Ray Render Preparation` thread. After `Begin`, the primary thread signals it only when the renderer returns work. In mode 2 it runs `Render.Subspace.PrepareNext`, including animation tracks, IK and attachment callbacks. Independent matrix calculations use `xr_parallel_for` per skeleton. The preparation thread freezes caster transforms and retains bone snapshots in `Render.Subspace.FreezeCasters`.

On the same thread, `Render.Subspace.SubmitCasters` packs skinning matrices from retained snapshots in `Render.WorldBones.PackPalettes` and builds the back queues. Each reused cascade has its own dynamic queue.

After the existing frame task join, `Render.Subspace.CommitDynamics` publishes the views, dynamic queues, actor and surviving poses together. Camera geometry and shadows share the last completed palette. Animation can trail by one frame. A new or reactivated visual seeds its back buffer from live matrices. Spawning clears both buffers. Mode 2 has no separate pose or shadow wait during rendering. Check `Frame.WaitForSecondaryTasks` for unfinished game work and `Frame.WaitForRenderPreparation` for remaining preparation time. Mode 1 retains its same-frame pose join.

With `r4_sun_shadow_cache` enabled, the renderer can reuse a matching set of three sun views while the camera and sun remain stable and the capture is at most 64 ms old. All three views refresh together. For slices with dynamic casters, R4 saves opaque static depth after the HOM and static passes. It restores that depth before drawing current casters, the player and grass, including one last refresh when a caster leaves. Each saved 2048 x 2048 D32 slice costs 16 MiB. If allocation fails, the slice falls back to a full redraw. In `r4_sun_shadow_cache_stats`, `reused` counts skipped view preparations. The slice counters `static` and `restored` distinguish full depth rebuilds from GPU copies. Rain and reflection views remain static.

VSLR builds and draws its cubemap from the current camera. Each face reuses its static draw queues while the view, sector and culling settings match. Updates appear as `Render.VSLR.BuildGraph` on the primary thread in Optick.

The first frame, a skipped frame, a sector change, and incompatible pass settings use synchronous static collection. After rendering, the main thread waits for the tasks, publishes HOM visibility updates, and swaps the queue buffers. Reset, unload, and destruction wait before releasing level data. A sudden camera move within the same sector can delay visible static geometry by one frame.

Shutdown in `EngineLoopAndDestroy`: spatial DBs, `DEL_INSTANCE(g_pGamePersistent)`, `pApp`, input, `cfg_save`, sound, `Device` / unload DLLs. Then `EndPlay`.

## Autotest

Launch `xrEngine.exe` from the game folder. Implementation: `src/xrEngine/Autotest.cpp`. `FrameBegin` runs from `on_idle`, `FrameEnd` from `dxRenderDeviceRender`.

```text
xrEngine.exe -autotest -autotest_frames 120 -autotest_warmup 150 -autotest_timeout 300 -autotest_cmd r_aa 3;start server(jupiter/single/alife/new) client(localhost)
```

| Flag | Default | Effect |
| --- | --- | --- |
| `-autotest` | вЂ” | Hide the game window every frame, force windowed mode, suppress the error window, disable sound and mouse capture, set `rs_fps_limit` and `rs_main_menu_fps_limit` to 0, gather statistics and write the report |
| `-autotest_sound` | off | Enable sound for scenarios that wait for playback to finish. `-nosound` still takes precedence. Place before `-autotest_cmd` |
| `-autotest_frames N` | 120 | Measured frames |
| `-autotest_warmup N` | 150 | Level frames skipped before measuring |
| `-autotest_timeout S` | 300 | `exit` after this many seconds |
| `-autotest_out <path>` | `$logs$\autotest.csv` | Timing report. One path token |
| `-autotest_hash` | off | Per-frame CRC of the swapchain into the `hash` column |
| `-autotest_shot [N]` | off | `$logs$\autotest_NNNN.tga` every N measured frames. Flag with no N means every frame |
| `-autotest_post_cmd <cmd>` | вЂ” | One console command on the level when warmup ends, run at the start of the next frame before the game thread (for example `set_weather default_rain` or `save name`). Place it before `-autotest_cmd` |
| `-autotest_cmd <cmds>` | вЂ” | Console commands once the main menu is up and `g_loading_events` is empty. Split on `;`. Also runs `keypress_on_start 0` |

`-autotest_cmd` copies the rest of `Core.Params`. Put it last. `-autotest_post_cmd` stops at the next ` -autotest` flag.

CSV columns: `frame,calc_ms,dump_ms,total_ms,calls,verts,polys,static_dips,hash`.

Log tail:

```text
~ [autotest] frames=вЂ¦ errors=вЂ¦ out=вЂ¦
~ [autotest] median calc=вЂ¦ms dump=вЂ¦ms total=вЂ¦ms
~ [autotest] RESULT: PASS|FAIL
```

`errors` counts log lines containing `[error]`, `[LUA] Error:` or `!!!DLTX ERROR`, including startup errors before frame sampling. `Finish` calls `exit(Autotest::Verdict())`: `0` when `errors` is 0 and the sample count reached the frame target, otherwise `1`. It does not go through `EngineLoopAndDestroy`.

With `-autotest`, Lua can call `menu:AutotestInventoryAction(listType, section, slot)` on a visible actor menu. In inventory mode, `iActorSlot` moves the matching equipped item to the bag. In trade mode, start with both offer lists empty. Use `iPartnerTradeBag` to buy or `iActorBag` to sell. Pass the slot number for equipment and zero for trade. Check item ownership and money after a trade. A true return indicates that the UI action was dispatched. The call returns false outside Autotest, for unsupported lists or when the item cannot be found.

During `-autotest`, use `level.autotest_input(action, phase)` to dispatch a bound keyboard or mouse button to the active input receiver, including tutorials. Use an action name from the active bindings such as `forward` or `use`. Send `press` once, `hold` on each frame while moving, and `release` once. The result indicates dispatch only. Check the actor position or UI state separately because the game can consume or block input. This call does not change physical keyboard state.

During `-autotest`, poll `get_hud():AutotestQuestionId(index)` and `get_hud():AutotestQuestionText(index)` for the current conversation. Indexes start at zero. Both calls return `nil` outside the active talk window, while its questions are changing, or past the last entry. Pass the index and the expected dialogue or phrase ID to `get_hud():AutotestSelectQuestion(index, id)`. The method returns `false` if the option is unavailable or the ID has changed. A successful call dispatches the same click as the UI. Wait for the next update and check the actual effect on the conversation, inventory, or task. IDs can repeat across conversations.

For R4 motion-vector checks, `o.dx11_disable_motion_vectors` is initialized from the `DISABLE_MOTION_VECTORS` shader option in `r4.cpp`; AA/upscaler cvars do not control that option automatically in this branch. Select `renderer_r4` in the startup config or use `-r4` before testing R4 features. Replace `jupiter` with the map. `-autotest_shot 30` checks the presented image. The velocity target needs a windowed RenderDoc capture.

Sources: [application](../../src/xrPlay/Application.cpp), [load stages](../../src/xrEngine/x_ray.cpp), [device loop](../../src/xrEngine/device.cpp), [thread tasks](../../src/xrEngine/EngineThreading.cpp), [autotest](../../src/xrEngine/Autotest.cpp).
