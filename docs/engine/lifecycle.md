# Startup and frame

Entry: `CApplication::Run` in `src/xrPlay/Application.cpp`.

```text
BeginPlay
InitEngine
MigrateToGameWindow
EngineLoopAndDestroy → Device.Run
EndPlay → Core._destroy
```

After `BeginPlay`, `Run` starts the splash thread unless `-autotest` is active, then calls `SteamWorks.BeginPlay()`. Non-`DEBUG_DRAW` Windows builds take a single-instance mutex.

## BeginPlay

1. `SDL_Init` (audio, video, gamepad, events)
2. `Debug._initialize`
3. `EnumerateDisplayModes` (fallback 1024×768)
4. `g_AppInfo.Window`: `SDL_WINDOW_HIDDEN` on Windows; the flag is replaced by `SDL_WINDOW_VULKAN` off Windows
5. `EngineLoadStage1(CommandLine)`

## InitEngine

Stages 1–5 are in `src/xrEngine/x_ray.cpp`. Stages between them are in `CApplication::InitEngine`. `Device.Run` is `EngineLoopAndDestroy`, after stage 5 returns.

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

`InitSettings`: `$game_config$/system.ltx` → `pSettings`, `game.ltx` → `pGameIni`. Missing file aborts. FS root: `-fsltx` or `fsgame.ltx`.

Stage 4 order: `InitSound1` (`-nosound`) → `execUserScript` (`default_controls`, config file) → `InitSound2` → `-start` / `-load` → `CFontManager` → `Device.InitRenderDevice(Engine.External.GetAPI())` (creates `GRHI`; D3D11 for R4, D3D9 otherwise) → `Device.Create`.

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
    SDL_PollEvent → on_event   # sets quiting on close
    on_idle()
```

`on_idle` (`device.cpp`):

| Condition | Body |
| --- | --- |
| `!b_is_Ready` | sleep 100 ms |
| `g_loading_events` non-empty | run front; pop if it returns true; `pApp->LoadDraw()`; return |
| else | particles, `ModelDefferClear`, due `m_time_callbacks`, `UpdatePlayerHud` |
| | primary `FrameMove()` processes `seqFrame`, starts `PreRenderThread` from `CEngineApp::OnFrame`, and queues R4 static capture when the camera is applied |
| | `secondary_tasks.run(&XRay::Engine::GameThread)` |
| | active client: `Begin`, `seqRender`, `End` |
| | `secondary_tasks.wait()`, `EndRender` |
| | R4 waits for the static geometry thread and publishes the completed queues |

`FrameMove`: `dwFrame++`, smooth `fTimeDelta` (clamp `EPS_S`…`0.1`), `seqFrame`. Paused: `fTimeDelta = 0` then still clamped. Dedicated server ignores `Pause`.

`g_loading_events` consumers include `CLevel::net_start1`…`net_start6`. `net_start4` pops itself, `push_front`s `net_start_client1`…`6`, returns false so `on_idle` does not pop the new front that frame.

## Threads

`src/xrEngine/EngineThreading.cpp`.

| Thread | Work |
| --- | --- |
| Primary | SDL, `FrameMove`, `seqRender`, swapchain |
| `PreRenderThread` | Discord update, `seqParallelRender`, rain items, `UpdateParticles` (menu closed) |
| `GameThread` | HUD `OnFrameMT`, level sound events, `Sheduler.Update`, `seqParallel` (including `CLevel::script_gc`), `seqFrameMT` (sound if `mtSound`, physics if `mtPhysics`), persistent `OnFrameMT` (framework callback) |
| `X-Ray Static Geometry` | Prepare HOM depth, traverse portals into private frustums, cull static world visuals, and populate CPU draw queues |
| `Static G-buffer task` | Record opaque static mesh and tree draws from the previous world graph on a private D3D11 deferred context |
| `X-Ray Shadow Geometry` | Build current-frame static caster queues for local lights and sun cascades selected for refresh |

`seqFrame`: `CEngineApp` handles deferred events before starting `PreRenderThread`. It skips the task when those events queue loading work or request shutdown. `CGamePersistent` updates weather, DOF, and intros. `CLevel` handles networking and bullets and queues scripts and GC for `GameThread`. Physics and sound use `seqFrameMT` when `mtPhysics` / `mtSound` are enabled, otherwise `seqFrame`. Order within each list is registrator priority.

R4 queues static capture from `CCameraManager::ApplyDevice` after the world and HUD matrices are updated. The frame loop checks the final camera before starting `GameThread` for frames that skipped camera application or changed the camera again. The worker replaces an outdated capture with the newest request. It prepares the current frame's Z-fill, deferred, and forward queues while the main thread uses the previous frame's queues.

The worker keeps separate portal traversal and HOM rasterization state. The render thread uses the current camera for dynamic objects, lighting, and portal fades. It takes the worker's HOM depth if it is ready for that camera and rasterizes its own depth otherwise. It recomputes distance keys for sorted static items before merging them into the active queues.

R4 schedules world capture, shadow capture, and G-buffer recording in independent `xr_task_group` instances. Inside `Render.StaticScene.BuildGraph.Worker`, `Render.StaticScene.CollectStatic` measures the actual graph population. Its Optick tags give the target frame and graph pass (0 for Z-fill, 1 for deferred, 2 for forward). `Render.StaticScene.Adopt` carries the adopted graph's frame number. `Render.StaticScene.Wait` measures the wait after Present and before publication.

In split mode the graph builder publishes opaque draw groups in pass order. After Present, the primary thread pins texture views and snapshots sampler descriptions. The final camera update queues `Render.GBuffer.Static.Record` for graph N−1 alongside graph construction for N. The worker resolves mesh ranges, records D3D11 draws and publishes each group's command lists. At `DEFER_PART0_SPLIT`, `Render.GBuffer.Static.Submit` supplies current shader constants and executes those lists in order. `Render.GBuffer.Static.WaitForCommands` measures a dependency on an unfinished group. Changed material bindings can be recorded on another deferred context. An unsupported visual or failed recording uses `Render.GBuffer.Static.ImmediateMaterial`. After submission the renderer returns the opaque queues to their owner and renders the dynamic queues separately. An unavailable or incompatible graph takes the ordinary rendering path. Frame completion and device teardown drain recording tasks before releasing their resources.

R4 starts shadow collection from the same camera update as the world graph. It queues sun cascades first, followed by local shadow views. At drawing time the renderer matches the actual projection, sector, origin and culling settings. New or changed views join the running queue. In Optick, `Render.ShadowSubspace.add_static` carries a `Camera dispatch` tag of 1 for early work and 0 for late additions. If a static graph is pending, the primary thread collects the dynamic casters immediately and checks readiness again afterwards. A missed deadline cancels that job and uses synchronous collection for the current shadow map. After Present, the renderer drains outstanding jobs before reusing their storage.

The first frame, a skipped frame, a sector change, and incompatible pass settings use synchronous static collection. After rendering, the main thread waits for the tasks, publishes HOM visibility updates, and swaps the queue buffers. Reset, unload, and destruction wait before releasing level data. A sudden camera move within the same sector can delay visible static geometry by one frame.

Shutdown in `EngineLoopAndDestroy`: spatial DBs, `DEL_INSTANCE(g_pGamePersistent)`, `pApp`, input, `cfg_save`, sound, `Device` / unload DLLs. Then `EndPlay`.

## Autotest

Launch `xrEngine.exe` from the game folder. Implementation: `src/xrEngine/Autotest.cpp`. `FrameBegin` runs from `on_idle`, `FrameEnd` from `dxRenderDeviceRender`.

```text
xrEngine.exe -autotest -autotest_frames 120 -autotest_warmup 150 -autotest_timeout 300 -autotest_cmd r_aa 3;start server(jupiter/single/alife/new) client(localhost)
```

| Flag | Default | Effect |
| --- | --- | --- |
| `-autotest` | — | Hide the game window every frame, force windowed mode, suppress the error window, disable sound and mouse capture, set `rs_fps_limit` and `rs_main_menu_fps_limit` to 0, gather statistics and write the report |
| `-autotest_frames N` | 120 | Measured frames |
| `-autotest_warmup N` | 150 | Level frames skipped before measuring |
| `-autotest_timeout S` | 300 | `exit` after this many seconds |
| `-autotest_out <path>` | `$logs$\autotest.csv` | Timing report. One path token |
| `-autotest_hash` | off | Per-frame CRC of the swapchain into the `hash` column |
| `-autotest_shot [N]` | off | `$logs$\autotest_NNNN.tga` every N measured frames. Flag with no N means every frame |
| `-autotest_post_cmd <cmd>` | — | One console command on the level when warmup ends, run at the start of the next frame before the game thread (for example `set_weather default_rain` or `save name`). Place it before `-autotest_cmd` |
| `-autotest_cmd <cmds>` | — | Console commands once the main menu is up and `g_loading_events` is empty. Split on `;`. Also runs `keypress_on_start 0` |

`-autotest_cmd` copies the rest of `Core.Params`. Put it last. `-autotest_post_cmd` stops at the next ` -autotest` flag.

CSV columns: `frame,calc_ms,dump_ms,total_ms,calls,verts,polys,static_dips,hash`.

Log tail:

```text
~ [autotest] frames=… errors=… out=…
~ [autotest] median calc=…ms dump=…ms total=…ms
~ [autotest] RESULT: PASS|FAIL
```

`errors` counts log lines that contain `[error]`. `Finish` calls `exit(Autotest::Verdict())`: `0` when `errors` is 0 and the sample count reached the frame target, otherwise `1`. It does not go through `EngineLoopAndDestroy`.

For R4 motion-vector checks, `o.dx11_disable_motion_vectors` is initialized from the `DISABLE_MOTION_VECTORS` shader option in `r4.cpp`; AA/upscaler cvars do not control that option automatically in this branch. Select `renderer_r4` in the startup config or use `-r4` before testing R4 features. Replace `jupiter` with the map. `-autotest_shot 30` checks the presented image. The velocity target needs a windowed RenderDoc capture.

Sources: [application](../../src/xrPlay/Application.cpp), [load stages](../../src/xrEngine/x_ray.cpp), [device loop](../../src/xrEngine/device.cpp), [thread tasks](../../src/xrEngine/EngineThreading.cpp), [autotest](../../src/xrEngine/Autotest.cpp).
