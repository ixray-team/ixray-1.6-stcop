# Engine

Source of truth for `src/`. Modder docs stay in `docs/docs`.

Current branch uses separate `xrRender_R1`, `xrRender_R2`, and `xrRender_IXR` client renderers. Entry is `CApplication::Run` in `src/xrPlay/Application.cpp`. Verify external documentation against the current sources.

| Doc | Contents |
| --- | --- |
| [architecture.md](architecture.md) | DLL load, globals, registrators, factory |
| [lifecycle.md](lifecycle.md) | Load stages, `on_idle`, threads |
| [core.md](core.md) | Memory, `FS`, ltx, console, input, sound |
| [rendering.md](rendering.md) | R1/R2/R4 selection, APIs, dynamic and static frames |
| [volumetric-fog.md](volumetric-fog.md) | Froxel fog of the forward frame: passes, volumes, formulas, commands, debug views, stages and checks |
| [volumetric-fog-backlog.ru.md](volumetric-fog-backlog.ru.md) | Froxel fog: the list of stages, the current one, notes and risks of the finished ones (Russian) |
| [terrain.md](terrain.md) | Heightmap authoring, mesh export, implicit lighting bake, landscape shading |
| [gameplay.md](gameplay.md) | Level, ALife, Lua, class files |
| [actor-light-perception.md](actor-light-perception.md) | Gunslinger torch detection, AI memory integration, caching |
| [camera-focus.md](camera-focus.md) | Actor camera focus, Lua API, input ownership, transitions |
| [item-parameters.md](item-parameters.md) | Inventory parameter rows, signs, icon colors |
| [imgui-windows.md](imgui-windows.md) | In-game ImGui panels: the top bar and its strips, detached desktop windows, input and checks |
| [frame-profiler.md](frame-profiler.md) | In-game frame profiler and script timing markers |
| [hud-adjust.md](hud-adjust.md) | In-game Hud Adjust: controls, export and screen guides |
| [cutscene-adjust.md](cutscene-adjust.md) | Legacy cutscene adjustment: configs, controls and closing the tool |
| [actor-animations.md](actor-animations.md) | Actor animation library, playback and favorites |
| [spawn-manager.md](spawn-manager.md) | In-game object browser, icons and spawning |
| [weapon-customize.md](weapon-customize.md) | In-game Weapon Customize: attachments on bones, preview, checks |
| [weather-editor.md](weather-editor.md) | Live environment editing, texture browsing and saving |
| [ai-grid-editor.md](ai-grid-editor.md) | In-game AI grid editor |
| [dof-setup.md](dof-setup.md) | In-game DOF setup: base camera, physical presets, events, HUD and weapon profiles |
| [level-inspector.md](level-inspector.md) | In-game Level Inspector: modder guide and checks |
| [render-debug.md](render-debug.md) | Render debug window: debug views (overdraw, ids, surface values, streaming), render targets, tiles |
| [profiler.md](profiler.md) | In-game Profiler: flame graph, controls and CSV export |
| [cinema-film-maker-editor.md](cinema-film-maker-editor.md) | In-game Cinema Film Maker Editor: fake NPCs and particles, held items, animation playlists, scene save/load |
| [wind.md](wind.md) | The level's wind for modders: weather keys, boxes and flow files, explosion, anomaly and helicopter keys, Lua, debug view, checks |
| [cinema-editor.md](cinema-editor.md) | In-game Cinema Editor (rewrite): object rows, animation blocks, global camera, lights, particles, lanes, undo, presets, markers, v5 scenes in gamedata |
| [physics-abstraction.md](physics-abstraction.md) | Plan to hide ODE behind xrPhysics interfaces for Box3D |
| [build.md](build.md) | Targets and CMake options |
| [style.md](style.md) | RAII, types, platform split |

Agent entry: [AGENTS.md](../../AGENTS.md).
