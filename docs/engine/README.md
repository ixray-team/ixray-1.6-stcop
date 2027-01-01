# Engine

Source of truth for `src/`. Modder docs stay in `docs/docs`.

Current branch uses separate `xrRender_R1`, `xrRender_R2`, and `xrRender_R4` client renderers. Entry is `CApplication::Run` in `src/xrPlay/Application.cpp`. Verify external documentation against the current sources.

| Doc | Contents |
| --- | --- |
| [architecture.md](architecture.md) | DLL load, globals, registrators, factory |
| [lifecycle.md](lifecycle.md) | Load stages, `on_idle`, threads |
| [core.md](core.md) | Memory, `FS`, ltx, console, input, sound |
| [components-viewer.md](components-viewer.md) | Components Viewer: live object components, checks |
| [rendering.md](rendering.md) | R1/R2/R4 selection, APIs, dynamic and static frames |
| [sdk-shader-selection.md](sdk-shader-selection.md) | SDK Engine Shader chooser: shaders.xr and XML materials, naming and checks |
| [transport-cars-ui-3d.md](transport-cars-ui-3d.md) | World-space car 3D UI: text/video on bones, telemetry presets, legacy config mapping, culling and caches |
| [transport-cars-window-lighting-plan.md](transport-cars-window-lighting-plan.md) | Dynamic R4 car window lighting, headlight coverage and verification |
| [gameplay.md](gameplay.md) | Level, ALife, Lua, class files |
| [condlist.md](condlist.md) | Logic condlists parsed and evaluated by the engine, Lua API |
| [actor-light-perception.md](actor-light-perception.md) | Gunslinger torch detection, AI memory integration, caching |
| [camera-focus.md](camera-focus.md) | Actor camera focus, Lua API, input ownership, transitions |
| [sound-shaders.md](sound-shaders.md) | Voice and bus DSP shaders, reflection registration, Lua API |
| [footprints.md](footprints.md) | Footprints of actors, NPCs and monsters: config, limits and checks |
| [item-parameters.md](item-parameters.md) | Inventory parameter rows, signs, icon colors |
| [physics-lcp.md](physics-lcp.md) | ODE direct solver diagnostics and regression test |
| [physics-flat-contacts.md](physics-flat-contacts.md) | ODE collision switch, flat seams, limits and regression checks |
| [physics-softbody.md](physics-softbody.md) | XPBD soft body prototype: object parameters, model format, limitations |
| [physics-abstraction.md](physics-abstraction.md) | Plan to hide ODE behind xrPhysics interfaces for Box3D |
| [detail-layers-editor.md](detail-layers-editor.md) | In-game vegetation detail masks, brush and previews |
| [object-placement.md](object-placement.md) | Object placement picker, controls, sample data and checks |
| [hud-adjust.md](hud-adjust.md) | In-game Hud Adjust: controls, export and screen guides |
| [third-person-adjust.md](third-person-adjust.md) | Third-person item placement and weapon fire points |
| [weapon-customize.md](weapon-customize.md) | Inventory weapon preview and attachment slots |
| [ai-grid-editor.md](ai-grid-editor.md) | In-game AI grid editor |
| [omf-editor.md](omf-editor.md) | In-game OMF Editor: motion flags and marks, saving loaded .omf files, deleting motions |
| [texture-editor.md](texture-editor.md) | In-game Texture Editor: texture/THM inspection, filters, previews and checks |
| [weather-editor.md](weather-editor.md) | In-game Weather Editor: time, cycles, rain, sky, lighting and viewer integration |
| [level-inspector.md](level-inspector.md) | In-game Level Inspector: modder guide and checks |
| [level-viewer.md](level-viewer.md) | In-game scene viewers, resources, controls, memory and lifecycle checks |
| [insights.md](insights.md) | xrInsights: recording .ixtrace captures, Timing and Memory Insights panels, checks |
| [cinema-editor.md](cinema-editor.md) | In-game Cinema Editor for timeline, scene playback, camera lenses, audio and export |
| [dof-setup.md](dof-setup.md) | Configure classic and physical depth of field and preview lens profiles |
| [cinema-film-maker-editor.md](cinema-film-maker-editor.md) | In-game Cinema Film Maker Editor: fake NPCs and particles, held items, animation playlists, scene save/load |
| [dynamic-anomalies.md](dynamic-anomalies.md) | Динамические аномалии: кластеры по гейм-графу, смена после выброса, конфиг, консоль |
| [dynamic-anomalies.en.md](dynamic-anomalies.en.md) | Dynamic anomalies (English): game graph clusters, surge relocation, config, console |
| [build.md](build.md) | Targets and CMake options |
| [android.md](android.md) | Android port: platform macros, NDK configuration, open work |
| [style.md](style.md) | RAII, types, platform split |

Agent entry: [AGENTS.md](../../AGENTS.md).
