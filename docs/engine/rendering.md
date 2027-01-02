# Rendering

This branch uses separate client renderer DLLs. Dedicated servers load `xrRender_DS0`; `on_idle` skips `seqRender` for them.

## Renderer selection

| Token | DLL | API | Lighting | Main frame source |
| --- | --- | --- | --- | --- |
| `renderer_r1` | `xrRender_R1` | D3D9 | static | `src/Layers/xrRenderPC_R1/FStaticRender.cpp` |
| `renderer_r2` | `xrRender_R2` | D3D9 | dynamic, deferred | `src/Layers/xrRenderPC_R2/r2_R_render.cpp` |
| `renderer_r4` | `xrRender_R4` | D3D11 | dynamic, deferred | `src/Layers/xrRenderPC_R4/r4_R_render.cpp` |

`CApplication::ConfigureRenderer` applies `-r4`, `-r2`, or the config renderer before DLL loading. The console command in `src/xrEngine/xr_ioc_cmd.cpp` sets `rsR2` / `rsR4` only until the renderer library is loaded (`Device.m_pRender`); later calls from `user.ltx` or the options menu only change the saved token, so `-r2` / `-r4` survive the config and the running renderer keeps its device API. `CEngineAPI::InitializeNotDedicated` tries R4 when `rsR4` is set, then R2 if R4 loading fails or `rsR2` is set. `Initialize` falls back to R1 when no renderer loaded. Changing the renderer requires a restart.

`CreateRendererList` checks each renderer library beside the executable and emits its token independently (`.dll` on Windows, `lib*.so` elsewhere). `-perfhud_hack` bypasses the presence checks. Dedicated list is a dummy `renderer_r1` token.

`CEngineAPI::GetAPI()` returns `ERHI_API_LAYER::D3D11` for `rsR4`, otherwise `D3D9`. This branch has no `ELightingMode`, `LightingModeLockActive`, `LightingModeIsStatic()` / `LightingModeIsDynamic()`, or `renderer_r4_static` token. R1 is its own renderer.

## Device and resources

`Device.InitRenderDevice(Engine.External.GetAPI())` creates `GRHI` and its device during stage 4. `src/xrRHI` contains D3D9 and D3D11 backends; Linux builds use DXVK Native. `message_loop` calls `GRHI->BeginFrame()` before SDL polling. `Device.ConnectToRender` binds the renderer device interface (`dxRenderDeviceRender` for clients).

Shared code is in `src/Layers/xrRender`, `xrRenderDX9`, and `xrRenderDX10`; renderer CMake files select the sources compiled into each DLL. Resources use `CResourceManager`; materials use `IBlender` and shader permutations. R4 compute shaders use `CSCompiler`. Game code requests visuals through `Render` (`ModelPool`, `SkeletonAnimated`, `WallmarksEngine`, `PSLibrary`).

## R4 texture streaming

Set `r4_texture_streaming 1` before loading a level. Keep `r__no_ram_textures on` for the standard GPU texture path. Set `r4_texture_streaming 0` and reload the level to disable streaming. The switch defaults to 0. A single-threaded D3D11 device or RAM staging disables streaming.

| Command | Default | Effect |
| --- | --- | --- |
| `r4_texture_stream_budget` | 0 | Automatic VRAM budget. A positive value caps the streamed pool in MiB. |
| `r4_texture_stream_upload` | 16 | MiB per worker batch, up to 12 textures. A larger mip chain runs alone. |
| `r4_texture_stream_bias` | 0 | Range from −2 to 2. Positive values favor lower resolution. |
| `r4_texture_stream_aggression` | 1 | Range 0.25 to 4. Divide 1.5 seconds by this value for ordinary mip retention. |
| `r4_texture_stream_prefetch` | 0.3 | Camera lookahead in seconds from 0 to 1. Zero disables prediction. |
| `r4_texture_icon_cache` | 8 | MiB for cached opaque 3D UI icons, up to 64. Zero disables caching. |
| `r4_texture_ui_budget` | 64 | Soft MiB threshold for larger icons. Zero disables early release. |
| `r4_texture_frame_budget` | 17 | Frame duration threshold in ms, up to 50. Zero disables throttling. |
| `r4_texture_stream_stats` | | Print eligible and tracked counts, estimated resident mip bytes, budget, queue, swaps, upload volume, failures and completed predictive upgrades. |

The Windows backend queries local DXGI memory usage and leaves one eighth of the reported budget free. It subtracts estimated usage outside the streamed pool. Without DXGI memory information the automatic target is 512 MiB. The coarsest available mip chains remain resident even when the target is lower. Actual VRAM usage also includes driver allocations, old views held by queued draws and uploads in flight.

R4 registers level material bindings `s_base`, `s_bump` and `s_bumpX` after loading level.details. All shader bindings used by detail geometry stay pinned, including shared grass atlases. Names containing "grass" are also excluded. Eligible world textures start with a mip chain near 128 pixels on the longest edge. R4 measures UV stretch for static meshes at level load. Valid mappings refine the projected sphere estimate using the nearest point on the sphere. Tiled detail maps use the material scale when available and request full detail for unknown mappings. Terrain, sky, lightmaps and single-mip textures stay on the normal loading path.

The renderer defers unused actor, weapon and item textures and selected actor and Gunslinger UI panels until first use. It registers eligible model textures at the start and end of camera warmup. The rotating warmup camera does not request world upgrades. Normal frames estimate demand from projected bounding spheres. Large newly visible surfaces, first-person weapons and icons can trigger an early update. The planner reserves full detail for visible 3D icons. Small quick slots keep priority for 1.5 seconds. Larger icons keep it for 350 ms or 100 ms above the soft inventory threshold. Opaque icons with stable transforms, bones, lighting and fully loaded materials can reuse supersampled samples for up to one second. Unused entries expire after 500 ms. Translucent and emissive draws bypass caching. A material shared with the world may need several frames to regain full detail. Global texture quality and the resolution cap still apply.

Camera movement and rotation predict nearby static materials using a 24 m grid. Prediction requests up to 512 pixels at default bias and ranks below visible surfaces. A sudden turn or teleport can expose coarse mips until uploads finish. Above 70% occupancy a smoothed pressure signal reduces retention by up to 85%. When the moving average frame duration exceeds the frame threshold, R4 halves batch size and upload allowance and targets 0.25 ms for publication.

With streaming enabled, eligible standalone model vertex and index buffers retain their original data in system memory until first GPU use. This trades RAM and first-use upload cost for lower VRAM use. Shared level geometry stays on the normal path. Single-threaded D3D11 devices bypass deferred model uploads.

The fast path supports tightly packed 2D power-of-two BC DDS files with mipmaps. The worker reads the selected mip range from the engine's file mapping and creates a replacement D3D11 texture. Compressed archive entries still require full decompression by the filesystem. The render thread swaps the surface and view together before world rendering, with a soft 1 ms publication limit. Failed replacements keep the previous texture. Level unload, device reset and texture profile reload cancel outstanding work.

During Autotest, R4 logs local usage every ten device frames during precaching and samples DXGI local and nonlocal process usage in bytes every 60 device frames outside precaching. Match the logged frame number to `device_frame` in the Autotest CSV to exclude warmup. The accompanying `details` line counts unique level detail bindings, how many are pinned, and how many entered streaming. The engine's `texture_bytes` estimate can include a DDS header on the standard loading path. Use the DXGI fields for process measurements.

After a successful Autotest exit, run `python tests/integration/r4_streaming_report.py engine.log autotest.csv --mode 1` on a captured pair. Use `--mode 0` for the baseline. Include at least 60 measured frames in a level. The report checks streaming mode, pinned detail bindings and upload failures. When VRAM snapshots are present, it also checks group and buffer totals separately from CPU copies. DXGI fields are null on unsupported devices. Compare the same save, resolution and quality settings with no FPS cap or screenshots for timing. The 1% and 0.1% low rates use the reciprocals of the mean slowest frame durations in each fraction, rounded up to whole frames.

## R4 VRAM profile

Use `r4_vram_overlay 1` in Windows builds with `DEBUG_DRAW` for a live ImGui window. It updates once per second with a 60-sample DXGI graph, category totals and up to 30 largest matching surfaces. Ctrl+Alt toggles the debug panel and Alt toggles input capture. Disable the overlay for frame-time benchmarks.

Run `r4_vram_profile` in a level to print the 20 largest surfaces and category totals. `r4_vram_profile full` prints every registered surface. `r4_vram_profile full 260` skips 260 rendered scene frames outside device precaching before taking the snapshot. The same delay works with `top`. Logging the full list can stall the capture frame. For Autotest, schedule the snapshot during warmup and exclude that frame from timing measurements.

The `[VRAM]` header reports DXGI process usage and budget in bytes where supported. `surface_bytes` estimates logical payload from format, mip dimensions, depth, array layers and sample count. A native texture is counted once across render targets, texture aliases and animation frames. Staging surfaces are excluded. `unknown` counts unsupported layouts. The device group includes swap chain buffers and device render surfaces. Additional counters cover D3D11 buffers, in-flight mip uploads and old texture objects still referenced after publication. `tracked_bytes` combines these counters with surface payload. `delta_MiB` is the signed difference from local DXGI usage. Residency, resource alignment, driver allocations and unregistered objects can affect it. Small surface counts cover payloads below 64 KiB. `deferred_model_cpu_bytes` is CPU data, excluded from the GPU estimate.

R4 crops 2x RGBA16F and D16 icon scratch targets to the scissor on feature level 11 and above. The viewport offset preserves the original projection. Large scratch targets and the PDA target expire after two seconds of inactivity. For grayscale atlases the standard `hud\font` shader uses only coverage. R4 stores that channel in A8 when supported. Custom shaders that read atlas RGB should use a separate shader name.

`targets` covers registered 2D and cube targets. The sun depth array is listed separately. `stream` and `icons` describe streamed materials and active 3D icons. `details` covers pinned detail geometry including grass. `detail_maps` covers fixed detail textures. `stream_detail` covers eligible tiled maps. At native resolution, scene effects and subsequent backbuffer postprocessing reuse one HDR scratch target. Other render sizes keep separate targets. Unstreamed textures are grouped by asset path. Terrain and lightmaps with a single mip stay at native resolution.

SMAA, TAA history, GTAO scratch, half-depth and the new depth-of-field buffers are allocated when their passes first run. They retain the original dimensions and formats and persist until target teardown. Changing settings can allocate additional targets during a session.

## R4 dynamic frame

`CRender::Render` in `src/Layers/xrRenderPC_R4/r4_R_render.cpp` is reached from `seqRender`.

| Early out | Result |
| --- | --- |
| `OnRenderPPUI_query` | `render_menu` |
| menu skips scene, or no level and no HUD | select LUT render target and return |
| `m_bFirstFrameAfterReset` | `xrRender_apply_tf`, clear the flag, return |

Main order:

1. Offscreen reflections if `o.offscreen_reflecitons` and `!o.dx11_use_legacy_light`, with jitter cleared.
2. TAA/upscaler jitter if `ps_r_scale_mode > 1` or `ps_r2_aa_type == 3`. Upscaler phases are `r4_rendertarget_phase_dlss.cpp`, `r4_rendertarget_phase_fsr.cpp`, and `r4_rendertarget_phase_xess.cpp`.
3. Allocate `rt_ui_pda` when required, clear it while resident and render active PDA or scope UI once.
4. Clear `rt_Generic_0` and `rt_Velocity`, then render sky.
5. Build `ViewBase`; run `HOM.Render` here unless `R2FLAG_EXP_MT_CALC` is set.
6. Clear normals, depth and stencil through `phase_scene_prepare`.
7. `render_main(true)` collects visible geometry; `r_dsgraph_render_graph` submits it.
8. G-buffer: `phase_scene_begin`, HUD, scope, graph 0, LODs, details, `phase_scene_end`. `R2FLAG_EXP_SPLIT_SCENE` draws graph 0 early; a scope mask disables splitting.
9. `phase_occq` for lights, wallmarks, sun cascades (`render_sun_cascades`), light accumulation, and `phase_combine`.
10. Within combine, the renderer calls `render_forward` for forward geometry, puddles, and volumetric combine. Postprocessing is in `r4_rendertarget_phase_*.cpp`.

Reflections and sun cascades are called from this render path. `PreRenderThread` runs `seqParallelRender`, rain item updates, and particle updates; it has no `CollectSunCascades` or `CollectReflections` delegates in this branch. GPU submission and swapchain operations stay on the primary thread.

## R4 snow and rain

R4 applies snow before wallmarks and rain wetness after them. When creating render targets, including after a reset, `SupportsGBufferUAV` checks typed UAV reads and writes for the active color, normal and surface formats. The normal format `R10G10B10A2_UNORM` requires a separate capability check.

If the driver lacks support, the log records `using MRT fallback for G-buffer updates`. Each active pass snapshots the G-buffer, then writes three render targets with a fullscreen pixel shader. Keep `rt_Generic_1` available for the albedo snapshot until both passes finish. Forward rendering clears it before drawing distortion. The fallback leaves velocity untouched.

For an R4 Autotest, place `-autotest_gbuffer_mrt` before `-autotest_cmd` to exercise the fallback on a GPU with typed UAV support. Omit the flag to use hardware detection. The log reports `R4 G-buffer mode=UAV` or `R4 G-buffer mode=MRT` on startup and reset. This flag has no effect outside Autotest.

## 3D scope target detector

With `g_3d_scopes on` on R4, a lensed scope enables target frames through `scope_alive_detector = scope_detector` in its scope section (or a weapon upgrade). The detector also works when there is no 2D `scope_texture`. The section `scope_detector` supplies `vis_frame_speed`, `vis_frame_color`, `found_snd`, and `catch_snd`, as in the 2D detector.

`CActor::RenderScopeUI` routes the active first-person weapon to `TBinocularsVision::DrawScopeUI`. Visual-memory selection stays in the main frame update; rendering updates only target projection with the current world camera once per frame. The regular 2D UI query stays separate; switching to alternate aim, grenade mode, zooming out, or removing the scope leaves the shared texture clear of detector frames.

Detector upgrades are applied after HUD/addon initialization. `LoadScopeEffects` resolves weapon and scope defaults, then installed upgrades, so `up_sect_wpn_gauss_detector` remains active after addon reloads and save loading. Upgrade previews do not apply the detector.

`rt_ui_pda` (`$user$ui_pda`) uses RGBA16F to retain coverage alpha. `hud_scope_detector` writes linear premultiplied color with `ONE / INVSRCALPHA` blending, preserving overlapping frames. The scope shaders sample it in normalized screen coordinates, recover straight color and apply `lerp(World, UI.xyz, UI.w)` before scope fade and the reticle. Normalized coordinates keep the overlay aligned when render resolution differs from display resolution. Ordinary, variable-reticle, night-vision and Gauss scope materials bind `s_scope_ui` to the shared texture.

## R2 dynamic frame

R2 has its own `CRender::Render` in `src/Layers/xrRenderPC_R2/r2_R_render.cpp` and D3D9 render targets and phases. It collects visibility, fills the deferred scene, accumulates lighting, combines the result, and draws forward geometry. R4-specific upscalers and motion-vector targets belong to R4 sources.

## R1 static frame

`src/Layers/xrRenderPC_R1/FStaticRender.cpp` implements visibility calculation and `CRender::Render` for R1. It uses D3D9 and its own render target; there is no `r4_R_static.cpp` path in this branch.

Frame order: actor item UI → `Target->Begin` → HUD, graph 0, details, LODs → sky and clouds → `L_Dynamic` pass 0 → wallmarks, `L_Shadows`, LODs, graph 1 → `L_Dynamic` pass 1 → portal fade, sorted geometry, `L_Glows`, flares, rain/thunderbolts → `Target->End` → `L_Projector->finalize`.

Static lighting uses `L_Dynamic`, `L_Shadows`, `L_Projector`, and `L_Glows`. Deferred combine changes in R2/R4 do not apply to this path.

## Visibility and shader options

Sectors and portals are traversed from the camera sector. HOM rejects hidden objects before drawing. Deferred renderers use occlusion queries for lights.

Grass uses `CDetailManager` and `ps_r__detail_*` cvars. Renderer cvars register in `src/Layers/xrRender/xrRender_console.h`; presets are `rspec_*.ltx` console scripts. Shader permutations belong to material blenders and renderer shader options.

R4 initializes `o.dx11_disable_motion_vectors` in `r4.cpp` from the `DISABLE_MOTION_VECTORS` entry in `EngineExternal().ShadersOptions`. It is not derived by a `NeedMotionVectors()` helper from AA, upscaler, or motion-blur cvars in this branch. Check the option, scene shader permutations, and `rt_Velocity` when debugging motion vectors; inspect the target with a windowed RenderDoc capture. Autotest launch details are in [lifecycle.md](lifecycle.md).

Sources: [renderer loading](../../src/xrEngine/EngineAPI.cpp), [R4 frame](../../src/Layers/xrRenderPC_R4/r4_R_render.cpp), [R1 frame](../../src/Layers/xrRenderPC_R1/FStaticRender.cpp), [shader options](../../src/xrCore/EngineExternal.cpp).

## Scope lens chromatic aberration

R4 lens materials share `scope_lens.hlsli`. `SampleScopeScene` reads the scene snapshot and separates its red and blue samples in opposite diagonal directions using the Gunslinger edge-distance formula. The existing `m_hud_params.z` channel carries `scope_abberation`; both legacy constant binding and fixed constant buffers export the same value. No new GPU constant is introduced. Permanent scopes read the weapon's setting; detachable scopes use their own setting with the weapon as fallback. Installed upgrades are reapplied on scope reload.

Sampling uses the source texture dimensions and clamps coordinates to its texel centers. At zero strength, the helper retains the original scene load and skips the extra texture samples. Scene sampling precedes material night vision, the reticle and detector UI. The helper is included by all four lens shaders in every game package.

## Scope postprocess effects

`scope_nightvision = scope_contrast` and `scope_nightvision = scope_nightvision_gauss` load the configured `.ppe` animation for the weapon. Installed scope effects are reapplied after addon initialization. For R4 3D scopes, the animator supplies an independent postprocess state; the lens material chooses whether R4 processes the world snapshot in `$user$accum` before rendering the lens, detector frames and reticle. Separate color-map aliases and noise timing leave the actor camera postprocess independent. The lens PPE stays active throughout normal zoom-in and zoom-out animations, until the zoom rotation factor reaches zero; switching implementations only after zoom completion would produce a bright material-NVG flash during the transition. Detector UI still requires fully completed zoom. Alternate aim and grenade mode disable the lens effect. `SPPInfo::lerp` adds to color-map influence and interpolation, gray, blur and duality, so `Device.ScopePostprocess` is reset to `pp_zero` before every `Process`, as `CCameraManager::UpdatePPEffectors` does for camera effectors; otherwise the color-map influence grows every frame and the lens turns white.

The `models_zoomnight` lens receives the same configured PPE profile through the scope snapshot. Its `ScopePostprocessActive` constant is bound from the current renderer state when the lens pass is selected. When PPE is active, `model_scope_lense_night` skips its additional material night-vision amplification; applying both effects compounds the configured profile with the material's brightness and green gain before scene exposure. The material effect remains available when no PPE pass is active, and zero material brightness leaves the snapshot unchanged.

The Lua material option `:scope_postprocess(false)` requests a raw world snapshot for the HUD scope; the default is `true`. R4 checks this flag on the queued HUD materials before preparing the snapshot. No weapon or profile names are checked in the game component or renderer. For the Gauss material, use `false` to let `model_scope_gauss` provide its own grayscale gain, blue tint, brightness jitter and electronics-interference noise. It uses the existing `s_tonemap` texture and tonemap functions to restore HDR color before composing the lens; no additional shader constant or binding is needed. The existing brightness steps remain active, and the 2D scope continues to use `nightvision_gauss.ppe`. Setting `true` selects the snapshot PPE when available; the Gauss shader uses the existing `ScopePostprocessActive` binding to skip its own amplification and tint, while retaining electronics-interference noise.

D3D11 postprocess shaders sample color lookup tables and noise at mip level zero. Lookup-table sampling must not depend on screen-space brightness derivatives: selecting different mip levels across image edges produces bands. Noise coordinates use floating-point image-to-texture ratios to preserve grain size across resolutions.

At zero brightness, the 2D weapon postprocess stays disabled. Recreating an expired zero-factor animator at full strength causes alternating bright/dark frames; enabled animators receive their factor immediately on creation. Brightness upgrades initialize their new control range and retain installed parameters across addon reloads. Saved brightness is consumed only after a nonzero control range is available.

The 3D postprocess shaders convert the HDR world snapshot to display colors using the current exposure before evaluating the `.ppe` color table. They then invert tone mapping and exposure before returning the snapshot to the lens shader. This prevents the scene combine from applying exposure twice to display colors and washing out the scope. The conversion matches `combine_2` without the bloom term: exposure is divided by `bloom_amount + 1` (its square root with legacy lighting). Legacy lighting squares colors only to mix bloom and tone-maps the unsquared color, so the scope shaders must not square or take the square root around tone mapping: at high night exposure that brightens the lens to white.

## Visor glass and rain drops

Full equipment configuration, condition mapping, accumulation/reset rules, wiping animation setup, assets and troubleshooting: [English guide](../docs/main/en/gameplay/equipment/visor-glass.md) / [Russian guide](../docs/main/ru/gameplay/equipment/visor-glass.md).

R2 and R4 use `r2_use_rain_drops` to enable visor droplets. `r2_rain_drops_mode texture` selects the existing normal-map effect; `procedural` selects animated procedural drop layers. Both appear in advanced video options and can be changed without restarting. Texture droplets remain the default. R1 does not draw these effects.

An equipped helmet or outfit must have `glass_present = true`. A helmet with glass takes precedence over an outfit with glass. Glass is active only for the living actor in first-person view. `hud_gas_mask_avaliable` and `hud_rain_drops_avaliable` retain their existing spelling and independently control the glass and droplets. The base scientific outfit and protective helmet declare glass in the corresponding game packages.

`hud_gas_mask_type = flat` is the default and selects ordinary flat glass. R4 uses ten normal maps selected by the equipped item's condition, plus cracks, refraction and reflections. `hud_gas_mask_type = curved` selects hemispherical glass with distortion towards the edges: the original four-stage `effector_gasmask` shader and its condensation effect. `r4_use_gasmask` controls both glass implementations. Flat glass draws the selected droplet implementation in its own pass; curved glass and disabled glass postprocess use a separate droplet pass. `VisorGlassType` carries the selected `Flat` or `Curved` type from equipment to the renderer.

`IGame_Persistent::VisorRain` owns the accumulation state for both drop modes. The primary render thread checks for overhead cover once a second with a 50-metre upward ray, then changes coverage by 0.05 per second, capped by rain density. `CActor::ClearMaskCB`, called by the `Left` motion mark of `anm_gasmask` or the configured clear-mask animator, clears coverage. The dedicated item animator also invokes an unconsumed callback at natural completion; the HUD-item animation requires its motion mark. Drops accumulate again in rain and dry gradually under cover while rain continues. Rain stopping clears them immediately. Disabling droplets, removing or replacing the glass item, changing the view entity and disconnecting reset the state. This state is independent of weapon droplets and world wetness.

The D3D11 shaders calculate procedural normals with finite differences. R2 computes height once and uses screen derivatives, scaled to the same normal strength, to fit within the minimum Shader Model 3 instruction limit. The shared algorithm is in `shaders/{r2,d3d11}/shared/VisorDrops.hlsli`; flat-glass damage textures are in `textures/shaders/gasmasks/`. The curved-glass shader and textures remain available.

## Actor night vision

R4's `nvg_render.ps.hlsl` uses three profiles selected by `shader_effect_range` in the equipped item's `nightvision_sect`. Profile color/gain and postprocessing parameters come from `shader_nvg_color` and `shader_nvg_postprocessing`; an explicit armor `nightvision_color` takes precedence. Profile changes through upgrades take effect on the next activation. Generation zero keeps the PPE route.

`CNightVisionEffector` retains logical device state while electronics interference suppresses the shader. Actor updates reset only visor fields in `ShaderParams`; the night-vision profile persists between frames. Clearing the whole structure would zero its radial coefficient and turn the image black. `PhaseEffectSQ` derives a locally rate-limited `NightVisionInterference` from the current counter exported as `m_affects.x`, including immediate script updates when loading an emission. Initial activation uses the current counter directly. The shader fades through `smoothstep(0.02, 0.4, ...)`, with small downward pulses during the transition, and returns the original scene at complete suppression. Falling interference restores the effect. The exported electronics interface and other devices are unchanged.

`CUIGameCustom::Render` maintains the single-instance `nv_tunnel` custom static with `hud/nvg_vignette.dds` while the actor is alive, in first-person view and has logically enabled, active night vision. Shader suppression leaves this UI mask visible. Manual switch-off, battery depletion and equipment removal use the existing device lifecycle; death and leaving first-person view hide the mask. Caption clearing recreates it on the next draw. No custom-static pointer is retained across UI resets. Weapon/scope night vision remains separate.

Configuration, default coefficients, resource setup and manual verification: [English guide](../docs/main/en/gameplay/equipment/night-vision.md), [Russian guide](../docs/main/ru/gameplay/equipment/night-vision.md).

Sources: [game effector](../../src/xrGame/EffectorNightVision.cpp), [armor profile](../../src/xrGame/ArmorBase.cpp), [portable device](../../src/xrGame/nvg.cpp), [UI lifecycle](../../src/xrGame/ui/UIGameCustom.cpp), [R4 pass](../../src/Layers/xrRenderPC_R4/r4_rendertarget_phase_screen_postprocess.cpp), [shader](../../gamedata/shaders/d3d11/nvg_render.ps.hlsl), [UI definition](../../gamedata/configs/ui/ui_custom_msgs.xml).
