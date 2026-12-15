# Volumetric fog

The froxel fog of the forward frame, after Bart Wronski, *Volumetric Fog*, SIGGRAPH 2014 (Advances in Real-Time Rendering). The air of the view's frustum is written into a grid of froxels. It is then marched along the view into two values: the light it scatters to the eye and the share it lets through. One fullscreen pass lays both over everything opaque by the frame's depth, the marks on it included. What blends is drawn after that pass and fogs itself at its own depth. Either way this replaces the distance fog. Sources: `src/Layers/xrRenderIXR/VolumetricFog.{h,cpp}`, `shaders/common/vfog_common.hlsli`, `shaders/lighting/vfog_*.hlsl`, `shaders/blends/vfog_apply.xml`.

The work is staged. The full list of stages, the current one and the notes and risks of each finished stage are in [volumetric-fog-backlog.ru.md](volumetric-fog-backlog.ru.md).

- **Stage 1:** the grid, the integral, the debug views.
- **Stage 1b:**
  - the fog over opaque surfaces moves into one pass after the marks;
  - water and the blended statics fog at their own depth;
  - the air starts at the weather's `fog_near`;
  - it is lit by one colour, the weather's fog colour, and closes at `fog_far`;
  - nothing hands a point over to the sky behind it, and nothing reads the sky by the view's direction: either showed the sky through the level;
  - the level's marks that multiply are drawn before the pass, the LOD cards' blended half after it.
- **Stage 1c:** the light around is the fog colour plus the sky's mean light, and near the eye the light of the cube the reflections keep around it, as six lobes corrected for parallax ("The light around" below).
- **Stage 2:** the sun through its cascades and the heightfield, and the frame's lamps through their shadow maps, both by a Henyey–Greenstein phase ("The sun and the lamps" below). The old shafts and lamp volumes no longer run with the fog.
- **Stage 2b:** the froxels' own history of what the shadows let through, a point of the froxel a frame, and a filter of the shadow maps in the air ("The froxels' history" below).
- **Stage 3** (current): the medium. Air in front of the weather's `fog_near`, a least scattering for beams, the sky seen through a finite height of air, a low layer that thins with height ("The medium" below).
- **Audit fixes:** resources over a reset, the fog with no grid where a pass is turned down or the air is clear, the history's validity, the shadow maps' lookups, the debug views of the frame itself ([volumetric-fog-audit-response.ru.md](volumetric-fog-audit-response.ru.md)).
- **Stage 2c:** the scattered image, what the fog smears of the scene behind it ("Scattered image" below).
- **Looked into** (no code): whether the heightfield's sun shadows can stand in for the cascades past them in the air; the summary is in the backlog.
- **Later stages, in order:**
  1. visibility in metres for new weathers;
  2. noise with the wind and local volumes;
  3. the sky's reach indoors and the light around;
  4. the lamps' own settings, their choice by what they add, shadows past the grid;
  5. particles, rain, the HUD, the reflections, water, MSAA by the sample;
  6. cost, by measurements;
  7. weather keys and the editor;
  8. acceptance.

## Switch and grid

`r_volumetric_quality` (a video setting, recompile class):

| Value | Fog |
| --- | --- |
| off / low / medium | none: the distance fog |
| high | 80 layers of depth, to the weather's `fog_far`, 512 m at most |
| ultra | 144 layers of depth, to the weather's `fog_far`, 1024 m at most |

**Grid size.** Across and down the grid has one froxel every `r_vfog_pixel_size` pixels of the view (10 by default: 192x108 at 1920x1080, 256x144 at 2560x1440, 384x216 at 3840x2160), rounded up, between 16x9 and 512x512. `r_vfog_slices` (auto / 64 / 96 / 128) sets the layers of depth; `auto` is the tier's. A change of either, or of the view's size, remakes the volumes in the next frame.

- **Shading quality.** The froxel fog needs `r_shading_quality medium` or higher. At `low` the setting forces `r_volumetric_quality off`, and the shaders define `USE_VFOG` only from `medium` up.
- **Applied tier.** `g_VolumetricFog` holds the tier the video settings applied (`VideoSettingsApply.cpp`).
- **Old effects.** With the fog drawn, the shafts and volumetric lamps of the lower tiers (`ForwardVolumetrics`) do not run: the fog scatters the sun and the lamps itself.

**Volumes:**
- two RGBA16F 3D volumes, `$user$vfog_media` and `$user$vfog_integrated`, 8 bytes a froxel. At 1920x1080 and the default froxel size a volume is 13.3 MB at high and 23.9 MB at ultra, 26.5 MB and 47.8 MB for the two; at 3840x2160 a volume is 53 MB and 96 MB, 106 MB and 191 MB for the two;
- two R8 3D volumes of the same size, `$user$vfog_history0` and `1`, a byte a froxel, the frame before's and this one's in turn: together a quarter of one volume above (3.3 MB at 1920x1080 high). Made with the grid, also with `r_vfog_temporal 0`;
- two R32F textures a texel a column, `$user$vfog_depth0` and `1`, in turn the same way;
- `CRender::VFog` owns them, not the render target; they are remade when the size they should have changes (the view's size, `r_vfog_pixel_size`, `r_vfog_slices`, the tier);
- a level load or unload lets them go, and the next frame that draws the fog makes them again.

## Passes

`CRender::RenderForwardLevel` calls `VFog.Render(Cmd)` right after `HeightfieldShadows.Render`: it writes the fog's constants, makes the grid and runs `vfog_lobes`, so every surface knows the fog is on. The froxels themselves are lit later, in `VFog.Apply`, once the depth of everything opaque is copied to `$user$position`: `vfog_depth`, `vfog_inject`, `vfog_integrate`, then the pass over the colour. The lamp atlas, the sun cascades and the lamps' records of the frame are still there. Nothing reads the integrated volume before that; the fog's two debug views are drawn by `vfog_apply` itself, from this frame's volume. All passes are recorded on the primary thread. The frame's submit and present do not change: on D3D12 the submit thread sends them as before.

| GPU event | Shader | Groups | Reads | Writes |
| --- | --- | --- | --- | --- |
| — (CPU) | — | — | weather mix, `r_vfog_*`, `RFrame` | `CBVolumetricFog` (b6), `vfog_grid.w = 1` |
| `vfog_lobes` (only with the reflections' cube around the eye, `r_vfog_ibl_scale` and `r_vfog_local_radius` above 0) | `lighting\vfog_lobes` | one group of 6 | `$user$env_fwd` t0 (the cube as its octahedral map), `$user$env_temp` t1 (its distances), the lobes of the frame before t2 | `$user$vfog_lobes0` / `1` in turn (6x2, RGBA16F) |
| `vfog_depth` | `lighting\vfog_depth` | 8x8x1 | `$user$position` t0 | `$user$vfog_depth0` / `1` in turn, u0 (R32F, a texel a column): the furthest view depth, m, of the column's pixels; the sky and the HUD count as endlessly far |
| `vfog_inject` | `lighting\vfog_inject` | 4x4x4 | b0, b1, b4, b6; the lobes t0, this frame's `$user$vfog_depth` t1, `$user$position` t2, the history t3 and the columns' depth t4 of the frame before, the lamps' tiles t48 (`$user$light_tiles`), the heightfield t49, the sun's cascades t50, the lamps' atlas t51, the lamps' records t56, what the spots project t36–t45 | `$user$vfog_media` u0: `(sigma_s * L, sigma_t)` per metre; `$user$vfog_history0` / `1` in turn, u1: the share of the sun's light that reached the froxel |
| `vfog_integrate` | `lighting\vfog_integrate` | 8x8x1, a loop along Z | `$user$vfog_media` t0 | `$user$vfog_integrated` u0: `(S, T)` at each layer's far end |
| `vfog_debug` (only while `r_vfog_debug_slice >= 0`) | `lighting\vfog_debug` | 8x8x1 | the chosen volume t0 | `$user$vfog_debug` (2D) |
| `vfog_apply` | `blends\vfog_apply` (fullscreen, pixel) | — | `$user$position`; `s_vfog` t59 | `rt_Generic_0` rgb, blend `one, srcalpha`: `dst * T + S`; then `vfog_grid.w = 2` |

**Volume writes.** The volumes are written through a storage view of the whole depth (`GpuResource::VolumeStorageView`), made with the volumes and kept as long as they are. A dispatch whose shader writes a volume at a slot it was not given fails with a log line. `NriPass::Dispatch` tells whether it was recorded: when `vfog_depth`, `vfog_inject` or `vfog_integrate` is turned down, the opaque surfaces have already left their fog to `vfog_apply`, so the pass still runs with `vfog_grid.w = 3`: no grid, the weather's air alone by each point's distance (the formula of the tail past the grid, from the eye on), and what blends after it takes the same. No surface reads the volume of an earlier frame, and the old shafts do not come back for a frame.

**Clear air.** With no extinction (`r_vfog_density_scale 0`) nothing is lit and nothing is laid: no `vfog_lobes`, no depth copy, no froxel pass and no `vfog_apply`; `vfog_grid.w` goes from 1 to 3 at the place of `vfog_apply`, which makes the fog of every later surface the identity.

**A device reset** (`vid_restart`, a change of the targets) lets the fog's volumes and targets go with the render targets; the next frame makes them again. Left alive, its compute-written targets came back from the reset without their storage use.

**Off.** At a tier below `high` the volumes are let go in the same frame. A grid that could not be made is not asked for again; another size is, and so is the same one once the fog has been turned off and on.

### Where `vfog_apply` runs

With the froxel fog drawn, the end of the opaque part of `RenderForwardLevel` is ordered so:

1. `ForwardOpaque`, the grass, `ForwardLods` (the cards cut out, which write depth), the sky, `Wallmarks`.
2. `ForwardMarks`: the scene's blended bins that multiply what is under them (scene pass `64 | 4096`, source blend `destcolor`). These are the level's own marks on walls.
3. `vfog_apply`.
4. `ForwardOpaqueLate`: the LOD cards where they fade in (scene pass 16 and the graph's late cards). They blend and write no depth, so the pass cannot fog them; they fog themselves.
5. `ForwardBlendedStatics`: the rest of the blended bins (scene pass `64 | 8192`: water without WBOIT, covering marks, light planes), the graph's second priority and the puddles.
6. The distortion, WBOIT, `ForwardSorted`, rain and the HUD's sorted surfaces.

Without the froxel fog there is no `ForwardMarks` and no `vfog_apply`: the order is `ForwardOpaqueLate`, then `ForwardBlendedStatics` with every blended bin (scene pass 64).

Why the two moves:
- **Marks before the pass.** Multiplied after it, a mark multiplies the air's light in front of the wall as well: `(c * T + S) * 2m`, not `(c * 2m) * T + S`. On a dark wall at 69 m (`T` 0.62) a capture showed a mark 39–67 % darker than the fog around it.
- **Blended cards after the pass.** Drawn before it with no depth, the far cards were taken for the sky and left without fog: black shapes at the edge of the level.

What the pass does:
1. **Fresh depth.** It copies the depth again (`copy_position`), because the depth pass leaves out the grass and the cut-out LOD cards. Under `r_msaa` it first resolves the multisampled depth into the window's depth: the nearest sample, as `RenderForwardOcclusion` does.
2. **Skipped pixels.**
   - The HUD (depth below 0.02, its own depth range) is left clear.
   - The sky (depth 1: the sky writes no depth) is fogged as a point past `fog_far`, by `r_vfog_sky` of that: at 1 it turns whole to the air's light, as the edge of the level does, so no line shows between them.
3. **Phase switch.** It sets `vfog_grid.w = 2`.

What `vfog_grid.w` means to the surfaces:

| `vfog_grid.w` | Opaque surfaces | Blended surfaces |
| --- | --- | --- |
| 0 | distance fog | distance fog |
| 1 (before `vfog_apply`) | no fog; `vfog_apply` lays it | no fog; `vfog_apply` lays it |
| 2 (after `vfog_apply`) | — | fog at their own depth |

Why one pass after the marks: a mark that multiplies the wall is drawn over the wall's colour. Fogged in each shader, `(c * T + S) * m` is not `(c * m) * T + S`: the fog under a mark was multiplied by the mark.

### Which shaders read `s_vfog`

- **Forward scene:** pixel stage `t59`. The vertex stage's `t59` is a page of vertices.
- **`scene_light`:** `GpuScene::Light` binds it at `t59` for the debug views only. Opaque pixels are fogged by `vfog_apply`.
- **`GfxCmdList` draws:** bound beside `s_sky_behind` (`RenderSkyBehind`).
- **Not read:** a reflection-cube face (`SURFACE_REFLECTION_FACE`) keeps the distance fog.

How each kind of surface takes the fog:

| Surface | Before `vfog_apply` | After `vfog_apply` |
| --- | --- | --- |
| opaque (`default_shade`, `scene_light`) | none | — |
| blended through `default_shade` (glass, statics of pass 64, the blended LOD cards, sorted) | none | `rgb * T + S`, alpha kept |
| `water_baked` | — | `rgb * T + S`, alpha kept |
| `wallmark` that covers | whole, no fading | `rgb * T + S`, alpha kept |
| `wallmark` that multiplies (`WALLMARK_MULTIPLY`) | whole: the frame draws all of them here | `lerp(0.5, mark, T)`, an approximation kept for a mark the graph draws late |

## Grid and formulas

**Layers** are exponential in view depth:
- the boundaries are `b(0) = 0`, `b(1) = N`, and `b(k) = N * exp((k - 1) * log(F / N) / (D - 1))` for `k = 1..D`;
- `N` is `r_vfog_near`, `F` the grid's far end, `D` its depth;
- layer `i` spans `b(i)..b(i + 1)`;
- a view depth maps back to `k = 1 + (D - 1) * log(z / N) / log(F / N)` (`vfog_layer`).

**The integral** is energy-conserving (Hillaire 2015). Each layer is taken as even air and integrated whole, so the result does not depend on the layer thickness.

```
ds = (b(i + 1) - b(i)) * |ray per metre of view depth|
Tr = exp(-sigma_t * ds)
S += T * (Ls - Ls * Tr) / sigma_t        (Ls = sigma_s * L, as the inject pass stores it)
T *= Tr
Integrated[i] = (S, T)
```

**Sampling** (`vfog_sample`):
- The layer coordinate is `w = (clamp(k, 1, D) - 0.5) / D`, with trilinear filtering.
- In front of the first boundary the result fades to `(0, 0, 0, 1)` at the eye.
- Past `F`, a tail of the same air is added: `S = S_grid + T_grid * S_tail`, `T = T_grid * T_tail`. The tail's light is `L`, the light around, the same all over the view. It is not read back from the last layer as `S_grid / (1 - T_grid)`: where the air starts near the grid's end both are half floats next to `(0, 1)`, and their quotient gave none or half of the light in the middle of the view, a dark clear patch that grew as `fog_density` fell.
- A layer of no air is skipped by the integral, so the share let through stays exactly 1 in front of `fog_near`.
- **Closing at `fog_far`.** Over the last fifth of the way to the weather's `fog_far` (metres along the ray), what is left goes to none: `T' = T * saturate((fog_far - d) / (0.2 * fog_far))`, `S' = S + L * (T - T')`. The distance fog hid the edge of the level whole; the extinction alone left a fiftieth to a seventh of it.
- A surface becomes `colour * T' + S'`. Nothing moves toward the sky behind it: the air's own light is what a point turns to.

**Stage 1b air:**
- `Start = clamp(fog_near, 0, fog_far)`: the air begins `Start` metres along the ray, where the distance fog began. The layer that holds `Start` gets the share of itself past it.
- `sigma_t = ln(50) * (0.5 + 0.5 * fog_density) / max(fog_far - Start, 1) * r_vfog_density_scale`. At the weather's `fog_far`, the densest fog lets through a fiftieth and the clearest about a seventh.
- The light around reaches a point of the air from every side, so what it scatters does not depend on where the eye looks. It is the sum of three parts (stage 1c), described under "The light around" below.
- **Rejected:** `L` read from the sky cube along each froxel column. In a thick fog the whole view turned to a blurred picture of the sky, which read as the sky showing through the level, and the columns below the horizon read the cube's dark underside.

## The light around (stage 1c)

`L(p) = L_far + near(p) * (L_local(p) - L_sky)`, linear, where `p` is a point of the air.

**Far from the eye: `L_far = L_fog + L_sky`**, one colour all over the view (`vfog_scatter.rgb`). The tail past the grid and the closing at `fog_far` use it too.
- `L_fog = fog_color` decoded to linear, times `r_vfog_ambient_scale`.
- `L_sky`: the sky's light under an open sky (`vfog_sky.rgb`).
  - Source: the mean colour of the weather's two ambient cubes (`$user$env_s0` / `env_s1`, the small sky cubes that light the level's surfaces), blended by the weather's weight.
  - It is multiplied by `sky_color * 1.2`, as the sky is drawn, and decoded to linear.
  - It is taken over the whole sphere with the ground dark (`5 / 6`), times `r_vfog_ibl_scale`.
  - The mean is measured on the CPU when a weather loads, from the cube's file, as its brightness already was.

**Near the eye: `L_local(p)`**, from the cube the reflections keep around the eye (`r_offscreen_reflection_quality`).
- The cube stands at the eye along the world's axes. Its faces reach `0.4 * far_plane`, and it holds the distance of every texel.
- `vfog_lobes` turns it into six lobes, one along each axis both ways. A lobe has:
  - the light its side holds, by its share (how much of the side is the scene; the rest is sky), read from the blurriest level of the octahedral map;
  - how far the side is, `d`: the harmonic mean of 8x8 distances over the face.
- The lobes settle over time (0.9 of the frame before at 60 frames a second, by the frame's time at any other rate). A frame without them drops the history. In the frame of a camera cut they are not read at all: the cube is still the old place's.
- At a point `p` from the cube's middle, side `i` weighs `(d_i / max(d_i - p.n_i, d_i / 4))^2`: the air by a lit wall is lit by it. This is the parallax correction: the cube's sides are a box fitted to its depth.
- `L_local = sum(w_i * (light_i * r_vfog_ibl_scale + (1 - share_i) * sky_i)) / sum(w_i)`. `sky_i` is the sky's light, none for the side that faces the ground.
- Under an open sky with nothing near, `L_local = L_sky`, and the term adds nothing.

**The way over: `near(p)`.**
- `R = r_vfog_local_radius * D`, where `D` is the harmonic mean of the six `d_i`: the size of the place the eye is in.
- `near = smoothstep` of `1 - r / R`, where `r` is how far `p` is from the eye.
- In a room of 3 m the cube lights the air for some 7 m. The air past a window is lit by the sky again.

**What this is not.** The light changes with where a point of the air is, by six lobes, never with where the eye looks. No picture of the sky or of the level can show in the fog.

**Without the cube** (`r_offscreen_reflection_quality off`, the first frames of a level, `r_vfog_local_radius 0`) the air keeps `L_far`. With `r_vfog_ibl_scale 0` it is lit by the fog colour alone, as in stage 1b.

## The sun and the lamps (stage 2)

Each reaches a point of the air along one way, so what the air scatters of it depends on where the eye looks. `vfog_inject` adds both to the light around, per froxel, as the mean over a few points inside it:

`L(p) += L_sun * phase(cos_sun) * V_sun(p) + sum over lamps(L_lamp(p) * phase(cos_lamp))`

- **Scale.** A light is taken as it lights a surface that faces it (colour doubled and decoded, no division by pi). Air that scatters evenly sends a quarter of that to the eye; `r_vfog_sun_scale` and `r_vfog_local_scale` multiply it.
- **Phase.** Henyey–Greenstein, scaled to 1 at `g = 0`: `(1 - g^2) / (1 + g^2 - 2 g cos)^1.5`, `g = r_vfog_anisotropy`. `cos` is 1 where the eye looks into the light. At the default 0.5 the air toward the sun is 6 times brighter than evenly lit air, away from it 0.22 times.
- **Points of a froxel.** A shadow's edge is finer than a froxel, so one point a froxel lights or darkens the air a whole froxel at a time and the edge shows as steps. The sun is taken at `r_vfog_sun_samples` points (4) and the lamps at `r_vfog_lamp_samples` (2), spread along the froxel's depth and across it by a fixed pattern, the same in every froxel and every frame. The lamps take them every frame, each lamp along its own stretch of the froxel (below); the sun where a froxel has no history (below). With `r_vfog_jitter 1` the pattern is shifted every frame, by a sequence of 16 that every froxel enters at its own turn: each frame is then noisier, and what smooths the picture over frames (TAA, DLSS, FSR, XeSS) is left to make the mean; with none of them the noise stays in the picture. Across the view the points come in pairs, one mirrored through the froxel's middle from the other, and an odd count has its first point in the middle, so their mean is the middle: two points both to one side of it shifted the light of every froxel the same way. Each point lies at its view depth along its own ray.
- **Spread of the points.** They reach `r_vfog_sample_spread` froxels to each side of the froxel's middle, across the view and in depth, thicker towards the middle (a tent). At the default 0.5 they stay inside the froxel. At 1 they span two froxels, and a froxel holds what the lookup between froxels makes of it: a light that crosses the layers askew then leaves no pattern along it (the expanded froxel sampling of The Last of Us Part II), at the price of light taken from past the froxel's sides. No point stands in front of where the air starts.
- **The sun's shadow, `V_sun`.** The sun's cascades and, past them, the level's heightfield, as a surface reads them (`surface_sun_shadow`), by `r_vfog_shadow_filter` at each point. Past both the sun is taken as unblocked.
- **A lamp.** The lamps of the frame's list (`g_surface_lights`, up to 63) that reach the 16 px tiles of the view the froxel's points are seen in (`$user$light_tiles`, the tiles the surfaces use; a tile is tested by its sides alone, so it holds at any depth), with the falloff a surface gets, its shadow map and the texture a spot projects. A froxel's points may fall into several tiles: the lamps of all of them are tried. A frame with no lamps reads no tile.
- **A lamp that wants a shadow** (its shadow flag set, lamp shadows on, not a HUD lamp) lights no air it has no shadow map for this frame: a lamp past the shadow entries' limit, a lamp left out of the atlas, a side of a point lamp's cube with no map. A surface takes such a lamp whole; in the air that lit the room behind a wall. A lamp with no shadow flag lights the air unshadowed, as before.
- **A lamp's shadow in the air** is read by `r_vfog_shadow_filter` (one tap, 3x3 or 5x5 texels of the map), at the point's own depth from the lamp less 2.5 cm. The depth scale and bias of the lamp's matrix, which keep a surface from shadowing itself, are taken out: they are a share of the map's depth, so in metres they grow with the square of the way from the lamp, and the air behind a thin wall was lit. The two numbers ride in the lamp's shadow entry (`direction.zw` of its second record). The filter's taps are spread over what the froxel covers of the map, up to 4 texels apart: a texel apart they read 3 texels of the tens a froxel spans, and a shadow's edge stepped from froxel to froxel. They take the depth with no bias of their own. The lookup is moved in from the edge of the lamp's place in the atlas by as much as the taps reach; the texture a spot projects is read where the point is, not where the lookup was moved to, so the picture's edge is the same under every filter.
- **A lamp at a time.** Every lamp is lit and shadowed by itself, and the lamps are summed: no lamp's shadow dims another lamp's light. A lamp lights the stretch of the froxel's middle ray that lies inside its range, within the part of the layer that holds air and that the eye sees. Its light with nothing in its way is the mean of four points of that stretch, with no map read, times the stretch's share of the layer: taken at one depth, a cone or a falloff thinner than a layer lit a froxel whole or not at all, a torch's beam showed the layers as steps, and a lamp smaller than a far layer fell between the points. The share its shadow map and its projected texture let through is taken at `r_vfog_lamp_samples` points of the same stretch, spread across the view by `r_vfog_sample_spread`, each weighed by the lamp's light there. Where the lamp lights none of those points and does light the middle ray, the share is read once more at the brightest of the four. A lamp with neither a map nor a projected texture reads nothing but its four points. Nothing is kept over frames.
- **The light a torch sheds all around** (the torch's second light, with no cone) casts its owner alone and no level, so in the air it shines through walls around whoever carries it. `r_vfog_local_use_omni 0` leaves these lights out of the air; surfaces take them as before. Such a light is told by what it casts: a light with no cone that casts one object alone or, in the first person, passes the viewer by. Its record has a quarter more in `color.w`.
- **A cone's edge.** A spot that projects a texture is cut sharp at its cone on a surface. In the air the cut fades over what one froxel spans as the lamp sees it, centred on the cone: a sharp cut stepped from froxel to froxel. Other spots keep the surface's soft edge.
- **Where the heightfield answers.** With `r4_heightfield_shadows 1` on a level that has a heightfield, the air takes the sun's shadow from it wherever the cascades do not cover a point, as a surface does. The widest cascade is `r2_sun_far` (160 m) across around the eye; from some 80 m on, to the grid's end, the heightfield answers. The grid reaches the weather's `fog_far` (346 m in the clear weather) so that the long shafts of far hills and buildings are in it: past a grid's end the sun is unshadowed (next line). `r_vfog_debug_sun` shows which source answers where.
- **The grid's far end** is the weather's `fog_far`, where the air closes, and no further than 512 m at `high` and 1024 m at `ultra`. The layers grow with depth: at 350 m a froxel is some 2.4 m across at 1920 wide and some 30 m deep at `high`. Only where `fog_far` is past that limit is there air past the grid, lit by the unshadowed far light.
- **Far from the eye.** The tail past the grid and the closing at `fog_far` add the sun unshadowed by the same phase, so the grid's end does not show against the sun.
- **A static sun, or `r_shadow_quality off`** (no cascades) puts no sun in the air: nothing would keep it out of a room.
- **A shadow's edge is linear in the air.** Where a filter finds half of a map's texels lit, the air takes half of the light. A surface takes that share to the power 2.2 (0.22 for a half), which the air took too before; the heightfield's answer was linear already.
- **A spot's map is read only in front of the spot and inside its place in the atlas,** and the filter's taps are held inside that place: at a cone's edge and with the 5x5 filter the lookup was another lamp's map.
- **Froxels with no air** (in front of `fog_near`) skip all of it.
- **Old effects.** With the fog drawn, `ForwardVolumetrics` (the sun shafts and the lamps' volumes) does not run.

### The froxels' history

A few fixed points a froxel leave a shadow's edge a froxel coarse, and as the eye moves the edge steps from froxel to froxel. With `r_vfog_temporal 1` (default) the fog has its own filter over frames for the sun's shadow. The lamps have none: a lamp on a head moves or stands from frame to frame, and a share kept for the lamps of a froxel together was another lamp's as often as its own, which flickered and let light through walls. It does not lean on TAA, DLSS, FSR or XeSS and works the same under every anti-aliasing and upscaling mode, MSAA, FXAA, SMAA and none included.

- **What is kept.** Only the share of the sun's light that its shadows let through. The light itself, the air and the fog's colour are never kept, so a change of weather, a lamp's colour or its flicker shows in the same frame.
- **No history of a frame without the sun.** A frame the air takes no sun in (its colour is zero, `r_vfog_sun_scale 0`, no cascades) leaves no history to the next: every froxel would be kept as reached, and with the sun back a room showed it through its roof for as long as the history holds. None either in the frame after `r_vfog_debug_sun` is changed, or after the sun has turned by more than a degree in one frame (the time of day set by hand).
- **A point a frame.** A froxel with a history takes the sun's shadow at one point, another every frame: evenly anywhere within `r_vfog_sample_spread` froxels of its middle, across the view and in depth, by a sequence of 16 that every froxel enters at its own turn. The point moves in the world; the shadow map is read where the point is. It is clamped to the frame's depth as the fixed points are.
- **Finding the history.** The froxel's middle in the world is carried into the grid of the frame before by that frame's camera and layers, and the history is read there between froxels. The kept share falls by `e` every `r_vfog_temporal_time` seconds (0.1) whatever the frame rate, and is never over 0.99.
- **Empty air keeps nothing.** A froxel in front of where the air starts holds no share; when the weather moves `fog_near` toward the eye, the froxels that now hold air start from the fixed points.
- **No history** in the first frame, after a frame without the fog, a new grid or a cut of the camera; for a froxel whose middle was outside the grid of the frame before or within half a froxel of its edge; and for one the frame before did not light, hidden then behind what the eye saw (by `$user$vfog_depth` of that frame: the nearest column and the eight around it). Such a froxel takes the fixed points (`r_vfog_sun_samples`) and starts its history from them: it is right in its first frame, a froxel coarse, and settles after.
- **A byte a froxel.** The history is R8; the value is rounded up or down by chance, so a share that changes by less than a byte's step a frame still gets there.
- **`r_vfog_temporal 0`:** the fixed points alone, every frame, as in stage 2. The history volumes stay but are not read.
- **The shadow maps' filter,** `r_vfog_shadow_filter` (off / 3x3 / 5x5, default 3x3): the lamps' atlas and the sun's cascades are read in the air over that many texels. It softens an edge by texels of the map, so mostly near a lamp, where a froxel covers few of them, and it takes the grain off a single point's answer. Far from a lamp a froxel covers tens of texels and the history does the work. The heightfield past the cascades keeps its own filter.

### The medium

The air is one medium of three parts, summed in every froxel and in the formulas past the grid.

- **The weather's air** starts at the weather's `fog_near` and closes at `fog_far`, as before. The weather's `fog_density` moves that start: `fog_near = (1 - fog_density) * 0.85 * fog_distance`, at the eye at 1 and at 85% of the way at 0, while the extinction per metre falls as the start comes nearer (0.040 to 0.011 at `fog_distance 350`). The stock weathers have 0.9 nearly everywhere: the air starts 8.5% of the way out, some 30 m in the clear weather.
- **In front of `fog_near`** the same air is there, `r_vfog_haze` of it (0.05): not a layer of its own, which stood twice where a weather or a zone brings `fog_near` to the eye. At 0.05 a point 30 m off keeps 0.98 of its light. Without it a lamp in a room drew no beam, in any weather that starts its fog past the room.
- **The low air** (`r_vfog_ground_density`, off at 0): `density * exp(-(y - base) / height)` above `r_vfog_ground_base`, a world height, and `density` under it. It lies in hollows and leaves roofs clear; the base is the level's own, so it is off until set.
- **A beam** is scattered by no less extinction than `r_vfog_beam` for the lamps (0.005 per metre) and `r_vfog_beam_sun` for the sun (0.001), whatever the air hides: the light the air scatters of them is `L * max(extinction, beam)`, what it hides is by its extinction alone. This is not physical: thin air gives off more of a lamp's light than it takes away. It is what lets a torch or a window's shaft show in air that leaves the scene clear.
- **The sky** is seen through `r_vfog_top` metres of air above the eye (30): a ray that climbs leaves the air after that much height, so straight up the sky is nearly clear, and towards the horizon the way through the air has no end and the sky is hidden as the edge of the level is. `r_vfog_sky` still scales what is laid.
- **Past the grid, and with no grid,** the same three parts are summed along the ray by a formula (`vfog_thickness`): the weather's air whole, the low air by four points of the stretch.
- **`r_vfog_density_scale`** scales all of it, the beams' least included; at 0 with no low air nothing is drawn.

### Scattered image

Light that crosses fog is not only dimmed: part of it is scattered a little aside and still reaches the eye, so things seen through fog lose their outlines and a lamp or the sun gets a soft glow. The froxels do not trace that. `phase_post` adds it in screen space, after the idea of OCASM's SSMS: the picture is blurred, and each pixel gives way to the blur by how much of it the fog hides.

- **Source.** `$user$bloomA`, the picture at half size that the bloom's first level always draws (also with the bloom off): after the anti-aliasing and the scaling, so at the screen's size under DLSS, FSR, XeSS and every anti-aliasing mode. The full picture is not read again.
- **Weight.** `vfog_scatter_prefilter` takes it to a quarter size, every texel times `1 - T` at its depth, with that weight in alpha (`$user$vfog_scatter0`, RGBA16F). The sky's weight is `r_vfog_sky * r_vfog_scatter_sky` of its own; the HUD's is 0.
- **Blur.** `r_vfog_scatter_radius` levels (4), each half the one before (`$user$vfog_scatter1`..`4`, four taps down), then added back up level by level into the level above (nine taps, blended one-one into the target, no second set of targets).
- **Laid** in `combine_2`, before the bloom is added: `colour = lerp(colour, blur.rgb / blur.a, r_vfog_scatter * (1 - T))`. Divided by its alpha, the blur is the mean of the pixels the fog hides, each by how much: a pixel the fog does not hide (the hands, the weapon, a near wall) is in no pixel's blur, and keeps its own colour. SSMS has no such division, and near things darken the fog around them there.
- **No history:** nothing of a frame before is in it, and nothing trails.
- **Not drawn** with `r_vfog_scatter 0`, without the froxel fog, in clear air (`r_vfog_density_scale 0`), under a debug view and at `r_shading_quality low`: no pass, and `combine_2` takes no extra lookup.
- **Cost:** one pass at a quarter of the screen with four depth and four fog lookups a texel, then three small passes down and three up; in `combine_2` one depth, one fog and one blur lookup a pixel. Memory at 2560x1440: some 2.6 MB.

## Console


| Command | Range | Default | Meaning |
| --- | --- | --- | --- |
| `r_vfog_distance` | 0–2048 | 0 | the grid's far end in metres; 0 is the tier's limit (512 / 1024). Never past the weather's `fog_far`, never under 8. A short one (128) puts the layers closer together near the eye and leaves the far sun unshadowed |
| `r_vfog_near` | 0.1–4 | 0.5 | the first layer's far end, m |
| `r_vfog_density_scale` | 0–10 | 1 | multiplies the air's extinction. Below 1 the closing at `fog_far` is laid by the same share; at 0 there is no fog at any distance |
| `r_vfog_ambient_scale` | 0–10 | 1 | multiplies the fog colour's part of the light the air scatters |
| `r_vfog_ibl_scale` | 0–10 | 1 | multiplies the sky's part and the part of the cube around the eye; 0: the fog colour alone |
| `r_vfog_local_radius` | 0–8 | 2.5 | how far the cube around the eye lights the air, in mean distances of the cube; 0: not at all |
| `r_vfog_sun_scale` | 0–10 | 1 | multiplies the sun's light in the air; 0: none |
| `r_vfog_local_scale` | 0–10 | 1 | multiplies the lamps' light in the air; 0: none |
| `r_vfog_anisotropy` | 0–0.9 | 0.5 | how much more of the sun and the lamps the air scatters forward; 0: evenly |
| `r_vfog_pixel_size` | 4–32 | 10 | the pixels of the view a froxel is wide and high; smaller is a finer grid, and its cost grows by the square |
| `r_vfog_slices` | auto / 64 / 80 / 96 / 128 / 144 | auto | the grid's layers of depth; auto: 80 at high, 144 at ultra |
| `r_vfog_sun_samples` | 1–8 | 4 | the points of a froxel without a history the sun's shadow is taken at; 1: its middle |
| `r_vfog_local_use_omni` | 0 / 1 | 1 | the light a torch sheds all around lights the air; 0: it does not (a switch for comparing the two) |
| `r_vfog_lamp_samples` | 1–4 | 2 | the points of a froxel a lamp's shadow and projected texture are taken at, every frame, along the lamp's stretch of the froxel; the lamp's light itself is always four points |
| `r_vfog_jitter` | 0 / 1 | 0 | those points, and the sun's where a froxel has no history, are shifted every frame; needs TAA or an upscaler to smooth the noise (a switch for comparing the two) |
| `r_vfog_sample_spread` | 0–1 | 0.5 | how many froxels to each side the points of a froxel reach; 0.5: inside the froxel, 1: two froxels wide, 0: all at its middle (a lamp's points still lie along its stretch of the froxel's depth) |
| `r_vfog_cubic` | 0 / 1 | 1 | `vfog_apply` reads the grid by a cubic filter across the view (four lookups); 0: linear, one lookup |
| `r_vfog_sky` | 0–1 | 1 | how much of the fog is laid over the sky; 0: the sky as it is drawn |
| `r_vfog_haze` | 0–1 | 0.05 | the air in front of the weather's `fog_near`, as a share of the air past it; 0: none, as before |
| `r_vfog_beam` | 0–0.1 | 0.005 | the least extinction, per metre, the lamps' light is scattered by; 0: by the air's own |
| `r_vfog_beam_sun` | 0–0.1 | 0.001 | the same for the sun; high values lay a veil towards the sun |
| `r_vfog_top` | 1–1000 | 30 | how high above the eye the air stands, m: the sky is seen through that much of it; larger hides more of the sky above the horizon |
| `r_vfog_ground_density` | 0–1 | 0 | the low air's extinction at its base, per metre; 0: none. 0.02 leaves a fiftieth of a point 200 m off |
| `r_vfog_ground_base` | -1000–1000 | 0 | the world's height of the low air's base, m |
| `r_vfog_ground_height` | 0.1–500 | 5 | the height over which the low air thins by e, m (by half every 0.69 of it) |
| `r_vfog_scatter` | 0–1 | 0.5 | how much of what the fog hides of a pixel gives way to the scene blurred around it; 0: off, no pass |
| `r_vfog_scatter_sky` | 0–1 | 0.5 | the share of that for the sky: 1 smears the clouds and the sun's disc as a far wall, 0 leaves the sky sharp and out of the blur |
| `r_vfog_scatter_radius` | 2–5 | 4 | the levels of the blur, each twice as wide; the widest is 1/32 of the screen at 4 |
| `r_vfog_temporal` | 0 / 1 | 1 | the froxels keep what the sun's shadows let through over frames, a point of the froxel a frame; 0: the fixed points alone. The lamps are not kept either way |
| `r_vfog_temporal_time` | 0.03–0.5 | 0.1 | seconds over which that history settles; shorter follows a moving shadow sooner and shows more grain |
| `r_vfog_shadow_filter` | off / 3x3 / 5x5 | 3x3 | the texels of a shadow map read at each point in the air; off: one tap |
| `r_vfog_debug_sun` | off / heightfield / cascades / source | off | what shadows the sun in the air, for checking: the heightfield alone (wherever it covers, the cascades left out), the cascades alone, or the sun's light in the air coloured by what answers at each point: green the cascades, red the heightfield, blue nothing |
| `r_vfog_debug_slice` | -1–143 | -1 | the layer `$user$vfog_debug` shows; -1 none |
| `r_vfog_debug_volume` | media / integrated / history | integrated | which volume it shows; history: the share of the sun its shadows let through, in red |

## Debug views

- `r_debug_view vfog_transmittance`: `T` at each surface, white clear, black hidden; on the sky what `r_vfog_sky` leaves of it, white at `r_vfog_sky 0`. White all over in air with no extinction.
- `r_debug_view vfog_slice`: a colour per layer at each surface, grey past the grid.

Both views are blue where there is no froxel fog (a lower tier, a reflection face, the editors). On what is opaque they are drawn by `vfog_apply` in place of the fog, from this frame's volume and by the filter the fog itself is read with; a blended surface shows its own value. Under any other debug view `vfog_apply` does not run, so that view's colours are not fogged over. The Render debug window lists `$user$vfog_debug` while a slice is picked: [render-debug.md](render-debug.md).

## Limitations (stage 2)

- **The air has no noise yet,** and the weather's own part of it no height: only the low air thins upwards.
- **Every froxel the eye sees is lit now.** Before, the froxels in front of `fog_near` held no air and were skipped, most of the grid in a clear weather; `vfog_inject` costs more by as much. `r_vfog_haze 0`, `r_vfog_beam 0`, `r_vfog_beam_sun 0` bring the skip back.
- **Beams are brighter than the air is thick.** A lamp close to the eye in clear air adds light and hides nothing; many bright lamps near each other may wash the air out. `r_vfog_beam` and `r_vfog_local_scale` set it.
- **The sky's air is a flat slab above the eye,** of the weather's air alone: it moves with the eye, and from a hill the horizon's haze is as from a valley.
- **The low air past the grid** is summed at four points of the stretch: a thin layer far off may be missed or doubled there.
- **Medium and high differ more near the eye:** the distance fog of the lower tiers has no air in front of `fog_near`.
- **The scattered image is a look, not a tracing.** It is as wide on the screen at any distance, where real scattering is wider the further the light went through the fog. Bright things are clamped at 64 before the blur.
- **The scattered image at silhouettes.** Under DLSS, FSR and XeSS the depth is the rendered frame's, smaller than the screen and jittered: the edge between a sharp near thing and the smeared fog behind it may show that depth's steps. Without TAA a small bright highlight far in the fog may flicker in the blur.
- **What blends reads the depth behind it** in the scattered image: glass or smoke in front of far fog is smeared as the fog behind it is.
- **Shadows in the air are a froxel coarse.** Nothing finer than a froxel shows, and thin shafts far off merge. The history smooths how an edge crosses the grid; it does not sharpen it.
- **A shadow of the sun that moves trails** in the air for some `r_vfog_temporal_time` after it: a door that opens, a character crossing a shaft, the sun's shadows at a fast time factor. Shorter time, less trail, more grain. A lamp's shadows never trail.
- **Grain.** A froxel with a history takes the sun at one point a frame. At a low frame rate the history holds few frames (at 30 fps and 0.1 s some four), and a hard edge near the eye may shimmer; `r_vfog_shadow_filter`, a longer time or `r_vfog_temporal 0` are the ways out.
- **Lamps get no history:** their shadows step across the grid as the eye turns, a froxel at a time, by `r_vfog_lamp_samples` points and `r_vfog_shadow_filter`. `r_vfog_jitter 1` trades the steps for noise.
- **Lamps cost every point every frame:** four points of light a lamp a froxel, and `r_vfog_lamp_samples` shadow lookups for a lamp with a map or a projected texture, where a froxel with a history took one. A lamp whose range the froxel's middle ray does not cross costs one test.
- **A lamp narrower than a froxel off its middle ray is missed:** a lamp's stretch is where the froxel's middle ray crosses its range, and a cone thinner than the gaps between the four points may still fall between them.
- **Froxels lit only for the columns two to their side** (at a silhouette) have no history and stay on the fixed points.
- **The history's edges.** At the sides of the view and where something stepped out of the way the air is a froxel coarse for the first frames.
- **Lamps cost by their count in a tile,** by the froxels and by `r_vfog_lamp_samples`. A tile holds every lamp whose range crosses it at any depth, so a lamp lit far behind a froxel is still tried there; many lamps in one direction at `ultra`, a small `r_vfog_pixel_size` or a 4K view is the case to measure.
- **Every lamp lights the air,** by `r_vfog_local_scale` alone: the volumetric flag of a lamp and its own intensity and distance, which the lamp volumes of the lower tiers follow, are not read.
- **A lamp that wants a shadow and gets no map** is missing from the air, though it lights surfaces.
- **Wider points leak a little.** At `r_vfog_sample_spread 1` a froxel takes light from up to a froxel past its own sides: the air just behind a thin wall may take some of the light in front of it. The cubic filter of `vfog_apply` widens what is in the grid a little more: it does not look at the depth of the columns beside.
- **Light through a wall.** A point of a froxel is not taken behind what the eye sees at its pixel, so a wall that faces the eye no longer shows the light behind it. A lamp's shadow map is read in the air without the depth scale and bias a surface needs (`r2_ls_depth_scale`, `r2_ls_depth_bias`: some 10 cm at 10 m from a lamp, more further off), 2.5 cm nearer the lamp at any distance in their place. What is left: a wall seen edge-on (the points to its side are in the open), a wall thinner than those 2.5 cm, and what is hidden only by something that blends.
- **Hidden froxels are dark.** A froxel that starts past what its column and the two columns to each side see is not lit: the rgb of `$user$vfog_media` is black there, its alpha still the air's extinction. Glass, water and particles stand in front of what is opaque and read only froxels that are lit.
- **The cubic filter is for the opaque scene only.** What blends after `vfog_apply` (water, glass, sorted surfaces) reads the grid by straight lines, and the cubic filter softens the fog's detail a little.
- **The grid's far end follows the weather.** With `fog_far` under the tier's distance the layers move as the weather changes; an interior is not given a shorter grid yet.
- **The grid follows the view's size.** A view that changes size every frame would remake the volumes every frame.
- **The far sun is unshadowed** past the cascades and the heightfield, in the tail past the grid and in the closing at `fog_far`: a far wall in shade at the end of a long tunnel that looks toward the sun is lit by it.
- **The sun's cloud mask** does not dim the sun in the air.
- **Indoors.** The room the eye is in lights its own air. A room seen from outside keeps the light of the open air: the cube stands at the eye and does not know what is inside. Stage 2 dims that by the reach of the sky at each froxel.
- **The cube's light** is a frame late, has the distance fog in it, and is absent without `r_offscreen_reflection_quality`. Its faces are drawn a few a frame, so the lobes follow a change of light over some ten frames; a cut of the camera drops what they held.
- **The fog colour and the sky add up.** A weather whose `fog_color` already matched its sky is brighter than in stage 1b; `r_vfog_ambient_scale` and `r_vfog_ibl_scale` set the two apart.
- **MSAA.** Under `r_msaa`, `vfog_apply` fogs every sample of a pixel by its nearest sample's depth. At an edge between near and far, the far samples get the near fog. A sky sample beside geometry gets that geometry's fog.
- **Still on the distance fog:** particles (`billboard`), rain, the HUD shaders and the portals.
- **The sky near the horizon is the air's light alone,** its clouds and a low sun's disc with it; how high that reaches is `r_vfog_top`. `r_vfog_sky` below 1 lets the sky through and brings the line at the edge of the level back by as much.
- **Reflections.** The reflection cube, SSLR misses and the mirrored cube keep the distance fog.
- **Light planes** and other blended bins that add keep their own shaders and are not fogged.
- **The air itself has no temporal filter.** With a uniform medium none is needed; only the shadows' share is kept.
- **Editors.** The editors do not draw it.
- **`fog_params`** stays as it is: culling and SSLR read it.

## RenderDoc checks (D3D11 and D3D12, a loaded level, `r_volumetric_quality high`)

1. **Pass order.** In `FORWARD_LEVEL_FRAME`, `vfog_lobes` comes after `HeightfieldShadows`; `vfog_depth`, `vfog_inject` and `vfog_integrate` come after the sky and the marks, right before the fullscreen `vfog_apply`.
2. **`vfog_inject`.**
   - u0 is a 3D RGBA16F texture of the view's size over `r_vfog_pixel_size` by 80 (192x108x80 at 1920x1080), and its storage view covers all 80 slices.
   - t50 is the sun's cascade array and t51 the lamps' atlas, both read as depth; t56 holds the frame's lamps (its first record's x is their count).
   - On D3D12 the debug layer reports no state errors, in a frame that drew lamp shadows as well.
   - In `$user$vfog_media` a slice across a shaft through a window or leaves is lit where the sun passes and dark beside it; around a lit lamp it shows the lamp's sphere or cone.
3. **`vfog_integrate`.**
   - t0 is `$user$vfog_media`, u0 `$user$vfog_integrated`.
   - In the Texture Viewer, slice 0 is near `(0, 0, 0, 1)`, and alpha falls steadily toward the last slice.
   - With a non-zero `fog_near`, the first slices stay at alpha 1.
   - With `r_vfog_local_radius 0`, the rgb of a slice is one colour all over it: the fog colour plus the sky's, by how much the air hides.
   - With it on, `vfog_lobes` comes before `vfog_inject`. `$user$vfog_lobes0/1` are 6x2: row 0 is each side's light and share, row 1 its distance in metres. In a room the shares are near 1 and the distances a few metres; under an open sky the upward lobe's share is near 0.
4. **`vfog_apply` placement.** It comes after `Wallmarks` and `ForwardMarks`, and before `ForwardOpaqueLate`, `ForwardBlendedStatics`, `ForwardSorted` and `ForwardOit`.
   - Its state: blend `ONE, SRC_ALPHA`, write mask RGB, no depth test.
   - Under `r_msaa` it is preceded by `depth_resolve_ms` into the window depth.
   - Per pixel: a wall is dimmed toward the fog colour, and at `fog_far` the output alpha is 0. HUD pixels keep their colour (output `(0, 0, 0, 1)`); a sky pixel at `r_vfog_sky 1` has output alpha 0 and the air's far light.
5. **Draw contents.**
   - A `ForwardOpaque` draw and the `SceneLight` dispatch write no fog. Pixel history at a far wall shows the colour change only at `vfog_apply`.
   - A draw of water in `ForwardBlendedStatics` reads t59 and writes fogged rgb with its own alpha.
   - `ForwardMarks` holds the `r1_wmarkmult` bins; `ForwardBlendedStatics` holds none of them.
   - A far LOD card in `ForwardOpaqueLate` is drawn after `vfog_apply` and comes out in the fog colour, not dark.
6. **`vfog_debug`.** `r_vfog_debug_slice 10`: `vfog_debug` follows `vfog_integrate` and writes `$user$vfog_debug`. At -1 it is gone.
7. **Lower tier.** `r_volumetric_quality medium`: no `vfog_*` events, the surfaces' shaders have no `s_vfog`, and `ForwardVolumetrics` runs as before.
8. **No old volumetrics.** At `high` there is no `ForwardVolumetrics` event (`accum_direct_volumetric`, `accum_volumetric_lv`).

## Autotest

Debug, then Debug and RelWithDebInfo for the final pass (never Release):

```powershell
build\bin\Debug\xrEngine.exe -autotest -autotest_frames 120 -autotest_shot 60 -autotest_cmd "r_volumetric_quality high;start server(sun_shafts/single/alife/load) client(localhost)"
```

```powershell
build\bin\RelWithDebInfo\xrEngine.exe -autotest -autotest_frames 120 -autotest_shot 60 -autotest_cmd "r_volumetric_quality ultra;r_debug_view vfog_transmittance;start server(sun_shafts/single/alife/load) client(localhost)"
```

Also run with `r_msaa 2` added before `start`.

Compare with the same save at `r_volumetric_quality medium`:
- near and mid distances look close;
- far hills and the far tree cards turn to the fog colour, and nothing dark stands at the edge of the level;
- no layer edge or grid end shows as a band.

The log has `* Volumetric fog: 192x108x80 froxels` (at 1920x1080) once per level and after each change of the grid, and no `! Volumetric fog` or `NriPass` error line.

## Check list after a build

1. `r_volumetric_quality medium`: the picture is as before the change.
2. `high` in a foggy weather:
   - the fog's colour and how far it reaches look close to `medium`;
   - `r_vfog_density_scale 0`: no fog at all at any distance, the edge of the level at `fog_far` included, and `vfog_transmittance` is white; at `0.5` the edge is half hidden.
3. **Indoors**, a room with windows: no sky shows through walls or the floor, in any fog and looking any way. In a dark room the air near the eye is dark, by a lit lamp or wall it is lit, and it does not change as the eye turns. Past the window it has the light of the open air. `r_vfog_local_radius 0` brings back one colour everywhere; `r_vfog_ibl_scale 0` the fog colour alone. The far wall is no more fogged than outside at the same distance. Close walls within the weather's `fog_near` are clear.
4. **Wallmarks:**
   - bullet marks, blood and the marks of the level itself on a fogged wall far off fade with the wall: no dark or light patches stand out of the fog;
   - near marks are unchanged.
5. **Water at a distance** fades into the fog as the shore beside it does. With WBOIT on and off, no water edge shows a dark or light rim.
6. **The HUD's weapon and hands** are not fogged. The sky is the air's light, and no line shows where the far land meets it, toward the sun and away from it; `r_vfog_sky 0` brings the sky and the line back.
7. **Fog density:** `r_vfog_density_scale 3` gives thicker fog, and `ultra` against `high` keeps the same mean brightness.
8. **Layers:**
   - `vfog_slice` shows thin bands near the eye, wide far off, and grey from `r_vfog_distance` on;
   - with `r_vfog_distance 64` the grey starts nearer, and the picture shows no seam there.
9. **`r_msaa 2` / `4`:** the fog is the same; only a thin edge between a near object and the far land or sky may differ.
10. **Reload and switch:** reload the level, run `vid_restart`, switch `high` / `ultra` / `medium`. There is no error, the fog returns, and the log line is printed for the new grid.
11. **Editors:** the frame keeps the distance fog.
12. **The sun in the air** (a clear morning or evening, weather with fog):
    - the fog toward the sun is brighter than away from it, and no band shows where the grid ends;
    - under a roof, a tree or in a room the air is not sunlit, and shafts stand in a window or between trunks;
    - `r_vfog_sun_scale 0` takes the sun out; `r_vfog_anisotropy 0` makes it even all round.
13. **Lamps in the air:**
    - the torch draws a cone in the fog and a lit lamp a glow, cut by what shadows them;
    - switching a lamp off takes its light out of the air in the same frame;
    - `r_vfog_local_scale 0` takes the lamps out.
14. **No doubling:** the old sun shafts and lamp volumes are gone at `high` / `ultra` and back at `medium`.
15. **Steps at a shadow's edge** (a shaft through a window, the torch's cone, a lamp behind a grating):
    - `r_vfog_sun_samples 1` against `4` and `8`: the shaft's edge goes from steps a froxel wide to a smooth ramp; its mean brightness stays;
    - `r_vfog_lamp_samples 1` against `2` and `4`: the same for a lamp's shadow in the air;
    - the torch's cone has no steps along its edge, turned any way, and is as wide as its light on a wall;
    - nothing flickers with the eye still, and nothing trails as it turns (`r_vfog_temporal 0` for the three lines above: with a history the fixed points are read only where there is none).
    - `r_vfog_sample_spread 0.5` against `1`: at 1 a torch's cone or a shaft that runs askew to the view has no repeating pattern along it; its mean brightness stays, and the air behind a thin wall may take some light.
    - a slanted shaft through a grating, in the middle of the view and at its side, `r_vfog_cubic 0`: `$user$vfog_media` at `r_vfog_lamp_samples 1`, `2`, `4` holds the same light in the same place, only smoother. Then `r_vfog_cubic 1` alone: a halo that is in the picture and not in the media is the filter's.
16. **Reading the grid:** `r_vfog_cubic 0` against `1` on a shaft's edge over a wall: at 1 no diamonds or straight bands a froxel wide show in the fog; water and glass in front look as before.
17. **Far end:** `vfog_slice` shows the bands end (grey) at the weather's `fog_far`, in a thick fog and in the clear weather alike, and no seam shows there. With `r_vfog_distance 128` they end at 128 m, and the air past it has no shafts.
18. **Grid size:**
    - `r_vfog_pixel_size 16`, `10`, `6`: the log prints the new grid each time, the fog's brightness stays and its detail gets finer;
    - `r_vfog_slices 64` / `96` / `128`: the same, and `vfog_slice` shows more bands;
    - `vid_mode` to another resolution and `vid_restart`: the grid follows, with no error.
19. **A shadowed lamp behind a wall,** in a closed room, the eye on the dark side:
    - the air on the dark side takes none of it; in RenderDoc the lamp's record in t56 has a fraction of 0.5 in `color.w`, its entry's page is in t51, and `$user$vfog_media` is dark there;
    - the same with the lamp atlas full (many shadowed lamps lit) and while the eye turns across the sides of a point lamp's cube;
    - a lamp with no shadow flag beside it keeps its light in the air.
20. **Lamps by the tiles:** a spot that moves across the view, at `r_vfog_sample_spread 0.5` and `1`: its light in the air has no seam every 16 pixels and none at the view's sides. In RenderDoc `vfog_inject` reads `$user$light_tiles` at t48, written this frame before it.
21. **The fog's own views:** with `r_debug_view vfog_transmittance` the frame has no `vfog_apply`, and the grey on a wall is `T` at its depth (white in front of `fog_near`, black at `fog_far`).
22. **A cut of the camera** (a teleport, a cutscene's cut) from a bright yard into a dark room: the air near the eye is the room's in the next frames, not the yard's fading out.
23. **Light through a wall:** a lamp behind a thin wall, the eye on the dark side, moving and turning: no patches a froxel wide on the wall or in the air in front of it. In RenderDoc this frame's `$user$vfog_depth0` / `1` (t1 of `vfog_inject`) holds the wall's distance in its columns, and `$user$vfog_media` is black in the layers behind the wall except within two columns of its silhouette.
    - the same wall 10 to 20 m from the lamp, 5 to 10 cm thick: the air behind it is dark; a wall the lamp lights has no dark froxels on its lit side. In RenderDoc the second record of the lamp's shadow entry in t56 holds `0.9999` and `0.00001` in `direction.zw`.
24. **Hidden froxels:** indoors `vfog_inject` takes less time than under an open sky at the same grid; around a pole against a far lit fog no dark or light rim a froxel wide shows, with `r_vfog_cubic 0` and `1`.
25. **The froxels' history** (the sun's shaft through a window; `r_vfog_temporal 0` against `1`):
    - walking and turning past it, at 0 the edge of the shadow in the air steps from froxel to froxel; at 1 it glides. The same with anti-aliasing off and under FXAA, SMAA, TAA and MSAA, and with DLSS, FSR and XeSS at native and scaled sizes: the fog's filter is its own;
    - with the eye still, no flicker and no crawl in the air after half a second; `r_vfog_temporal_time 0.03` shows more grain, `0.5` less and a longer trail;
    - a character or a door crossing the shaft leaves a trail no longer than about `r_vfog_temporal_time`;
    - the torch in the hand and a still lamp behind a grating: no trail and no lag at either setting;
    - a teleport or a cutscene's cut: no shadows of the old place in the air of the new one, in the first frame;
    - strafing past a pole or a doorway: the air that comes out from behind it has no dark or bright patch that fades in;
    - `r_vfog_debug_volume history` with `r_vfog_debug_slice` at a layer that holds air (in a clear weather the air starts some 30 m off: layer 50 at `high`; `vfog_slice` shows which): red in open sunlit air, black in the sun's shadow, smooth at edges; with the eye still it does not change between frames by more than a grain.
    - In RenderDoc `vfog_inject` reads a 3D R8 at t3 and writes the other one at u1, swapped every frame; t4 and t1 are the two `$user$vfog_depth` textures, swapped the same way. On D3D12 the debug layer reports no state errors over several frames.
26. **The shadow maps' filter:** `r_vfog_shadow_filter off` / `3x3` / `5x5` on a lamp's shadow near the lamp with `r_vfog_temporal 0`: the edge in the air gets softer, its place and the air's mean brightness stay; no light appears behind a wall. With `r_vfog_temporal 1` and `off` the air near the lamp has more grain than at `3x3`.
27. **Cost:** `vfog_inject` in the GPU profiler at `r_vfog_temporal 0` against `1`, under an open sky with the sun and in a room with several shadowed lamps, Debug and RelWithDebInfo: with a history it is not slower at `r_vfog_shadow_filter off`, and the price of `3x3` and `5x5` is read off there.
28. **A reset:** `vid_restart` with the same `vid_mode`, on D3D11 and D3D12, a slice picked: the fog, `$user$vfog_debug` and the light near the eye are back in the next frames; the log has a new `* Volumetric fog:` line and no NRI line about a storage view.
29. **A lamp with no map** (`r_vfog_temporal 1`, `r_vfog_ambient_scale 0`, `r_vfog_ibl_scale 0`, `r_vfog_sun_scale 0`, in air past `fog_near`):
    - two like lamps, one behind a wall; switch the open one off: the air goes dark in that frame, with no glow fading out over the next ones;
    - carry a shadowed lamp behind a wall and stop: no flash in the air on the eye's side when it stops;
    - fill the lamp atlas until a lamp loses its map: its light leaves the air in that frame and does not fade back in.
30. **Clear air:** `r_vfog_density_scale 0`: the frame has no `vfog_*` event and no old shafts; the picture has no fog at any distance, on water, glass and particles too. Back to 1: the fog returns in the next frame.
31. **The fog's views are this frame's:** `r_debug_view vfog_transmittance`, then change `r_vfog_density_scale`: the grey follows in the same frame. In RenderDoc the view's grey is written by the `vfog_apply` draw. `r_debug_view lit` (or any other view): no `vfog_apply` draw.
32. **`r_shadow_quality off`:** no sun in the air, indoors or out; lamps as before.
33. **A shadow's edge:** a shaft's penumbra in the air, `r_vfog_shadow_filter 5x5`, `r_vfog_temporal 0`: the ramp from lit to dark is even, not bunched toward the dark side; the lit air is as bright as before.
34. **The last column:** at 1920 and 3840 wide, a bright sky strip one pixel wide at the right edge of the view behind a near wall: `$user$vfog_depth` holds the far depth in its last column.
35. **A cut:** teleport from a bright yard into a dark room: the first frame has no light of the yard near the eye (the far light alone), the next ones take the room's.
36. **Scattered image** (`r_vfog_scatter 0` against `0.5` and `1`, a foggy weather, lamps and a bright sky in the distance):
    - far buildings and trees lose their hard outlines into the fog, more the further they are; near things and everything at arm's length stay sharp;
    - a lamp far in the fog has a soft glow around it; the sun's disc too at `r_vfog_scatter_sky` above 0;
    - the weapon and the hands: sharp, and no dark or light rim around them against far fog, standing still and turning. The same under DLSS, FSR and XeSS at a scaled size, TAA, MSAA and with anti-aliasing off;
    - the picture's brightness changes little with `r_vfog_scatter`: the blur is of the pixels the fog hides alone, each clamped to 64, so a very bright pixel gives less than it had;
    - turning fast: nothing trails;
    - `r_vfog_scatter_radius 2` against `5`: a tighter and a wider smear;
    - `r_vfog_density_scale 0`, `r_volumetric_quality medium`, any `r_debug_view`: no `phase_vfog_scatter` event.
    - In RenderDoc `phase_vfog_scatter` comes after the bloom's passes: one draw into `$user$vfog_scatter0` (a quarter of the screen; rgb dark and alpha 0 where the fog hides nothing, alpha near 1 far in the fog), draws down to `$user$vfog_scatter3`, then three blended draws back up. `combine_2` reads `$user$vfog_scatter0` at t49 and the fog's volume at t59.
    - GPU time of `phase_vfog_scatter` and of `combine_2` with it on and off, at 1080p and 4K, Debug and RelWithDebInfo.
37. **The heightfield in the air** (Zaton, `r4_heightfield_shadows 1`, a low sun, `r_volumetric_quality high`, `r_vfog_ambient_scale 0`, `r_vfog_ibl_scale 0`, `r_vfog_local_scale 0`):
    - `r_vfog_debug_sun source`: the air near the eye is green (the cascades), red past them over the level (the heightfield), blue off the heightfield's edge and everywhere with `r4_heightfield_shadows 0`;
    - `r_vfog_debug_sun heightfield`: shafts and shadowed air behind hills, buildings and trees over the whole grid, the near ones coarser than with `off`; under a roof or a bridge the air is dark;
    - `r_vfog_debug_sun cascades`: the same shafts near the eye, none past the widest cascade;
    - `off` against `heightfield` at the same place: where both answer, the shadows in the air lie in the same places;
    - the shafts of far hills and buildings run on to where the air closes at `fog_far`; in the last fifth of the way there they fade into the unshadowed light of the closing.
    - `vfog_inject` in the GPU profiler against `r_vfog_distance 128` with `r_vfog_slices 64`, the grid before this change.
    - In RenderDoc `vfog_inject` has `$user$heightfield_shadow` at t49 and `HeightfieldParams.x` is 1 in b4; `vfog_depth.w` in b6 is the mode.
38. **The medium** (a clear weather, `r_volumetric_quality high`):
    - a lamp in a room and the torch draw a beam in the air right at the eye; `r_vfog_beam 0` and `r_vfog_haze 0` take it away, and the picture is then as before this stage;
    - `r_vfog_haze 0` against `0.05` and `0.3`: things within 30 m barely change at 0.05 and grey a little at 0.3; nothing steps at `fog_near` as the eye moves;
    - `r_debug_view vfog_transmittance`: white at the eye, a smooth fall, no ring at `fog_near` and none at the grid's end;
    - the sky: nearly clear overhead, hidden at the horizon, no line between the level's edge and the sky; `r_vfog_top 10` against `30` and `100` lowers and raises how far up the haze reaches; looking up and down changes nothing in steps;
    - the sun low in a clear weather: shafts through windows and leaves near the eye with `r_vfog_beam_sun 0.001`; at `0.02` a veil towards the sun;
    - the low air: `r_vfog_ground_density 0.02`, `r_vfog_ground_base` at the level's lowest ground, `r_vfog_ground_height 5`: fog in the hollows, roofs and hills clear, the same seen from above and from inside; it does not move with the eye;
    - a weather or a zone that takes `fog_density` to 1: no jump and no doubling of the air as `fog_near` reaches the eye;
    - `r_vfog_density_scale 0` with `r_vfog_ground_density 0`: no fog and no `vfog_*` event; with a low air set, its scale is 0 too and the same holds;
    - the scattered image (`r_vfog_scatter 0.5`): near things stay sharp with the haze on.
    - In RenderDoc `$user$vfog_media` has a small alpha in the layers in front of `fog_near` (0.05 of the alpha past it) and light around a lamp there; `vfog_air` and `vfog_ground` are the last two vectors of b6 (336 bytes).
    - `vfog_inject` in the GPU profiler against `r_vfog_haze 0`, `r_vfog_beam 0`, `r_vfog_beam_sun 0` in a clear weather outdoors.
39. **Lamps while the eye moves** (a room with several shadowed spots and point lamps, the torch on; `r_vfog_ambient_scale 0`, `r_vfog_ibl_scale 0`, `r_vfog_sun_scale 0`):
    - walk and turn past a still lamp behind a grating: its shafts in the air look the same every frame, a froxel coarse, with no frames where they change and come back;
    - the torch's cone, turned across a wall and into open air: its edge and its falloff have no steps a layer deep; `r_vfog_sample_spread 0.5` against `1`;
    - a shadow's edge in the torch's beam (a pole, a door frame): finer steps than before at `r_vfog_lamp_samples 2`, and `r_vfog_shadow_filter off` brings the old ones back;
    - a lamp switched off and on, and one that starts to swing: the other lamps' shadows in the air do not change;
    - a shadowed lamp behind a wall, the eye on the dark side (check 19): still no glow in the air;
    - In RenderDoc `vfog_temporal.w` of b6 is 1 (0 with `r_vfog_temporal 0`); `vfog_inject` in the GPU profiler in this room against the build before, Debug and RelWithDebInfo.
40. **Lamps without a history** (several characters with torches on their heads, idle and walking, some behind walls; the sun's light off as in 39):
    - `r_vfog_temporal 1` and `0` look the same for the lamps: no flicker of a head torch's beam with the eye still, none of its light in the air behind a wall it does not reach;
    - turning the eye across a head torch's beam: the edges of its shadows step a froxel at a time and do not blink;
    - `r_vfog_local_use_omni 1` against `0`: at 1 a glow stands in the air around each carrier and the viewer, through thin walls too; at 0 it is gone and the beams, the other lamps and every surface stay as they were. In RenderDoc the torch's coneless light has a fraction of 0.25 or 0.75 in `color.w` in t56 at 0, and 0 or 0.5 at 1; so in the first person and in the third;
    - `r_vfog_jitter 0` against `1`, under TAA, DLSS, FSR and XeSS and with anti-aliasing off: at 1 the steps at a lamp's shadow edge give way to grain; note whether the grain is gone under each mode, whether anything trails behind the torch's beam turned fast, and how it looks with anti-aliasing off (the noise stays there). `vfog_temporal.w` is 1 with `r_vfog_jitter 1`;
    - `vfog_inject` in the GPU profiler in a room with several shadowed lamps against the build before, at `r_vfog_lamp_samples 1`, `2`, `4`, Debug and RelWithDebInfo.
41. **A lamp at a time** (`r_vfog_temporal 0`, `r_vfog_jitter 0`, `r_vfog_ambient_scale 0`, `r_vfog_ibl_scale 0`, `r_vfog_sun_scale 0`, `r_vfog_scatter 0`; two shadowed lamps A and B that light the same air, one of them behind a wall from part of it):
    - four captures with the eye still: no lamp, A alone, B alone, both. In `$user$vfog_media` (rgb, linear) the light of both less the light of none equals the sum of A's and B's each less the light of none, to a half float's rounding, in the air both reach and in the air one is shadowed from;
    - a narrow spot wholly behind a wall, small lamps on characters' heads behind walls, idle and walking: none of their light in the air on the eye's side, in no frame, at `r_vfog_lamp_samples 1` and `4`, `r_vfog_sample_spread 0`, `0.5` and `1`, `r_vfog_shadow_filter off`, `3x3` and `5x5`;
    - a spot that projects a picture with a frame at its edge: the frame's place in the air does not move between `r_vfog_shadow_filter off`, `3x3` and `5x5`;
    - a small lamp 100 m and more from the eye, where a layer is deeper than its range: its glow in the air is steady as the eye moves towards it, with no layer at which it goes out;
    - `r_vfog_local_scale 0.5` halves the lamps' light in the air everywhere and turns none of it on;
    - under a roof with the eye still: `r_vfog_sun_scale 0`, wait a second, `r_vfog_sun_scale 1`: no flash of the sun in the room's air in the first frames. The same with `r_vfog_debug_sun heightfield` and back to `off`;
    - `r_vfog_density_scale 0` with `r_debug_view vfog_transmittance`: white all over in the same frame. `r_vfog_sky 0` with air: the sky is white in the view;
    - a frame with no lamps in RenderDoc: `vfog_inject` runs with `g_surface_lights[0].position.x` of 0; with `r_vfog_local_scale 0` and the default `r_vfog_beam`, `vfog_air.y` in b6 is 0;
    - `vfog_inject` in the GPU profiler against the build before, in a room with several shadowed lamps and in the open with none, Debug and RelWithDebInfo.
