# Editor Autotest

Run from the repository root on Windows with PowerShell 7, a desktop session,
graphics and audio devices, and a configured build with `IXRAY_EDITORS=ON`.
The runner starts each real editor and runs its checks after the first frame.

```powershell
cmake --build build --config RelWithDebInfo --target LevelEditor ActorEditor ParticlesEditor ShaderEditor
$Sdk = 'D:\Editors\soc\level_editor'
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Mode Smoke
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Editor LevelEditor -Mode Stress -Iterations 10
```

Use `-BinDir` for another build. The default timeout is 300 seconds per
process. Override it with `-TimeoutSeconds`. The default mode is `Regression`.
`Stress` repeats the regression suite in fresh processes. All four editors
also run repeated operations within each process.

## Inputs and results

Use relative paths in `fs.ltx`. The four editors accept either the Shadow of Chernobyl SDK or the Call of Pripyat SDK.
Each run creates a workspace in `build/editor-autotest`. It copies the level,
packed libraries and editable particle fixtures. Preferences and exports stay
local to that run. The launcher shares large asset directories through temporary
junctions. Treat those assets as read-only when adding tests.

Each editor writes `[EditorAutotest]` events to its normal log. A failed check
stops that editor's suite. The launcher runs the remaining editors and saves
`results.json` with exit codes, timeouts, elapsed times, events and log folders.
A passing run requires successful checks, the shutdown marker and a zero exit
code. The launcher also compares the level source files with their initial
hashes. Timeouts and crashes fail the run even after all checks have passed.

## Coverage

| Editor | Smoke | Additional regression checks |
| --- | --- | --- |
| Level | Load `zaton` or `l01_escape`, select and deselect visible paths and scene objects, verify Object List rows | Edit Mode tools, registered commands, undo/redo, randomized actions, memory growth, duplicate names, concurrent batch errors and progress, pending tree refresh, heightmap holes, detail cleanup, PIE artefact positions, portal rebuild, shutdown with unsaved environment modifiers |
| Actor | Open a static model and check geometry | File history, import and export, preview, LOD, motion and bone tools, physics, randomized actions and memory growth |
| Particles | Validate editable effects and groups, load and clear a preview object | Editor commands, particle actions, effects, groups, animation curves, library imports and exports, Monkey and memory checks |
| Shader | Populate the active library and verify the preview cube | Five commands, library round trips, cube after reload, Monkey and memory checks |

The level batch error check deliberately logs synthetic errors through a local
`CLog`. It leaves the editor's global error flag intact. The particle import
check fails on an unreadable or empty archive. Invalid groups in that external
archive appear as `WARN` events. Validation errors in the repository's editable
fixtures fail the suite.

Add checks to the editor's `*Autotest.cpp` using `EditorAutotest::Check`.
The switches `-editor_smoke` and `-editor_autotest` run in the current working
directory. Use the launcher to prepare fixtures and isolate writes.

## Level Editor

```powershell
$Sdk = 'D:\Editors\cop\editors'
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Editor LevelEditor
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Editor LevelEditor -Mode Monkey -Seed 12345 -Steps 5000 -Cycles 300
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Editor LevelEditor -Mode Stress -Iterations 2 -TimeoutSeconds 450
```

Regression and Stress visit the scene tools registered by `EScene`, excluding
the dummy entry. Each tool must activate, change visibility and pass its data
checks. `Coverage` compares successful checks with the tool names declared
in the Level Editor headers. Missing or unexpected entries fail the run.

| Edit Mode tools | Checks |
| --- | --- |
| Scene Object, Way Points | Object List selection, lookup, mesh references, snap list, links and serialization |
| Group, Sector, Portal | Group members, sector geometry, polygon vertices and repeated portal reconstruction |
| Shape, Puddles | Shape data, serialization, selection, duplication, fragment files, undo and redo of shape edits |
| Glow, Light, Sound Source, Sound Env, Fog Volumes | Selection, binary save and reload, name and position |
| Spawn Element, Static Particles | Spawn data, particle reference, serialization, repeated spawn generation |
| AI Map, Wallmarks | Select, invert, compare selected and unselected counts |
| Detail Objects | Slot and object lifetime while a background reader is active |
| Terrain | Mesh generation from a heightmap with holes and import of raw heights |

Regression and Stress also compare successful command dispatches against the
69 registrations in `LevelEditor/Editor/UI_LevelMain.cpp`. See `Coverage.Commands`
for the executed names, missing entries and unexpected entries. Each run must
cover both registries. The checks include scene and fragment round trips,
backup recovery, level parts, target flags, clipboard operations, model
reloading, summary reports, compiler diagnostics and build outputs. Batch
clipboard data stays in memory, and backups use the temporary directory.
Build and export commands write to separate level directories. The suite
waits for each job and reads its output before proceeding.

Window checks cover opening or requesting the relevant UI. Sound geometry
checks cover scheduling and consuming the refresh request. These counts
exclude shared commands, individual dialog controls, external compiler
execution and source lines. Empty parts use temporary objects. The CoP suite uses `zaton` for selection and spawn generation.
For the portal check it loads `labx8`, merges sectors `sector_0031` and
`sector_0030` in memory to remove a single-edge boundary, then rebuilds
portals twice. Source scene files are checked against their initial hashes.
The SoC suite uses `l01_escape`.

Standalone Monkey runs history, randomized edits, memory checks and shutdown
with a live environment modifier. It uses a small scene with an SDK model
and generated objects. The log records `[LevelMonkey]` before each action.
Repeat the seed and step count to replay the action sequence. Regression and
Stress include the same checks and add the full map tests.

After six warm-up cycles each memory sample follows model loading, waypoint
and shape serialization, duplication, Object List refresh, undo snapshot, scene
reset and history cleanup. See `[LevelMemory]` in the log and `Memory` in
`results.json`. All three stress suites use the thresholds and median windows described
under Memory checks below.

## Particle Editor

```powershell
$Sdk = 'D:\Editors\cop\editors'
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Editor ParticlesEditor
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Editor ParticlesEditor -Mode Monkey -Seed 75001 -Steps 10000 -Cycles 10000 -MemoryLimitMB 4
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Editor ParticlesEditor -Mode Stress -Iterations 3
```

Each process uses a fresh `particles-<iteration>` workspace. Save, backup and
reload use editable files copied from `gamedata_soc/particles`. The packed
round trip uses `gamedata/autotest.xr`. A separate import opens the SDK copy
of `particles.xr`.

Regression and Stress compare `COVER` events with the 12 commands registered
in `UI_ParticleMain.cpp` and the 38 action entries in `actions_token_impl`.
Each action goes through binary save, load, byte comparison and compilation
with a runtime ID check. Separate fixtures exercise both legacy TargetColor
layouts, playback, action ordering, import, rename, deletion, group creation,
references, cloning, compaction, animation curve interpolation and list filters.
These counts cover the two registries. Dialog interaction, shared editor menus
and every possible combination of action parameters are outside this metric.

Group creation adds a single enabled slot referencing the selected effect.
The group name appends `_group` and a name conflict cancels creation.
Jump to Item follows the first reference in the list.

Monkey replays a seeded sequence of playback, selection, edits and preview
changes. See `[ParticleMonkey]` in the log. Each measured cycle loads a preview
model, plays an effect and a group, clears the selection and drains deferred
model deletion. See `[ParticlesMemory]` and the memory thresholds below.

## Shader Editor

```powershell
$Sdk = 'D:\Editors\cop\editors'
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Editor ShaderEditor
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Editor ShaderEditor -Mode Monkey -Steps 1000 -Seed 12345
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Editor ShaderEditor -Mode Stress -Iterations 2 -Cycles 60
```

Each Shader Editor process uses a fresh `shader-<iteration>` directory.
Regression and Stress compare dispatches with `ui_shadermain.cpp`. The five
commands reset the camera, save, invoke the backup alias for save, reload and
refresh lists. The runner enables saving with `-shader_test_save` only inside
the disposable copy. Direct autotest launches omit both save commands.
The suite compares sorted item names in engine shaders, compiler shaders,
materials, material pairs and sound environments. Materials and pairs share
one file. The suite renders the cube again after reloading.

Monkey uses a seed to repeat library changes, selections, camera resets,
list refreshes and previews of the plane, box, sphere and teapot.
Each memory cycle visits all five libraries and loads and releases the box.
See `[ShaderMonkey]` and `[ShaderMemory]` in the log.

The engine shader tool renders the SDK's `editor\ShaderTest_Box` with
`default` from six orthographic directions. The test reads back GPU frames
with and without the model, checks the silhouette and samples 64 points
per face. Ray hits supply the mesh UVs for looking up `$shadertest.dds`.
At least 56 points per face must match within a two-pixel neighborhood
and a summed RGB difference below 65. The test also switches to the
fallback shader, restores `default` and checks that clearing the preview
restores the background. The runner saves `ShaderEditor-<iteration>/cube.png`
with the six views in camera direction order +X, -X, +Y, -Y, +Z, -Z.

The test then renders every engine shader on the same cube from the last
camera direction. It checks surface assignments, visible pixels and the
empty border. Textured passes must retain color variation. Particle and
world shadow frames must differ from `default`. Terrain shaders keep
`$shadertest` on stage 0. The test checks the material's detail map and
its texture transform on stage 1.

High detail scales can average out at full-cube distance. A close-up of
the +Z face checks that each available sample differs from `default` and
that Zaton grass differs from sand in at least 5% of the pixels. The
test checks the applied UV scale for scale-only transforms and looks for
fine detail in the yellow area to catch a uniform tint after reload. When
all samples exist, `ShaderEditor-<iteration>/terrain.png` shows `default`
and `levels\bar_asphalt` above `levels\zaton_grass` and `levels\zaton_sand`.

For palette types missing from the SDK library, the test registers temporary
materials in the renderer and removes them after capture. It also checks
that releasing the preview restores the cached model's original shader.
The `[ShaderMaterials]` log entry reports item, terrain and type counts.
Regression and Stress repeat the full sweep after reload.

## Actor Editor

```powershell
$Sdk = 'D:\Editors\cop\editors'
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Editor ActorEditor
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Mode Monkey -Seed 12345 -Steps 2500 -Cycles 100
pwsh -File util/test-editors.ps1 -SdkRoot $Sdk -Editor ActorEditor -Mode Stress -Iterations 3
```

Each process starts in `actor-<iteration>` under the run directory. The
launcher stages copies of the SDK's static model, rig and detail object,
plus `ActorEditorLevel.cform` from the repository. For legacy SDKs with
no main addon manifest, it stages a local manifest and copies the SDK's
`engine_external.ltx` to the local config directory for startup. Backup,
import, mesh and LOD outputs are private to that process.

Regression and Stress compare successful command dispatches with registrations
in `UI_ActorMain.cpp`. The report lists covered commands, missing commands and
stubs under `Coverage`. A missing command fails the run. Of 21 registrations,
20 have implementations. `COMMAND_SHOW_CLIPMAKER` calls an empty handler and
is counted only as a dispatch. This metric covers Actor Editor commands.
It excludes shared editor commands, dialog interaction, pixel comparisons
and source line coverage.

The checks exercise undo and redo, recent files, Save As and backups, import,
OBJ, CPP, DM, OGF and OMF output, batch conversion, thumbnails, both LOD
qualities, Make Dynamic, property targets, viewport transforms and preview.
A generated clip on the SDK skeleton exercises playback, motion marks,
notifications, optimization, SKL and SKLS, bone data and parts, smoothing,
animation quantization, physics and engine preview.

### Replaying randomized actions

Regression and Stress include Monkey. Without `-Editor`, `-Mode Monkey` runs the
Actor Editor fixture setup, randomized actions and memory check. The local
random generator uses `-Seed` (default 184729) and `-Steps` (default 250).
Look for `[ActorMonkey]` in the editor log for the last step, action and value.
Repeat the same mode, SDK, seed and step count to reproduce the action sequence.
Timing and scheduling can still vary.

### Memory checks

After six warm-up cycles, `-Cycles` (default 24, minimum 6) repeats loading
the animated object, rebuilding properties, playing the clip, starting and
stopping physics, running batch conversion and clearing the scene. Each `[ActorMemory]` line records
process private bytes and Windows handle count after clearing. The `Memory`
report compares medians of the last and first three samples. Growth above
`-MemoryLimitMB` (default 16 MiB) or four handles fails the test. Longer runs
with a lower budget can expose smaller leaks. Caches can also cause growth.
The three stress suites write sample logs after measurement so the UI log
retains no new sample messages during the measurement window.
This check cannot prove leak freedom or identify allocation sites.
