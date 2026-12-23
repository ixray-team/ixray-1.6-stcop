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
`Stress` repeats the regression suite in fresh processes. Level Editor and Actor
Editor also run repeated operations within each process.

## Inputs and results

Use relative paths in `fs.ltx`. Level Editor and Actor Editor accept either
the Shadow of Chernobyl SDK or the Call of Pripyat SDK.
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
| Level | Load `zaton` or `l01_escape`, select and deselect visible paths and scene objects, verify Object List rows | Edit Mode tools, undo/redo, randomized actions, memory growth, duplicate names, concurrent batch errors and progress, pending tree refresh, heightmap holes, detail cleanup, PIE artefact positions, portal rebuild, shutdown with unsaved environment modifiers |
| Actor | Open a static model and check geometry | File history, import and export, preview, LOD, motion and bone tools, physics, randomized actions and memory growth |
| Particles | Validate editable effects and groups from `gamedata_soc/particles` | Play, stop, reload, check TargetColor layouts 0 and 1, import SDK `particles.xr` |
| Shader | Populate the active library | Switch through all five libraries and compare list sizes across refreshes |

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

Coverage measures these 18 tool classes. It does not measure every menu
command, dialog, external compiler or source line. Empty parts use temporary
objects. The CoP suite uses `zaton` for selection and spawn generation.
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
`results.json`. Both editors use the thresholds and median windows described
under Memory checks below.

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
This check cannot prove leak freedom or identify allocation sites.
