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
`Stress` repeats the regression suite in fresh processes. It does not measure
long-term memory growth within one process.

## Inputs and results

Use the standard Shadow of Chernobyl SDK with relative paths in `fs.ltx`.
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
| Level | Load `l01_escape`, select and deselect visible paths and scene objects, verify Object List rows | Duplicate names, concurrent batch errors and progress, pending tree refresh, heightmap holes, detail cleanup, PIE artefact positions, portal rebuild, shutdown with unsaved environment modifiers |
| Actor | Open `corps\corp_dog.object` and check geometry | Clear and reload, compare face and vertex counts |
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
