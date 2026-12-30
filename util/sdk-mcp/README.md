# IX-Ray SDK Macro MCP

To generate an AI map, prepare the AI Map tool's Snap List in Level Editor, then
chain `Add ai node` → `Generate ai map`. Pass world coordinates `X Y Z` as the
first argument of `Add ai node`. `Generate ai map` takes no arguments and returns
the resulting node count. Both commands use the configured Snap List as-is.

The `run_sdk_macro` tool runs a Macro Editor JSON graph or a text command-list macro in the Level Editor that is already open, through its `ExecCommand`. The server never starts an editor: open Level Editor first. Without `--editor` and `--fsltx` it connects to any open Level Editor; pass them to restrict it to one executable or SDK configuration. If no editor is open the tool returns `editor_not_running`, `editor_sdk_mismatch` when only editors with another `fs.ltx` are open, and `editor_busy` while the editor is running another macro.

Build the `LevelEditor` target and put the matching editor binaries and dependencies in your SDK.

To include MCP in a Windows SDK build, configure the editor preset with
`cmake --preset Editors-x64-Windows -DIXRAY_SDK_MCP=ON` and build the
`LevelEditor` target. CMake stages `mcp/` in the editor's configuration output.
When assembling the SDK, place that directory beside `bin/` and `fs.ltx`.
The option defaults to off.

## Connect a packaged SDK

Use a system Python installation with `python` available on `PATH`. Install the
server dependencies in PowerShell, replacing `D:/SDK` with the folder where you
extracted the SDK.

```powershell
python -m pip install -r "D:/SDK/mcp/requirements.txt"
```

Use this entry in your MCP client's stdio server configuration.

```json
{
  "command": "python",
  "args": ["D:/SDK/mcp/server.py"]
}
```

The MCP client must be able to resolve the same `python` on its `PATH`. The server
finds `bin/LevelEditor.exe` and `fs.ltx` relative to the SDK root and uses `import/`
for macros. After switching Python versions, run the dependency installation
command again with the new interpreter.

While the server runs, Level Editor shows a green robot icon next to the Git button in the main menu bar. The tooltip lists each connected server's PID, `fs.ltx` and macro directory. The icon appears only for servers whose `--editor` is this editor's executable and disappears within a few seconds after the MCP client stops the server. The server announces itself with `<temp>/ixray-sdk-mcp/<pid>.json`; files left by a killed server are ignored. Left-click the icon to open the SDK MCP Log: every macro received from MCP in this editor session with its time, duration, OK/FAILED status and, for graphs, each executed command with its result (up to 200 runs; Clear empties it). Right-click the icon and choose `Stop MCP server` to terminate a server; the MCP client reports it as disconnected until it restarts the server.

Put trusted macro files in the configured directory and call `run_sdk_macro` with their filename. For a smoke test, put `COMMAND_TOGGLE_GRID()` in `smoke.txt` and call the tool with `{"name":"smoke.txt"}`. The result reflects the command handlers' return values. A command that starts a background task can return before the task finishes.

Use `list_sdk_macros(limit=10, offset=0, query="")` to discover `.json` graphs
and `.txt` command lists. The optional `query` matches a case-insensitive
substring of the filename before pagination. The response includes `macros`
(`name` and `format`), `total` matching files and, when more remain, `nextOffset`.
Pass that value as `offset` with the same query. Offsets start at zero and the
limit is 1–20. Invalid bounds return `invalid_page`. Each call reads the current
directory in filename order, so restart at zero if the directory changes.
If the name is known, call `run_sdk_macro` directly. Listing reads filenames
only. Level Editor validates the graph when it runs.

To run a node graph, save it in Macro Editor and copy `editor_macros.json` from the SDK's `$app_data_root$` to the configured macro directory. Call `run_sdk_macro` with `{"name":"editor_macros.json"}`. The response includes `success`, `exit_code`, and a `nodes` array in execution order. Each executed command has an `id`, `command`, `success`, and `result`. Start is the entry point. A failed command stops the entire graph, including any remaining branches. Re-entering an already visited node stops execution with an error on that node.

Text macros stop at the first failure and return one aggregate result. They use
the same rules as graph nodes. Integer zero means failure. Ordinary strings
such as a created object's name mean success. For `Load`, `Play in editor`,
`Add ai node` and `Generate ai map`, a string is an error message. Commands
that return structured data must produce valid JSON. `Validate level mode`
also requires `ready` to be true.

Batch `Load` waits for completion and refuses to replace a locked or unsaved
scene or a running Play in Editor session. A nested `COMMAND_RUN_MACRO` can
read a sibling file by name or absolute path, including a file created after
the editor started. A bare name missing from that directory can also refer
to an indexed file or the SDK import directory. Text lists nest up to 16
levels including the top-level list.

The editor publishes complete reports by replacing the destination only
after closing the temporary file. Each AI stage includes a non-null
`log_path` only if its own log was published. If the result file itself
cannot be published, direct invocation exits with code 2. A connected
client may time out because it receives replies through that file.

Direct editor invocation is available for troubleshooting:

```text
LevelEditor.exe --run-sdk-macro "D:\SDK\import\smoke.txt" "D:\SDK\result.json" -fsltx "D:\SDK\fs.ltx"
```

## Saved scene and asset checks

Two additional MCP tools run entirely in Python without an open editor or a
protocol change. Pass the saved level directory name without a path or extension.
They read the text `rawdata/levels/<level>/scene_object.part` and unpacked
`rawdata/objects/*.object` files under the SDK root. This is the directory
containing `--fsltx`, otherwise the parent of the editor's bin directory or
the parent of the macro directory. Use `--game-data /path/to/profile/gamedata`
to check a specific set of loose game files. The default is `<root>/gamedata`.
The server uses the location of `--fsltx` only. It does not read aliases
from that file or infer a game profile from the level name.
Custom filesystem aliases, archives, unsaved edits, spawn objects and dynamic
script dependencies are outside these checks.

- `scene_validate(level="example")` checks transforms, exact copies of the
  same model at the same transform and substantial overlap of oriented bounds.
  An overlap candidate requires 75% coverage of both projected intervals on
  each box face normal. Only nearly parallel faces on a thin axis (up to
  30 cm thick) use a separate 2 mm tolerance for `coplanar_candidate`.
  Neither result proves triangle intersection or visible flicker.
  Model paths accept both slash styles. Exact copies are grouped around
  one matching object, with one finding per additional copy.
  A filtered check still loads neighbours for comparison. Unavailable
  models outside the selection are counted in `skippedContextModels` when
  nonzero and do not produce individual findings. An empty selection
  skips model loading.
- `scene_validate(level="example", query="crate", support="floor")` also
  compares each target's bottom centre with the nearest upward-facing support
  triangle in the vertical direction. Both filters are case-insensitive
  substrings of object or model names. Supports are excluded from targets.
  `hits` counts probes with ground, out of `probed`. A signed `gap` over
  +0.10 m or below -0.10 m flags a possible floating or buried object.
  Choose the intended support for raised floors, mounted parts and vegetation.
- `asset_validate(level="example")` follows static model surfaces to shader
  names in `shaders.xr`, texture DDS and THM files, active bump pairs including
  the # map, and LOD colour and normal maps. It checks DDS headers and basic
  payload sizes, without decoding pixels. DX10 checks cover the first mip
  of every array slice, cube face or volume for common linear and BC formats.
  Legacy block checks cover DXT1–5, ATI1/2, BC4U/S and BC5U/S.
  Unknown FourCC and DX10 formats report `unsupported_dds`,
  `unsupported_lod` or `unsupported_bump`. Use `query` to narrow the model set.
  `allThm=true` additionally checks THM references throughout the texture
  library. Findings without a model can be unrelated to the selected scene.
  Model references are checked even if the object transform is invalid.
  File access errors report `unreadable_dds`, `unreadable_lod`, `unreadable_bump`
  or `unreadable_thm`. A bump finding lists the affected parts (`base` or `#`).

Both tools return counts and a snapshot ID by default. Repeat the same
level and filters with `snapshot`, `limit=1` through `20`, optional `kind`
and the previous `nextOffset` as `offset`. For example,
`scene_validate(level="example", snapshot="<id>", kind="overlap_candidate", limit=3)`.
`total` follows the kind filter, while `counts` always covers the scan.
Omit the snapshot to rescan after saving. Only the latest successful scan per
tool is held in memory. An expired or mismatched ID returns `stale_snapshot`.
Scans exceeding ten million spatial comparisons or 100,000 findings stop with
an error instead of returning partial results.

## Editor command reference

For the strict AI pipeline, add `--xrai D:/SDK/bin/xrLevelBuilder.exe` to the MCP server arguments. The compiler must support `--headless-ai`. Set `--timeout` for the expected build duration. Link `Start` → `Build ai map` → `Verify ai map` → `Build ai spawn`. Set the first argument of each command to the level directory name and the second to an absolute output directory. The compiler writes `level.ai` in the configured SDK and writes the spawn and dependent graphs in a new `spawn` subdirectory of the output directory. The same output directory contains `build.log`, `verify.log` and `spawn.log` for the stages that ran.

Each AI node also returns `compiler_exit_code`, `compiler_error_code`, `log_path` and `artifacts`. The compiler exit code and log path are null if unavailable. The error code is null on success and contains the compiler diagnostic when present. The artifact list contains files produced by that stage, including partial output on failure. Verification reads `level.ai` and returns an empty artifact list.

The editor stays open after the graph finishes. The response contains the editor's result only; there is no process exit code. Editors built before the connect-only server must be restarted once. The server requires pywin32 and an active Windows desktop. With `--xrai`, the compiler path is passed to the editor with each request and AI stages use the editor's own `fs.ltx`.

To create an editable scene, link `Start` → `Clear` → `Add library object` → `Save new level`. Add one node per object. Set its first argument to the SDK object reference without the `.object` suffix and its second argument to three space-separated coordinates `X Y Z` (Y up). The result is the new object's scene name. `Save new level` takes an unused absolute `.level` path in an existing directory and returns that path. The editor saves the companion scene parts beside the level. To extend a scene, use `Load` with the existing `.level` path in place of `Clear` and save to a new path.

Use `Search library models` to find SDK model references by a case-insensitive substring. It returns `models`, `total`, and `truncated`, with up to 100 matches. `Move scene object` and `Rotate scene object` take the exact scene instance name and an absolute `X Y Z` vector separated by spaces. Rotation uses degrees around the editor axes. Both commands return the instance name. To save edits as a separate copy, finish the graph with `Save new level`.

`Find scene model usage` takes an exact model reference without the `.object` suffix. Its read-only result lists matching instance names, models, positions, rotations in radians, and scales.

`Replace scene models` takes the expected model reference as its first argument. Its second argument is a JSON object such as `{"replacement":"props/fence_new","objects":["checkpoint_fence_0","checkpoint_fence_1"]}`. Use SDK library references as returned by the editor. The node checks that every listed instance can be edited and still uses the expected model before replacing any references. It keeps instance names, positions, rotations, and scales, and uses the new model's surfaces. Run `Save new level` after replacement to save a separate scene copy.

`List scene objects` returns the loaded scene objects as an array with `name` and `position` (`[X, Y, Z]`). `Delete scene object` takes the instance name and returns the removed name. Missing, locked, grouped, and read-only objects cause the node to fail. Finish with `Save new level` to write a separate copy.

`Duplicate scene object` takes the source instance name and a unique new name made of letters, digits or underscores. It copies the static object's model, transform and serialized properties and returns the new name. `Scale scene object` takes the instance name and an absolute positive scale vector `X Y Z`. For an object at unit scale, `2 2 2` doubles its size.

`Rename scene object` takes the current name and a new name. `Group scene objects` takes a new group name and a JSON array of at least two distinct scene object names as its second argument. Each command returns the resulting name. New names use letters, digits, or underscores and are stored in lowercase. Group members must be editable, unlocked, and outside existing groups.

`Create waypoint route` takes a unique route name and a JSON array of 1–256 world positions, such as `[[-3,0,-6],[-3,0,-2]]`. It links each point to the next and closes the loop. A single point has no links and can serve as a stationary post.

`Set level mode` sets the scene's map usage to `single`, `deathmatch` (also `mp`), or `freemp`. In a new scene, call it after `Clear`. Add an `actor` and a `graph_point` with `Add spawn entity` for Single. For Deathmatch and FreeMP, use `Add player respawn` with the mode and three world coordinates `X Y Z`. Each call creates one team-neutral respawn point. Add geometry and save with `Save new level`. The existing `Play in editor` command starts Single. Multiplayer playtesting uses a multiplayer game session.

Place `Validate level mode` before build or play nodes and pass the mode as its first argument. The node returns `ready`, `mode_mask`, object counts and an `issues` array with issue codes and object names. A false `ready` stops the graph.

For a standalone build, follow validation with `Export level build`. Set the copy's `level_path` to a unique directory name before exporting. The node writes `build.prj` and the game data, including respawn points in `level.game`, under the SDK's `$game_levels$` directory. Run xrLC in xrLevelBuilder against that project to compile the render geometry and collision data.

`Assign npc logic` takes the exact spawn object name and an existing LTX path relative to `gamedata/configs`, such as `scripts/checkpoint/guard.ltx`. The file supplies a `[logic]` section and can reference a route with `path_walk`. The command adds `[logic] cfg = ...` to the spawn object's custom data. Repeating the same assignment is safe. A different existing logic section causes the node to fail.

`Inspect scene object` takes the exact scene object name. It returns the object type, position, rotation in radians and scale. Static objects include their model reference, waypoint routes include their ordered positions, and spawn objects include their spawn section and LTX logic reference when present.

To build a test copy and start Play in Editor, link `Start` → `Load` → `Save new level` → `Build pie collision` → `Build pie ai map` → `Build pie game graph` → `Play in editor`. Set the first two command arguments to the source `.level` and the unused destination `.level` respectively. Run the graph while the open editor is idle. The three build nodes prepare collision and navigation for the embedded game. The final node builds the spawn and starts the game. The MCP response includes each executed node's result and the editor session's `log_path`.
