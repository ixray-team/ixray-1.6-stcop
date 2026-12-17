# Texture profiles

A profile is a set of replacements in one LTX section. Lua selects the section. The engine applies it between frames, keeps references to loaded textures and updates materials on the current level. You can switch profiles without reloading the level or restarting the game.

## Minimal example

Create an [addon](./general-information.md) with the following files. The addon author chooses the folder names and group ID.

```text
my_nature/
  addon.init
  configs/my_nature/styles.ltx
  scripts/my_nature_options.script
  textures/my_nature/autumn/grass.dds
  textures/my_nature/autumn/birch.dds
  textures/my_nature/autumn/ground.dds
```

In `configs/my_nature/styles.ltx`, use the original resource names on the left and paths relative to `textures` on the right. Check the tree and terrain names against the material table of your level.

```ini
[original]

[autumn]
levels\zaton\build_details = my_nature\autumn\grass
levels\zaton\terrain\terrain_zaton = my_nature\autumn\ground
levels\zaton\material\trees\trees_atp_birch_branch = my_nature\autumn\birch
```

The script `scripts/my_nature_options.script` adds a list to [addon settings](../scripting/ixr-framework/modules/ixr_options.md). This example uses literal labels. Use string table keys for localization.

```lua
local id = "my_nature"

local function change(group, name, value)
    if render.set_texture_profile(id, value) then
        render.apply_texture_profiles()
    end
end

function on_game_start()
    if not render.register_texture_profile(id, "my_nature\\styles.ltx") then
        return
    end
    SetOptionTitle("My Nature")
    SetOptionAddonName("My Nature")
    RegisterScriptCallback("on_init_ixr_options", function(options)
        options.register_option(nil, "season", "Season", options.combo_box(1, {
            options.combo_box_item("Original", true, "original"),
            options.combo_box_item("Autumn", true, "autumn")
        }), change)
    end)
end
```

Save your selection in the settings menu. On initialization, `ixr_options` passes the saved value to the callback. Keep the order of existing items when updating an addon because the module stores the selected index.

## LTX keys

| Key | Scope |
| --- | --- |
| `map\map_zaton` | Any DDS with this logical name, such as a PDA map |
| `levels\zaton\build_details` | Grass atlas on Zaton |
| `material\trees\birch` | First texture of each matching `fsL_SHADERS` entry |
| `levels\zaton\material\trees\birch` | The same material rule on Zaton only |

* Omit `gamedata`, `textures` and file system aliases. The `.dds` suffix is optional. Use lower case. The prefixes `levels\` and `material\` are reserved on the left.
* Ordinary DDS replacements keep the logical resource name, metadata and shader bindings. When a path changes, the engine reloads the matching resident DDS. Unused resources resolve the new path on first load.
* A `material\` rule creates a level material with the new first texture name, preserving the shader name, other textures and lightmaps. The new texture can have its own THM metadata. This targets level materials referenced by `shader_id`. Use ordinary DDS replacements for dynamic models with an embedded `OGF_TEXTURE`.
* Replace both `level_lods` and `level_lods_nm` for distant trees. Add individual rules for related DDS files such as the terrain mask `terrain\terrain_zaton_mask` and ground details when needed.
* Selecting a section replaces the entire selection for its group. Omitted keys revert to another group's rule or the original resource. Each mechanism resolves once from the original name. Ordinary DDS rules also apply to textures of the resulting material.

## Lua API

| Function | Result |
| --- | --- |
| `render.register_texture_profile(id, path [, priority])` | Registers an LTX file relative to `configs`. Priority defaults to 0. Returns `false` for an empty ID or an unavailable file. Registering a different path for the same ID clears its selection. |
| `render.set_texture_profile(id, section)` | Reads the section and checks target DDS files. An unknown group, missing section or missing DDS returns `false` and preserves the previous selection. An empty section name clears the group's selection. |
| `render.remove_texture_profile(id)` | Removes the group. Returns `false` if it did not exist. |
| `render.apply_texture_profiles()` | Queues a snapshot of selected rules on the main thread. Multiple pending requests collapse into the latest snapshot. |

You can register a separate group per level. Select all sections and call `render.apply_texture_profiles()` once. Also apply after clearing or removing a group.

For identical keys the highest priority wins. Ties go to the lexicographically last group ID. After merging groups the engine applies level-specific keys over global keys. Entering a different level recalculates its local rules automatically.

## Verification and limits

The log line `Reloaded N of M textures` counts reloaded file textures among all registered resources. The separate `Texture profiles` line reports active rules and changed materials. A zero material count is expected when a level is first loaded because its materials are created with the profile already applied.

If nothing changes, check the DDS path, case, current level, addon mount order and `.xrignore` in the game working directory. Reapplying an identical mapping does not refresh changes to file contents at the same path.

Profiles leave geometry, `level.details`, spawn data and AI navigation unchanged. Videos, sequences, user surfaces and render targets are excluded from reloading. Groups live in the current process and are independent of game saves.
