# Add-on integration in IX-Ray

## Lua Framework

CoP, CS, SoC and CoC share the [storage](modules/ixr_storage.md),
[timer](modules/ixr_timers.md), [trigger](modules/ixr_triggers.md) and
[signal](modules/ixr_signals.md) APIs. All four support `npc_before_auto_dialog`.
CoP's surge manager supports `on_configure_surge`. Once the Framework is ready,
repeated `init(false)` calls skip log configuration.

## Finding the loaded file

```lua
local fs = getFS()
local alias = "$game_scripts$"
local path = "xr_meet.script"
local entry = fs:exist(alias, path)
if entry then
    printf("source = %s", tostring(entry.addon_path or entry.name))
end
local reader = fs:r_open(alias, path)
if reader then
    fs:r_close(reader)
    reader = nil
end
```

The read-only `addon_path` field gives the physical path of an add-on override.
Otherwise inspect the virtual name and archives. Check `.xrignore` in the
game's working directory and the order in which add-ons were mounted.
`fs:rescan_path(alias)` marks an existing path for a rescan. Query `exist`
again after a rescan. Loaded Lua modules do not run again automatically.
Close a reader exactly once with `fs:r_close(reader)`.

## Conditions and tasks in CoP

To select a section in Lua, use a single selector with no whitespace,
arguments or extra branches.

```ini
active = @demo_quest.choose()
```

Define the function in `scripts/demo_quest.script` before the configuration
is parsed. At evaluation time the selector receives the actor and scheme object.

```lua
function choose(actor, npc)
    if actor and actor:has_info("demo_done") then return "walker@home" end
    return "walker@wait"
end
```

Return an existing section name. Use `nil` only if the field accepts no match.
Always supply a fallback for `active`. Preserve branch order and side effects.
Ordinary condition lists cache module and method names. The condition itself
runs on each evaluation.

For `title_functor`, `descr_functor`, `icon_functor` and `target_functor`,
use a qualified name such as `demo_quest.target` without parentheses.
The function receives the task ID, the field kind (`title`, `descr`, `icon`
or `target`), the configured value and the cached condition list.
Unqualified names resolve in `task_functor`. An unknown function raises an
error that identifies the missing name.

`ph_code` evaluates scheme transitions and the selected code's condition list.
It skips empty input. On a hit, a conditional `combat_ignore_keep_when_attacked`
keeps combat disabled if the result is `"true"`. Boolean flags also work.

## Targeted XML overrides

Place the patch beside the original virtual path. For `configs/ui/actor_menu.xml`
use `configs/ui/mod_actor_menu_demo.xml`. Check positions against the effective
document after previous patches.

```xml
<w override_target="actor_menu.xml">
  <actor_ch_info override_at="5">
    <name_static override_at="0" override="replace" x="10" y="18" width="140" height="16"/>
  </actor_ch_info>
</w>
```

`override_target` matches an exact filename with extension, ignoring case.
A patch for `actor_menu.xml` skips `actor_menu_16.xml`. Targeted patches are
skipped during UI texture atlas registration.

`override_at` is a zero-based index among all child elements. The engine checks
the tag and any supplied `id`. Omit the operation to edit nested children.
`replace` replaces an entire element, `remove` deletes it and `add` inserts at
the specified position. To append, use the current child count. Each operation
changes the indices seen by subsequent operations. Check the XML override log
for mismatches. Omitting `override_target` selects the original override logic.

## DLTX and campaign saves

An add-on with an incompatible save format can provide a unique ID in
`configs/mod_system_demo.ltx`. Use `![save_game]` if the section already exists.
For a new section, use the following form.

```ini
[save_game]
format_id = 1296126721
```

This example uses Mason's ID. Choose a distinct `u32` for another incompatible
campaign. The default is `0xffffffff`. The engine checks the ID in the save
header. Save and load dialogs filter entries through `valid_saved_game`.
Changing the ID hides existing saves without migrating them.

In a weather directory containing `rain.ltx`, the engine treats
`mod_rain_demo.ltx` as a DLTX patch. To register a standalone weather cycle,
choose a name that cannot match an existing file's patch pattern.
