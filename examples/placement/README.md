# Single-player placement example

See the [controls and test checklist](../../docs/engine/object-placement.md). Enable this directory as its own add-on. The two props are referenced through the game's VFS. The add-on needs no third-party assets. The game data must include the R4 placement shaders that accompany the engine changes.

The model cards read the same two visual paths used by the preview. Click a picture or its Place button. The example registers `sample_panel` and `sample_place stool|bucket` on the first actor update. It grants no inventory items and changes no stock sections. It creates a server object only after a valid confirmation. Content-specific rules such as cost, duplicate checks, light schedules, layout files and key storage belong to the calling add-on.

## Lua integration

- Check `placement.available()` in the active game. Use a distinct prefix for each tool. Call `placement.add_ogf(name, path)` with a path relative to the meshes directory, including the extension. The preview reader accepts supported OGF v4 triangle groups, with limits of 64 MiB per file, 128 materials and 1,000,000 expanded vertices. An unsupported mesh returns an invalid handle.
- Check `handle:valid()`, then use `handle:move(matrix)`, `handle:tint(fcolor)` and `handle:show(bool)`. For guides use `placement.add_marker(name)` or `placement.add_line(name)` with `handle:line(a, b, color)`. Call `placement.clear_owner(prefix)` to invalidate all handles with that prefix. Resources are level-local.
- `placement.capture_input(callback)` returns a token or zero if the input owner is busy. The callback receives `event, key, action, dx, dy`. Event numbers 0 through 4 mean press, hold, release, pointer delta and wheel. The wheel direction is passed in `dx`. Return true only for consumed events. Use `placement.input_owner()` to detect loss of ownership, `placement.key_down(key)` for a held modifier and `placement.release_input(token)` on every exit path.
- `placement.rotation(object)` reads XYZ radians. `placement.visible(object)` reads visibility. `placement.set_visible(object, bool)` and `placement.move(object, position, rotation)` require `placement_editable = true` on an eligible world object. Moving also requires a server object with no children and an empty container. Check the return value.
- `actor_static_contact = true` makes the opted-in ODE shell behave as static geometry on contact with the player. Set the appropriate fixed bones independently. Leave the key absent on movable props.
- On a newly created hanging-lamp server object use `set_light_properties(color, range, coneDegrees, bone, spot, shadows)` before client creation. Supply a valid bone in that object's mesh. Use the existing client lamp switch for power changes. On a client lamp, `set_lighting_features(shadows, volumetric)` queues a change for the next client update. Keep persistent choices in the add-on.
- After opening the PDA, `pda:ShowPositionOnMap(levelName, position)` centres its map on a level and position. Manage the lifetime of any marker in your script.

## Sending a panel to ImGui

Pass a table with `title`, `status`, optional `key` and `cancel` key codes, and consecutive rows to `placement.panel_show(table)`. It returns false when unavailable. The engine copies the view. Start a tab with `kind = "tab"` and a unique label. Put an optional `search` row first in a tab to filter `item` or `card` rows by label and value. Set `detail` on a numeric, time or toggle row to show help when the pointer rests over the setting. Set top-level `focus` to a tab label to switch to it. For a catalogue the first tab's `value` and `detail` label the two item actions.

| Row kind | Data beyond the label | Value returned on interaction |
| --- | --- | --- |
| `header`, `text` | None | None |
| `button` | Optional `detail` | `click` |
| `item` | `value`, optional `detail` | `give` or `place` |
| `card` | Relative `.ogf` path in `model`, optional `value` and `detail`. Use a tab containing only cards after any search row. Omit the first tab's `value` to hide Give | `give` or `place` |
| `select` | Optional second line in `detail`, `selected = 1` for the current entry | `click` |
| `name` | Top-level `name` sets the initial text. Change `edit_id` to start another edit | See `action` |
| `action` | Optional `same = 1` for inline controls, `tag` of `primary` or `danger`. Set `value = "name"` to submit the text | `click` or `name ` followed by the edit in Windows-1251 |
| `open`, `save` | `value` selects `txt` (default), `layout` or `pfint`. Supply raw text in `payload` for save | `data ` followed by bytes, `saved`, `cancel`, `dialog_error`, `extension_error`, `size_error` or `failed` |
| `bind` | Current label in `value`, top-level `prompt` and `reset` | Key code or `reset` |
| `toggle` | 0 or 1 in `number` | 0 or 1 |
| `number` | `number`, `low`, `high`, optional `value = "int"` | Numeric string on release |
| `time` | Minutes since midnight in `number` | Minutes on release |

Poll `placement.panel_poll()` during game updates. An empty string means no event. Otherwise read the one-based row index and value separated by a space. Indexes include tabs and headings. On `0 close`, on teardown and before capturing placement input, call `placement.panel_close()`. Validate edits in Lua, persist user preferences separately from mod defaults and republish the view to show the result.

## File exchange and overlays

Use `placement.menu_show(table)`, `placement.menu_poll()` and `placement.menu_close()` in the main menu. Close the panel when leaving the parent screen. This panel has a lifetime independent of a loaded level. The system picker chooses the path. Deploy the matching Windows SDL3 DLL with dialog support. On `dialog_error`, check the game log for the SDL error. Only the text passes through Lua. Keep the extension in the save name. Files must be nonempty and at most 256 KiB with no embedded NUL. Validate the received content and its sections before applying anything. Parse only the first space to separate the row index, preserving all line endings in the remaining payload.

For a scripted dialog that handles relative mouse motion, call `window:SetNeedCursor(false)` before `ShowDialog`. This opts that window out of showing and centring the game cursor. Other dialogs keep the default behaviour.

For a passive in-game overlay, call `placement.overlay_show(table)` with a `title`, `status` and a single `hint` row, or a sequence of `sector` rows with labels. Alternatively, use consecutive `shortcut` rows for a top-right legend. Set each key caption in `label`, the action in `value` and an optional state in `detail`. The top-level `prompt` labels the mode. The first row’s `tag` can be `success` or `danger` for the status colour. Republish only when the text changes. Sectors start at the top and proceed clockwise. Mark one row with `selected = 1`. Implement the gesture with the input callback, then call `placement.panel_close()` and release the token before opening a modal panel. Revalidate the target on release, especially when confirming removal.
