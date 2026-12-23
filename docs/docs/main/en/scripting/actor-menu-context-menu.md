# Actor menu context menu
> [!IMPORTANT]
> **Status**: Supported <br>
> **Minimal version**: 1.5

The actor menu (`CUIActorMenu`) builds the right click context menu of an item into a `CUIPropertiesBox`.
Scripts can add their own entries, remove engine entries, place an entry at a chosen position and handle
clicks on it. The same menu is used in the inventory, while trading, when searching a corpse or an inventory
box and in the mechanic upgrade window, so the current mode is passed to every callback.

## Engine callbacks

Two callbacks are read from the `[callbacks]` section of `game_global.ltx`:

```ini
OnActorMenuPropBoxAddItems = actor_menu.prop_box_add_items
OnActorMenuPropBoxClicked = actor_menu.prop_box_clicked
```

Both are called as `(prop_box, item, menu_mode)`:

* `prop_box` — the `CUIPropertiesBox` being filled;
* `item` — the item under the cursor, a `game_object`;
* `menu_mode` — a number of `EMenuMode`.

`OnActorMenuPropBoxAddItems` runs after the engine has added its own entries and before the box is shown.
A script may add, remove and reorder entries there. The box is shown only if at least one entry is left, so
removing every entry hides the menu, and adding entries to an item that had none shows it.

`OnActorMenuPropBoxClicked` runs for entries whose tag is `10000` or higher (`PropertiesBoxScriptTagBegin`)
and that the engine itself does not handle. Engine entries keep their own behaviour and never reach the
script.

## Events

`actor_menu.script` broadcasts both moments as signals, so an addon does not have to edit `game_global.ltx`:

```lua
on_actor_menu_prop_box_fill(prop_box, item, menu_mode)
on_actor_menu_prop_box_click(prop_box, item, menu_mode, tag)
```

```lua
RegisterScriptCallback("on_actor_menu_prop_box_fill", function(prop_box, item, menu_mode)
	printf("menu filled in mode %s, %s entries", menu_mode, prop_box:GetItemsCount())
end)

RegisterScriptCallback("on_actor_menu_prop_box_click", function(prop_box, item, menu_mode, tag)
	printf("entry with tag %s clicked on %s", tag, item:section())
end)
```

Both names must be registered in the intercept list — `ixr_framework/modules/ixr_module_signals.script`, or
`__ixr_override_signals_intercepts.script` when that file exists, since it replaces the module list.
`RegisterScriptCallback` and `SendScriptCallback` silently ignore events that are not registered there.

## Adding an entry

There is exactly one way to add a script entry:

```lua
local tag = prop_box:AddItem("st_my_action", PropBoxPos.ending)
```

The engine assigns the tag itself and returns it, so two mods can never clash over one tag: every entry
gets the next free number starting from `10000` (`PropertiesBoxScriptTagBegin`). Store the returned value to
recognise the entry in a click handler later in the same menu opening.

`position` is either an exact index or one of the named positions:

| Position | Where the entry goes |
| --- | --- |
| omitted or `PropBoxPos.ending` (`-1`) | the end of the list |
| `PropBoxPos.starting` (`-2`) | the top of the list |
| `PropBoxPos.center` (`-3`) | before the middle entry |
| `0`, `1`, `2`, … | that exact index; too large means the end |

`PropBoxPos` is published as a global table by `actor_menu.script`; its values are `-2` (starting), `-3`
(center) and `-1` (end), so the plain numbers work as well.

```lua
prop_box:AddItem("st_my_action")                     -- the end
prop_box:AddItem("st_my_action", PropBoxPos.starting)   -- the top
prop_box:AddItem("st_my_action", PropBoxPos.center)  -- the middle
prop_box:AddItem("st_my_action", 3)                  -- index 3
```

## Placing an entry relative to engine entries

To put an entry above the engine drop group ("drop", "drop all", "drop amount"), find the index of the
first entry that carries the `INVENTORY_DROP_ACTION` tag — all three of them share it:

```lua
local function find_tag_index(prop_box, tag)
	for i = 0, prop_box:GetItemsCount() - 1 do
		if prop_box:GetItemTagByIdx(i) == tag then
			return i
		end
	end

	return -1
end

local drop = find_tag_index(prop_box, ui_events.INVENTORY_DROP_ACTION)
prop_box:AddItem("st_my_action", drop) -- -1 adds it to the end
```

## Box API

| Call | Description |
| --- | --- |
| `prop_box:AddItem(text)` | Adds an entry to the end and returns its tag. |
| `prop_box:AddItem(text, position)` | Adds an entry at `position` and returns its tag. |
| `prop_box:RemoveItem(tag)` | Removes the first entry with the tag; a missing tag is a safe no-op. |
| `prop_box:RemoveAll()` | Removes every entry. |
| `prop_box:GetItemsCount()` | Number of entries in the box. |
| `prop_box:GetItemTagByIdx(index)` | Tag of the entry at `index`, or `4294967295` when the index is out of range. |
| `prop_box:GetSelectedItem()` | `CUIListBoxItem` that was clicked or is highlighted. |

`CUIListBoxItem`:

| Call | Description |
| --- | --- |
| `item:GetTAG()` | Entry tag; the click event already receives it as the fourth argument. |
| `item:GetData()` | Engine payload as an integer (slot number, `INVENTORY_ALL_CODE`, and so on); `0` for script entries, because Lua cannot hold a `void*`. |
| `item:GetTextItem()` | `CUIStatic` holding the entry text. |

## Tags

Script entries are tagged by the engine, starting from `10000` (`PropertiesBoxScriptTagBegin`). Engine
entries stay below that value and keep their tags, which are exported as `ui_events` constants and can be
used with `RemoveItem` or for the index lookup above:

```lua
ui_events.INVENTORY_DROP_ACTION
ui_events.INVENTORY_EAT_ACTION
ui_events.INVENTORY_EAT2_ACTION
ui_events.INVENTORY_EAT3_ACTION
ui_events.INVENTORY_EAT4_ACTION
ui_events.INVENTORY_EAT5_ACTION
ui_events.INVENTORY_DONATE_ACTION
ui_events.INVENTORY_PLAY_ACTION
ui_events.INVENTORY_TO_BELT_ACTION
ui_events.INVENTORY_TO_SLOT_ACTION
ui_events.INVENTORY_TO_BAG_ACTION
ui_events.INVENTORY_SHOP_OFFER_ITEM_ACTION
ui_events.INVENTORY_SHOP_UNOFFER_ITEM_ACTION
ui_events.INVENTORY_SHOP_CHOOSE_ITEM_ACTION
ui_events.INVENTORY_SHOP_UNCHOOSE_ITEM_ACTION
ui_events.INVENTORY_ATTACH_ADDON
ui_events.INVENTORY_REPAIR
ui_events.INVENTORY_UPGRADE
ui_events.INVENTORY_ATTACH_SCOPE_ADDON
ui_events.INVENTORY_DETACH_SCOPE_ADDON
ui_events.INVENTORY_ATTACH_SILENCER_ADDON
ui_events.INVENTORY_DETACH_SILENCER_ADDON
ui_events.INVENTORY_ATTACH_GRENADE_LAUNCHER_ADDON
ui_events.INVENTORY_DETACH_GRENADE_LAUNCHER_ADDON
ui_events.INVENTORY_RELOAD_MAGAZINE
ui_events.INVENTORY_UNLOAD_MAGAZINE
ui_events.INVENTORY_SELL_ITEM
ui_events.INVENTORY_PARSE_ITEM
ui_events.INVENTORY_TO_QUICK_SLOT_1
ui_events.INVENTORY_TO_QUICK_SLOT_2
ui_events.INVENTORY_TO_QUICK_SLOT_3
ui_events.INVENTORY_TO_QUICK_SLOT_4
```

## Example

An entry above the drop group, recognised by the tag the engine returned:

```lua
local TAG_DISMANTLE

RegisterScriptCallback("on_actor_menu_prop_box_fill", function(prop_box, item, menu_mode)
	if menu_mode ~= EMenuMode.mmInventory then
		return
	end

	local drop = -1
	for i = 0, prop_box:GetItemsCount() - 1 do
		if prop_box:GetItemTagByIdx(i) == ui_events.INVENTORY_DROP_ACTION then
			drop = i
			break
		end
	end

	TAG_DISMANTLE = prop_box:AddItem("st_dismantle", drop)
end)

RegisterScriptCallback("on_actor_menu_prop_box_click", function(prop_box, item, menu_mode, tag)
	if tag == TAG_DISMANTLE then
		printf("dismantle %s", item:section())
	end
end)
```

## Menu mode

`EMenuMode` is exported as a table of numbers, and both `menu:GetMenuMode()` and the `menu_mode` argument
of the callbacks return the same value:

```lua
local menu = ActorMenu.get_actor_menu()

if menu:GetMenuMode() == EMenuMode.mmTrade then
	-- trading
end
```
