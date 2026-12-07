> [!IMPORTANT]
> **Status**: Supported <br>
> **Minimum version**: 1.4

# Ammo, weapon, fire mode

## Overview

The weapon block in `hud_states` (`maingame.xml` / `maingame_16.xml`) has three parts:

| Part | XML node | Shows |
| --- | --- | --- |
| Ammo counter | `static_ammo_adaptive` or legacy `static_cur_ammo`, `static_fmj_ammo`… | Rounds in the magazine and in reserve |
| Badge | `static_wpn_icon` | Ammo icon, ammo name or caliber |
| Fire mode | `static_fire_mode` | `1` / `2` / `3` / `A` as text, label or icon |

Responsibilities are split:

- **XML** holds layout only: position, font, display mode (`mode`).
- **LTX** holds data: ammo classes, caliber labels, fire mode icons.
- **Console** lets the player override the XML mode.

## Quick start

Layout:

```xml
<hud_states>
  <static_ammo_adaptive x="910" y="698" width="72" height="36" separator="/">
    <clip_text x="0" y="0" width="30" height="36">
      <text font="letterica18" align="r" vert_align="c"/>
    </clip_text>
    <total_text x="30" y="0" width="30" height="36">
      <text font="letterica16" align="l" vert_align="c"/>
    </total_text>
  </static_ammo_adaptive>

  <static_wpn_icon x="990" y="710" width="45" height="24" stretch="1" mode="caliber">
    <caliber_text x="-4" y="9" width="30" height="20">
      <text font="letterica16" align="r"/>
    </caliber_text>
    <caliber_icon x="30" y="10" width="10" height="13" stretch="1"/>
  </static_wpn_icon>

  <static_fire_mode x="899" y="707" width="14" height="17" stretch="1" mode="icon">
    <text font="letterica16" align="c" vert_align="c"/>
  </static_fire_mode>
</hud_states>
```

Data (any `mod_system_*.ltx`):

```ini
[hud_ammo_classes]
regular = hud_ammo_class_regular

[hud_ammo_class_regular]
svg = ui_ammo_caliber_icon_regular_hud.svg

[hud_fire_modes]
single = ui_inGame2_icon_fmode_single, ui_fire_mode_single
auto   = ui_inGame2_icon_fmode_auto, ui_fire_mode_auto

![ammo_9x18_fmj]
hud_ammo_class = regular
hud_label      = ui_hud_caliber_9x18
```

## Ammo counter

### Adaptive counter

Enabled by the presence of `static_ammo_adaptive`. The legacy counter nodes (`static_cur_ammo`, `static_fmj_ammo`, `static_ap_ammo`, `static_third_ammo`, `static_grenade`) are hidden.

| Attribute / child | Meaning |
| --- | --- |
| `separator` | Text before the reserve, `/` by default. An empty string removes it |
| `clip_text` | Rounds in the magazine, chambered round included |
| `total_text` | Reserve of the current ammo type |

What is shown:

- **Weapon**: `30` and `/ 120`.
- **Grenade launcher**: loaded grenades and grenade reserve.
- **Hand grenade**: `1` and the grenade count.
- **Infinite ammo**: `∞`.
- **Knife, binoculars, bolt, detector**: counter is hidden.

The reserve can be shown in magazines: 87 rounds with a 30-round magazine give `/ 3`. Use the `reserve="mags"` attribute or the `hud_wpn_ammo_reserve mags` command.

#### Extra attributes

All attributes are optional. Without them the counter works as before.

| Attribute | Meaning |
| --- | --- |
| `chamber` | Chambered round: `sum` (default, `31`), `separate` (`30+1`), `dot` (`30` plus the `chamber_dot` marker) |
| `low` | Magazine fraction below which ammo is "low", e.g. `0.25` |
| `empty` | Round count treated as "empty", usually `0` |
| `blink` | Blink rate in hertz while ammo is low or empty |
| `empty_text` | String shown instead of the number when the magazine is empty, e.g. `st_hud_reload` |
| `reserve` | `rounds` (default) or `mags` |
| `mags_suffix` | String after the reserve in magazines, e.g. `st_hud_mags` → `/ 3 mag.` |

#### Children

| Node | Meaning |
| --- | --- |
| `<anim on_shot="punch" on_reload="roll"/>` | `punch` kicks the number on each shot, `roll` counts up smoothly on reload and on switching to the grenade launcher |
| `<low_color>`, `<empty_color>` | Number color when ammo is low or empty |
| `<chamber_dot>` | Chambered round marker for `chamber="dot"` |
| `<ammo_pips>` | A row of round icons instead of the number for small magazines |

`anim` attributes: `punch_time` (s), `punch_x`, `punch_y` (offset in pixels), `roll_time` (s). The `<punch_color>` child sets the flash color.

`ammo_pips` attributes: `max` (largest magazine that gets icons, 10 by default), `texture`, `pip_width`, `pip_height`, `spacing`, `vertical="1"`, `replace_text="0"` (keep the number). Colors are the `<active_color>` and `<spent_color>` children.

```xml
<static_ammo_adaptive x="910" y="698" width="72" height="36" low="0.25" empty="0" blink="3" chamber="separate">
  <clip_text …/>
  <total_text …/>
  <anim on_shot="punch" on_reload="roll" punch_y="-2"/>
  <low_color color="hd_warning"/>
  <empty_color color="hd_negative"/>
  <ammo_pips x="0" y="30" width="72" height="6" max="8" pip_width="6" texture="ui_hud_pip">
    <spent_color r="255" g="255" b="255" a="60"/>
  </ammo_pips>
</static_ammo_adaptive>
```

### Reserve per ammo type

The `static_ammo_types` node lists every ammo type of the weapon with its count, e.g. `FMJ 120  AP 40`. The current type is highlighted.

| Attribute / child | Meaning |
| --- | --- |
| `separator` | Text between types, two spaces by default |
| `min_types` | Show only when the weapon has at least this many types, 2 by default |
| `<active_color>`, `<inactive_color>` | Color of the current and other types |

The label comes from the ammo's `hud_label`, otherwise from `inv_name_short`.

### Legacy counter

Used when there is no `static_ammo_adaptive`:

| Node | Meaning |
| --- | --- |
| `static_cur_ammo` | Rounds in the magazine |
| `static_fmj_ammo`, `static_ap_ammo`, `static_third_ammo` | Reserve per ammo type |
| `static_ammo` | `magazine/total` line inside `static_weapon` |
| `static_grenade` | Launcher grenades |
| `active_ammo_color`, `inactive_ammo_color` | Color of the current and other ammo types |

In the `caliber` badge mode `static_fmj_ammo` and `static_ap_ammo` are hidden.

## Badge (static_wpn_icon)

The mode is set with `mode`:

| `mode` | Shows |
| --- | --- |
| `icon` (default) | Current ammo icon from the inventory atlas |
| `ammo_text` | Short ammo name (`inv_name_short`); with `show_weapon_name="1"` the weapon name |
| `caliber` | Caliber label in `caliber_text` and class icon in `caliber_icon` |

Children for `caliber`:

| Node | Meaning |
| --- | --- |
| `caliber_text` | Label (the ammo's `hud_label`). Without this node the label is drawn on the badge itself |
| `caliber_icon` | Ammo class icon. The class sets the texture or SVG, the XML does not need one |

For a detector and the bolt (with the adaptive counter also the knife and binoculars) the `caliber` mode shows the item's `hud_label`, or its short name when there is none.

If `caliber` has no data source (no LTX classes and no XML catalog), the badge falls back to `ammo_text` and the log reports `! Caliber HUD: cannot load`.

In `icon` mode the icon size is scaled by `WeaponIconScale` in `engine_external.ltx`.

### Extra badge nodes

| Node | Shows |
| --- | --- |
| `next_ammo` | The next ammo type the player carries: `> AP`. The `prefix` attribute sets the prefix |
| `no_ammo_color` | Label color when the player has no compatible ammo at all |
| `no_ammo` | A separate label for the same case |
| `condition_bar` | Weapon condition bar (progress bar, `min="0" max="1"`) |
| `broken_icon` | Icon shown once the weapon can misfire |

Child coordinates are relative to the badge.

## Ammo classes

A class describes how a group of ammo looks: regular, armor-piercing, expansive and so on. One class drives both the HUD and the inventory mark.

### Class registry

```ini
[hud_ammo_classes]
regular   = hud_ammo_class_regular
ap        = hud_ammo_class_ap
```

Class name on the left, its section on the right.

### Class section

| Key | Meaning |
| --- | --- |
| `svg` | HUD SVG icon. Takes priority over `icon` |
| `icon` | HUD raster icon (id from `textures_descr`) |
| `short` | Default label when the ammo has no `hud_label` |
| `mark_texture` | Inventory mark: `.svg` or texture id. Without it the class adds no mark |
| `mark_size` | Mark size, e.g. `20,20` |
| `mark_anchor` | Corner: `top_left`, `top_right`, `bottom_left`, `bottom_right` |
| `mark_offset` | Mark offset |
| `mark_clr` | Mark color |
| `tint` | HUD icon color: `r,g,b` or `r,g,b,a` |

### Ammo section

```ini
![ammo_5.45x39_ap]
hud_ammo_class = ap
hud_label      = ui_hud_caliber_545_ap
```

| Key | Meaning |
| --- | --- |
| `hud_ammo_class` | Class name from `[hud_ammo_classes]` |
| `hud_label` | String table id of the caliber label |

`hud_label` works on any item, for example a detector: `hud_label = st_detector1`.

### Inventory marks

If an ammo section has `hud_ammo_class` and the class has `mark_texture`, the ammo gets a mark automatically. The item's own `item_custom_mark*` keys win over class values. To remove the mark from one ammo type, set `item_custom_mark = false`.

### Adding ammo from an addon

One DLTX patch per ammo type is enough, no need to copy a shared file:

```ini
![ammo_9x21_sp10]
hud_ammo_class = ap
hud_label      = ui_hud_caliber_9x21
```

The ammo section must exist in the game, otherwise the log reports `DLTX ERROR`. Keep patches for a mod's ammo in that mod's addon.

## Fire mode (static_fire_mode)

| `mode` | Shows |
| --- | --- |
| `raw` (default) | The mode code as is: `1`, `2`, `3`, `A` |
| `label` | Localized label |
| `icon` | Icon; falls back to the code as text when no icon is found |

The `<text>` child sets the text style. Keep it in `icon` mode too, for the fallback.

### Mode table

```ini
[hud_fire_modes]
single  = ui_inGame2_icon_fmode_single, ui_fire_mode_single
auto    = ui_inGame2_icon_fmode_auto, ui_fire_mode_auto
burst_2 = ui_inGame2_icon_fmode_2burst, ui_fire_mode_burst_2
burst_3 = ui_inGame2_icon_fmode_3burst, ui_fire_mode_burst_3
burst_n = ui_inGame2_icon_fmode_3burst, ui_fire_mode_burst_3
```

The value is `icon, label string`; either can be empty. `burst_N` is an N-round burst, `burst_n` is the fallback for any burst without its own key.

Lookup order:

1. `<mode_mapping text="…" icon="…"/>` or `<mode_label text="…" st="…"/>` inside `static_fire_mode`, exact code match.
2. `[hud_fire_modes]`.
3. The code as text.

Without XML aliases and without a `[hud_fire_modes]` section the built-in values are used: `icon_fmode_*` icons and `ui_fire_mode_*` labels.

### Grenade launcher

The `grenade_launcher` key in `[hud_fire_modes]` adds a separate mode for the launcher: in launcher mode the indicator shows its icon or label. Without the key nothing changes.

```ini
grenade_launcher = , ui_fire_mode_gl
```

### Switch hint

The `<hint>` child of `static_fire_mode` briefly shows the name of the new mode. Its coordinates are relative to `hud_states`.

| Attribute | Meaning |
| --- | --- |
| `duration` | Display time in seconds, `0.6` by default |
| `view` | `label` (default) or `raw` |

### Mode strip

The `fire_mode_strip` node shows all weapon modes in a row with the current one highlighted.

| Attribute / child | Meaning |
| --- | --- |
| `view` | `icon` (default), `label`, `raw` |
| `item_width`, `item_height`, `spacing` | Cell size and gap |
| `vertical` | `1` for a column |
| `hide_single` | `1` (default) hides the strip when there is only one mode |
| `<text>` | Label font |
| `<active_color>`, `<inactive_color>` | Color of the current and other modes |

## Events

| Node | Shown when |
| --- | --- |
| `static_misfire` | The weapon misfired. `blink` sets the blink rate. The string can name the key: `$$ACTION_WPN_RELOAD$$` |
| `reload_progress` | Reloading. Same node format as `progress` (`CUIProgressShape`) |
| `static_ammo_pickup` | The player looks at compatible ammo. Attributes `format` (`+%d`) and `show_name="1"` |

```xml
<static_misfire x="890" y="682" width="125" height="16" blink="2">
  <text font="hd_text_16" align="c" color="hd_negative">st_hud_misfire</text>
</static_misfire>
```

## Contextual display

With contextual display on (`hud_contextual_status 1`) the weapon block only appears on activity. `contextual="always"` on a node keeps that node visible. Works for `static_ammo_adaptive`, `static_wpn_icon`, `static_fire_mode`, `static_ammo_types`, `fire_mode_strip` and the other block nodes.

Event nodes (`static_misfire`, `reload_progress`, `static_ammo_pickup`, `hint`) are always visible by default. `contextual="auto"` makes them follow the block.

## Lua API

The `hud_weapon` module:

| Function | Action |
| --- | --- |
| `hud_weapon.set_visible(bool)` | Hide or show the whole weapon block |
| `hud_weapon.is_visible()` | Current state |
| `hud_weapon.flash()` | Reveal the block under contextual display and kick the counter |
| `hud_weapon.set_badge_override(string)` | Replace the badge label (string id or text) |
| `hud_weapon.clear_badge_override()` | Restore the normal label |
| `hud_weapon.set_callback(event, "script.func")` | Subscribe to an event |
| `hud_weapon.clear_callback(event)` | Unsubscribe |

Events:

| Event | Arguments |
| --- | --- |
| `ammo_low` (`on_hud_ammo_low`) | `(weapon id, rounds in magazine)` when ammo becomes low or empty. Needs `low` or `empty` |
| `fire_mode_changed` (`on_hud_fire_mode_changed`) | `(weapon id, mode code)`: `1`, `2`, `3`, `A`, `GL` |

```lua
function on_game_start()
	hud_weapon.set_callback("ammo_low", "my_script.on_ammo_low")
end

function on_ammo_low(id, clip)
	printf("hud: low ammo on [%d]: %d", id, clip)
end
```

## Console commands

| Command | Values | Description |
| --- | --- | --- |
| `hud_wpn_badge` | `auto`, `icon`, `ammo_text`, `caliber` | Badge mode. `auto` follows the XML |
| `hud_wpn_firemode` | `auto`, `raw`, `label`, `icon` | Fire mode view. `auto` follows the XML |
| `hud_wpn_ammo_reserve` | `auto`, `rounds`, `mags` | Reserve in rounds or magazines. `auto` follows the XML |
| `hud_wpn_preset` | preset name | Runs the commands from `[hud_wpn_preset_<name>]` |
| `hud_reload_layout` | — | Rereads `system.ltx` and the HUD layout without restarting the level |

The `hud_wpn_*` commands are saved to `user.ltx` and apply immediately, without reloading the level.

### Presets

A preset is an LTX section with console commands. Only `hud_*` commands are allowed.

```ini
[hud_wpn_preset_minimal]
hud_wpn_badge        = icon
hud_wpn_firemode     = raw
hud_wpn_ammo_reserve = mags
```

`hud_wpn_preset minimal` applies it. HD HUD ships `minimal`, `classic` and `detailed` presets and an entry in the addon options menu.

## Compatibility

Old layouts work unchanged. `mode` wins over the legacy attributes when both are present.

| Legacy attribute | New |
| --- | --- |
| `static_wpn_icon caliber="1"` | `mode="caliber"` |
| `static_wpn_icon display_mode="text"` | `mode="ammo_text"` |
| `static_fire_mode use_icon="1"` | `mode="icon"` |
| `static_fire_mode use_text_labels="1"` | `mode="label"` |

The legacy XML caliber catalog is still supported:

```xml
<hud_group_catalog>
  <group icon="ui_ammo_caliber_icon_ap" svg="ui_ammo_caliber_icon_ap_hud.svg">
    <section name="ammo_5.45x39_ap">ui_hud_caliber_545_ap</section>
  </group>
</hud_group_catalog>
```

The file is read from `configs/ui/`, named by the `hud_group_catalog` (or `caliber_config`) attribute. Without the attribute the engine looks for `hud_group_catalog.xml`, but only when the game has no `[hud_ammo_classes]` section. When both sources exist, LTX data of an ammo section wins over XML.

## Troubleshooting

| Symptom | Cause |
| --- | --- |
| A digit instead of the fire mode icon | No key in `[hud_fire_modes]` or no texture in `textures_descr` |
| Empty caliber badge | The ammo has no `hud_ammo_class` / `hud_label` |
| `! HudAmmoClass: unknown class [x]` | Class `x` is missing from `[hud_ammo_classes]` |
| `!!!DLTX ERROR Attemped to override section` | A patch for ammo that does not exist in the current game |
| The counter does not blink or change color | No `low` / `empty` attribute or no `low_color` / `empty_color` node |
| `ammo_pips` are not shown | The magazine is larger than `max`, or the grenade launcher is active |
| `! hud_wpn_preset: section [...] not found` | No `[hud_wpn_preset_<name>]` section |

Related material: [general information](general-information.md), [UI overview](ui-advanced-features.md), [SVG icons](svg-icons.md), [item parameters](item-parameters.md).
