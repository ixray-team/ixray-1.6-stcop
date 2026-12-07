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

`hud_wpn_ammo_reserve mags` shows the reserve in magazines: 87 rounds with a 30-round magazine give `/ 3`.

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

## Console commands

| Command | Values | Description |
| --- | --- | --- |
| `hud_wpn_badge` | `auto`, `icon`, `ammo_text`, `caliber` | Badge mode. `auto` follows the XML |
| `hud_wpn_firemode` | `auto`, `raw`, `label`, `icon` | Fire mode view. `auto` follows the XML |
| `hud_wpn_ammo_reserve` | `rounds`, `mags` | Reserve in rounds or magazines |

The commands are saved to `user.ltx` and apply immediately, without reloading the level.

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

Related material: [general information](general-information.md), [UI overview](ui-advanced-features.md), [SVG icons](svg-icons.md), [item parameters](item-parameters.md).
