> [!IMPORTANT]
> **Status**: Supported <br>
> **Minimum version**: 1.4

# Quick slots panel

## Overview

The panel contains 4 quick slots and supports auto-hide, smooth fade-in, and red highlighting of empty slots.

## Ready XML: panel behavior

```xml
<quick_slots_panel
  show_speed="3.0"
  hide_speed="4.0"
  hide_delay="2.0"
  empty_red_glow_counter="1"
  empty_red_glow_icon="1"
  empty_red_intensity="1.0"
/>
```

## One template for all slots

Instead of four `quick_slot0` … `quick_slot3` nodes you can describe one `quick_slots` template. When it exists, the `quick_slotN` nodes are ignored.

| Attribute | Meaning |
| --- | --- |
| `x`, `y`, `width`, `height` | The first slot |
| `count` | Number of slots, 0 to 4, 4 by default |
| `spacing` | Step between slots in pixels, 34 by default |
| `vertical` | `1` stacks slots in a column |

```xml
<quick_slots x="10" y="725" width="28" height="34" stretch="1" count="4" spacing="34">
  <counter x="14" y="18" width="16" height="16" hide_single="1" low="1">
    <window_name>counter</window_name>
    <text font="hd_text_16" align="c" vert_align="c"/>
    <low_color color="hd_warning"/>
  </counter>
  <key x="0" y="0" width="12" height="12">
    <text font="hd_text_16" align="l" a="140"/>
  </key>
  <use_fx time="0.18" offset_y="-3">
    <color color="hd_title"/>
  </use_fx>
  <hint_glow x="0" y="0" width="28" height="34" stretch="1" blink="1.5">
    <texture a="110">ui_hd_hud_quick_slot_back</texture>
  </hint_glow>
</quick_slots>
```

The children below work both in the template and in the legacy `quick_slotN` nodes. All of them are optional.

## Counter

Extra `counter` attributes:

| Attribute / child | Meaning |
| --- | --- |
| `format` | Number format, e.g. `×%d`. Without it: the prefix from `engine_external.ltx` plus the number |
| `hide_single` | `1` hides the counter when there is a single item |
| `low` | "Low" threshold: at this count and below (but not 0) the counter changes color |
| `<low_color>` | Counter color below the threshold |

## Key

The `key` node shows the slot key inside the cell. The text comes from `quick_use_str_N` with short key names and follows key rebinding.

| Attribute | Meaning |
| --- | --- |
| `st` | A custom string instead of `quick_use_str_N` |
| `first` | `1` (default) shows only the first key when several are bound |

## Use feedback

The `use_fx` node kicks the icon when the item count in the slot goes down.

| Attribute / child | Meaning |
| --- | --- |
| `time` | Duration in seconds, `0.2` by default |
| `offset_x`, `offset_y` | Offset at the start of the effect, `0`, `-3` by default |
| `<color>` | Icon flash color |

## "Useful now" hint

The `hint_glow` node highlights the slot when its item is useful right now. The rule lives in the item section:

```ini
![medkit_army]
hud_quick_hint = health:0.5, bleeding:0.3
```

Conditions are comma separated, the threshold follows a colon. One matching condition is enough.

| Condition | Matches when | Default threshold |
| --- | --- | --- |
| `health` | Health is below the threshold | `0.5` |
| `bleeding` | Bleeding is above the threshold | `0` |
| `radiation` | Radiation is above the threshold | `0.1` |
| `psy` | Psy health is below the threshold | `0.5` |
| `power` | Stamina is below the threshold | `0.3` |
| `satiety` | Satiety is below the threshold | `0.3` |
| `thirst` | Thirst is below the threshold | `0.3` |

The `blink` attribute of `hint_glow` is the pulse rate in hertz, `0` disables pulsing. No highlight when the item has run out.

## Usage

1. Add blocks to `configs/ui/maingame.xml`.
2. Check `hud_hide_quick_slots`.
3. If needed, bind `show_quick_slots` in `configs/ui/ui_keybinding.xml`.

Related material: [UI overview](ui-advanced-features.md).
