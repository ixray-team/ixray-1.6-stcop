# 3D Shells

The engine supports two methods for displaying shell casings:
- **Particles** — the default method. Shells are particle effects from `shell_particles`.
- **3D Model** — a physically simulated 3D shell that bounces off surfaces.

To enable 3D shells, add `shell_section` to the weapon section.

---

## Weapon Parameters

| Parameter | Type | Default | Description |
|-----------|------|---------|-------------|
| `shell_section` | string | — | 3D shell definition section. If set — a 3D shell is **always** used instead of particles, for every ammo type |
| `shell_section_0` | string | — | 3D shell section for ammo type with index 0 |
| `shell_section_1` | string | — | 3D shell section for ammo type with index 1 |
| `shell_section_N` | string | — | 3D shell section for ammo type with index N. Indices start at 0 and follow the same order as ammo types in `ammo_class` |
| `shell_point` | vector3 | `0, 0, 0` | Shell ejection point: offset from the weapon origin in its local coordinate system, **in meters** (X, Y, Z). Configured separately for world and HUD (see "Where to Put Parameters") |
| `shell_dir` | vector3 | `1, 0, 0` | Ejection direction in weapon-local axes: X = right, Y = up, Z = forward. Normalized automatically, so a rough direction like `1, 0, 0` is enough. Rotates together with the weapon |
| `shell_ejection_speed` | float | 20.0 | Base ejection speed in meters per second. Each casing starts with 80–120% of this speed plus the weapon holder's movement velocity |
| `shell_ejection_dispersion_angle` | float | 30.0 | Random spread of the ejection direction in degrees: `0` — strictly along `shell_dir`, `30` — a 30° cone, `90` — the maximum possible spread. Values above 90 are clamped to 90 |
| `spawn_shell_on_last_shot` | bool | `true` | Whether to eject a 3D shell on the last shot — when no cartridges remain in the magazine and chamber afterwards. When `false`, the last shot only plays a particle from `shell_particles` and no 3D shell appears: used for pump-action weapons and bolt-action rifles, where the casing should "wait" for the bolt to be cycled |
| `shell_time` | float | `0.0` | Delay before the 3D shell is ejected after a shot, **in seconds** (fractional values allowed: `0.15` = 150 ms). At `0` — ejection happens at the moment of the shot. The deferred ejection is cancelled if, before the delay expires, the weapon stops belonging to its holder (e.g. is dropped). Particles ignore `shell_time` |

### Where to Put Parameters

- `shell_section`, `shell_section_N`, `shell_dir`, `shell_ejection_speed`, `shell_ejection_dispersion_angle`, `spawn_shell_on_last_shot`, `shell_time` — read **only from the weapon section** (e.g. `[w_ak74]:wpn_ak74`). The HUD section ignores them
- `shell_point` — set independently in two places: in the weapon section (world: NPCs, third-person view) and in the HUD section (first person view). The value is not carried over between sections — define it in both, otherwise in one of the modes the shell will eject from `0, 0, 0`

### Search Priority

- If `shell_section` is set — used for **all** ammo types
- If not — searches `shell_section_0`, `shell_section_1`, ... by ammo type index
- If the shot has no dedicated section but other `shell_section_N` are set — any of the configured sections is used by default
- If nothing found — uses particles from `shell_particles`

The shell section is chosen by the ammo type of the shot being fired: chamber first, then magazine, then the weapon's current ammo type.

### Ejection Conditions

Shot ejection requires both conditions.
- the weapon did not misfire;
- at least one `shell_section`/`shell_section_N` section is set.

Particles from `shell_particles` play only within 5 m of the camera, while 3D shells work at any distance.

### Delayed Ejection

- `shell_time` only affects 3D shells (when `shell_section`/`shell_section_N` is set): particles are always emitted at the moment of the shot
- The delay is counted from the moment of the shot, not from the actual bolt movement — tune the value to match the length of the cycling animation
- If, before the delay expires, the weapon stops belonging to its holder, the deferred ejection is cancelled (no shell appears)

### Handing off an animated casing on a shot

For a magazine-fed weapon with an animated casing, bind a mark and bone in the HUD section. Mark each hands clip variant when the casing has fully left the screen, before the bone resets. On combined models, mark the HUD model clip.

```ini
[wpn_example_hud]
shell_eject_anm_shoot = shells_hud_out_shot:gilza
shell_eject_anm_shoot_aim = shells_hud_out_shot:gilza
```

Bind a mark and bone for each shot alias (`anm_shoot`, `anm_shots`, `anm_shot` and their underscore suffix variants). The engine retains the fired ammo type and clip variant for each shot. The start of the first mark interval triggers one physical casing with the sampled pose and velocities, even when another shot starts first. The casing also inherits the shooter’s linear velocity. Restarting a clip does not animate the previous casing in parallel.

A valid HUD binding replaces normal ejection and its `shell_time` delay. Missing bindings, bones or marks keep normal ejection. Misfires, last-shot rules, reload ejection and additional objects retain their existing behavior.

### Ejection on a reload motion mark

In the HUD section, append the full `anm_*` alias to `shell_eject_`. Place a `shells_hud_out` or `shells_hud_out_*` mark in the hands clip. For a combined model, place it in the HUD model clip. Marks trigger during first-person reloads. Bind each animation variant separately, including `_last`.

| Binding | Object | Ejection settings |
|---|---|---|
| `mark:bone` | Automatic casing | Defaults |
| `mark:bone:object` | Explicit section | Defaults |
| `mark:bone::params` | Automatic casing | Named settings section |
| `mark:bone:object:params` | Explicit section | Named settings section |

Automatic selection uses `shell_section` or `shell_section_N` for the current ammo type when the mark fires. An explicit object section needs class `SHELL_S_` and a `visual`. Separate multiple bindings with commas. Bones sharing a mark can have independent settings.

```ini
[wpn_example_hud]
shell_eject_anm_reload_jammed = shells_hud_out_bullet:jam_eject
shell_eject_anm_reload_2 = shells_hud_out_both:left::eject_left, shells_hud_out_both:right::eject_right

[eject_left]
shell_dir = -1, 0.3, 0
shell_ejection_speed = 2
shell_ejection_dispersion_angle = 5

[eject_right]
shell_dir = 1, 0.3, 0
shell_ejection_speed = 3
```

The engine converts the bone pose from HUD to world space. By default the object continues the motion and rotation of the bone at the mark. In all modes, the engine adds the shooter’s velocity to the object’s linear velocity. The animation controls the visibility of the animated mesh.

| Setting in the fourth field's section | Default | Effect |
|---|---|---|
| `shell_dir` | With positive speed, the direction of bone motion at the mark. Falls back to the bone’s local +Z axis if stationary or unavailable. | A nonzero vector in weapon-local axes, as for shot ejection. Changes the impulse direction while preserving the object's orientation. |
| `shell_ejection_speed` | From animation | With an explicit `0`, the object retains only the shooter’s velocity and falls without initial spin. Positive values set speed in m/s with the standard 0.8–1.2 multiplier. Negative values are invalid. |
| `shell_ejection_dispersion_angle` | `0` | Cone angle in degrees, clamped to 0–90. |

Omit `shell_ejection_speed` to inherit linear and angular velocity from the bone. This also applies to bindings without a settings section. In this mode the engine ignores `shell_dir`, dispersion and random spin. If sampling fails, the object falls without an impulse. Normal shot ejection is unchanged.

The mark sets the time and the bone sets the position, so `shell_time` and `shell_point` do not apply. When replacing `shell_drop_down`, set `shell_ejection_speed = 0` in the fourth field’s settings section for free fall.

Jam-clearing marks on `anm_reload_jammed*` and `anm_reload_misfire*` preserve shot ejection through `shell_point` or `shell_bone`. Explicit objects also preserve it. For other reloads, a valid automatic casing binding transfers first-person casing ejection from the shot to the reload mark, as on a double-barrelled shotgun.

---

## Additional Ejected Objects

Magazine-fed weapons can eject multiple physics objects, such as belt links, with each shot. The weapon section defines the objects. Use the same non-empty suffix for all keys for an object, for example `belt_link`. Numeric suffixes such as `0` and `1` also work, and gaps are allowed.

| Parameter | Description |
|-----------|-------------|
| `additional_shell_mesh_<slot>` | LTX section with class `SHELL_S_` and a `visual`. Each ejection point needs its own section, even when multiple sections share the same `.ogf`. The weapon's regular shell sections are reserved for regular casings. |
| `additional_shell_point_<slot>` | Offset in meters relative to the model. Set it in the weapon section for third person and in HUD model coordinates for first person. A missing offset uses the regular shell point for that view. |
| `additional_shell_dir_<slot>` | Direction in weapon-local axes. Defaults to `shell_dir`. |
| `additional_shell_ejection_speed_<slot>` | Initial speed in m/s. Defaults to `shell_ejection_speed`. |
| `additional_shell_ejection_dispersion_angle_<slot>` | Spread angle in degrees. Defaults to `shell_ejection_dispersion_angle` and is clamped to 0–90°. |

Additional objects eject immediately on a successful shot, including the last shot. The `shell_time` and `spawn_shell_on_last_shot` settings control the regular casing. All physics objects share the shell buffer.

## Shell Section Definition

Each 3D shell is a separate section:

```ini
[shell_5.45x39]
class     = SHELL_S_
$spawn    = "physics\shell"
$prefetch = 8
visual    = dynamics\weapons\wpn_shells\5_45x39.ogf
```

| Parameter | Description |
|-----------|-------------|
| `class` | Required: `SHELL_S_` |
| `$spawn` | Required: `"physics\shell"` |
| `$prefetch` | Number of prefetched objects in the pool |
| `visual` | Path to the 3D shell model (`.ogf`) |

Sections can inherit from each other:

```ini
[shell_12g_blue]:shell_12g
visual = dynamics\weapons\wpn_shells\12g_blue.ogf
```

---

## Example: Weapon with 3D Shells

```ini
; Weapon section (for NPC and world)
[w_ak74]:wpn_ak74
shell_point = 0.017, 0.054, 0.17
shell_dir = 1.0, 0.0, 0.0
shell_section_0 = shell_5.45x39
shell_section_1 = shell_5.45x39

; HUD section (for first person view)
[w_ak74_hud]:wpn_ak74_hud
shell_point = 0.017, 0.054, 0.17
```

> `shell_point` is configured separately for HUD and World. HUD position is for first person view, world position is for NPCs.

## Example: Delayed Ejection (Bolt/Pump)

For bolt-action rifles and pump-action shotguns: the casing is not ejected at the moment of the shot, but slightly later — visually when the bolt is cycled.

```ini
[w_mp43]:wpn_mp43
shell_section = shell_12g
shell_point = 0.02, 0.05, 0.22
shell_dir = 1.0, 0.15, 0.0
shell_ejection_speed = 12.0
shell_time = 0.4 ; ejection 0.4 s after the shot — timed to the cycling animation
spawn_shell_on_last_shot = false ; the last casing is not ejected by the shot itself
```

## Example: Custom Shell

```ini
[shell_9x19_custom]
class     = SHELL_S_
$spawn    = "physics\shell"
$prefetch = 8
visual    = dynamics\weapons\wpn_shells\9x19.ogf

[w_pm]:wpn_pm
shell_section = shell_9x19_custom
```
