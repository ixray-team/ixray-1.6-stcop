# Dynamic Anomalies

An optional mechanic: clusters of anomalies are scattered across a level and fully replaced after every surge (emission). Everything is data-driven through `gamedata/configs/misc/dynamic_anomalies.ltx`, which is included from `system.ltx`. No engine code changes are needed to tune it. Russian version: [dynamic-anomalies.md](dynamic-anomalies.md).

## What it does

- **Clusters on the game graph.** Every game graph vertex of a level may receive one cluster: a group of anomalies of a single type around one of the vertex points. Gravity stays with gravity, electra with electra; types never mix and keep a distance from each other.
- **Context.** Vertices get tags (for example `metal`, `swamp`). The cluster type is chosen by tags: a type can require a tag, forbid it, or multiply its weight.
- **Air.** Each type defines the share of anomalies that hang in the air (usually gravity). The height is limited by the ceiling: an upward ray keeps anomalies out of geometry.
- **Exclusions.** Rules remove areas from spawning: safe zones, quest locations, any area of a level. A rule can be active only while given info portions are set.
- **Artefacts.** Chance, per-cluster maximum and a weighted artefact list are set on the cluster type.
- **Surge.** After a surge all clusters are removed and created again with a different layout.
- **Start.** In a new game and when entering a level, clusters are placed across the whole level at once, not only around the player.

## Enabling

**Options → Gameplay → Dynamic anomalies**: the switch, density, airborne anomalies, artefacts in anomalies. The mechanic is off by default. When switched off, clusters are removed once the player moves farther than `release_distance` from them.

Console (the `dynano` command and `g_dynamic_anomalies*` variables):

| Command | Effect |
| --- | --- |
| `dynano status` | State, epoch, counters, cache sizes |
| `dynano list` | All clusters with type, position and anomaly count |
| `dynano on` / `off` | Switch on or off |
| `dynano reroll` / `surge` | Remove everything and create a new layout, as after a surge |
| `dynano clear` | Remove everything and create nothing until the next surge |
| `dynano reload` | Re-read the config |
| `dynano density <0..4>` | Multiplier of the cluster chance |
| `dynano air <0/1>`, `dynano artefacts <0/1>` | Airborne anomalies and artefacts |

## What happens and when

- The layout changes when the number returned by the Lua function `epoch_function` (the surge counter by default) changes: old clusters are removed, new ones are created. If the function is not set or not found, game time and `relocate_hours` are used. A value of 0 disables relocation.
- The layout depends on the save and the epoch number, so equal conditions give the same result. A different `seed` gives a different world.
- Clusters live in the world as ordinary server objects and are saved with the game. On load they are restored and missing ones are created.
- Only the level the player is on is laid out. Other levels are filled on the first visit.
- Works only in single player with ALife.

## Configuration

### Section `[dynamic_anomalies]`

| Key | Meaning |
| --- | --- |
| `allowed_levels` | Levels where the mechanic works. Empty: all |
| `epoch_function` | Lua function whose number defines the layout |
| `relocate_hours` | Relocation by game time when there is no function |
| `veto_function` | Lua veto function: `(level, vertex, x, y, z, type) -> bool`, `false` forbids the cluster |
| `cluster_types`, `context_rules`, `exclusion_rules` | Lists of type, context and exclusion sections |
| `full_level_generation` | `true`: the whole level at once; `false`: only vertices within `activation_radius` of the player |
| `initial_sweep_clusters`, `sweep_clusters` | Clusters created in the first pass and in each following update |
| `vertex_cluster_chance` | Cluster chance per vertex. The main density knob |
| `max_clusters`, `max_objects` | Hard limits for everything the system keeps in the world |
| `min_actor_distance` | A cluster is not created closer to the player than this (plus the cluster radius) |
| `relocate_min_distance` | On a new epoch old clusters are removed only when the player is farther than this. 0: immediately |
| `release_distance` | Removal distance after the option is switched off |
| `static_anomaly_clearance` | Distance kept from anomalies placed in the level editor |
| `update_period_ms`, `vertex_budget`, `anchor_cache_ms`, `retry_ms` | Performance and retry rate |
| `seed` | 0: derived from the save, otherwise a fixed value |
| `cluster_marker` | Marker stored in the objects' custom data. Do not change |

### Context `[dyn_ctx_*]`

Conditions (all given ones must match): `level`, `vertices` (ids and ranges), `location_types` (vertex location types of the game graph), `center` + `radius` (level coordinates). Result: `tags`. Tags of all matching rules are combined.

### Exclusions `[dyn_excl_*]`

- Area: the same `level`, `vertices`, `location_types`, `center` + `radius`, plus `margin`.
- Anchors: `anchor_radius` around server objects chosen by `anchor_sections` (section), `anchor_names` (object name, `*` and `?` are supported), `anchor_story_ids` (names from `game_story_ids.ltx` or numbers) and `anchor_any_story = true` (any object with a story id).
- Condition: `require_info` and `forbid_info`. The rule works only while the player has all required info portions and none of the forbidden ones. This closes an area for the duration of a quest.

Rules are checked for the cluster center and for each anomaly separately. Quest objects with a story id are protected by the `dyn_excl_story_objects` rule.

### Cluster types

`weight`, `require_tags`, `forbid_tags`, `tag_weights` (`tag:multiplier`), `zones` and `artefacts` (`section:weight` lists), `min_count` and `max_count`, `cluster_radius_min` and `_max`, `spacing`, `zone_radius_min` and `_max`, `air_chance`, `air_height_min` and `_max`, `artefact_chance` (per anomaly), `artefact_max` (per cluster), `artefact_anomaly_value`, `separation_other_type`, `separation_same_type`, `max_clusters`.

Sections in `zones` must be anomalous zones (`zone_mine_*`, `zone_buzz` and similar), otherwise they are skipped with a log message. Sections in `artefacts` must be artefacts.

## Extending

- **New type.** Create a type section and add it to `cluster_types`.
- **New tag.** Write it in `tags` of a context rule and use it in `tag_weights`, `require_tags`, `forbid_tags`. Up to 64 tags in total.
- **Safe zone.** Add the name of its smart terrain to `anchor_names` of the `dyn_excl_safe_zones` rule, or create your own rule and add it to `exclusion_rules`.
- **Close an area during a quest.** A rule with an area or anchors and `require_info = your_info_portion`.
- **Veto from scripts.** Write a Lua function and set it in `veto_function`. It is called once per cluster.
- **Other surge binding.** Write a function returning a number and set it in `epoch_function`.

Addons override the settings the usual way (DLTX) without editing the base file.

## Limitations and risks

- The config sections exist only in `gamedata` (Call of Pripyat). In other variants (`gamedata_coc`, `gamedata_cs`, `gamedata_soc`) the mechanic idles without a config and logs a warning. Port the config and adapt section, level and smart terrain names to your game.
- Safe zone names and the artefact-to-anomaly mapping in the base config are approximate. Check them with `dynano list` and in the game.
- A large number of clusters loads ALife and saves: every anomaly and artefact is a server object. Watch `max_objects` and `max_clusters`.
- The first pass creates many objects in one update. If you see hitches, lower `initial_sweep_clusters` or `vertex_cluster_chance`.
- Artefacts the player has picked up are not removed when the layout changes. Unpicked ones are removed with their cluster and created again elsewhere.
- Airborne anomalies are checked with an upward ray against static geometry only.
- An error in a Lua veto or epoch function can break the mechanic. A missing function is disabled with a log message.
- If a type is removed from the config, its clusters in old saves are removed on load.
- A quest script that places or removes anomalies itself does not know about clusters. Cover such areas with exclusion rules.

## Checks after a build

- Enable the option in a new game: the log shows created clusters, `dynano list` lists them, and anomalies stand in different parts of the level.
- Make sure there are no clusters near Skadovsk, Yanov, the Scientists' bunker, the Laundromat and quest objects.
- Run `dynano surge` and check that the layout changed. Go through a real surge and check the same.
- Save and load: `dynano list` must show the same clusters. Switch the option off and make sure clusters disappear once you move away from them.
- Check airborne gravity anomalies and artefacts in clusters. Check levels that are excluded by `allowed_levels`.
