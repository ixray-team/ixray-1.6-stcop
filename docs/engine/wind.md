# Wind

Grass and trees sway with one wind field that the renderer builds around the camera every frame. This page tells modders where that wind comes from and which keys change it.

## The wind stack

From the bottom up; each layer works on what the layers below gave it:

1. **The level's wind**: one speed and heading for the whole level, chosen in this order: the level's own wind when its override is on (saved in `level.wind_zones`); else the weather's `wind_velocity` and `wind_direction` when the velocity is above 0; else the engine's own breeze, 3 m/s in calm weather and up to 12 m/s as the weather's wind strength rises, its heading wandering slowly over minutes. A heading set by the level or the weather wanders too, up to about 16° either side over a minute or two, so no wind holds one way. When the weather, the storm or the level's setting changes the wind, the wind glides to the new one over about a second and a half instead of jumping.
2. **The storm**: during an emission the level's wind blows up to three times as fast, and the gusts are up to twice as strong.
3. **The level's shape**: at every level load the engine works out how buildings, rocks and hills more than 2 m above the ground nearby turn the wind, in squares of 4 m. The wind flows around them, speeds up in gaps and stops inside them. Nothing to author.
4. **The painted flow** (`level.wind_flow`): a painted square holds a direction and a speed, the speed as a gain of 0 to 32 times the level's wind speed. The wind there turns to that direction at that speed; the weight says how far. Gain 0 paints a calm lane, 1 a lane at the level's speed, 3 a gale, and the top of the range is far past anything natural. The painted speed does not depend on what the level's shape did to the wind there.
5. **Wind boxes** (`level.wind_zones`): one kind of box does everything. Inside it the wind turns towards the box's forward arrow by its **Turn** (0 keeps the heading, 1 follows the arrow); its speed becomes the box's **Speed**, either in m/s or as a multiple (0 to 32) of the wind's own speed there, so that it follows the weather; and the gusts are multiplied by its **Gusts** (0 steady, up to 4). The box fades in over its Edge Fade, the share of its half size from its sides inward, and its **Weight** says how far it takes the wind at all. Where boxes overlap, the wind is the average of what each wants, by weight and fade: their order does not matter. A box acts on its footprint on the ground.
6. **Gusts**: three layers of moving patches of stronger and weaker wind, carried along by the wind: broad surges about 80 m across that run with it, patches of about 28 m that push some 25° off it, and small puffs of about 12 m that push some 35° off it to the other side. Each layer's angle swings slowly back and forth (over half a minute to a minute) and each runs at its own pace, so where they overlap the wind swells, eases and turns smoothly from one side to the other instead of blowing one fixed way. Between them they change the wind's speed by up to about half either way; the wind never turns back on itself. The level's Gusts (0 to 2, 1 by default) scales them everywhere, whichever wind blows.
7. **Sources**: explosions, anomalies, helicopters and scripts push the air around a point for a while.
8. **A floor**: a slow, swirling drift of up to 0.5 m/s everywhere, so that nothing stands perfectly still.

## What the wind does to plants

The speed of the wind sets both how far a plant bends and how fast it moves. The ripples in the grass run downwind at about four fifths of the wind's speed, 5 to 11 m from crest to crest, and beat faster as it rises: once every two seconds in a breeze, twice a second in a gale. The `swing_*_speed` keys of the `details` section no longer set the grass's tempo; the `swing_*_amp` keys still set how far it flutters.

| Wind at the place | Grass | Trees |
| --- | --- | --- |
| 3 m/s, a breeze | Leans a few degrees and sways slowly and widely | Leaves shiver, branches drift a little, the trunk stands |
| 6–12 m/s | Leans 10 to 30 degrees; the slow sway gives way to a quicker, smaller one | Branches turn up to about 10 degrees, crowns start to rock |
| 20 m/s and more | Lies half down (50 degrees and more) and shivers fast; gusts roll over it as waves | The trunk bends up to 10 degrees at its top, branches turn up to 20 degrees downwind and swing less, held over by the wind; leaves shiver |

Past about 40 m/s nothing bends further, so the top of the speed ranges cannot fold a plant flat or stretch it.

A tree's foot stands still. Above it the tree moves in three ways at once: its trunk bends downwind, more the higher up; every part away from the trunk and above the ground turns level about the trunk at its own height, towards downwind, the sides of the crown out of step; and the leaves shiver across the wind. Nothing bobs up and down. Most of this is a steady bend that follows the wind and its gusts. A tree follows them with a lag of about half a second, as a heavy crown would: a gust or a turn of the wind leans it over smoothly, and it never twitches from one frame to the next, however strong the wind. A small part swings back and forth at the weather's tree tempo (`trees_speed`), a tempo that does not rise with the wind, and the level's **Tree sway** (0 to 2) scales that part: at 0 a tree only bends. A tree's parts have no joints of their own: a branch turns about the trunk's axis, not about the point where it grows from the trunk.

## Leaves and dust

Where the wind blows at about 4 m/s or more it carries leaves and dust along the ground around the camera, more of both the harder it blows; from 16 m/s there are as many as the settings allow. They move with the same wind as the grass, so they bend along a painted lane, stop in a calm box, race through a fast one, and an explosion's wave raises a ring of them from the ground it passes.

- **Leaves** come from under trees: they lie on the ground within a crown and a half of a trunk, slide along it with the wind and hop when a gust takes them, no higher than a hand's breadth in a light wind and under a metre in a gale. A place with no trees nearby has no leaves.
- **Dust** is raised from the ground anywhere outdoors and runs along it with the wind, a quarter of a metre to a metre high, following the ground up and down slopes.
- Neither appears inside a building's footprint or passes through one; they do not collide with single objects. In grass taller than the dust flies, the grass hides most of it.
- Both thin out with the distance: at 50 m a piece shows at less than half its strength.
- Both follow the wind's direction and are drawn out by its speed. A puff of dust is round in still air and is drawn out along the wind into a thin streak as the wind strengthens: about six times as long and a little over half as wide in a wind of about 20 m/s, so that in a strong wind the dust reads as flows along the ground. It bends where the wind turns, and a streak flying straight at the camera stays round. A leaf is curled, flexes as it tumbles and is drawn out along its flight.
- Neither appears inside a building's footprint or passes through one; they do not collide with single objects.

They are drawn with the game's own particle sprites: the leaves of `pfx\pfx_leaves_01` (green) and `pfx\pfx_leaves_02` (brown), at a real leaf's size of 7 to 12 cm, and the puffs of `pfx\pfx_smokepuffs1` for the dust, 0.5 to 1.3 m wide. A mod replaces those textures, or names others in `shaders\blends\effects_wind_debris.xml`; a replacement keeps the sheets' layout (2 × 2 leaves, 4 × 2 puffs). A leaf is small: from 30 m away it is under three pixels, so leaves are seen among the trees, not across a field.

The level's **Dust opacity** sets the opacity of each puff. Weather can scale it with `wind_dust_opacity`.

How much there is: the level's **Leaves** and **Dust** (0 to 2 each, 1 by default) times the weather's `wind_leaves` or `wind_dust`, respectively. The common `wind_debris` multiplier applies to both amounts.

## Grass under feet

The player, stalkers and monsters press the grass down where they stand and walk. A blade near a creature's feet lies down away from it, up to 75 degrees, and flutters less in the wind; it rises again over 3 seconds once the creature has gone, so a walker leaves a short trail of bent grass behind it, and one that stands still keeps the grass down under itself.

- The pressed circle is the creature's physical radius: about 0.35 m for a person, more for a large monster (0.25 to 1.5 m). A blade bends most at the middle and less towards the edge; where circles overlap the strongest press counts, they do not add up.
- Only living creatures on the ground within 40 m of the camera press grass. A body lying in the grass, a creature in the air and one on a floor or a bridge above the grass do not.
- Only grass that sways bends; leaves and twigs lying on the ground do not.
- Nothing to author: no keys or files.

What the lowest settings skip: at the lowest shading quality (the minimal preset) no grass is pressed. The SDK editors press none.

Limits: the 16 places nearest the camera within 32 m are drawn pressed; a walking creature leaves a new place every third of its radius, so with several creatures walking near the camera the parts of their trails farthest from it stand up early. The engine keeps at most 256 places at once.

## Weather keys

In a weather cycle's section (the same sections that hold the sky and the fog):

| Key | Meaning |
| --- | --- |
| `wind_velocity` | The level's wind in m/s. 0 (as in the original games) leaves the engine's breeze |
| `wind_direction` | The way the wind blows, in degrees: 0 towards +z, 90 towards −x, as a heading turns an object |
| `wind_intensity` | Multiplies the level's wind whatever its source: the level's own override, `wind_velocity` or the engine's breeze. 1 when the key is absent; 0 is calm, 32 the most. A weather uses it to make any level windier or calmer without touching its heading |
| `wind_debris` | Multiplies the leaves and the dust the wind carries. Defaults to 1 and ranges from 0 to 4 |
| `wind_gusts` | Scales the level's gust strength |
| `wind_tree_sway` | Scales the back-and-forth motion of trees |
| `wind_leaves` | Scales the amount of leaves independently of dust |
| `wind_dust` | Scales the amount of dust independently of leaves. Set it to 0 to stop new dust in rain |
| `wind_dust_opacity` | Scales the opacity of each dust puff |

The level's wind override takes priority over `wind_velocity` and `wind_direction`. The five effect multipliers above range from 0 to 2, default to 1 and blend between weather sections. Their products with the level settings are capped at 2. `wind_debris` then scales the amounts of both leaves and dust. Edit these values in [Weather Editor](weather-editor.md#wind-and-dust).

## Level files

| File | Holds |
| --- | --- |
| `level.wind_zones` | The level's own wind and the wind boxes. Older files are still read and the next save writes the new form: a Direction box becomes a box of Turn 1 at its speed, an Intensity box one of Turn 0 with its multiplier; the still older Set, Boost and Calm boxes become Turn 1 at their speed, Turn 0 at their amount and Turn 0 at 1 − their amount; a level-wide Set box becomes the level's own wind with the override on. The zones of the old text file become boxes of Turn 0 |
| `level.wind_flow` | The painted flow, square by square. It belongs to the level's grass grid: a level without grass has no flow. A flow painted before speeds existed is read as gain 1, and one saved while the top speed was 3x keeps its speeds; the next save writes the new form |

## Explosions

Every explosive (grenades, rockets, barrels, the helicopter's own explosion) sends a blast wave through the air from where it explodes: a ring that runs outward to its radius, fast at first and slowing, pushing everything outward as it passes, with a weaker pull back towards the centre behind it; inside the ring the air churns and settles over the wave's time. Keys in the explosive's section:

| Key | Meaning | Default |
| --- | --- | --- |
| `wind_radius` | How far the ring runs, m | 1.5 × `blast_r` |
| `wind_strength` | The push of the ring where it starts, m/s; it weakens as the ring runs out and is gone at the radius | 25 |
| `wind_time` | How long the ring takes to reach the radius, s | 0.8 |

`wind_strength = 0` turns the wave off.

## Anomalies

An anomaly moves the air around its centre while it is enabled, and sends a burst out every time it fires. Keys in the anomaly's section:

| Key | Meaning | Default |
| --- | --- | --- |
| `wind_idle_kind` | `swirl` (around it, a third drawn inward), `burst` (outward) or `none` | `swirl` |
| `wind_idle_strength` | The push at the centre while idle, m/s | 3 |
| `wind_idle_radius` | How far it reaches while idle, m | 1.5 × the anomaly's radius |
| `wind_blowout_kind` | `burst` or `swirl` | `burst` |
| `wind_blowout_strength` | The push of a firing, m/s | 15 |
| `wind_blowout_radius` | How far a firing reaches, m | 2 × the anomaly's radius |
| `wind_blowout_time` | How long a firing's burst lasts, s | 0.6 |

The idle wind follows an anomaly that moves, and stops while the anomaly is disabled.

## Helicopters

A flying helicopter pushes the air outward in a ring on the ground under it: nothing straight under it, strongest at half the radius, nothing at the radius. The push weakens with height and is gone above 40 m; a dead helicopter pushes nothing. Keys in the helicopter's section:

| Key | Meaning | Default |
| --- | --- | --- |
| `wind_radius` | The ring's radius on the ground, m | 25 |
| `wind_strength` | The push at its strongest, with the helicopter at the ground, m/s | 14 |

## Lua

| Call | Does |
| --- | --- |
| `level.set_wind_storm(value)` | Sets the storm, 0..1. It stays until set again or the level changes |
| `level.add_wind_burst(position, radius, strength, seconds)` | A burst of air out from `position` (a `vector`), fading out over `seconds` |
| `level.add_wind_swirl(position, radius, strength, seconds)` | The same, but the air circles around `position` |

The shipped `surge_manager.script` raises the storm to 1 over the first 35 seconds of an emission and sets it back to 0 when the emission ends. A mod with its own emission script does the same with two lines: `level.set_wind_storm(math.min(seconds_since_start / 35, 1))` in its update, `level.set_wind_storm(0)` where it ends.

## Seeing the wind

- `r_debug_view wind` colours the frame by the wind at every pixel's place: the hue is the direction, the brightness the speed (full at 12 m/s). Obstacles of the level's shape are dark; past the 256 m square around the camera the colours are dimmer.

## Console

Headings are in degrees, as `wind_direction` takes them: 0 towards +z, 90 towards −x. All act at the camera.

| Command | Does |
| --- | --- |
| `nature_wind_level <heading> <speed> <gusts> [tree sway]` | Turns the level's own wind on: its heading, its speed in m/s, its gusts (0..2) and, when given, its tree sway (0..2). |
| `nature_wind_level off` | Turns the override off: the weather's wind (or the breeze) blows again |
| `nature_wind_flow <radius> <heading> <gain>` | Paints the flow over a disc: that heading at gain 0..32 times the level's speed, at full weight |
| `nature_wind_flow <radius> <heading> <gain> erase` | Erases the paint over the disc |
| `nature_wind_burst <radius> <strength> <seconds> [burst\|swirl\|downwash\|wave]` | A source for its seconds; `wave` is an explosion's blast, `burst` when left out |
| `nature_wind_storm <0..1>` | Sets the storm |
| `nature_wind_debris <leaves> <dust> [dust opacity]` | Sets the level's Leaves and Dust (0..2 each) and, when given, its Dust opacity (0..2). |

## What the lowest settings skip

At the lowest shading quality (the minimal preset), and on a level without grass, the grass and the trees take the level's wind alone: no turning by the level's shape, no flow, no boxes, no gusts and no sources. The storm still applies. Trees there bend their trunks and keep the old small sway: their branches do not turn and their leaves do not shiver. No leaves or dust fly there.

## Limitations

- A box acts on its footprint: the wind has no height, so a box cannot calm the air at the top of a tower and leave it at its foot.
- A tree model whose trunk does not stand on the model's own origin (a leaning trunk, a clump of several trunks) turns its branches about the wrong axis; it still moves in one piece.
- Trees drawn by the SDK editors keep the old small sway.
- Leaves and dust know the ground in squares of 4 m, so on a steep slope they fly a little above or into it; they are stopped by buildings as whole footprints, not by walls, and dust does not know wet ground or water from dry (use `wind_debris` in the weather).
- The game takes the 16 boxes and the 32 sources nearest the camera.
- Far from the camera (past the 256 m square) the grass and the trees take the level's wind through its shape and the painted flow only: no boxes, gusts or sources.

## Post-build checks

Run with `r_fps_limit 30` and a level with grass and trees (a saved game in the open, such as the Zaton field).

1. `nature_wind_level 90 8 1` then watch a tree and the grass for a minute: the wind's heading drifts slowly and the gust patches cross the grass at a steady pace; nothing flickers.
2. Play (or leave the game running) for an hour, then repeat check 1, and also after a weather change: the grass and the trees move exactly as they did at the start. Before this fix both swung harder and faster the longer the game had run, worst while the weather was changing.
3. `nature_wind_level 90 25 1`: trees lean and their crowns rock, but no branch twitches or jitters from frame to frame; a gust leans a tree over smoothly within about half a second. `nature_wind_level 90 25 1 0`: trees only bend, no swing.
4. In the wind debug view (`r_debug_view wind`), the colours (the heading) shift gradually from patch to patch rather than all one hue; with `nature_wind_level off` in a calm weather the field still moves.
5. `nature_wind_level 0 3 1`, then `nature_wind_level 180 15 1`: the grass and the trees settle into the new wind over about a second and a half (easing through a near calm, as the wind reverses), not in one frame.
6. `nature_wind_debris 0 2` with `nature_wind_level 90 4 1`: the dust puffs are round; at `nature_wind_level 90 20 1` they are long thin streaks lying along the wind and bending with it. Looked at straight downwind they stay round.
7. Throw an F1 into grass: the ring still runs out sharp (the grass does not lag it); the trees in its path lean after it with their half-second lag.
8. The minimal preset: grass and trees sway with the level's wind alone, as before, and the wind still changes without steps.
