# Footprints

Actors, NPCs and monsters leave prints of their feet on the ground. The prints are wallmarks, so they lie on the static collision geometry and need no changes in a level. The feature is off until `system.ltx` (or a `mod_system_*.ltx`) has the section `[footprints]`.

A print is placed at the moment of a step, the same moment when the step sound plays (`step_params` of the creature). It is placed under the foot bone (`foot_bones`) and turned along the foot.

## Creatures

```ini
[footprints]
distance = 60                          ; metres from the camera to the creature, 40 by default
stalker_step_manager = footprint_boot  ; step_params section = list of mark sections
m_dog_step_params = footprint_paw
```

The key is the `step_params` section of the creature, so all creatures with the same steps are covered by one line. A line `footprints = <mark sections>` in the section of a creature overrides it, an empty value switches the prints off.

## Marks

```ini
[footprint_boot]
materials = materials\snow             ; ground materials, exact names from gamemtl.xr
shader = effects\footprint             ; effects\wallmark by default
left = win\boot1_l, win\boot2_l        ; textures, a random one is taken for every step
right = win\boot1_r, win\boot2_r
size = 0.2, 0.4                        ; width and length, metres
offset = 0.005, 0.07                   ; outwards and forward from the foot bone, metres
reach = 0.9                            ; how far below the bone the ground may be, a step may come while the foot is still up
stride = 0.75                          ; metres between prints, see below; 0 by default
life_time = 300                        ; seconds, 120 by default
```

- The top of a texture is the toes.
- `stride` places the prints by the distance passed instead of the step events, left and right in turn. The `offset` is then counted from the middle of the body, so its first number is half of the distance between the feet. Use it for the actor, whose animation is not seen and steps too rarely for the speed.
- If a creature has several mark sections, the first one that accepts the material of the ground is used: list different prints for snow and mud this way.
- The time runs ten times slower while a print is in view, as for other wallmarks. `r__wallmark_ttl` does not affect the prints.
- The shader gets the age of a print in the alpha of the vertex colour: 0 is new, 1 is about to disappear.

## Limits

- Not more than 1024 prints of one texture, the oldest one disappears first.
- No prints on slopes steeper than 60 degrees and on surfaces that suppress wallmarks.
- Prints are not saved with the game.
- `EnableActorStepWallmarks` in `engine_external.ltx` is an older separate feature for the actor only. Do not enable both for one material.

## Checks after a build

1. Walk, sprint and crouch in the first person: left and right prints alternate and point along the way.
2. An NPC and a four-legged monster leave prints of their own kind, the hind feet too.
3. No prints on a material that is not in the list, in a jump and on walls.
4. Without `[footprints]` nothing changes.
