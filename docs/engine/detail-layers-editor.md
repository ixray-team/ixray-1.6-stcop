# Detail Layers Editor

Open **Game → Editors → Detail Layers Editor** on a loaded level with R4 and `DEBUG_DRAW` (Debug or RelWithDebInfo). Alt toggles mouse capture.

## Controls

- **Scale** paints grass scale; **Mix** chooses cluster assets to replace grass.
- Left mouse paints on the surface under the cursor. Positive **Press intensity** builds up the mask, negative intensity reduces it; the default is zero. Right mouse wipes the mask under the brush.
- **Use pattern**, seed, frequency, threshold and sharpness control the noise pattern. Preview, minimap and cursor options show the affected area.
- **Generic** adjusts global detail generation, **Trample** adjusts vegetation bending, and **Wind** adjusts vegetation wind. With trample enabled, cars press vegetation only through their wheel contact patches: the contact points define one oriented footprint under the car, and an airborne car leaves no marks.
- **Save masks** writes the current painted masks. **Clear masks** clears them and requests a cache rebuild. **Rebuild cache** refreshes the detail cache; **Clear trail** removes the visual brush trail.

## Data and limitations

The editor overlays the loaded level's baked detail data. Painted masks are saved under `$level$/detail_layers/` as `user_mask_detail_fmb_noise.bin` and `user_mask_detail_perlin_scale.bin`, and loaded with the level. Untouched areas keep their baked or generated values. The mask save action saves painted masks; global detail, wind and trample settings are separate console settings.

Painting requires loaded detail data. Surface picking uses static level geometry and skips passable materials and actor obstacles; dynamic objects do not participate. Entering **Mix** enables cluster replacement and refreshes the cache. This tool edits detail vegetation, rather than the level mesh or terrain heightmap.

Car trample marks follow the real ground contact of the wheels: the contact points define one oriented rectangle under the car, refreshed while the car moves or turns and once per second while it stands. The rectangle is centred on the contact span rather than on the average contact, so an uneven set of wheels (a six-wheel car, or one wheel lifted off the ground) still produces a rectangle that covers them evenly, and it reaches 0.5 m past the contact span at the front and at the rear and 0.1 m on each side. An airborne car leaves no marks, and a car on a slope does not press grass beside its contact footprint. A car that loses wheel contact for a moment, or whose physics shell is switched off while it stands, keeps this contact footprint, so resting the body on the ground or stopping the engine does not make the pressed shape jump. A car that was moved while its physics was off, or one with no contact history, gets one rectangle built from the wheel bones in the current pose, with the same margins, so it presses the trail under its wheels instead of the full width of the body; only a car without usable wheel bones uses its whole-body bounds, also extended by 0.5 m at each end and 0.1 m on each side, and only when a downward probe finds ground close below. The pressed depth follows the car speed: below about 50 km/h the visible press blends in over time, and at 50 km/h or faster the grass under the contact footprint is pressed immediately. Cars fold the grass at a constant rate taken from **Press speed**, so a standing car lowers it fully in about 1.25 s at the default 0.8, and the bend stays even instead of slowing down near full depth. The last mark on a plant decides its rate: a round mark from the actor or an object switches it back to the gradual blend. The actor and other dynamic objects still use round marks. The effect requires R4 and enabled trample; pressed grass recovers according to the Trample cool time and press speed settings.

## Post-build checks

Use Debug first, then repeat in RelWithDebInfo:

1. Load an R4 level with detail vegetation.
2. Open the editor, release mouse capture with Alt, and check the cursor and preview over solid ground. Passable surfaces and actor obstacles should not intercept picking.
3. Paint and wipe a small area in Scale and Mix; confirm that the visible change follows the selected surface.
4. Open **Mix → Replace with** and scroll through the list. Confirm that thumbnails remain visible while the menu is open.
5. Save masks, reload the level, and confirm that the painted area persists while untouched vegetation stays unchanged.
6. Enable Trample, drive a car through tall grass, and confirm that the pressed area follows the wheel contact footprint under the car rather than a circle or a patch beside it. Drive down a slope: grass beside the car should stay upright. Jump the car: while it is airborne, no new grass should be pressed under it. Drive a car with an uneven wheel layout (six wheels, or lift one wheel on a bump) and confirm the trail stays centred under the car and reaches 0.5 m past the wheels at the front and the rear and 0.1 m on each side. Stop the engine while the car stands in the grass: the pressed rectangle should keep the wheel-shaped footprint instead of jumping to the full body size. Load a save with the car already parked in the grass, or move a car with its physics off: the rectangle should be rebuilt from the wheels and stay narrower than the body, including cars with a turret or wide mirrors. Drive slowly and fast: at about 50 km/h the grass under the car should be pressed immediately, at walking speed it should bend in gradually, and the bend should advance at a steady rate rather than slowing near the end. Step out of the car, walk over the same patch, and confirm the actor's round mark bends the grass the gradual way again. Leave the car and confirm the grass recovers after the cool time.
