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

Car trample marks follow the real ground contact of the wheels: the contact points define one oriented rectangle under the car, refreshed while the car moves or turns and once per second while it stands. An airborne car leaves no marks, and a car on a slope does not press grass beside its contact footprint. A car with an inactive physics shell uses its visual footprint only when a downward probe finds ground close below. The pressed depth follows the car speed: below about 100 km/h the visible press blends in over time, and at 100 km/h or faster the grass under the contact footprint is pressed immediately. The actor and other dynamic objects still use round marks. The effect requires R4 and enabled trample; pressed grass recovers according to the Trample cool time and press speed settings.

## Post-build checks

Use Debug first, then repeat in RelWithDebInfo:

1. Load an R4 level with detail vegetation.
2. Open the editor, release mouse capture with Alt, and check the cursor and preview over solid ground. Passable surfaces and actor obstacles should not intercept picking.
3. Paint and wipe a small area in Scale and Mix; confirm that the visible change follows the selected surface.
4. Open **Mix → Replace with** and scroll through the list. Confirm that thumbnails remain visible while the menu is open.
5. Save masks, reload the level, and confirm that the painted area persists while untouched vegetation stays unchanged.
6. Enable Trample, drive a car through tall grass, and confirm that the pressed area follows the wheel contact footprint under the car rather than a circle or a patch beside it. Drive down a slope: grass beside the car should stay upright. Jump the car: while it is airborne, no new grass should be pressed under it. Drive slowly and fast: at about 100 km/h the grass under the car should be pressed immediately, at walking speed it should bend in gradually. Leave the car and confirm the grass recovers after the cool time.
