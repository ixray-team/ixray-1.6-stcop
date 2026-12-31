# Weather Editor

The **Weather Editor** edits the active level's weather descriptors. The same descriptor controls are embedded in every parallel viewer under **Lighting → Weather Editor settings**, with session-local state.

## Time and presets

- **Weather cycle** selects an installed 24-hour weather cycle. A cycle name alone does not guarantee rain.
- **Current section** jumps to a descriptor within that cycle. Rain starts only where the interpolated `rain_density` is above zero; roofs and other shelters can suppress visible drops.
- **Time factor** controls environment time progression. **Game time → Apply** sets the ordinary game clock, while **Sync** copies the current clock into the editable fields.
- Viewer Lighting displays the current time and effective mixed rain density. Viewer rain uses the same drop simulation and scene rendering as the ordinary game, pumped by the owning session on the primary thread.

## Descriptor settings

- **Atmosphere**: ambient set and color, clouds texture/color, far plane, fog distance/density/color, hemisphere color, sky color/rotation/texture.
- **Rain**: type, density, color, angle, drop length/width, minimum/maximum speed, and angle rotation.
- **Sun and thunderbolt**: flare set, sun color and direction where supported, shaft intensity, thunderbolt collection/duration/period.
- **Wind and water**: water intensity, wind velocity/direction, and tree amplitude.

Texture selectors enumerate installed DDS files through the virtual file system, including packed archives and loose game data. The filter and selected path apply only when **OK** is pressed; **Cancel** leaves the previous value unchanged.

## Saving and scope

- In the ordinary Weather Editor, edits mark the cycle as modified. **Save** writes the modified cycles to their weather configuration under `$game_weathers$`; **Reset** reloads weather configuration and discards those edits.
- Viewer descriptor edits affect only that viewer session. They do not save over installed weather files and do not alter the primary game's weather.
- The simple viewer lighting override remains a separate render-only option. It is restored after the viewer pass and is not a substitute for editing the weather descriptor.

## Post-build checks

1. Open the ordinary Weather Editor in a running game and change a descriptor without affecting a parallel viewer.
2. In a viewer, select a cycle and then a section with nonzero rain density; confirm visible rain and the reported effective density. Check a zero-density section as a control.
3. Change fog, sky, sun, and wind values and confirm only the intended session changes.
4. Open texture selectors from both the ordinary editor and a viewer; verify packed/loose files, filter, OK, and Cancel.
5. Confirm ordinary game weather still advances and renders correctly after closing the viewer.
