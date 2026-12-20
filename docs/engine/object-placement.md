# Object placement

The optional single-player example places two props from Call of Pripyat in the current level. It demonstrates an in-world model preview, a small ImGui picker and the transition between a menu and gameplay controls. Installing the engine alone does not add any items, menus or shortcuts to a game.

## Try it

1. Use the R4 renderer, matching game data and an original Call of Pripyat installation. Copy the contents of [the example](../../examples/placement/) into `ixr_addons/placement/`. Restart the game and start a new single-player session.
2. After loading, enter `sample_panel` in the console and close the console. Choose a stool or bucket. The picker takes mouse input while it is open. Close it with Escape or the window close button. The developer toolbar can stay hidden.
3. Alternatively, enter `sample_place stool` or `sample_place bucket`. Aim at a nearby surface. When the target is too far away the preview looks for a surface below a point in front of the player. A red preview means there is no placement point within range.
4. Turn the mouse wheel to rotate. Press the game's **Use** key to place one prop or the **Quit** key to cancel. Once placed, the object belongs to the current game. Use a disposable save for testing.

## Customize the example

In `configs/mod_system_placement_sample.ltx`, set `range` in metres and `rotation_step` in degrees under `[sample_placement]`. Keep both positive. The two object sections supply mesh paths and fixed bones. They opt in to editing and static contact with the player. Restart after changing the file. The example uses original game assets by path. It ships no models or textures.

The picker supports tabs, searchable item lists, command buttons, key assignment with reset, switches, numbers and daily times. Each add-on supplies its own controls, captions, conflict checks and persistence. The two-prop example uses only buttons.

## Limits

The ImGui picker needs a Windows build with `DEBUG_DRAW`. Use the direct commands when the picker is unavailable. Preview drawing targets R4 in the main game. There is no multiplayer or parallel viewer workflow. Previews show the mesh at rest with a tint. Animated materials, moving bones and advanced collision checks are outside the example. A valid range alone does not guarantee room to place the object.

## Post-build checks

- With the example disabled, verify normal controls, console, inventory and the developer toolbar.
- With it enabled, try both direct commands, then the picker with the developer toolbar hidden. Check mouse capture, both ways to close the panel and repeated reopening.
- Aim near, far and at the sky. Check rotation, confirmation, cancellation, and restored weapon and movement input. Confirm that cancelling leaves no world object.
- Save and reload a placed object. Walk against it and check that it stays put. Switch levels with a preview open. Check that the old preview and mouse capture are gone.
- Verify that a missing mesh or unavailable renderer leaves the player in control. Check a build without the picker separately.
