# Object placement

The optional single-player example places two props from Call of Pripyat in the current level. It demonstrates an in-world model preview, a small ImGui picker and the transition between a menu and gameplay controls. Installing the engine alone does not add any items, menus or shortcuts to a game.

## Try it

1. Use the R4 renderer, matching game data and an original Call of Pripyat installation. Copy the contents of [the example](../../examples/placement/) into `ixr_addons/placement/`. Restart the game and start a new single-player session.
2. After loading, enter `sample_panel` in the console and close the console. Click the picture of a stool or bucket, or the **Place** button below it. The picker takes mouse input while it is open. Close it with Escape or the window close button. The developer toolbar can stay hidden.
3. Alternatively, enter `sample_place stool` or `sample_place bucket`. Aim at a nearby surface. When the target is too far away the preview looks for a surface below a point in front of the player. A red preview means there is no placement point within range.
4. Turn the mouse wheel to rotate. Press the game's **Use** key to place one prop or the **Quit** key to cancel. Once placed, the object belongs to the current game. Use a disposable save for testing.

## Customize the example

In `configs/mod_system_placement_sample.ltx`, set `range` in metres and `rotation_step` in degrees under `[sample_placement]`. Keep both positive. The two object sections supply mesh paths and fixed bones. They opt in to editing and static contact with the player. Restart after changing the file. The example uses original game assets by path. It ships no models or textures.

## Controls available to add-ons

The example shows model cards. Their pictures come from the same meshes as the in-world previews and the textures in the active game data. Pictures appear as cards become visible. Hover over a slider, its caption or a switch to see any explanation supplied by the add-on. An add-on can provide a second action such as adding the item to the inventory. It can also offer searchable lists, tabs, key assignment with reset, switches, numbers and daily times.

An add-on can show a hint when you aim at a prop or highlight a sector on a circular menu. The add-on chooses the keys, hold time, selection rules, actions and safety checks. During placement, an optional shortcut panel in the top right shows the item, mode, current bindings, settings and placement status. The panel and hints leave mouse and keyboard input with the game. A scripted control window for relative movement can omit the cursor while keeping the camera still. Other dialogs request their usual pointer by default. A scripted lamp can switch shadows and volumetric light independently of power. The effect depends on the renderer and lamp type.

A separate panel can run in the main menu. An add-on may present a library of named layouts, open the system file picker or save a selected layout. Keep the requested file extension when saving. The Windows build needs its matching SDL3 library with file dialogs enabled. A dialog error occurs before the game reads or writes a file. The add-on defines the format, handles conflicts and decides when to change the game world. It can also point the PDA map at a saved position during play. The stock example does not register shortcuts or install a layout library.

## Limits

The ImGui picker needs a Windows build with `DEBUG_DRAW`. Use the direct commands when the picker is unavailable. Preview drawing targets R4 in the main game. There is no multiplayer or parallel viewer workflow. World previews show the mesh at rest with a tint. Cards use a fixed viewing angle and sample DXT1, DXT3 or DXT5 textures. Other materials can appear flat. The picker caches up to 384 distinct previews per panel lifetime. File exchange accepts text up to 256 KiB. Animated materials, moving bones and advanced collision checks are outside the example. A valid range alone does not guarantee room to place the object.

## Post-build checks

- With the example disabled, verify normal controls, console, inventory and the developer toolbar.
- With it enabled, try both direct commands, then the picker with the developer toolbar hidden. Check mouse capture, both ways to close the panel and repeated reopening.
- Aim near, far and at the sky. Check rotation, confirmation, cancellation, and restored weapon and movement input. Confirm that cancelling leaves no world object.
- Save and reload a placed object. Walk against it and check that it stays put. Switch levels with a preview open. Check that the old preview and mouse capture are gone.
- Verify that a missing mesh or unavailable renderer leaves the player in control. Check a build without the picker separately.
- Check both stock card pictures against their world previews. With a shortcut panel enabled, switch modes, rotate the preview and verify its status. Check that the panel closes on placement and cancellation. Open inventory afterwards and check the pointer. With an add-on using hints or a circular menu, confirm that a tap, hold, release and cancellation each produce the intended action. Verify ordinary input after looking away.
- For an add-on with file exchange, launch both system dialogs from the installed build. Check opening a real file, saving a copy, cancelling, invalid data and returning to play. Verify that browsing in the main menu cannot place or remove objects in a level. Check the PDA for a saved position on each supported map.
- For an add-on with lamp controls, test power and shadow changes separately. Check that the setting on one light leaves other lights alone.
