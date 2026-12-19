# ODE contacts on triangulated surfaces

`ph_collision_fixes 1` is the default for cylinder, sphere and box contacts with level triangles. A saved `ph_collision_fixes 0` in `user.ltx` overrides this default and restores legacy behavior. The command participates in normal console configuration saves. It takes effect on the next collision query without reloading the level. Sleeping bodies need to move before they generate new contacts. Box3D does not register this command.

The collider checks shared edges within the primitive's bounding sphere using the current triangle query. A closed neighborhood with matching winding, transform, model, plane and solid material supplies a single set of plane contacts. At a vertex this requires checking the whole local fan. An open edge, a sharp change in slope, a material boundary or missing neighbors keeps individual triangle tests. The search stops at 64 faces or 4096 candidate inspections per primitive. Dense meshes and unwelded seams can therefore still exhibit edge contacts.

On a single triangle a sphere uses the projected center inside the face and the closest point among all three finite edges outside it. A used edge or vertex suppresses only that feature on the same material and instance. For a box with a triangle-plane contact, the collider clips the incident faces against the triangle, then keeps up to four distinct support points with individual depths. A ledge can support a box even when none of the original corners is over it.

When a sharp mesh edge runs almost parallel to a box face (the edge contact normal is within about one degree of the face normal), the collider clips the finite edge to that face's footprint. Each end still touching the face contributes its own depth. A lifted end supplies no support. A neighboring triangle sharing the reversed edge on the same material and instance cannot submit that edge a second time. Oblique edge impacts keep their single contact.

The same switch resets per-query feature flags and corrects cylinder endpoint, cap and rim calculations on the individual triangle path. It does not change suspension settings, friction coefficients, dynamic body pairs or the solver step.

## Sliding friction

`ph_friction_fixes 1` is the independent ODE default for ordinary contacts with the level and between bodies. Above 0.05 m/s of relative sliding speed, the first friction axis follows the motion at the contact point, including rotation. Motion into the surface does not count. At or below the threshold ODE keeps its default axes to avoid reacting to jitter. Wheel directions, custom surface directions and material coefficients are preserved.

Use `ph_friction_fixes 0` for the original behavior. The setting is saved in `user.ltx` and applies to newly generated contacts. The solver still limits friction separately on each axis, so the force needed to start moving a stationary box can still depend on direction.

With `IXRAY_UNIT_TEST`, run `level_selftest physics_friction_direction` to check the direction calculation and wheel override. On a flat part of ai_test, compare pushing the same box at 0, 22.5 and 45 degrees at 50 and 100 Hz. Rotate the box with the push and aim at the center of the face. Compare lateral drift and stopping distance at equal initial speed separately from the first push.

## Verification

- With `IXRAY_UNIT_TEST` enabled, run `level_selftest physics_flat_contacts` once the device is ready. Require a logged pass for that named test and one test executed. It uses a local copy of two ai_test triangles, tests both orders and checks that open edges, different materials, different transforms and a slope break do not merge. Single-triangle cases cover the nearest edge and vertex in all cyclic orders, a face hit, feature flags, a 20 cm cube overhanging a ledge by 18 cm, a narrow support, a tilted cube and complete loss of support.
- With Car Pack Extra mounted, cross the ai_test seam at X 812, ground Y -5.4, Z 374.2 in both directions along Z. Compare identical runs with the switch off and on at 50 and 100 Hz. Include straight rolling, braking and lateral sliding. Look for unexplained vertical velocity changes and loss of support.
- The same self-test checks both triangle orders on the ai_test ridge (triangles 53544 and 55592) with two supporting ends and with either end lifted. In game, load the `box` save at 50 Hz and 18 iterations, observe the wooden boxes near X 764.28, Y -10.32, Z 552.13, then nudge them across the ridge. Check for persistent rocking and verify they still tip when the center of mass moves beyond the support. Reload after changing the switch to compare from the same starting state.
- Check box resting stability, rolling spheres, walking and jumping on stairs, real curbs, ramps, ledges and transitions between surface materials. Restore the original frequency and switch setting after comparing.
