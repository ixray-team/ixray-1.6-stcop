# Soft bodies (prototype)

XPBD soft bodies on a tetrahedral mesh, simulated next to ODE. ODE backend only. A body takes its shape from a model with tetrahedra. Without such a model the object stays invisible and has no physics, and the log has a message about it.

## Objects

An object is a section with `class = SOFTBODY` and a `visual` in the format below. The game data has no such sections. The test bag of chips is a separate add-on, `ixray-softbody-chips`: put it into `ixr_addons` and enter `g_spawn soft_body_chips`.

| Parameter | Meaning | Default |
| --- | --- | --- |
| `soft_density` | kg/m^3 | 300 |
| `soft_compliance` | softness, m/N: `0.00001` is firm, `0.001` is jelly | 0.0001 |
| `soft_volume_compliance` | how easily the body is squeezed, 0 keeps the volume | 0 |
| `soft_damping` | loss of speed, 1/s | 0.5 |
| `soft_friction` | friction | 0.6 |
| `soft_radius` | distance to the ground and objects, m | 0.04 |
| `soft_skin` | distance to other soft bodies, m, the two values are added | 0.005 |

The object is saved with the game, but its shape and current place are not: after a load, or a return from offline, the body appears whole at the original spawn point.

## Model format

An OGF model of type 21, one mesh, no bones and no children:

| Chunk | Contents |
| --- | --- |
| 1 | usual header |
| 2 | texture and shader, as in other models (`models\model`) |
| 3 | `u32` format (0), `u32` count, then per vertex position, normal, tangent, binormal (3 floats each) and 2 texture coordinates |
| 4 | `u32` count and `u16` indices |
| 29 | `u32` count and positions of the tetrahedra vertices, `u32` count and four `u32` indices per tetrahedron |

The visible vertices do not have to match the tetrahedra: the game binds each one to the tetrahedron that holds it, or to the closest face. Keep the tetrahedra inside of the surface by the value of `soft_radius` and `soft_skin`, then the visible surface touches the ground and the neighbours. Flat tetrahedra and vertices outside of any tetrahedron are not allowed, the game stops with an error.

The Level Editor, Actor Editor and Blender add-on do not export this type. The model of the chips bag comes from scripts.

## How it works

- The renderer averages the deformation of the tetrahedra in their vertices and bends the visible mesh after it, normals included. It is done on the CPU once per moved pose. Sleeping and culled bodies cost nothing.
- The drawn pose is interpolated between physics steps, like other physical objects.
- `SoftBodySolver` holds the mesh, edge length and tetrahedron volume constraints and contacts. It does not depend on ODE.
- `ODE/SoftBody.cpp` runs one solver step from `PhTune`, before ODE integrates the bodies. It collects level triangles and nearby bodies, then writes the changed velocities back. Body gravity is predicted for the step and subtracted before the write.
- Positions are stored relative to a moving origin because float world coordinates are too coarse for substep velocities.
- Bodies close to each other form a group that is solved together, substep by substep, and falls asleep and wakes as a whole. Bodies spawned inside each other are pushed apart along the shortest axis.
- Separate groups are solved in parallel on worker threads. Groups that push the same object go one after another. Inside a group only the search for contacts between bodies is parallel, so one big heap gains less from extra cores than several small ones. Queries to ODE and to the level stay on the physics thread.
- Edges and tetrahedra are sorted on creation into batches of four without common vertices and solved with SIMD. Contacts are searched and rejected four at a time too.

## Limitations

- Only surface vertices collide. Objects smaller than a mesh cell can sink between them.
- No self-collision.
- Bodies keep a gap to each other (`soft_skin`) and to the ground and objects (`soft_radius`). A model has to hide it, see the model format.
- The speed of every vertex is limited by `soft_radius`, so a crushed body cannot explode: the bag does not fly faster than about 7 m/s.
- Bullets do not hit soft bodies. Wallmarks are not drawn on them.
- Motion vectors use one average motion per body, so fast local bending can blur slightly with temporal upscaling.
- Soft bodies collide with each other by vertices against faces. Two edges that cross without a vertex nearby are not detected until a vertex gets inside.
- Tall or shifted stacks of soft bodies sag and topple.
- Characters push a soft body but cannot stand on it.
- A sleeping object is treated as static and stays in the air if the soft body moves away from under it.
- An awake soft body costs time every physics step (100 per second). It falls asleep after half a second of calm and wakes when something moves within 20 cm of it. A character standing still next to it does not keep it awake. Very soft bodies take longer to calm down. Destroying a level surface under a sleeping body does not wake it.
- Object contact callbacks, hit damage, sounds and material friction are not used.

## Checks after a build

The checks need the `ixray-softbody-chips` add-on.

1. `g_spawn soft_body_chips`: the bag is textured, has a shadow, settles on the ground without a visible gap, without sinking or trembling.
2. Drop a box on it: the bag flattens, the box comes to rest and does not sink into the ground.
3. Walk into it: the bag is pushed away and the actor is not thrown.
4. Spawn bags far from the level origin: no extra jitter.
5. Spawn two bags at one point: they separate, none stays inside the other.
6. Drop several bags in one place and push them: they slide off each other, bend and calm down. With a dozen bags (`g_spawn soft_body_chips 12`) the frame rate drops for a few seconds at most and recovers once the heap is asleep, even with the actor standing next to it.
7. Load a save and quit to the menu with bags spawned: no crash. After the load the bag is back at its spawn point.
8. Spawn two heaps of bags a few meters apart, then put one box so that it rests on two separate bags: nothing trembles or flies off, and the box lies still.
9. Start the game without the add-on: no errors about `soft_body_chips` in the log.
