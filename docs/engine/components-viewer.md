# Components Viewer

Debug window that lists the gameplay components attached to objects in the running game: anomaly behaviours, weapon scope and ammo parts, HUD lights, particle players, burning, damage and similar optional features.

## Opening

**Game → Editors → Components Viewer** (debug builds with in-game editors). `Alt` toggles mouse capture.

## What it shows

- One collapsible section per component type, titled with the type name and the number of objects that currently have it.
- Inside a section, every object holding that component: its address and the component's values (zoom factors, brightness, positions and so on). Vectors and colors are shown on one line; grouped parameters (for example the breaking parameters of torches and lasers) are an expandable sub-node. Types that expose no values show only the owner address.
- Only objects that currently have at least one component appear. A component disappears from the list as soon as it is removed or its object is destroyed.

## Data sources

The window reads live game state only; it has no ltx settings of its own. Component values come from the object's own configuration (weapon, scope, anomaly sections) as loaded by the game.

## Limitations

- Read-only: values cannot be edited from the window.
- Objects are identified by address, not by name or section.
- With many objects the list can be long; collapse the sections you do not need.

## Post-build checks

1. Start a level, open the window: anomaly and particle components are listed with non-zero counts.
2. Equip a scoped weapon and change zoom: the scope zoom values update live.
3. Leave the area of an anomaly so it goes offline or is destroyed: its components disappear without errors.
4. Load a save and change level: the window keeps working and shows no stale entries.
