# First-Person Legs
> [!IMPORTANT]
> **Status**: Supported <br>
> **Minimum Version**: 1.1

## Config Setup

A first-person legs system has been implemented. To display legs, you need to add the following to the hand HUD section (`actor_hud_*`):

```ini
[actor_hud_01]
legs_visual = actor\stalker_legs\trenchcoat_outfit ; Visual of legs for this hand combination
legs_shift_delta = -0.67                           ; Legs offset relative to actor direction (optional, default value -0.55)
```

## Model Setup

For this system to work correctly, a special model is required that represents the character model without a head and hands, with the body attached to the `bip01_pelvis` bone

![image](https://github.com/user-attachments/assets/c8a52ae3-2f27-47bd-923e-43ae03e14283)

Animations for legs are required. The current implementation requires the same skeleton for the legs model and the character model.

## Legs in a Car

In a car, the same legs (`legs_visual`) can be shown in first person on any seat instead of the regular player model. The mode is set by `driver_first_person_legs` in the vehicle section in `vehicles.ltx`: `auto` (default; only when the OGF exists), `on` (enable when `legs_visual` is set, loading errors are logged) or `none` (always disabled). The HUD section is looked up from the outfit HUD section, the current hands section and `actor_hud`. Third person keeps the regular actor model; `legs_shift_delta` does not apply in a car.
