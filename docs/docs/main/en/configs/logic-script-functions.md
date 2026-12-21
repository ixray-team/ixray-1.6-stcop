# Calling Lua functions in LTX logic

> [!IMPORTANT]
> **Status**: Supported<br>
> **Minimum version**: 1.4

## Overview

In Call of Pripyat and Clear Sky, LTX logic can call conditions and effects from other Lua scripts. Join the script name without its extension and the function name with a dot. For example, use `my_logic.check_condition()` for `scripts/my_logic.script`. You can skip registration in `xr_conditions.script` and `xr_effects.script`.

Without a prefix, the scripts look up conditions in `xr_conditions` and effects in `xr_effects`. The scripts bundled with Shadow of Chernobyl and CoC support only this lookup.

## Syntax

Define both functions in `my_logic.script`. Make them accessible outside the file.

```lua
function check_condition(actor, npc)
    return actor:has_info("some_info")
end

function apply_effect(actor, npc)
    actor:give_info_portion("walker_started")
end
```

### Condition

```ini
[walker@start]
on_info = {=my_logic.check_condition()} walker@next
```

The switch to `walker@next` occurs when the function returns `true`. In this example, the actor must have the `some_info` info portion.

### Effect

```ini
[walker@start]
on_info = {+some_info} walker@next %=my_logic.apply_effect()%
```

In this variant, LTX checks the condition. The function gives the actor the `walker_started` info portion during the switch.

## See also

- [Configuring LTX and DLTX](ltx-examples.md)
