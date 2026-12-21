# Calling Script Functions in LTX Logic

> [!IMPORTANT]
> **Status**: Supported <br>
> **Minimum Version**: 1.4

LTX logic can call condition and effect functions from any Lua namespace by specifying their names in the `namespace.function` format. These functions do not need to be registered in `xr_conditions.script` or `xr_effects.script`.

For example, functions defined in `my_logic.script` use the `my_logic` namespace.

## Condition Function

Call `my_logic.check_condition` to check whether to switch to another logic section:

```ini
[walker@start]
on_info = {=my_logic.check_condition()} walker@next
```

## Effect Function

Call `my_logic.apply_effect` when switching to another logic section:

```ini
[walker@start]
on_info = {+some_info} walker@next %=my_logic.apply_effect()%
```
