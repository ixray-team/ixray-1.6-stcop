# IXR Framework (LUA Framework)
> [!IMPORTANT]
> **Status**: Supported<br>
> **Minimum version**: 1.4.0

## IXR SIGNALS Module
A system for centralized real-time game event broadcasting, greatly simplifying gameplay feature development by structuring chaos into a compact, elegant solution.
* Overridable interceptor options for the addon system
* Controls event connections via allowed interceptors list
* Supports real-time editing of interceptors
* Subscribe to events
* Broadcast events
* Unsubscribe from events
* Supports closures as functors for subscriptions
* Easily implement your own events for your project
* Synergizes with the autoloader module, allowing wireless event connections for scripts (just put the script file in the game folder)

External overridable settings are stored in __ixr_override_signals_intercepts.script, compatible with the addon system for overriding event interceptors:
```lua
--// Example event interceptor configuration for __ixr_override_signals_intercepts.script
function configure(_ref_ixr_signals)
  --// Example event interceptor registration
  _ref_ixr_signals.add_intercept("on_item_take", {"item_game_object", "is_actor_exists_bool"}) -- actor
  ...
end

--// Method signature for registering an interceptor: _ref_ixr_signals.add_intercept
args:
  event_name (string)(required) - event name
  args_table (table)(required) - argument list (used as documentation)
retval: (void)
```

Events without a registered interceptor by name will be ignored. This is intentional so interceptors can be used to disable unwanted event processing.

When an event is triggered by name via SendScriptCallback, it is broadcast to all subscribers who registered a callback with RegisterScriptCallback.

```lua
--// Add a callback interceptor
AddIntercept(name, args_map)
args:
  name (string)(required) - callback name to intercept.
  args_map (table)(required) - argument mapping table.
retval: (bool) - success.

--// Remove a callback interceptor
RemoveIntercept(name)
args:
  name (string)(required) - callback name.
retval: (bool) - success.

--// Register a script callback
RegisterScriptCallback(name, func_or_userdata)
args:
  name (string)(required) - callback name.
  func_or_userdata (function|userdata)(required) - function or object to call.
retval: (bool) - success.

--// Unregister a script callback
UnregisterScriptCallback(name, func_or_userdata)
args:
  name (string)(required) - callback name.
  func_or_userdata (function|userdata)(required) - function or object to remove.
retval: (bool) - success.

--// Call a script callback
SendScriptCallback(name, ...)
args:
  name (string)(required) - callback name.
  ... (variadic list) - arguments to pass to the callback.
retval: (mixed) - result of the callback execution.
```

### Examples:
```lua
--// Add a callback interceptor
AddIntercept("my-event-name", {"game_object"})

--// Remove a callback interceptor
RemoveIntercept("my-event-name")

--// Register a script callback
RegisterScriptCallback("my-event-name", test_event)

--// Unregister a script callback
UnregisterScriptCallback("my-event-name", test_event)

--// Call a script callback with arbitrary arguments
SendScriptCallback("my-event-name", ...)

--// Example implementation with autoloader
function on_game_start()
  --// subscribe to event and set closure function (method 1: inline)
  RegisterScriptCallback("my-event-name",
    function (obj)
      ...
    end
   )

  --// subscribe to event and set closure function (method 2: by reference)
  RegisterScriptCallback("my-event-name", this.test_event)
end

function test_event(obj)
  --// will be called when SendScriptCallback("my-event-name", ...) is triggered
end
```

List of events with arguments:
```ini
("level_input_on_key_press",        {})
("on_key_press",                    {"dik_key_number"})
("on_key_release",                  {"dik_key_number"})
("on_key_hold",                     {"dik_key_number"})
("on_mouse_move",                   {"dx_number", "dy_number"})
```

### Deferring an automatic NPC conversation

In CoP, CS, SoC and CoC, `xr_meet` sends `npc_before_auto_dialog` when
attempting an automatic conversation in `self` mode. Set `interaction.allow`
to `false` to defer the conversation. The return value is ignored. The scheme
can retry on a later update. Manual conversations remain available.

```lua
RegisterScriptCallback("npc_before_auto_dialog", function(npc, interaction)
    if db.actor and db.actor:has_info("demo_cutscene") then
        interaction.allow = false
    end
end)
```

Leave the table unchanged when you have no objection. Another subscriber
may already have blocked the conversation.

### Emission profiles in CoP

All four data sets register these signal names. The CoP implementation of
`CSurgeManager` emits them. Subscribe before manager initialization.

```lua
RegisterScriptCallback("on_configure_surge", function(profile)
    profile.levels.demo_lab = {disabled = true}
    profile.levels.demo_valley = {initial_respawn = true}
end)
```

`initial_respawn` sets the initial respawn flag. Per-level entries can also set
`first_sound`, `second_sound` and `after_sound`. The profile fields
`first_surge_min`, `first_surge_max`, `warning_time`, `shock_time`,
`lethal_time` and `duration` use seconds. Keep phases in chronological order.
`on_surge_completed` carries no arguments.
