# Condlist

Condlists of the logic (`on_info = {+info =func(a:b)} section %+info =effect%, ...`) are parsed and evaluated by the engine. The conditions and the effects stay Lua functions: `xr_conditions`, `xr_effects` or `namespace.function`. A mod adds or replaces them in Lua as before; the engine looks a function up on every call, so a replacement made at any time is used.

## Lua API

| Call | Result |
| --- | --- |
| `xr_logic.parse_condlist(npc, section, field, src)` | Table of the usual format: `{ {section=, infop_check={...}, infop_set={...}}, ... }`. Parsed once, the table keeps its compiled form |
| `xr_logic.pick_section_from_condlist(actor, npc, condlist)` | Section of the first branch whose conditions pass, after its effects and infos; `nil` for none or for `never` |
| `xr_condlist.parse(src)`, `xr_condlist.pick(actor, npc, condlist)` | The same calls without the `xr_logic` wrappers |

## Behaviour

- The syntax and the results are those of the original `xr_logic.script`: the same splitting of the branches, `+`/`-` infos, `~N` probability (one `math.random(100)` per call), `=`/`!` functions with `:`-separated parameters (numbers become numbers), `never`.
- A table from `parse_condlist` is compiled once. Do not change it afterwards: the compiled form does not see the change. A table built or changed by a script is still accepted, it is compiled on every call and is slower.
- Infos are checked in the ALife registry directly; giving an info calls `actor:give_info_portion`, removing one calls the global `disable_info`.
- The parser reports the first syntax error of a condlist through `abort`, with the whole string: a symbol out of `a-z A-Z 0-9 . , { } % @ - + = ~ ! _ ( ) : / \` and spaces, `{` or `%` without its pair, `}` without `{`, `{` inside `{...}` or between percents, `%` inside `{...}`, a `+ - = ~ !` sign outside `{...}` and `%...%` (a bracket or a percent is missing). The condlist is still parsed as the original `xr_logic` does.
- A missing function is reported through `abort` with its name and script, then the call fails as before.

## Checks

- A new game and a save load on Zaton, Jupiter and Pripyat: NPCs take their jobs, switch sections, quests give and remove infos.
- The Logic Editor of the Level Editor checks the conditions through the same calls.
