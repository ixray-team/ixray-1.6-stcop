# ODE direct solver diagnostics

The direct Step solver can switch a constraint between its free state and a bound without advancing the current variable. Several simultaneous contacts can require a sequence of such pivots. A small negative step is corrected only when the affected value is within eight machine epsilons of its target, scaled by the larger of one and the magnitudes of the row scale and target. The scale is the current force for a force limit or the right-hand side for a residual. An underflowed step cannot clear a nonzero driving residual.

The solver compares free, lower and upper states by original row number during runs of zero pivots. A positive step resets the history. Each driving row also has a safety budget of 64 plus 16 times the current subproblem size. A zero divisor leaves other finite blocking steps available. If no finite step exists, the solver stops.

## Reading the game log

Search for `[ph_lcp]` in the game log. Use `ph_lcp_debug` in the console to check the current level or set it for this session. The command is available in ODE builds and is not saved to `user.ltx`.

| Command | Game log |
| --- | --- |
| `ph_lcp_debug 0` | Off by default in Release and Shipping |
| `ph_lcp_debug 1` | Failures only by default in Debug and RelWithDebInfo |
| `ph_lcp_debug 2` | All categories |

Only ODE Step produces these reports. The command does not change solver behavior, QuickStep, `ph_collision_fixes` or ODE's separate `LCP internal error` message. Enabled events are sampled per physics thread and category at counts 1 through 4, then 8, 16, 32 and so on. Each solve is counted in the first applicable category below.

| Category | Meaning |
| --- | --- |
| `failure` | Early exit. Check the reason and the island size. |
| `roundoff` | A small violation was snapped to a valid limit. |
| `zero-divisor` | Another constraint supplied a finite step. |
| `zero-pivot` | A constraint changed state without a positive step. |

`bodies` and `joints` describe the island. `n` is the number of scalar rows. `row` and `blocker` are zero-based original row indices, with -1 for unavailable values. `cmd` identifies the last recorded step (1 for a residual, 2/3 for the driving limits, 4 for releasing a bound, 5/6 for reaching a bound). `s` is the proposed step. `zeros`, `corrected` and `divisors` are counts within the reported solve.

On a failed pivot the solver clears the unfinished suffix including the driving row. Earlier rows can still provide partial forces. Invalid inputs and nonfinite output discard the entire result. There is no automatic retry.

## Verification

With `IXRAY_UNIT_TEST` enabled, run `level_selftest physics_lcp` and check for a logged pass. The test uses isolated reports, so intentionally invalid inputs do not generate gameplay warnings. Cases cover nine successive pivots, simultaneous limits of both signs, float rounding, friction, a zero divisor, cycling, last-row cleanup and invalid values.

For an in-game check, repeatedly spawn `veh_zaz968` on level ground and slopes. Load the `btr` save at 50 Hz, drive, brake and stop. Check stacks of boxes and articulated bodies as well. Compare visible jolts with any `failure` messages. A recovered pivot alone is normal.
