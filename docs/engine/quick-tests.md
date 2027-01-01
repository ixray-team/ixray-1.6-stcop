# Quick tests without launching the game

Use these checks when the user requests tests. Follow [AGENTS.md](../../AGENTS.md) for build, test and launch permissions. Run the PowerShell examples from the repository root unless stated otherwise. The Python tools use the standard library.

| Question | First check | Requirements |
| --- | --- | --- |
| Does a config reference an existing Lua function, LTX parent or XML node? | [Static validators](#static-validators) | Python 3 and selected source files |
| Does a Lua file parse or does a standalone function behave correctly? | [LuaJIT cases](#luajit-cases) | Python and a matching game LuaJIT library |
| What does xrCore read after includes and overrides? | [Configuration snapshots](#configuration-snapshots) | Existing snapshot binaries and a game directory |
| Did a recorded scenario reach its expected result? | [Autotest logs](#autotest-logs) | Existing log, exit code and scenario evidence |

## Static validators

[contracts.py](../../tests/validators/contracts.py) accepts decoded file contents. This example checks a callback, both parent references in `defines.ltx` and a sample patch against the CoP inventory XML.

```powershell
@'
from pathlib import Path
import sys
sys.path.insert(0, "tests/validators")
from contracts import lua_modules, require_function, ltx_parents, xml_targets

def read(path):
    return Path("gamedata", path).read_text(encoding="cp1251")

modules = lua_modules({"dialogs.script": read("scripts/dialogs.script")})
require_function(modules, "dialog action", "dialogs.break_dialog")
ltx_parents({"defines.ltx": read("configs/defines.ltx")})
xml_targets(read("configs/ui/actor_menu.xml"),
            '<w><item_colors><default override="replace"/></item_colors></w>',
            "inventory color patch")
'@ | python -B -
```

An exception identifies the failed check. Adapt the paths, encoding and expected callback to the change. Supply the complete set of parent sections for one configuration. The validators recognize literal Lua declarations, section headers and simple XML selectors. They do not run Lua, expand includes, mount add-ons or apply a sequence of patches. Check the installation's `.xrignore` and mounted file order when choosing inputs.

## LuaJIT cases

[runner.py](../../tests/lua/runner.py) starts a separate process per trusted case with the case directory as its working directory. Standard Lua libraries are available. Engine globals such as `db` and `level` need explicit stubs. A case must return boolean `true`. A timeout, exception, missing return or early exit fails the case.

```powershell
$lua = 'build/bin/RelWithDebInfo/lua51.dll'
New-Item -ItemType Directory -Force build/quick-tests | Out-Null
@'
assert(loadfile("../../gamedata/scripts/dialogs.script"))
return true
'@ | Set-Content build/quick-tests/dialogs_syntax.lua -Encoding ascii
python -B tests/lua/runner.py $lua build/quick-tests/dialogs_syntax.lua --timeout 5 --report build/quick-tests/lua.xml
```

This example compiles the script in memory without executing its body. For behavior checks, add assertions against actual function results. Pass multiple case paths after the library to run a suite. The default timeout is 10 seconds per case. Exit code 0 means every case passed.

## Configuration snapshots

Use [TestIniSnapshot](../../src/test/IniSnapshot.cpp) and [TestXmlSnapshot](../../src/test/XmlSnapshot.cpp) from the directory containing the intended `fsgame.ltx`. Both resolve inputs relative to `$game_config$`. Replace the example directory with the installation under investigation.

```powershell
$bin = (Resolve-Path build/bin/RelWithDebInfo).Path
Push-Location 'D:\Games\CoP'
try {
    & "$bin\TestIniSnapshot.exe" system.ltx
    if ($LASTEXITCODE) { throw 'INI snapshot failed' }
    & "$bin\TestXmlSnapshot.exe" 'ui\actor_menu.xml'
    if ($LASTEXITCODE) { throw 'XML snapshot failed' }
} finally {
    Pop-Location
}
```

Compare the printed INI sections and values against expected DLTX changes. Inspect diagnostics as well as the exit code. The XML tool compares serialized roots from two reads in the same process. Also verify the expected patched node in the output. Equal reads alone can miss an unapplied patch.

Both [CMake targets](../../src/test/CMakeLists.txt) require `IXRAY_TESTS=ON`, which defaults to off. If a build is explicitly requested, use the [build instructions](build.md) with that option and select `--target TestIniSnapshot TestXmlSnapshot`.

## Autotest logs

[autotest_report.py](../../tests/integration/autotest_report.py) evaluates existing runs. Call `write_report(folder, suite, engine, addon, cases)` with a list of mandatory scenarios. Each scenario is a dictionary with `id`, `log` (path), `exit`, `event` (exact completion line) and `checks` (named booleans derived from observations).

The reporter reads logs as Windows-1251. It requires exit code 0, the engine PASS marker, the exact scenario event and at least one check, with every check true. Missing evidence, timeouts and skipped mandatory cases fail the report. It writes `junit.xml` and `cases.jsonl` and returns 0 only if every case passes. See the [example cases](../../tests/integration/test_autotest_report.py) and [Autotest launch options](lifecycle.md#autotest).

## Check the tools themselves

These commands use fixtures. Run the relevant command when changing a helper. Successful fixture tests say nothing about a particular game installation.

```powershell
python -B tests/validators/test_contracts.py
python -B tests/integration/test_autotest_report.py
python -B tests/lua/test_runner.py build/bin/RelWithDebInfo/lua51.dll
```
