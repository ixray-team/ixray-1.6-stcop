"""Check X-Ray logic without executing scripts or modifying gamedata.

    python util/validate_logic.py
    python util/validate_logic.py --warnings gamedata_coc gamedata_soc
    python util/validate_logic.py gamedata/configs/scripts/jupiter

The default scan checks LTX syntax and obvious repeated assignments in Lua
strings. Use --warnings to include unresolved xr_conditions/xr_effects calls,
unusual combat results, repeated effects and literal zone references.
Edition-specific checks use the enclosing gamedata directory name.
This is a source scan. It does not mount addons, expand includes or run Lua.

Exit codes: 0 = no syntax errors, 1 = errors found, 2 = invalid input or I/O failure.
"""

import argparse
import re
import sys
from functools import lru_cache
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
EDITIONS = ("gamedata", "gamedata_coc", "gamedata_cs", "gamedata_soc")
SECTION = re.compile(r"^!{0,2}\[([^\]]+)\]")
MISSING_EQ = re.compile(r"^([\w.]+)\s*[{%]")
BLOCK = re.compile(r"\{([^{}%]*)\}|%([^{}%]*)%")
TOKEN = re.compile(r"([=!])([\w.]+)(?:\([^(){}%,!=+~-]*\))?|[+-][\w.]+|~[0-9]+")
SELECTOR = re.compile(r"@\w+\.\w+\(\)")
LOGIC_KEY = re.compile(r"on_\w+|(?:combat|enemy)_ignore_cond|suitable|active|condlist_?\d*")
LUA_DEFINITION = re.compile(r"^\s*(?:function\s+(\w+)\s*\(|(\w+)\s*=(?!=))", re.M)

# Only inspect string literals. Concatenated fragments need not contain a full condlist.
LUA_LITERAL = re.compile(
    r"--\[(=*)\[.*?\]\1\]|--[^\n]*|"
    r'''"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|\[(=*)\[.*?\]\2\]''',
    re.S,
)
LUA_ASSIGN = re.compile(r"""(?:["'\[\n]|\\n)\s*(on_\w+|combat_ignore_cond|suitable|invulnerable)\s*=\s*=""")
LUA_ZONE = re.compile(r"\b(?:npc|actor|enemy)_in_zone\(((?:smart|self|npc)\.[\w.]+)\)")


def read_text(path):
    data = path.read_bytes()
    try:
        return data.decode("utf-8-sig")
    except UnicodeDecodeError:
        return data.decode("cp1251", errors="replace")


def collect_files(paths):
    files = set()
    for path in paths:
        if not path.exists():
            raise FileNotFoundError(f"Path not found: {path}")
        candidates = path.rglob("*") if path.is_dir() else [path]
        found = False
        for item in candidates:
            if item.name.lower().endswith((".ltx", ".script", ".lua")) and item.is_file():
                files.add(item.resolve())
                found = True
        if not found:
            raise ValueError(f"No .ltx, .script or .lua files in {path}")
    return sorted(files)


@lru_cache(maxsize=None)
def definitions(path):
    if not path.is_file():
        return None
    source = LUA_LITERAL.sub(" ", read_text(path))
    return {a or b for a, b in LUA_DEFINITION.findall(source)}


def check_tokens(body, module, scripts):
    if body.count("(") != body.count(")"):
        yield "E003", f"unbalanced parentheses in '{body[:60]}'"
        return
    pos = 0
    while pos < len(body):
        token = TOKEN.match(body, pos)
        if not token:
            if body[pos] not in "=!+-~":
                yield "E005", f"missing operator or invalid token near '{body[pos:pos + 40]}'"
            else:
                yield "E005", f"invalid or repeated operator near '{body[pos:pos + 40]}'"
            return
        name = token[2]
        if scripts and name and "." not in name:
            known = definitions(scripts / (module + ".script"))
            if known is not None and name not in known:
                yield "W001", f"no static definition of '{name}' in {module}.script"
        pos = token.end()


def check_branch(branch, key, edition, scripts):
    result = BLOCK.sub("", branch)
    if any(char in result for char in "{}%"):
        yield "E003", "unmatched or nested '{...}' or '%...%'"
        return
    if any(char in result for char in "=!+~") or re.search(r"-[a-zA-Z_]", result):
        yield "E004", f"operator outside a condition or effect in '{result[:60]}'"
        return
    if result.count("(") != result.count(")"):
        yield "E003", "unbalanced parentheses"
        return

    checks = effects = 0
    for block in BLOCK.finditer(branch):
        if block[1] is not None:
            checks += 1
            yield from check_tokens(block[1], "xr_conditions", scripts)
        else:
            effects += 1
            yield from check_tokens(block[2], "xr_effects", scripts)
    # SoC's meet zones use condition@condition pairs within the same field.
    if checks > 1 and not (key == "zone" and "@" in result):
        yield "E006", "multiple condition blocks in one branch, check the comma or merge the checks"
    if effects > 1:
        yield "W002", "multiple effect blocks in one branch, check for repeated effects"
    if key == "combat_ignore_cond" and not SELECTOR.fullmatch(result):
        if edition in ("gamedata", "gamedata_coc") and result not in ("true", "false"):
            yield "W003", f"expected true or false, got '{result}'"
        elif "@" in result:
            yield "W003", f"combat_ignore_cond cannot switch sections to '{result}'"


def check_field(key, value, section, edition, scripts):
    if value.startswith("="):
        yield "E001", "extra '=' after assignment"
        return
    if key == "combat_ignore_condition":
        yield "E007", "use combat_ignore_cond instead of combat_ignore_condition"
    if (
        edition in ("gamedata", "gamedata_coc")
        and key == "combat_ignore"
        and section.split("@")[0] in ("walker", "remark", "camper", "animpoint")
    ):
        yield "E007", "use combat_ignore_cond for this stalker scheme"

    # MP loadouts use braces to attach scopes and other weapon addons.
    if key == "default_weapons" or not value or '"' in value:
        return
    if not LOGIC_KEY.fullmatch(key) and not any(char in value for char in "{}%"):
        return
    # xr_ini removes unquoted spaces before xr_logic splits parameters and branches.
    value = "".join(value.split())
    for branch in re.split(r"[,|]", value):
        if branch:
            yield from check_branch(branch, key, edition, scripts)


def check_ltx(path, warnings):
    root = next((p for p in path.parents if p.name in EDITIONS), None)
    edition = root.name if root else None
    scripts = root / "scripts" if root and warnings else None
    section = ""
    for number, raw in enumerate(read_text(path).split("\n"), 1):
        line = raw.split(";", 1)[0].split("//", 1)[0].strip()
        if not line or line.startswith("#"):
            continue
        header = SECTION.match(line)
        if header:
            section = header[1]
            continue
        missing = MISSING_EQ.match(line)
        if missing:
            yield number, "E002", f"[{section}] {missing[1]}: missing '=' before logic"
            continue
        key, sep, value = line.partition("=")
        if not sep:
            continue
        key = key.strip().lower()
        for code, message in check_field(key, value.strip(), section, edition, scripts):
            yield number, code, f"[{section}] {key}: {message}"


def check_lua(path):
    text = read_text(path)
    if not LUA_ZONE.search(text) and not LUA_ASSIGN.search(text):
        return
    for literal in LUA_LITERAL.finditer(text):
        value = literal[0]
        if value.startswith("--"):
            continue
        for pattern, code in ((LUA_ASSIGN, "E001"), (LUA_ZONE, "W004")):
            for match in pattern.finditer(value):
                number = text.count("\n", 0, literal.start() + match.start(1)) + 1
                if code == "E001":
                    yield number, code, f"{match[1]}: extra '=' in generated assignment"
                else:
                    yield number, code, f"literal '{match[1]}' as zone name, check Lua concatenation"


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("paths", type=Path, nargs="*", help="Files or directories, defaults to all four editions")
    parser.add_argument("--warnings", action="store_true", help="Include potential problems and unresolved Lua names")
    args = parser.parse_args()
    errors = warnings = 0
    try:
        files = collect_files(args.paths or [ROOT / name for name in EDITIONS])
        for path in files:
            issues = check_ltx(path, args.warnings) if path.name.lower().endswith(".ltx") else check_lua(path)
            for line, code, message in issues:
                if code.startswith("W"):
                    if not args.warnings:
                        continue
                    warnings += 1
                else:
                    errors += 1
                print(f"{path}:{line}: {code} {message}")
    except (OSError, ValueError) as exc:
        parser.error(str(exc))
    summary = f"Checked {len(files)} files, {errors} errors"
    print(summary + (f", {warnings} warnings." if args.warnings else "."))
    return int(errors > 0)


if __name__ == "__main__":
    sys.exit(main())
