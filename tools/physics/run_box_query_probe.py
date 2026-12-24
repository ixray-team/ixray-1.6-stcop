"""Run isolated sequential local-game probes using an already-built engine."""

import argparse
import hashlib
import json
import os
import shutil
from pathlib import Path
import subprocess
import time

ROOT = Path(__file__).resolve().parents[2]
GAME = Path(r"D:\SteamLibrary\steamapps\common\Stalker Call of Pripyat")
ENGINE = ROOT / "build/x64/bin/Debug/xrEngine.exe"


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--mode", type=int, choices=range(4), required=True)
    parser.add_argument("--run", default="pilot")
    args = parser.parse_args()
    runtime = ROOT / "_appdata_ixray_/box_query_runs/runtime"
    runtime.mkdir(parents=True, exist_ok=True)
    for name in ("gamedata", "levels", "resources", "localization", "patches", "mp"):
        target = GAME / name
        link = runtime / name
        if target.is_dir() and not link.exists():
            if os.name == "nt":
                subprocess.run(["cmd", "/c", "mklink", "/J", str(link), str(target.resolve())], check=True)
            else:
                os.symlink(target, link, target_is_directory=True)
    (runtime / "fsgame.ltx").write_bytes((GAME / "fsgame.ltx").read_bytes())
    profile = ROOT / "_appdata_ixray_/box_query_runs" / f"mode{args.mode}_{args.run}"
    profile.mkdir(parents=True, exist_ok=False)
    cache = ROOT / "_appdata_ixray_/box_query_runs/mode1_pilot02/shaders_cache"
    if cache.is_dir():
        shutil.copytree(cache, profile / "shaders_cache")
    config = (ROOT / "_appdata_ixray_/user.ltx").read_text(encoding="utf-8", errors="replace")
    config += "\nrenderer renderer_r4\nvid_mode 1280x720\nrs_fullscreen off\n"
    (profile / "user.ltx").write_text(config, encoding="utf-8")
    commands = (
        f"ph_box_query_test {args.mode} 300 337.691 33.2424 -353.558 15;"
        "g_god on;ph_collision_fixes 1;ph_friction_fixes 1;"
        "start server(all/single/alife/new) client(localhost)"
    )
    command = [
        str(ENGINE), "-r4", "-nosound", "-overlaypath", str(profile),
        "-autotest", "-autotest_frames", "900", "-autotest_warmup", "1",
        "-autotest_timeout", "360",
        "-autotest_shot", "300",
        "-autotest_post_cmd", "run_string box_query_probe.start()",
        "-autotest_cmd", commands,
    ]
    metadata = {
        "command": command, "cwd": str(runtime),
        "revision": subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT, text=True).strip(),
        "binaries": {name: digest(ENGINE.parent / name)
                     for name in ("xrEngine.exe", "xrPhysics.dll", "xrGame.dll")},
        "probe_sha256": digest(ROOT / "gamedata/scripts/box_query_probe.script"),
        "config_sha256": digest(profile / "user.ltx"),
    }
    start = time.monotonic()
    with (profile / "process_stdout.txt").open("w", encoding="utf-8") as output:
        process = subprocess.Popen(command, cwd=runtime, stdout=output, stderr=subprocess.STDOUT)
        metadata["pid"] = process.pid
        try:
            metadata["exit_code"] = process.wait(timeout=420)
        except subprocess.TimeoutExpired:
            process.kill()
            metadata["exit_code"] = process.wait()
            metadata["external_timeout"] = True
    metadata["elapsed_seconds"] = time.monotonic() - start
    (profile / "run.json").write_text(json.dumps(metadata, ensure_ascii=False, indent=2), encoding="utf-8")
    print(json.dumps(metadata, ensure_ascii=False, indent=2), flush=True)


if __name__ == "__main__":
    main()
