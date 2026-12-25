"""Repeat the validated local Box Query scenario sequentially; abort on an invalid run."""

import argparse
import hashlib
import json
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--first", type=int, default=2)
    parser.add_argument("--last", type=int, default=3)
    parser.add_argument("--reference", type=Path, required=True, help="run.json from a valid run using the current DLLs/probe")
    parser.add_argument("--modes", type=int, nargs="+", choices=range(7), default=[0, 4, 5, 6])
    args = parser.parse_args()
    if not 1 <= args.first <= args.last <= 10:
        parser.error("require 1 <= first <= last <= 10")
    reference = json.loads(args.reference.read_text(encoding="utf-8"))
    if not reference.get("autotest_pass") or reference.get("probe_discovered") != 3:
        raise SystemExit("Reference must be a completed valid probe.")
    if hashlib.sha256((ROOT / "gamedata/scripts/box_query_probe.script").read_bytes()).hexdigest() != reference.get("probe_sha256"):
        raise SystemExit("Probe differs from reference; create a new reference run before launching repeats.")
    for name, expected in reference["binaries"].items():
        actual = hashlib.sha256((ROOT / "build/x64/bin/Debug" / name).read_bytes()).hexdigest()
        if actual != expected:
            raise SystemExit(f"{name} differs from reference; no game launched.")
    for repeat in range(args.first, args.last + 1):
        for mode in args.modes:
            label = f"repeat{repeat:02d}"
            subprocess.run([
                sys.executable, str(ROOT / "tools/physics/run_box_query_probe.py"),
                "--mode", str(mode), "--run", label,
            ], check=True, cwd=ROOT)
            profile = ROOT / "_appdata_ixray_/box_query_runs" / f"mode{mode}_{label}"
            metadata = json.loads((profile / "run.json").read_text(encoding="utf-8"))
            valid = (
                metadata.get("autotest_pass")
                and metadata.get("probe_discovered") == 3
                and metadata.get("probe_sample_count", 0) >= 45
                and not metadata.get("native_assert")
                and not metadata.get("fatal_log")
                and not metadata.get("external_timeout")
                and all(metadata.get(key) == reference.get(key)
                        for key in ("binaries", "probe_sha256", "config_sha256"))
            )
            text = (profile / "comparison.log").read_text(encoding="utf-8", errors="replace")
            headers = [line for line in text.splitlines() if " same_set=" in line]
            if mode in (1, 2, 3):
                valid = valid and bool(headers) and all(f" mode={mode} " in line for line in headers)
            else:
                valid = valid and not headers
            valid = valid and "reorder refused:" not in text and "skipped: test supports" not in text
            if not valid:
                raise SystemExit(f"Invalid probe {profile}; no further game launches.")
            print(f"VALID mode={mode} repeat={repeat}; process exit={metadata['exit_code']}", flush=True)


if __name__ == "__main__":
    main()
