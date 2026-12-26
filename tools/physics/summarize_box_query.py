"""Summarize bounded ODE Box Query diagnostics; never launches the game."""

import argparse
from collections import Counter
from pathlib import Path
import re


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("logs", nargs="+", type=Path)
    args = parser.parse_args()
    for path in args.logs:
        headers = []
        contacts = Counter()
        mismatches = 0
        warnings = []
        bodies = {}
        probe_errors = []
        for line in path.read_text(encoding="utf-8", errors="replace").splitlines():
            if "[box_probe]" in line:
                match = re.search(
                    r"tick=(\d+) id=(\d+) name=(\S+) .*?body=\(([^)]+)\) vel=\(([^)]+)\)", line)
                if match:
                    tick, identifier, name, position, velocity = match.groups()
                    bodies.setdefault((identifier, name), []).append((
                        int(tick), tuple(map(float, position.split())),
                        tuple(map(float, velocity.split()))))
            if "SCRIPT ERROR" in line or "[autotest] RESULT:" in line or "[autotest] timed out" in line:
                probe_errors.append(line.strip())
            if "[ph_box_query]" not in line:
                continue
            fields = dict(re.findall(r"(\w+)=([^\s]+)", line))
            if "same_set" in fields:
                headers.append(fields)
            if "contact" in fields:
                contacts[fields.get("q")] += 1
            used = fields.get("contains_used", fields.get("contains_mixed"))
            if used is not None:
                mismatches += used != fields["contains_positive"]
            if "skipped:" in line or "reorder refused:" in line:
                warnings.append(line.strip())
        print(f"\n{path}")
        print(f"  Logged queries: {len(headers)} (not all physics steps)")
        print(f"  Modes: {dict(Counter(h['mode'] for h in headers))}")
        print(f"  Applied: {dict(Counter(h['applied'] for h in headers))}")
        print(f"  Different multisets: {sum(h['same_set'] == '0' for h in headers)}")
        print(f"  Same multiset, different order: "
              f"{sum(h['same_set'] == '1' and h['same_order'] == '0' for h in headers)}")
        print(f"  Nonunique candidates: {sum(h['unique'] == '0' for h in headers)}")
        print(f"  Used/positive predicate disagreements: {mismatches}")
        print(f"  Printed contacts: {sum(contacts.values())}")
        for warning in warnings:
            print(f"  WARNING: {warning}")
        for (identifier, name), samples in bodies.items():
            first, last = samples[0], samples[-1]
            print(f"  BODY {identifier} {name}: samples={len(samples)} ticks={first[0]}..{last[0]}")
            print(f"    first={first[1]} last={last[1]} delta_y={last[1][1] - first[1][1]:.9f}")
            print(f"    last_velocity={last[2]}")
        for error in probe_errors:
            print(f"  PROCESS: {error}")
        if not headers:
            print("  No comparisons captured: check mode, focus, backend and cache refresh.")
        print("  This summary does not establish the cause of a physical outcome.")


if __name__ == "__main__":
    main()
