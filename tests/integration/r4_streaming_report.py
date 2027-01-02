"""Summarize one R4 Autotest run, excluding warmup by device frame ID."""
import argparse
import csv
import json
import math
from pathlib import Path
import re
from statistics import fmean, median

from autotest_report import verdict


def timing(frame_ms):
    slowest = sorted(frame_ms, reverse=True)
    if not slowest or any(not math.isfinite(ms) or ms <= 0 for ms in slowest):
        raise ValueError("Expected positive frame durations")

    def low(divisor):
        count = math.ceil(len(slowest) / divisor)
        return 1000 / fmean(slowest[:count])

    return dict(frames=len(slowest), mean_ms=fmean(slowest), median_ms=median(slowest),
                worst_ms=slowest[0], fps=1000 / fmean(slowest), low_1=low(100), low_01=low(1000))


def summarize(log, frames, mode):
    durations = timing(float(row["frame_ms"]) for row in frames)
    measured = {int(row["device_frame"]) for row in frames}
    samples, details, failures = [], [], []
    for line in log.splitlines():
        if "[autotest] R4 frame=" in line:
            fields = {k: int(v) for k, v in re.findall(r"(\w+)=(\d+)", line)}
            if fields["frame"] in measured:
                samples.append(fields)
        elif "[autotest] R4 details=" in line:
            details.append(tuple(map(int, re.search(r"details=(\d+) pinned=(\d+) streamed=(\d+)", line).groups())))
        elif "R4 texture streaming:" in line:
            failures.append(int(re.search(r"(\d+) failures", line).group(1)))

    usage = [row["local_bytes"] / 2**20 for row in samples]
    checks = dict(unique_frames=len(measured) == len(frames),
                  measured_mode=bool(samples) and all(row["streaming"] == mode for row in samples),
                  grass=bool(details) and all(count == pinned and streamed == 0 for count, pinned, streamed in details),
                  uploads=not mode or (bool(failures) and not any(failures)))
    complete = f"[autotest] frames={len(frames)} errors=0 out=" in log
    return dict(status=verdict(0, log, complete, checks), checks=checks, timing=durations,
                detail_bindings=max((row[0] for row in details), default=0), dxgi_samples=len(samples),
                local_median_mib=median(usage) if usage and min(usage) else None,
                local_max_mib=max(usage) if usage and min(usage) else None)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("log", type=Path)
    parser.add_argument("csv", type=Path)
    parser.add_argument("--mode", type=int, choices=(0, 1), required=True)
    args = parser.parse_args()
    with args.csv.open(encoding="utf-8-sig", newline="") as source:
        result = summarize(args.log.read_text(encoding="cp1251", errors="replace"),
                           list(csv.DictReader(source)), args.mode)
    print(json.dumps(result, indent=2))
    raise SystemExit(int(result["status"] != "PASS"))
