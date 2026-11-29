#!/usr/bin/env python3
"""Run independent resumable chunks of the standalone search."""
import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import subprocess
from time import perf_counter

FRONTIER = {
    2: 300, 3: 300, 4: 200, 5: 150, 6: 100, 7: 65, 8: 50, 9: 40,
    10: 32, 11: 28, 12: 25, 13: 21, 14: 19, 15: 17, 16: 16,
    17: 15, 18: 14, 19: 13, 20: 12, 21: 11, 22: 10, 23: 10, 24: 10,
    25: 9, 26: 9, 27: 8, 28: 8, 29: 8, 30: 8,
    **dict.fromkeys(range(31, 41), 7), **dict.fromkeys(range(41, 55), 6),
    **dict.fromkeys(range(55, 75), 5), **dict.fromkeys(range(75, 95), 4),
}


def jobs(panel):
    if panel == "smoke":
        yield ("exhaustive", 5, (8,))
        yield ("map", 94, (70,))
        yield ("map", 178, (105,))
        yield ("two-minimum", 94, (1,))
    elif panel == "exhaustive":
        for n, end in FRONTIER.items():
            # Long rows can be run on several cores, with the largest m early.
            for hi in range(end, 0, -8):
                yield ("exhaustive", n, tuple(range(hi, max(0, hi-8), -1)))
    elif panel in ("map", "continuous-map"):
        for n in range(2, 241):
            yield (panel, n, (250,))
    elif panel == "two-minimum":
        for n in range(2, 95):
            yield ("two-minimum", n, (1,))
    elif panel == "continuous-deficits":
        for n in range(2, 25):
            yield ("continuous-deficits", n, (n,))
    elif panel == "unrestricted-deficits":
        for n in range(40,46):
            yield ("deficits", n, (n,))
    elif panel == "deficits":
        for n in range(2, 40):
            yield ("deficits", n, (n,))
        for n in range(40, 95):
            yield ("deficits", n, (3,))


def work(binary, root, job):
    mode, n, maxima = job
    key = f"{mode}-{n:03d}-{maxima[0]:04d}"
    path = root/(key+".tsv")
    if path.exists():
        return key, None
    start = perf_counter()
    rows = []
    for m in maxima:
        result = subprocess.run([binary, mode, str(n), str(m)], check=True,
                                stdout=subprocess.PIPE, text=True)
        lines = result.stdout.splitlines()
        if not lines or not lines[-1].startswith(f"summary\t{n}\t"):
            raise ValueError(f"Missing summary in {key}")
        rows += lines
    elapsed = perf_counter()-start
    temp = path.with_suffix(f".{os.getpid()}.tmp")
    temp.write_text("\n".join(rows)+f"\nseconds\t{elapsed:.6f}\n")
    temp.replace(path)
    return key, elapsed


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("panel", choices=("smoke", "map", "continuous-map", "exhaustive", "two-minimum", "deficits", "continuous-deficits", "unrestricted-deficits"))
    parser.add_argument("binary")
    parser.add_argument("output", type=Path)
    parser.add_argument("--workers", type=int, default=3, choices=range(1, 5))
    parser.add_argument('--min-n',type=int,default=2)
    parser.add_argument('--max-n',type=int,default=240)
    parser.add_argument('--chunks-only',action='store_true')
    parser.add_argument('--reverse',action='store_true')
    args = parser.parse_args()
    root = args.output/args.panel
    root.mkdir(parents=True, exist_ok=True)
    start = perf_counter()
    count = 0
    with ThreadPoolExecutor(max_workers=args.workers) as pool:
        selected = [job for job in jobs(args.panel) if args.min_n <= job[1] <= args.max_n]
        if args.reverse:
            selected.reverse()
        for _, elapsed in pool.map(lambda j: work(args.binary, root, j), selected):
            count += 1
            if count % 50 == 0:
                print(f"{args.panel}: {count} chunks gathered", flush=True)
    timing = dict(wall_seconds=perf_counter()-start, chunks=count, workers=args.workers)
    if not args.chunks_only:
        (root/"timing.json").write_text(json.dumps(timing)+"\n")
    print(args.panel, timing, flush=True)


if __name__ == "__main__":
    main()
