"""Replay the joint binomial scan in two precisions and check precise reference profiles."""
import argparse
from collections import Counter
from fractions import Fraction
from itertools import combinations_with_replacement
import json
from math import comb
from pathlib import Path
import random
import subprocess

import mpmath as mp


ROOT = Path(__file__).resolve().parents[4]
GOLDEN = ROOT / "univariateML-cpp/include/cppunivariate/distributions/binom/golden.json"


def input_line(name, maxit, counts, start=0):
    pairs = " ".join(f"{x} {f}" for x, f in sorted(counts.items()))
    return f"{name} {maxit} {start} {len(counts)} {pairs}\n"


def likelihood(counts, size):
    n = sum(counts.values())
    total = sum(x * f for x, f in counts.items())
    p = Fraction(total, n * size)
    value = p**total * (1 - p)**(size*n - total)
    for x, f in counts.items():
        value *= comb(size, x)**f
    return value


def precise_large_profile(counts, candidates):
    # Full log likelihood using log-gamma at 80 digits, independent of the scan.
    mp.mp.dps = 80
    n = sum(counts.values())
    total = sum(x * f for x, f in counts.items())
    mu = mp.mpf(total) / n
    constant = sum(f * mp.loggamma(x + 1) for x, f in counts.items())
    face = total * mp.log(mu) - total - constant

    def ell(size):
        size = mp.mpf(size)
        return sum(f * (mp.loggamma(size + 1) - mp.loggamma(size - x + 1))
                   for x, f in counts.items()) - constant + total * mp.log(mu / size) + (
                       n*size - total) * mp.log1p(-mu / size)

    low = high = max(counts)
    while ell(high + 1) > ell(high):
        low = high + 1
        high *= 2
    while low < high:
        mid = (low + high) // 2
        if ell(mid + 1) > ell(mid):
            low = mid + 1
        else:
            high = mid
    keys = sorted(set(candidates) | {low})
    return {
        "high_precision_crossing": low,
        "profile_above_poisson": {k: mp.nstr(ell(k) - face, 14) for k in keys},
        "forward_increment": {k: mp.nstr(ell(k + 1) - ell(k), 14) for k in keys},
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("native")
    parser.add_argument("double")
    args = parser.parse_args()
    golden = Counter(json.loads(GOLDEN.read_text())["data"])
    cases = {
        "golden": golden,
        "ordinary1": Counter([2, 6, 6]),
        "ordinary2": Counter(range(1, 6)),
        "ordinary3": Counter([1, 3, 3, 4]),
        "wang": Counter([1, 4, 4, 4]),
        "large_counts": Counter([1000000, 1000001, 1000003, 1000008, 1000011]),
    }
    cases.update({f"repeat{v}": {0: 1, v: v} for v in [20, 50, 100, 1000, 5000, 1000000]})
    request = "".join(input_line(k, maxit, v) for k, v in cases.items()
                      for maxit in ([100, 1000] if k.startswith(("repeat", "large")) else [100]))
    request += input_line("budget", 11, cases["repeat20"])
    request += input_line("repair", 100, cases["ordinary1"], 30)
    rng = random.Random(577)
    for size in (10, 30):
        for i in range(100):
            sample = Counter(sum(rng.random() < 0.5 for _ in range(size)) for _ in range(80))
            request += input_line(f"sim{size}_{i}", 100, sample)
    grid = {}
    for n in range(2, 7):
        for x in combinations_with_replacement(range(7), n):
            total = sum(x)
            if x[0] == x[-1] or n * total + total**2 <= n * sum(v*v for v in x):
                continue
            name = f"grid{len(grid)}"
            grid[name] = Counter(x)
            request += input_line(name, 100, grid[name])

    result, grids = {}, {}
    for mode, executable in vars(args).items():
        stdout = subprocess.run([executable], input=request, text=True,
                                check=True, capture_output=True).stdout
        result[mode], grids[mode] = {}, {}
        simulations = {10: [], 30: []}
        for line in stdout.splitlines():
            name, maxit, status, size, certified, singleton, iterations, *scan = line.split(",")
            row = {"status": int(status), "iterations": int(iterations)}
            if scan:
                row.update(size=int(float(size)), certified=bool(int(certified)),
                           singleton=bool(int(singleton)), evaluations=int(scan[0]),
                           scan_size=int(scan[1]), scan_complete=bool(int(scan[2])))
            if name.startswith("sim"):
                simulations[int(name[3:].split("_")[0])].append(row)
            elif name.startswith("grid"):
                grids[mode][name] = row
            else:
                result[mode][f"{name}/{maxit}"] = row
        for size, rows in simulations.items():
            work = sorted(row["evaluations"] for row in rows if row["status"] == 0)
            result[mode][f"simulated_{size}"] = {
                "fits": len(rows), "finite": len(work),
                "certified": sum(row.get("certified", False) for row in rows),
                "median_evaluations": work[len(work)//2],
                "max_evaluations": max(work),
            }

    grid_summary = Counter(samples=len(grid))
    for name, counts in grid.items():
        feasible = range(max(counts), 65)
        scores = [likelihood(counts, size) for size in feasible]
        best = max(scores)
        winners = {size for size, score in zip(feasible, scores) if score == best}
        grid_summary["exact_co_winners_through_64"] += len(winners) > 1
        changes = [a < b for a, b in zip(scores, scores[1:]) if a != b]
        grid_summary["strict_rises_after_fall_through_64"] += any(
            not a and b for a, b in zip(changes, changes[1:]))
        for mode, rows in grids.items():
            row = rows[name]
            if row.get("certified", False):
                grid_summary[f"{mode}_certified"] += 1
                if row["size"] <= feasible.stop - 1:
                    assert row["size"] in winners, (name, counts, row, winners)
                else:
                    elected = likelihood(counts, row["size"])
                    assert elected >= best, (name, counts, row, winners)
    result["exact_grid"] = dict(grid_summary)
    result["high_precision"] = {}
    for name in ("repeat1000", "repeat5000", "repeat1000000", "large_counts"):
        candidates = [result[mode][f"{name}/100"]["size"] for mode in ("native", "double")]
        result["high_precision"][name] = precise_large_profile(cases[name], candidates)
    print(json.dumps(result, indent=2))


if __name__ == "__main__":
    main()
