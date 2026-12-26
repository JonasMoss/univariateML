"""Compare both native count search paths and candidate verdicts to Python."""
import argparse
from collections import Counter
import json
import math
from pathlib import Path
import random
import subprocess
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from count_fit import fit, verify
from count_samples import samples
from verifier import bits, decode


def fixtures():
    stored = {(r["family"], r["name"]): r for r in
              map(json.loads, (HERE.parent / "count_fit.jsonl").read_text().splitlines())}
    for name, xs in samples():
        for family in ("pig", "nbinom"):
            row = stored[family, name]
            seed = tuple(map(decode, row.get("native_words", ("0"*16, "0"*16))))
            yield family, name, xs, seed


def extra():
    rng = random.Random(96)
    for family in ("pig", "nbinom"):
        for xs in ((), (-1, 0), (0, 4), (0,)*13+(2,)*3, (0,)*13+(3,)*7,
                   (0, 2**31-1), (2**31-1,)*4, tuple(range(46))):
            yield family, xs
        for _ in range(24):
            k = rng.randrange(1, 10)
            xs = [0]*k + [rng.randrange(3, 24) for _ in range(k)]
            rng.shuffle(xs)
            yield family, tuple(xs)


def variants(pair):
    yield (0., 0.)
    if pair is None:
        return
    yield pair
    for i in (0, 1):
        for direction in (0., math.inf):
            bad = list(pair)
            bad[i] = math.nextafter(pair[i], direction)
            yield tuple(bad)


def line(family, xs, seed):
    return " ".join(map(str, (family, *map(bits, seed), *xs)))+"\n"


def cases():
    for family, name, xs, seed in fixtures():
        _, pair = fit(family, xs)
        for candidate in (seed, *variants(pair)):
            yield line(family, xs, candidate), verify(family, xs, candidate), pair
    for family, xs in extra():
        if not xs or min(xs) < 0:
            yield line(family, xs, (0., 0.)), "invalid", None
            continue
        _, pair = fit(family, xs)
        for candidate in variants(pair):
            yield line(family, xs, candidate), verify(family, xs, candidate), pair
        if xs == (0, 4):
            for candidate in ((math.nan, math.inf), (-0., -1.), (2.**-64, 2.**64),
                              (2.**64, 2.**-64), (math.ulp(0.), .5)):
                yield line(family, xs, candidate), verify(family, xs, candidate), pair


def check(exe):
    rows = list(cases())
    data = "".join(row[0] for row in rows)
    output = subprocess.check_output([exe], input=data, text=True)
    counts = Counter()
    for (request, expected, pair), raw in zip(rows, output.splitlines(), strict=True):
        actual, a, b = raw.split()
        words = tuple(map(bits, pair)) if pair else ("-", "-")
        if actual != expected or (a, b) != words:
            raise AssertionError((request[:120], expected, words, raw))
        counts[actual] += 1
    print(len(rows), "comparisons", counts)


def benchmark(exe):
    runs = [(f, name, xs, seed, mode) for f, name, xs, native in fixtures()
            for mode, seed in (("cold", (0., 0.)), ("seeded", native))]
    data = "".join(line(f, xs, seed) for f, _, xs, seed, _ in runs)
    output = subprocess.check_output([exe, "--time"], input=data, text=True)
    for (f, name, xs, seed, mode), raw in zip(runs, output.splitlines(), strict=True):
        status, a, b, *times = raw.split()
        _, pair = fit(f, xs)
        if pair is None:
            continue
        if tuple(map(bits, pair)) != (a, b) or status != verify(f, xs, seed):
            raise AssertionError((f, name, mode, raw))
        median, p95 = map(int, times)
        yield dict(family=f, name=name, mode=mode, median_ns=median, p95_ns=p95)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("exe", type=Path)
    parser.add_argument("--timings", type=Path)
    args = parser.parse_args()
    check(args.exe.resolve())
    if args.timings:
        args.timings.write_text("".join(json.dumps(r)+"\n" for r in benchmark(args.exe.resolve())))
