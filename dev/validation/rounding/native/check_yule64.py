"""Verify Yule–Simon fits by independent exact sums at both rounding cuts."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import json
from pathlib import Path
import random
import subprocess
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from verifier import cell, decode


def cases():
    for xs in ([], [0], [-1], [2, 0], [1, -(2**63)], [4097, -1]):
        yield "invalid", xs
    for n in (1, 2, 7, 64):
        yield "ones", [1]*n
        yield "near_one", [1]*(n-1)+[2]
    for xs in ([3], [1, 2, 3], [2, 5, 2, 10], [64], [1, 3, 32]):
        yield "ordinary", xs
    for x in (4097, 2**63-1):
        yield "budget", [1, x]


def campaign():
    rng = random.Random(917)
    for n in (1, 2, 5, 12):
        for _ in range(20):
            yield "random", [rng.randint(1, 80) for _ in range(n)]
    yield "cap", [4096]
    yield "imbalanced", [1]*512 + [2]


def score(xs, c):
    # Sum over observations, without using the native tail histogram.
    return sum(1 - sum(c/(c+j) for j in range(1, x+1)) for x in xs)


def check(exe, stress):
    items = list(campaign() if stress else cases())
    lines = [" ".join(map(str, xs)) for _, xs in items]
    output = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (group, xs), line in zip(items, output.splitlines(), strict=True):
        status, *data = line.split()
        expected = ("invalid_input" if not xs or min(xs) < 1 else
                    "unattained" if max(xs) == 1 else
                    "inconclusive" if max(xs) > 4096 else "certified")
        if status != expected:
            raise AssertionError((group, xs, line))
        row = dict(group=group, inputs=xs, status=status)
        if status == "certified":
            word, valid = data
            c = cell(decode(word))
            lo, hi = score(xs, Q(c.lower)), score(xs, Q(c.upper))
            odd = int(word, 16) & 1
            if valid != "1" or lo < 0 or hi > 0 or (odd and (lo == 0 or hi == 0)):
                raise AssertionError((xs, word, lo, hi))
            row.update(word=word, in_domain=True)
        elif data:
            raise AssertionError(line)
        yield row


def guards(rows):
    yield "import UnivariateML.Family.YuleSimonCheck"
    yield "open UnivariateML.YuleSimon.Check"
    for i, row in enumerate(rows):
        if row["status"] not in ("certified", "unattained"):
            continue
        xs = row["inputs"]
        vector = "fun i => #[" + ", ".join(map(str, xs)) + "][i.val]'i.isLt"
        yield f"private def x{i} : Fin {len(xs)} → ℕ := {vector}"
        if row["status"] == "unattained":
            yield f"#guard decide (Boundary x{i})"
            yield f"#guard !decide (Accept x{i} 4607182418800017408)"
        else:
            w = int(row["word"], 16)
            yield f"#guard decide (Accept x{i} {w})"
            for bad in (w-1, w+1):
                yield f"#guard !decide (Accept x{i} {bad})"
if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--output", type=Path)
    parser.add_argument("--lean", action="store_true")
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
    if args.campaign and args.lean:
        parser.error("The campaign checks exact cut signs. Use --lean on the replay corpus.")
    rows = list(check(args.exe.resolve(), args.campaign))
    print(len(rows), Counter(r["status"] for r in rows))
    if args.lean:
        source = "\n".join(guards(rows))+"\n"
        subprocess.run(["lean", "--stdin"], text=True, input=source, check=True,
                       cwd=HERE.parents[2]/"lean")
        print("Lean:", source.count("#guard decide"), "accepted,",
              source.count("#guard !decide"), "rejected")
    if args.output:
        args.output.write_text("".join(json.dumps(r, sort_keys=True)+"\n" for r in rows))
