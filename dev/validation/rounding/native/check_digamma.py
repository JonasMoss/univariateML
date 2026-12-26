"""Validate positive digamma enclosures with Arb and Lean."""
import argparse
from fractions import Fraction as Q
from pathlib import Path
import random
import subprocess
import sys

from flint import arb, ctx, fmpq

HERE = Path(__file__).resolve().parent


def cases():
    for x in (Q(1, 2), Q(1), Q(3, 2), Q(7, 3), Q(1, 2**53), Q(2**53 + 1, 2**53)):
        yield x, 64, 128
    for x in (Q(1, 2**1074), Q(sys.float_info.max), Q(2**1024), Q(2**100, 3)):
        yield x, 64 if x < 1 else 0, 128
    for k in (0, 1, 16, 128, 256):
        yield Q(1), k, 128
    rng = random.Random(907)
    for _ in range(48):
        x = Q(rng.randrange(1, 2**54), rng.randrange(1, 2**54))
        yield x, rng.choice((32, 64, 128)), rng.choice((96, 128, 192))


def check(exe):
    rows = list(cases())
    lines = [f"{x.numerator} {x.denominator} {k} {bits}" for x, k, bits in rows]
    invalid = ["0 1 64 128", "-1 1 64 128", "1 2 0 128", "1 1 4097 128",
               "1 1 1 15", "1 1 1 4097"]
    out = subprocess.check_output([exe], input="\n".join(lines + invalid)+"\n", text=True)
    results = out.splitlines()
    if results[len(rows):] != ["-"]*len(invalid):
        raise AssertionError(results[len(rows):])
    for (x, k, bits), raw in zip(rows, results[:len(rows)], strict=True):
        a, b, lo, hi = map(int, raw.split())
        with ctx.workprec(bits + 128 + x.denominator.bit_length()):
            t = arb(fmpq(x.numerator, x.denominator))
            if not arb((a, -bits)) <= (t+k).log() <= arb((b, -bits)):
                raise AssertionError((x, k, "log"))
            if not arb((lo, -bits)) <= t.digamma() <= arb((hi, -bits)):
                raise AssertionError((x, k, "digamma"))
        # The analytic remainder, log interval and rounding slack bound the width.
        grid = 1 << bits
        width = Q(691, 32760) / (x+k)**12
        if not width <= Q(hi-lo, grid) <= width + Q(b-a+k+4, grid):
            raise AssertionError((x, k, "width"))
        yield x, k, grid, a, b, lo, hi


def guards(rows):
    yield "import UnivariateML.Family.DigammaBounds"
    yield "open UnivariateML.Gamma.Bounds UnivariateML.Generic.RationalExp"
    for x, k, grid, a, b, lo, hi in rows:
        pred = f"Accept 16 40 {k} ({x})"
        log = f"⟨{a}/{grid},{b}/{grid}⟩"
        psi = f"⟨{lo}/{grid},{hi}/{grid}⟩"
        yield f"#guard decide ({pred} {log} {psi})"
        yield f"#guard !decide ({pred} {log} ⟨{hi}/{grid},{hi}/{grid}⟩)"
        yield f"#guard !decide ({pred} ⟨1,0⟩ {psi})"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--lean", action="store_true")
    args = parser.parse_args()
    rows = list(check(args.exe.resolve()))
    print(len(rows), "Arb checks passed")
    if args.lean:
        source = "\n".join(guards(rows))+"\n"
        subprocess.run(["lean", "--stdin"], input=source, text=True, check=True,
                       cwd=HERE.parents[2]/"lean")
        print("Lean:", source.count("#guard decide"), "accepted,",
              source.count("#guard !decide"), "rejected")
