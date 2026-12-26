"""Test the two conditional Pareto II pilots against exact cuts and Arb."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import math
from pathlib import Path
import random
import subprocess
import sys

from flint import arb, ctx
from mpmath import mp

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from replay_kumar import box, vector
from verifier import bits, cell, decode, OVERFLOW


def cases(campaign):
    top, tiny = sys.float_info.max, math.ulp(0.)
    rng = random.Random(90264)

    def wide():
        return math.ldexp(rng.uniform(.5, 1.), rng.randint(-1073, 1024))

    for mode in ("shape", "scale"):
        if campaign:
            for n in (1, 3, 7, 16):
                for _ in range(12):
                    yield mode, -wide(), wide(), [wide() for _ in range(n)]
                    yield mode, -2., rng.uniform(.01, 5.), [rng.uniform(-2., 9.) for _ in range(n)]
            continue
        for mu, val, xs in (
                (-2., .75, [-1., 0., 3.]), (-.5, 2., [-.25, .25]), (0., 1., [1.]),
                (-1., 1., [tiny, 1.]), (1., 1., [math.nextafter(1., 2.)]),
                (-top, top, [top]), (-top, .25, [top]), (0., top, [tiny]),
                (0., tiny, [top]), (0., 1., [0., 0.]), (0., 1., [0., 1.]),
                (0., 2., [0., 1.]), (0., .5, [0., 1.]), (-2., 3., [-2., 1., 2.]),
                (0., 1., []), (0., 1., [-1.]), (math.nan, 1., [2.]), (0., 1., [math.inf]),
                (0., 0., [1.]), (0., math.inf, [1.]), (0., 1., [1.]*4097)):
            yield mode, mu, val, xs
    if not campaign:
        for x in (math.nextafter(2.**-52, 0.), 2.**-52, math.nextafter(2.**-52, 1.)):
            yield "shape", 0., 2.**-1023, [x]
        # One excess exactly between consecutive normal doubles.
        for mu in (-2.**-53, -3*2.**-53):
            yield "shape", mu, 1., [1.]


def verify(mode, mu, v, xs, word):
    if (not xs or not math.isfinite(mu) or not math.isfinite(v) or v <= 0 or
            any(not math.isfinite(x) or x < mu for x in xs)):
        return "invalid_input"
    if len(xs) > 4096:
        return "inconclusive"
    gaps = [Q(x)-Q(mu) for x in xs if x > mu]
    if mode == "shape":
        def sign(c):
            return (1+Q(v))*sum(t/(t+c) for t in gaps)-len(xs)
        if sign(0) <= 0:
            return "unbounded" if sign(0) < 0 else "unattained"
        if sign(OVERFLOW) >= 0:
            return "out_of_range"
        c = cell(decode(word))
        assert c.compare(sign(c.lower), sign(c.upper))
    else:
        if not gaps:
            return "unbounded"
        with ctx.workprec(256):
            t = len(xs)/sum((arb(x.numerator)/x.denominator/arb(v)).log1p() for x in gaps)
            if t > OVERFLOW.numerator:
                return "out_of_range"
            c = cell(decode(word))
            assert t*c.lower.denominator > c.lower.numerator
            assert t*c.upper.denominator < c.upper.numerator
    return "certified"


def guards(rows):
    yield "import UnivariateML.Family.ParetoIICheck"
    yield "open UnivariateML.Transfer.ParetoII.Check"
    for (mode, mu, v, xs), word in rows:
        if min(xs) <= mu:
            continue
        data = vector(int(bits(x), 16) for x in xs)
        m, w, a = int(bits(mu), 16), int(bits(v), 16), int(word, 16)
        if mode == "scale":
            ratios = [(Q(x)-Q(mu))/Q(v) for x in xs]
            if max(ratios) > 10:
                continue
            precision = 192 if max(ratios) < Q(1, 2**32) else 100
            with mp.workprec(256):
                z = vector(box(mp.log1p((mp.mpf(x)-mu)/v), precision) for x in xs)
            pred = f"HeldScale 6 36 {data} {z} {m} {w} {{}}"
        else:
            pred = f"HeldShape {data} {m} {{}} {w}"
        yield f"#guard decide ({pred.format(a)})"
        yield f"#guard !decide ({pred.format(a ^ 1)})"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    parser.add_argument("--lean", action="store_true")
    args = parser.parse_args()
    if args.campaign and args.lean:
        parser.error("Use --lean on the fixed cases.")
    samples = list(cases(args.campaign))
    lines = [" ".join([mode, bits(m), bits(v), *map(bits, xs)]) for mode, m, v, xs in samples]
    out = subprocess.check_output([args.exe.resolve()], input="\n".join(lines)+"\n", text=True)
    counts, rows = Counter(), []
    for sample, line in zip(samples, out.splitlines(), strict=True):
        status, word, domain = line.split()
        assert verify(*sample, word) == status, (sample, line)
        assert (word != "-") == (status == "certified")
        assert int(domain) == (word != "-" and decode(word) > 0)
        counts[status] += 1
        if status == "certified":
            rows.append((sample, word))
    print(len(samples), counts)
    if args.lean:
        src = "\n".join(guards(rows))+"\n"
        subprocess.run(["lean", "--stdin"], input=src, text=True, check=True,
                       cwd=HERE.parents[2]/"lean")
        print("Lean:", src.count("#guard decide"), "accepted,", src.count("#guard !"), "rejected")
