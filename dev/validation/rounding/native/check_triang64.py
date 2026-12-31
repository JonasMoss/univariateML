"""Exact checks of triangular maximizing mode sets and endpoint rounding cells."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import math
from pathlib import Path
import random
import subprocess
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import bits, cell, decode, OVERFLOW

TINY, TOP = math.ulp(0.), sys.float_info.max


def cases(campaign):
    if campaign:
        rng = random.Random(90173)
        for _ in range(80):
            scale = math.ldexp(1., rng.choice([-1074, -640, -20, 0, 400, 1018]))
            data = [scale*rng.randint(-15, 15) for _ in range(rng.randrange(1, 10))]
            yield "c", -16*scale, 16*scale, data
            yield "c", -16*scale, 16*scale, data+[-x for x in data]
            for coord, held in [("a", 16*scale), ("b", -16*scale)]:
                yield coord, held, scale*rng.randint(-16, 16), data
        return
    for a, b, xs in [
            (0, 1, []), (0, 0, [0]), (0, 1, [-1]), (0, 1, [0, 1]),
            (0, 2, [0, 1]), (0, 2, [1, 2]), (0, 4, [1, 3]),
            (0, 4, [1, math.nextafter(3., 4.)]), (-1, 1, [-0., 0.]),
            (-TOP, TOP, [-1, 1]), (-TOP, TOP, [-TINY, 0., TINY]),
            (-TOP, TOP, [-TINY, math.nextafter(TINY, TOP)]),
            (0, math.inf, [1]), (0, 1, [math.nan]), (0, 2, [1]*65)]:
        yield "c", a, b, xs
    for a, c, xs in [
            (1, 1, [1, 1, math.nextafter(1., 2.)]),
            (0, 0, []), (0, -1, [0]), (0, 1, [0, 2]), (0, 1, [-1]),
            (0, 0, [0]), (0, 0, [1]), (0, 1, [1]), (0, 3, [1, 2]),
            (0, 1, [1, 2, 3]), (-5, -4, [-4, -3]), (-2, -2, [-1]),
            (-1, -1, [2.**-54]), (-1, -1, [3*2.**-54]),
            (-2*TINY, -2*TINY, [-2*TINY, -TINY]),
            (-TOP, -TOP, [0]), (-TOP, -TOP, [TOP]), (0, 0, [TOP]),
            (-TOP, -2, [-1, TINY, 1]), (0, 0, [1, TINY]),
            (0, 1, [1, math.nextafter(1., 2.)]), (math.nan, 0, [1]),
            (0, 1, [math.inf]), (0, 1, [2]*65)]:
        yield "b", a, c, xs
        yield "a", -a, -c, [-x for x in xs]


def check(row, line):
    name, h, k, xs = row
    _, *words = line.split()
    if not xs or not all(map(math.isfinite, [h, k, *xs])):
        return "invalid"
    if len(xs) > 64:
        return "deferred"
    h, k = Q(h), Q(k)
    xs = list(map(Q, xs))
    if name == "c":
        if h >= k or min(xs)<h or max(xs)>k:
            return "invalid"

        def likelihood(c):
            # Evaluate the density at both endpoints as well as every knot.
            def density(x):
                z = (x-h)/(c-h) if x<c else (k-x)/(k-c) if x>c else 1
                return 2*z/(k-h)
            return math.prod(map(density, xs))

        scores = {x: likelihood(x) for x in {h, k, *xs}}
        best = max(scores.values())
        if best == 0:
            return "invalid"
        winners = sorted(x for x, y in scores.items() if y == best)
        assert words == list(map(bits, winners))
        return "multiple" if len(winners)>1 else "certified"

    # Direct log-density derivatives in the original parameterization.
    if name == "b":
        if h>k or min(xs)<h or (h<k and min(xs)==h):
            return "invalid"
        if max(xs)<=k:
            if h==k:
                return "unbounded"
            assert words == [bits(k)]
            return "certified"

        def score(b):
            if b<=max(xs):
                return 1
            return sum(1/(b-x)-1/(b-k) for x in xs if x>k)-len(xs)/(b-h)
    else:
        if h<k or max(xs)>h or (h>k and max(xs)==h):
            return "invalid"
        if min(xs)>=k:
            if h==k:
                return "unbounded"
            assert words == [bits(k)]
            return "certified"

        def score(a):
            if a>=min(xs):
                return -1
            return sum(1/(k-a)-1/(x-a) for x in xs if x<k)+len(xs)/(h-a)

    if score(OVERFLOW)>=0 or score(-OVERFLOW)<=0:
        return "overflow"
    word, = words
    c = cell(decode(word))
    assert c.compare(score(c.lower), score(c.upper))
    return "certified"


def guards(row, status, words):
    if status in ("invalid", "deferred"):
        return
    name, h, k, xs = row
    ws = [int(w, 16) for w in words]

    def rat(x):
        return f"(rational {int(bits(x), 16)})"

    sample = "![" + ", ".join(map(rat, xs)) + "]"
    args = f"{sample} {rat(h)} {rat(k)}"
    if name == "c":
        # Keep the claimed height fixed when removing or inserting a mode.
        def modes(values):
            return (f"let x := {sample}; let a := {rat(h)}; let b := {rat(k)}; "
                    f"Modes x a b (height x a b (rational {ws[0]})) {values}")

        yield f"#guard decide ({modes(ws)})"
        yield f"#guard !decide ({modes(ws[:-1])})"
        yield f"#guard !decide ({modes(ws+[ws[-1]])})"
        if len(ws) > 1:
            yield f"#guard !decide ({modes(ws[::-1])})"
        if 0 in ws:
            yield f"#guard !decide ({modes([w or 2**63 for w in ws])})"
        return

    pred = ("Upper" if name == "b" else "Lower") + " " + args
    if status == "unbounded":
        yield f"#guard decide (Collapse {args})"
        yield f"#guard !decide ({pred} (some 0))"
    elif status == "overflow":
        largest = int(bits(TOP if name == "b" else -TOP), 16)
        yield f"#guard decide ({pred} none)"
        yield f"#guard !decide ({pred} (some {largest}))"
    else:
        w, = ws
        yield f"#guard decide ({pred} (some {w}))"
        yield f"#guard !decide ({pred} (some {w ^ 1}))"
        if w % 2**63 == 0:
            yield f"#guard !decide ({pred} (some {w ^ 2**63}))"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    parser.add_argument("--lean", action="store_true")
    args = parser.parse_args()
    checks = ["import UnivariateML.Family.TriangularCheck", "open UnivariateML.TriangularCheck",
              "open UnivariateML.Weibull.Check (rational)"]
    rows = list(cases(args.campaign))
    data = "".join(" ".join([f, *map(bits, [h, k, *xs])])+"\n" for f, h, k, xs in rows)
    lines = subprocess.check_output([args.exe.resolve()], input=data, text=True).splitlines()
    for row, line in zip(rows, lines, strict=True):
        status, *words = line.split()
        assert bool(words) == (status in ("certified", "multiple"))
        assert check(row, line) == status, (row, line)
        if args.lean:
            checks.extend(guards(row, status, words))
    print(len(lines), Counter(line.split()[0] for line in lines))
    if args.lean:
        src = "\n".join(checks)+"\n"
        subprocess.run(["lean", "--stdin"], input=src, text=True, check=True,
                       cwd=Path(__file__).resolve().parents[3]/"lean")
        print("Lean:", src.count("#guard decide"), "accepted,", src.count("#guard !"), "rejected")
