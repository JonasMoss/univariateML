"""Replay shape-one SGED held-SD and joint results from check_skewged64."""
from fractions import Fraction as Q
from math import ceil, floor
import random
import subprocess
import sys

from check_skewged64 import cases
from arb_replay import rat, replay
from ged_knots import root_box
from power_cut import vector
from verifier import bits


def samples():
    for row in cases(False):
        op, p, _, _, xs = row
        if p == 1 and op in "mj" and xs and all(abs(x) < float("inf") for x in xs):
            if op == "m" or min(xs) < max(xs):
                yield row
    # A real interval whose public endpoints both round to the same word.
    yield "m", 1, 2, 2.**100, [1, 2, 3, 4, 5]
    rng = random.Random(9401)
    for j in range(16):
        u = 2.**rng.randint(-980, 980)
        xs = [u*rng.uniform(-5, 5) for _ in range(rng.randint(2, 9))]
        skew = [.5, 2., 1.25, .7][j % 4]
        for op in "mj":
            yield op, 1, skew, u, xs


def main(exe):
    rows = list(samples())
    lines = [" ".join([op, "1", *(float(v).hex() for v in (r,s,*xs))])
             for op, _, r, s, xs in rows]
    out = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    checks = []
    for row, line in zip(rows, out.splitlines(), strict=True):
        op, _, skew, sd, xs = row
        k, s = Q(skew)**2, Q(sd)
        x = list(map(Q, xs))
        rank = len(x)/(1+k)
        a, b = sorted(x)[ceil(rank)-1], sorted(x)[floor(rank)]
        status, domain, flag, *raw = line.split()
        assert status == ("multiple" if a < b else "certified"), (row,line)
        assert int(flag) == (a < b) and domain == "1"
        words = [int(bits(float.fromhex(y)),16) for y in raw]
        assert len(words) == 1 + (a < b) + (op == "j")
        if sd == 2.**100 and a < b:
            assert words[0] == words[1]
        data = vector(map(rat,x))
        args = f"{data} {rat(k)} {rat(a)} {rat(b)}"
        if op == "m":
            call = f"Held {args} {rat(s)} {root_box(s*s/(1+k*k))}"
        else:
            d = sum(max(a-y,(y-a)/k) for y in x)/len(x)
            call = f"Joint {args} {root_box((1+k*k)*d*d)}"
        if a == b:
            words.insert(1,words[0])
        checks.append(f"#guard decide ({call} {' '.join(map(str,words))})")
        for j in range(len(words)):
            for step in (-1, 1):
                bad = words.copy()
                bad[j] += step
                checks.append(f"#guard !decide ({call} {' '.join(map(str,bad))})")
        if a < b:
            checks.append(f"#guard !decide (Modes {data} {rat(k)} {rat(a)} {rat(a)})")
    replay("UnivariateML.Family.SGEDLaplaceCheck","UnivariateML.SGEDLaplaceCheck",checks)


if __name__ == "__main__":
    main(sys.argv[1])
