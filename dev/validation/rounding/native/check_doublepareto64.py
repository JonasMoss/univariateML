"""Compare fixed-scale rates and the full fixed-rate scale interval."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import json
import math
from pathlib import Path
import random
import subprocess

from check_gamma64 import HERE, TINY, TOP, UP, bits, box, decode, log_box, mp, vector


def cases():
    yield "rates", [1., 3., 7.], (2.,)
    yield "rates", [.5, 1., 2.], (1.,)
    yield "rates", [math.nextafter(1., 0.), UP], (1.,)
    yield "rates", [TINY, TOP], (1.,)
    yield "rates", [2., 2.], (2.,)
    yield "rates", [2., 3.], (2.,)
    yield "rates", [1., 2.], (2.,)
    yield "scale", [1.], (1., 3.)
    yield "scale", [2., 1., 4., 2.], (1., 1.)
    yield "scale", [1., 3., 2., 4.], (1., 1.)
    yield "scale", [2., 4., 8.], (1., 2.)
    yield "scale", [1., UP], (1., 1.)
    yield "scale", [TINY, TOP], (TOP, TINY)
    yield "scale", [TOP, TINY], (TINY, TOP)
    for mode, holds in (("scale", (1., 2.)), ("rates", (1.,))):
        yield mode, [], holds
        for bad in (0., -0., -1., math.inf, math.nan):
            yield mode, [1., bad], holds
            for i in range(len(holds)):
                yield mode, [.5, 2.], holds[:i]+(bad,)+holds[i+1:]


def campaign():
    rng = random.Random(90)
    for n in (2, 5, 20, 64):
        for _ in range(20):
            xs = [2**rng.uniform(-1000, 1000) for _ in range(n)]
            yield "rates", xs, (math.sqrt(min(xs))*math.sqrt(max(xs)),)
            yield "scale", xs, (float(rng.randint(1, 8)), float(rng.randint(1, 8)))


def reference(mode, xs, holds):
    absent = ["-"]*4
    if not xs or any(not (math.isfinite(x) and x > 0) for x in (*xs, *holds)):
        return "invalid_input", absent
    if mode == "scale":
        a, b = map(Q, holds)
        # Test the left and right slopes at every distinct observation.
        def optimal(t):
            lower = sum(x < t for x in xs)
            upper = sum(x <= t for x in xs)
            return (a+b)*lower <= b*len(xs) <= (a+b)*upper
        knots = list(filter(optimal, set(xs)))
        lo, hi = min(knots), max(knots)
        return ("certified" if lo == hi else "multiple"), list(map(bits, (lo, hi, *holds)))
    s, = holds
    if min(xs) == max(xs) == s:
        return "unbounded", absent
    if min(xs) >= s:
        return "pareto_limit", absent
    if max(xs) <= s:
        return "power_limit", absent
    with mp.workprec(384):
        logs = [mp.log(mp.mpf(x)/s) for x in xs]
        l = mp.sqrt(mp.fsum(-t for t in logs if t < 0)/len(xs))
        r = mp.sqrt(mp.fsum(t for t in logs if t > 0)/len(xs))
        rates = [float(1/(v*(l+r))) for v in (l, r)]
    return "certified", list(map(bits, (s, s, *rates)))


def check(exe, stress):
    items = list(campaign() if stress else cases())
    lines = [" ".join([mode, *map(bits, holds), *map(bits, xs)]) for mode, xs, holds in items]
    output = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (mode, xs, holds), line in zip(items, output.splitlines(), strict=True):
        status, *words, precision = line.split()
        expected = reference(mode, xs, holds)
        if (status, words) != expected:
            raise AssertionError((mode, xs, holds, expected, line))
        yield dict(free=mode, inputs=list(map(bits, xs)), held=list(map(bits, holds)),
                   status=status, words=words, precision=int(precision))


def witness(row):
    def log(word):
        x = Q(decode(word))
        return log_box(x, x, 144)

    def root(terms):
        grid = 1 << 128
        lo, hi = (sum(max(v, 0) for v in end)/Q(len(terms)) for end in zip(*terms))
        return box((Q(math.isqrt(int(lo*grid**2)), grid),
                    Q(math.isqrt(int(hi*grid**2))+1, grid)))

    xs = list(map(log, row["inputs"]))
    l, h = log(row["held"][0])
    left = root([(l-b, h-a) for a, b in xs])
    right = root([(a-h, b-l) for a, b in xs])
    return f"⟨{vector(map(box, xs))},{box((l,h))},{left},{right}⟩"


def guards(rows):
    yield "import UnivariateML.Family.DoubleParetoRateCheck"
    yield "import UnivariateML.Family.DoubleParetoScaleCheck"
    yield "open UnivariateML.DoublePareto"
    for i, row in enumerate(rows):
        if row["status"] == "invalid_input":
            continue
        n = len(row["inputs"])
        xs = vector(int(w, 16) for w in row["inputs"])
        yield f"private def x{i} : Fin {n} → ℕ := {xs}"
        if row["free"] == "scale":
            lo, hi, a, b = (int(w, 16) for w in row["words"])
            pred = f"ScaleCheck.Accept x{i} {a} {b}"
            yield f"#guard decide ({pred} {lo} {hi})"
            yield f"#guard !decide ({pred} {lo ^ 1} {hi})"
            yield f"#guard !decide ({pred} {lo} {hi ^ 1})"
            if lo != hi:
                yield f"#guard !decide ({pred} {lo} {lo})"
            continue
        s = int(row["held"][0], 16)
        if row["status"] != "certified":
            below = str(row["status"] == "power_limit").lower()
            above = str(row["status"] == "pareto_limit").lower()
            pred = f"RateCheck.Boundary x{i} {s}"
            yield f"#guard decide ({pred} {below} {above})"
            yield f"#guard !decide ({pred} (!{below}) {above})"
            yield f"#guard !decide ({pred} {below} (!{above}))"
            continue
        with mp.workprec(384):
            yield f"private def w{i} : RateCheck.Witness {n} := {witness(row)}"
        a, b = (int(w, 16) for w in row["words"][2:])
        pred = f"RateCheck.Accept 16 48 x{i} {s} w{i}"
        yield f"#guard decide ({pred} {a} {b})"
        yield f"#guard !decide ({pred} {a ^ 1} {b})"
        yield f"#guard !decide ({pred} {a} {b ^ 1})"
        yield f"#guard !decide (RateCheck.Accept 16 48 x{i} 0 w{i} {a} {b})"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--output", type=Path)
    parser.add_argument("--lean", action="store_true")
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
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
