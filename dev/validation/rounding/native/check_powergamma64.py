"""Check free scale fits against Arb and replay exact native brackets."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import json
import math
from pathlib import Path
import random
import subprocess

from check_gamma64 import (HERE, TINY, TOP, UP, bits, box, decode, log_box, mp,
                           number, probe, vector, verify)
from check_trgamma64 import FAMILIES, check_bracket


def cases():
    for shape in (None, .625):
        yield "adjacent", [1., UP], 1.25, shape
        yield "basic", [1., 2., 4.], 1.25, shape
        yield "integer", [.5, 1., 3.], 2., shape
        yield "fractional", [1., 16.], .5, shape
        yield "constant", [2., 2.], 1.5, shape
        yield "invalid", [], 1., shape
        for bad in (0., -0., -1., math.inf, math.nan):
            yield "invalid", [bad, 1.], 1., shape
            yield "invalid", [1.], bad, shape
    for bad in (0., -0., -1., math.inf, math.nan):
        yield "invalid", [1.], 1., bad


def campaign():
    rng = random.Random(921)
    for n in (2, 5, 12):
        for _ in range(10):
            xs = [2**rng.uniform(-8., 8.) for _ in range(n)]
            power = 2**rng.uniform(-2., 2.)
            for shape in (None, 2**rng.uniform(-3., 3.)):
                for family in FAMILIES:
                    yield family, "random", xs, power, shape
    for family in FAMILIES:
        for shape in (None, 1.25):
            yield family, "wide", [TINY, 1., TOP], 1.5, shape
            yield family, "adjacent", [1., UP], 1.25, shape
    # Both scales lie halfway between the first two positive subnormals.
    yield "trgamma", "tie", [TINY]*5+[2*TINY]+[3*TINY]*2, 2., 1.5
    yield "invtrgamma", "tie", [TINY, 2*TINY], 2., 45/32


def ties():
    # Test the opposite midpoint parity as well.
    yield from (case for case in campaign() if case[1] == "tie")
    yield "trgamma", "tie_down", [5*TINY], 2., 4.
    yield "invtrgamma", "tie_down", [2*TINY], 2., 25/16


def check(exe, stress=False):
    items = list(campaign()) if stress else [(f, *row) for f in FAMILIES for row in cases()] + list(ties())
    lines = [" ".join([f, "joint" if a is None else "shape1", bits(p),
                       bits(0. if a is None else a), *map(bits, xs)])
             for f, _, xs, p, a in items]
    output = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (family, group, xs, p, fixed), line in zip(items, output.splitlines(), strict=True):
        status, a, b, d, domain, lo, hi, precision = line.split()
        held = dict(shape2=p)
        if fixed is not None:
            held["shape1"] = fixed
        ref = verify(xs, family, held=held)
        expected = ref.get("decision", ref["outcome"])
        words = ["-", "-", "-"]
        if expected == "certified":
            words = [bits(held[k]) if k in held else ref["coefficients"][k]["candidate"]
                     for k in ("shape1", "shape2", "scale")]
        valid = expected == "certified" and ref["candidate_in_domain"]
        if (status, [a, b, d], domain) != (expected, words, str(int(valid))):
            raise AssertionError((family, xs, held, line, ref))
        if status == "certified":
            if fixed is None:
                check_bracket(family, xs, held, status, a, Q(lo), Q(hi))
            elif not Q(lo) == Q(hi) == Q(fixed):
                raise AssertionError(line)
        elif status == "out_of_range":
            # The wide forward joint case overflows scale only.
            check_bracket(family, xs, held, "certified",
                          ref["coefficients"]["shape1"]["candidate"], Q(lo), Q(hi))
        elif Q(lo) or Q(hi) or status not in ("unbounded", "invalid_input"):
            raise AssertionError(line)
        yield dict(group=group, family=family, inputs=list(map(bits, xs)),
                   held={k: bits(v) for k, v in held.items()}, status=status,
                   words=words, in_domain=valid, bracket=[lo, hi], precision=int(precision))


def exp_box(a, b, precision):
    grid = 1 << precision
    lo = int(mp.floor(mp.exp(number(min(a, b)))*grid)) - 1
    hi = int(mp.ceil(mp.exp(number(max(a, b)))*grid)) + 1
    return Q(lo, grid), Q(hi, grid)


def witness(row):
    p = Q(decode(row["held"]["shape2"]))
    if row["family"] == "invtrgamma":
        p = -p
    xs = [Q(decode(x)) for x in row["inputs"]]
    # Resolve the small Jensen gap before testing the shape bracket.
    extra = 112 if row["group"] == "adjacent" else 0
    logs = [log_box(x, x, 144+extra) for x in xs]
    ys = [exp_box(p*l, p*h, 128+extra) for l, h in logs]
    mean = [sum(end)/len(xs) for end in zip(*ys)]
    lm = log_box(*mean, 112+extra)
    l, h = map(Q, row["bracket"])
    lk = log_box(l, h)
    scale = exp_box((lm[0]-lk[1])/p, (lm[1]-lk[0])/p, 96+extra)
    return (f"⟨{vector(map(box, logs))},{vector(map(box, ys))},{box(lm)},"
            f"{probe(l)},{probe(h)},{box(lk)},{box(scale)}⟩")


def guards(rows):
    yield "import UnivariateML.Family.PowerGammaExact"
    yield "open UnivariateML.PowerGamma.Check"
    for i, row in enumerate(rows):
        if row["status"] == "invalid_input":
            continue
        n = len(row["inputs"])
        xs = vector(int(w, 16) for w in row["inputs"])
        yield f"private def x{i} : Fin {n} → ℕ := {xs}"
        inv = str(row["family"] == "invtrgamma").lower()
        p = int(row["held"]["shape2"], 16)
        if row["status"] == "unbounded":
            yield f"#guard decide (Constant {inv} x{i} {p})"
            yield f"#guard !decide (Constant {inv} x{i} 0)"
            continue
        if row["group"].startswith("tie"):
            q = Q(TINY) * (3 if row["group"] == "tie" else 5) / 2
            a, _, c = (int(w, 16) for w in row["words"])
            e = -2 if inv == "true" else 2
            pred = f"Exact {inv} x{i} {p} {a} ({e})"
            yield f"#guard decide ({pred} ({q}) {c})"
            yield f"#guard !decide ({pred} ({q}) {1 if row['group'] == 'tie' else 3})"
            yield f"#guard !decide ({pred} ({2*Q(TINY)}) {c})"
            continue
        with mp.workprec(320):
            yield f"private def w{i} : Witness {n} := {witness(row)}"
        held = str("shape1" in row["held"]).lower()
        a, _, c = (int(w, 16) for w in row["words"])
        m, degree = (80, 80) if row["group"] == "adjacent" else (16, 48)
        pred = f"Accept {inv} {held} {m} {degree} x{i}"
        yield f"#guard decide ({pred} {p} w{i} {a} {c})"
        yield f"#guard !decide ({pred} {p} w{i} {a ^ 1} {c})"
        yield f"#guard !decide ({pred} 0 w{i} {a} {c})"
        yield f"#guard !decide ({pred} {p} w{i} {a} {c ^ 1})"
        if held == "false":
            yield f"#guard !decide ({pred} {p} ({{w{i} with right := w{i}.left}}) {a} {c})"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--output", type=Path)
    parser.add_argument("--lean", action="store_true")
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
    if args.campaign and args.lean:
        parser.error("The campaign compares against Arb. Use --lean on the replay corpus.")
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
