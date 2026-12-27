"""Check free shape1 fits against Arb and replay exact native brackets."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import json
import math
from pathlib import Path
import random
import subprocess

from check_gamma64 import (HERE, OVERFLOW, TINY, TOP, UP, bits, box, cell, ctx,
                           decode, log_box, mp, number, vector, verify)
from exponential_rates import targets

FAMILIES = ("burr", "invburr")


def cases(family):
    yield "basic", [1., 2., 4.], 1.25, .625
    yield "constant", [2., 2.], 1.5, 2.
    yield "balanced", [1., 16.], .5, 4.
    yield "adjacent", [1., UP], 2., 1.
    yield "tiny_power", [1., 2.], TINY, 1.
    yield "extreme", [TINY], .001, TOP
    yield "extreme", [TOP], .001, TINY
    yield "invalid", [], 1., 1.
    for bad in (0., -0., -1., math.inf, math.nan):
        yield "invalid", [bad, 1.], 1., 1.
        yield "invalid", [1.], bad, 1.
        yield "invalid", [1.], 1., bad


def campaign():
    for family in FAMILIES:
        small, large = (TINY, TOP) if family == "burr" else (TOP, TINY)
        yield family, "range", [small], 1., 1.
        yield family, "subnormal", [large], TOP, 1.
        yield family, "refine", [small], .5, 1.
        yield family, "equal", [1.], TOP, 1.
    rng = random.Random(921)
    for n in (1, 2, 5, 12):
        for _ in range(10):
            xs = [2**rng.uniform(-12., 12.) for _ in range(n)]
            power, scale = 2**rng.uniform(-3., 3.), 2**rng.uniform(-6., 6.)
            for family in FAMILIES:
                yield family, "random", xs, power, scale


def check_bracket(family, xs, held, status, word, lo, hi):
    if status == "out_of_range":
        if lo < OVERFLOW or hi:
            raise AssertionError((lo, hi))
        return
    if not 0 < lo < hi:
        raise AssertionError((lo, hi))
    if cell(decode(word)).decide(lo, hi) != "certified":
        raise AssertionError((word, lo, hi))
    for prec in (256, 512, 1024, 2048):
        with ctx.workprec(prec):
            _, scores, _ = targets(family, sorted(xs), held)
            signs = scores["shape1"](lo), scores["shape1"](hi)
            if signs == (1, -1):
                return
            if None not in signs:
                break
    raise AssertionError((family, xs, held, lo, hi, signs))


def check(exe, stress=False):
    items = list(campaign()) if stress else [(f, *row) for f in FAMILIES for row in cases(f)]
    lines = [" ".join([f, bits(p), bits(c), *map(bits, xs)]) for f, _, xs, p, c in items]
    output = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (family, group, xs, p, c), line in zip(items, output.splitlines(), strict=True):
        status, a, b, d, domain, lo, hi, precision = line.split()
        held = dict(shape2=p, scale=c)
        ref = verify(xs, family, held=held)
        expected = ref.get("decision", ref["outcome"])
        words = ["-", "-", "-"]
        if expected == "certified":
            words = [ref["coefficients"]["shape1"]["candidate"], bits(p), bits(c)]
        valid = expected == "certified" and ref["candidate_in_domain"]
        if (status, [a, b, d], domain) != (expected, words, str(int(valid))):
            raise AssertionError((family, xs, held, line, ref))
        if status in ("certified", "out_of_range"):
            check_bracket(family, xs, held, status, a, Q(lo), Q(hi))
        elif Q(lo) or Q(hi) or status != "invalid_input":
            raise AssertionError(line)
        yield dict(group=group, family=family, inputs=list(map(bits, xs)),
                   held={k: bits(v) for k, v in held.items()}, status=status,
                   words=words, in_domain=valid, bracket=[lo, hi], precision=int(precision))


def witness(row):
    c = Q(decode(row["held"]["scale"]))
    p = Q(decode(row["held"]["shape2"]))
    ratios = [Q(decode(x))/c for x in row["inputs"]]
    if row["family"] == "invburr":
        ratios = [1/r for r in ratios]
    logs = [log_box(r, r, 144) for r in ratios]
    grid = 1 << 120
    powers = [(Q(int(mp.floor(mp.exp(number(p*l))*grid))-1, grid),
               Q(int(mp.ceil(mp.exp(number(p*h))*grid))+1, grid)) for l, h in logs]
    terms = [log_box(1+l, 1+h, 96) for l, h in powers]
    return "⟨" + ",".join(vector(map(box, v)) for v in (logs, powers, terms)) + "⟩"


def guards(rows):
    yield "import UnivariateML.Family.BurrRateCheck"
    yield "open UnivariateML.BurrRate.Check"
    for i, row in enumerate(rows):
        if row["status"] == "invalid_input":
            continue
        n = len(row["inputs"])
        xs = vector(int(w, 16) for w in row["inputs"])
        yield f"private def x{i} : Fin {n} → ℕ := {xs}"
        with mp.workprec(320):
            yield f"private def w{i} : Witness {n} := {witness(row)}"
        inverse = str(row["family"] == "invburr").lower()
        p, c = (int(row["held"][k], 16) for k in ("shape2", "scale"))
        overflow = row["status"] == "out_of_range"
        a = int(bits(math.inf) if overflow else row["words"][0], 16)
        wrong = a - 1 if overflow else a ^ 1
        pred = f"Accept {inverse} 16 48 x{i} {p} {c}"
        yield f"#guard decide ({pred} w{i} {a})"
        yield f"#guard !decide ({pred} w{i} {wrong})"
        yield f"#guard !decide ({pred} ({{w{i} with terms := w{i}.logs}}) {a})"
        yield f"#guard !decide (Accept {inverse} 16 48 x{i} 0 {c} w{i} {a})"
        yield f"#guard !decide (Accept {inverse} 16 48 x{i} {p} 0 w{i} {a})"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--output", type=Path)
    parser.add_argument("--lean", action="store_true")
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
    if args.lean and args.campaign:
        parser.error("The extreme campaign exceeds the replay witness budget")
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
