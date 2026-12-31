"""Check both conditional Gompertz fits against Arb and replay exact native brackets."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import json
import math
from pathlib import Path
import random
import subprocess

from check_gamma64 import (HERE, OVERFLOW, TINY, TOP, UP, bits, box, cell,
                           decode, mp, number, vector, verify)


def cases():
    for key in "ab":
        yield "ordinary", [1., 2., 4.], key, .25
        yield "zero", [0., -0.], key, 1.
        yield "mixed", [-0., .5, 1.], key, 1.
        yield "constant", [1., 1.], key, 1.
        yield "adjacent", [1., UP], key, .75
        yield "invalid", [], key, 1.
        for bad in (-1., math.inf, math.nan):
            yield "invalid", [bad, 1.], key, 1.
        for bad in (0., -0., -1., math.inf, math.nan):
            yield "invalid", [1.], key, bad
    yield "face", [1.], "a", 2.
    yield "face", [1.], "a", UP*2
    yield "face", [0., 2., 4.], "a", 1.
    yield "near_face", [1.], "a", math.nextafter(2., 0.)
    yield "subnormal_face", [1., TINY], "a", 2.


def campaign():
    rng = random.Random(905)
    for n in (1, 2, 5, 12):
        for _ in range(10):
            xs = [2**rng.uniform(-5., 5.) for _ in range(n)]
            for key in "ab":
                yield "random", xs, key, 2**rng.uniform(-5., 5.)
    yield "overflow", [TINY], "a", TINY
    yield "overflow", [TINY], "b", TINY
    yield "underflow", [TOP], "b", TOP
    yield "subnormal", [740.], "b", 1.
    yield "cancellation", [1., TINY], "a", 2.
    yield "cancellation", [1.], "b", TINY
    yield "wide", [0., TINY, TOP], "a", TINY
    yield "wide", [0., TINY, TOP], "b", TINY


def check(exe, stress=False):
    items = list(campaign() if stress else cases())
    lines = [" ".join([key, bits(t), *map(bits, xs)]) for _, xs, key, t in items]
    output = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (group, xs, key, t), line in zip(items, output.splitlines(), strict=True):
        status, a, b, domain, lo, hi, precision = line.split()
        ref = verify(xs, "gompertz", held={key: t})
        expected = ref.get("decision", ref["outcome"])
        words = ["-", "-"]
        cuts = (0, 0)
        if expected == "certified":
            words = [bits(t) if k == key else ref["coefficients"][k]["candidate"]
                     for k in "ab"]
            interval = cell(decode(words[1 if key == "a" else 0]))
            cuts = interval.lower, interval.upper
        elif expected == "out_of_range":
            cuts = OVERFLOW, 0
        valid = expected == "certified" and ref["candidate_in_domain"]
        if ((status, [a, b], domain) != (expected, words, str(int(valid))) or
                (Q(lo), Q(hi)) != cuts or status == "inconclusive"):
            raise AssertionError((group, xs, key, t, line, ref))
        yield dict(group=group, family="gompertz", inputs=list(map(bits, xs)),
                   held={key: bits(t)}, status=status, words=words,
                   in_domain=valid, cuts=[lo, hi], precision=int(precision))


def exp_box(t):
    grid = 1 << 120
    y = mp.exp(number(t))*grid
    return box((Q(int(mp.floor(y))-1, grid), Q(int(mp.ceil(y))+1, grid)))


def guards(rows):
    yield "import UnivariateML.Family.GompertzGrowthCheck"
    yield "import UnivariateML.Family.GompertzHazardCheck"
    yield "open UnivariateML.Gompertz UnivariateML.Generic.RationalExp"
    for i, row in enumerate(rows):
        status = row["status"]
        if status == "invalid_input":
            continue
        key, word = next(iter(row["held"].items()))
        fixed = int(word, 16)
        n = len(row["inputs"])
        xs = vector(int(w, 16) for w in row["inputs"])
        yield f"private def x{i} : Fin {n} → ℕ := {xs}"
        if status != "certified":
            pred = {"multiple": "GrowthCheck.Flat", "unbounded": "HazardCheck.Zero",
                    "unattained": "GrowthCheck.Face"}[status]
            yield f"#guard decide ({pred} x{i} {fixed})"
            yield f"#guard !decide ({pred} x{i} 0)"
            continue
        a, b = (int(w, 16) for w in row["words"])
        if key == "a":
            l, h = map(Q, row["cuts"])
            budget = "1 6" if row["group"] == "subnormal_face" else "16 48"
            pred = f"GrowthCheck.Accept {budget} x{i}"
            yield f"#guard decide ({pred} {a} ({l}) ({h}) {b})"
            yield f"#guard !decide ({pred} {a} ({l}) ({h}) {b ^ 1})"
            yield f"#guard !decide ({pred} {a} ({l}) ({l}) {b})"
            yield f"#guard !decide ({pred} 0 ({l}) ({h}) {b})"
        else:
            with mp.workprec(256):
                z = vector(exp_box(Q(decode(word))*Q(decode(x))) for x in row["inputs"])
            yield f"private def z{i} : Fin {n} → Box := {z}"
            pred = f"HazardCheck.Accept 16 48 x{i}"
            yield f"#guard decide ({pred} {b} z{i} {a})"
            yield f"#guard !decide ({pred} {b} z{i} {a ^ 1})"
            yield f"#guard !decide ({pred} {b} (fun _ => ⟨0,0⟩) {a})"
            yield f"#guard !decide ({pred} 0 z{i} {a})"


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
