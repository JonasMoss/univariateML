"""Compare beta fits with Arb and replay the native corners in Lean."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import json
import math
from pathlib import Path
import random
import subprocess

from check_gamma64 import HERE, bits, box, decode, log_box, mp, vector, verify

SHAPES = ("shape1", "shape2")


def cases():
    rng = random.Random(921)
    samples = [
        ("basic", [.1, .4]),
        ("symmetric", [.25, .75]),
        ("constant", [.25]),
        ("constant", [.5, .5]),
        ("edge", [math.ulp(0.), .125, math.nextafter(1., 0.)]),
        ("adjacent", [.5, math.nextafter(.5, 1.)]),
        ("close", [.49, .5, .51]),
    ]
    for n in (2, 3, 5, 12):
        samples.append(("random", [rng.random() for _ in range(n)]))
    for group, xs in samples:
        for hold in ({}, {"shape1": 1.25}, {"shape2": .625}):
            yield group, xs, hold
    for bad in (0., -0., -1., math.inf, math.nan):
        for key in SHAPES:
            yield "invalid", [.25], {key: bad}
    for bad in (0., -0., -1., 1., 2., math.inf, math.nan):
        yield "invalid", [.25, bad], {}
    yield "invalid", [], {}


def campaign():
    rng = random.Random(9031)
    samples = [[.125, .25, .5, .75], [.25, .75], [.5, math.nextafter(.5, 1.)],
               [math.nextafter(1., 0.), .125], [math.ulp(0.), .5]]
    for n in (2, 3, 10, 32):
        samples.extend([rng.uniform(.001, .999) for _ in range(n)] for _ in range(25))
    for xs in samples:
        for hold in ({}, {"shape1": 1.25}, {"shape2": .625}):
            yield "campaign", xs, hold


def check(exe, stress=False):
    items = list(campaign() if stress else cases())
    lines = []
    for _, xs, hold in items:
        key, value = next(iter(hold.items()), ("joint", 0.))
        lines.append(" ".join([key, bits(value), *map(bits, xs)]))
    output = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (group, xs, hold), line in zip(items, output.splitlines(), strict=True):
        status, a, b, domain, *rect = line.split()
        ref = verify(xs, "beta", held=hold)
        expected = ref.get("decision", ref["outcome"])
        words = ["-", "-"]
        if expected == "certified":
            words = [bits(hold[k]) if k in hold else ref["coefficients"][k]["candidate"]
                     for k in SHAPES]
        valid = expected == "certified" and ref["candidate_in_domain"]
        if (status, [a, b], domain) != (expected, words, str(int(valid))):
            raise AssertionError((group, xs, hold, line, ref))
        if status != "certified" and any(map(Q, rect)):
            raise AssertionError(line)
        yield dict(group=group, inputs=list(map(bits, xs)), status=status,
                   reference=ref.get("decision", ref["outcome"]),
                   held={k: bits(v) for k, v in hold.items()}, words=words, rectangle=rect)


def witness(row, precision):
    def log(t):
        return box(log_box(t, t, precision))

    def corner(a, b):
        return f"⟨{a},{b},{log(a+256)},{log(b+256)},{log(a+b+256)}⟩"

    l, v, h, w = map(Q, row["rectangle"])
    xs = [Q(decode(x)) for x in row["inputs"]]
    return (f"⟨{vector(map(log, xs))},{vector(log(1-x) for x in xs)},"
            f"{corner(l,v)},{corner(h,w)}⟩")


def guards(rows):
    yield "import UnivariateML.Family.BetaCheck"
    yield "open UnivariateML.Beta.Check"
    for i, r in enumerate(rows):
        if r["status"] in ("invalid_input", "inconclusive"):
            continue
        n = len(r["inputs"])
        xs = vector(int(w, 16) for w in r["inputs"])
        yield f"private def x{i} : Fin {n} → ℕ := {xs}"
        if r["status"] == "unbounded":
            yield f"#guard decide (Constant x{i})"
            yield f"#guard !decide (Constant (fun _ : Fin {n} => 0))"
            continue
        # The reduced-log path uses a fixed log(2) box. For concentrated
        # fits, use direct Taylor bounds and a finer witness instead.
        large = max(map(Q, r["rectangle"])) > 2**20
        with mp.workprec(320):
            yield f"private def w{i} : Witness {n} := {witness(r, 240 if large else 112)}"
        holds = " ".join(str(k in r["held"]).lower() for k in SHAPES)
        a, b = (int(w, 16) for w in r["words"])
        m, degree = (80, 64) if large else (16, 40)
        pred = f"Accept {holds} {m} {degree} 256 x{i}"
        yield f"#guard decide ({pred} w{i} {a} {b})"
        yield f"#guard !decide ({pred} w{i} {a ^ 1} {b})"
        yield f"#guard !decide ({pred} w{i} {a} {b ^ 1})"
        yield f"#guard !decide ({pred} ({{w{i} with hi := w{i}.lo}}) {a} {b})"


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
