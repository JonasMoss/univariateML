"""Cross-check gamma-family words and shape brackets, then replay in Lean."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import json
import math
from pathlib import Path
import random
import subprocess
import sys

from flint import ctx
from mpmath import mp

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from exact import nearest
from transformed import PARAMS, verify
from transformed_gamma import targets
from verifier import OVERFLOW, bits, cell, decode

FAMILIES = ("gamma", "invgamma", "lgamma", "naka")
TINY, TOP = math.ulp(0.), sys.float_info.max
UP = math.nextafter(1., 2.)


def cases(family):
    shape, other = PARAMS[family]
    rng = random.Random(921)
    start = 1.01 if family == "lgamma" else .01
    samples = [
        ("basic", [1.25, 2., 6.]),
        ("basic", [5., 2.]),
        ("constant", [2.]),
        ("constant", [3., 3.]),
        ("edge", [UP if family == "lgamma" else TINY, 2., TOP]),
        ("adjacent", [2., math.nextafter(2., 3.)]),
    ]
    for n in (3, 5, 12):
        samples.append(("random", [rng.uniform(start, 8.) for _ in range(n)]))
    for group, xs in samples:
        for hold in ({}, {shape: 1.25}, {other: .625}):
            yield group, xs, hold
    if family == "gamma":
        # The scale is halfway between two words. Test both parity cases.
        yield "tie", [1., UP], {shape: 1.}
        yield "tie", [UP, math.nextafter(UP, 2.)], {shape: 1.}
        yield "range", [TINY], {shape: 2.}
        yield "range", [TOP], {shape: .5}
    if family == "invgamma":
        yield "range", [TINY], {shape: .5}
        yield "range", [TOP], {shape: 2.}
    if family == "naka":
        yield "constant", [2.], {other: 4.}
        yield "adjacent", [2.], {other: math.nextafter(4., 5.)}
        yield "range", [TINY], {shape: 1.}
        yield "range", [TOP], {shape: 1.}
    if family == "lgamma":
        yield "invalid", [1., 2.], {}
        yield "range", [TOP], {shape: TINY}
        yield "range", [UP], {shape: TOP}
    if family == "gamma":
        yield "shape_overflow", [TOP], {other: TINY}
    elif family == "invgamma":
        yield "shape_overflow", [TINY], {other: TOP}
    elif family == "lgamma":
        yield "shape_overflow", [TOP], {other: TOP}
    yield "invalid", [], {}
    for bad in (0., -0., -.5, math.inf, math.nan):
        yield "invalid", [2., bad], {}
        yield "invalid", [2.], {shape: bad}
        yield "invalid", [2.], {other: bad}


def check_bracket(xs, family, held, word, lo, hi):
    shape = PARAMS[family][0]
    overflow = word == bits(math.inf)
    fits = lo >= OVERFLOW if overflow else cell(decode(word)).decide(lo, hi) == "certified"
    if lo <= 0 or lo > hi or not fits:
        raise AssertionError((family, xs, held, word, lo, hi))
    if shape in held:
        if not lo == hi == Q(held[shape]):
            raise AssertionError((held, lo, hi))
        return
    # The public words and the sign of each score probe are separate checks.
    for prec in (256, 512, 1024, 2048, 4096):
        with ctx.workprec(prec):
            _, scores, _ = targets(family, sorted(xs), held)
            signs = scores[shape](lo), scores[shape](hi)
            if signs == (1, -1):
                return
            if None not in signs:
                break
    raise AssertionError((family, xs, held, lo, hi, signs))


def check(exe):
    items = [(f, *case) for f in FAMILIES for case in cases(f)]
    lines = []
    for family, _, xs, hold in items:
        key, value = next(iter(hold.items()), ("joint", 0.))
        lines.append(" ".join([family, key, bits(value), *map(bits, xs)]))
    output = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (family, group, xs, hold), line in zip(items, output.splitlines(), strict=True):
        status, a, b, domain, l, r, precision = line.split()
        ref = verify(xs, family, held=hold)
        expected = ref.get("decision", ref["outcome"])
        words = ["-", "-"]
        if expected == "certified":
            words = [bits(hold[k]) if k in hold else ref["coefficients"][k]["candidate"]
                     for k in PARAMS[family]]
        valid = expected == "certified" and ref["candidate_in_domain"]
        if (status, [a, b], domain) != (expected, words, str(int(valid))):
            raise AssertionError((family, xs, hold, line, ref))
        if status in ("certified", "out_of_range"):
            # Use the lower bracket endpoint to propose a shape word and
            # require the entire native interval to fit the same cell.
            word = a if status == "certified" else bits(nearest(Q(l)))
            check_bracket(xs, family, hold, word, Q(l), Q(r))
        elif Q(l) or Q(r) or status == "inconclusive":
            raise AssertionError(line)
        yield dict(group=group, family=family, inputs=list(map(bits, xs)),
                   held={k: bits(v) for k, v in hold.items()}, status=status,
                   words=words, in_domain=valid, bracket=[l, r], precision=int(precision))


def vector(items):
    return "fun i => #[" + ", ".join(map(str, items)) + "][i.val]'i.isLt"


def number(x):
    return mp.mpf(x.numerator)/x.denominator


def log_box(lo, hi, precision=112):
    # Lean checks both endpoints. Neither mpmath nor the generator is trusted.
    scale = 1 << precision
    a = int(mp.floor(mp.log(number(lo))*scale)) - 1
    b = int(mp.ceil(mp.log(number(hi))*scale)) + 1
    return Q(a, scale), Q(b, scale)


def box(interval):
    a, b = interval
    return f"⟨{a},{b}⟩"


def probe(t):
    shifts = 256 if t < 256 else 0
    return (f"⟨{t},{shifts},{box(log_box(t, t))},"
            f"{box(log_box(t+shifts, t+shifts))}⟩")


def witness(r):
    family, held = r["family"], r["held"]
    other = PARAMS[family][1]
    xs = [Q(decode(x)) for x in r["inputs"]]
    # Adjacent observations can have a Jensen gap near 2^-106. The
    # bracket sign needs extra bits beyond those lost to cancellation.
    prec = 264 if r["precision"] > 160 else 112
    if family == "lgamma":
        # For the second log keep uncertainty in the inner log.
        ys = [log_box(x, x, prec + 32) for x in xs]
    else:
        values = {"gamma": lambda x: x, "invgamma": lambda x: 1/x,
                  "naka": lambda x: x*x}
        ys = [(y, y) for y in map(values[family], xs)]
    zs = [log_box(lo, hi, prec) for lo, hi in ys]
    if other in held:
        lo = hi = Q(decode(held[other]))
    else:
        lo, hi = (sum(end)/len(xs) for end in zip(*ys))
    center = box(log_box(lo, hi, prec))
    left, right = (probe(Q(t)) for t in r["bracket"])
    return (f"⟨{vector(map(box, ys))}, {vector(map(box, zs))}, "
            f"{center}, {left}, {right}⟩")


def guards(rows):
    yield "import UnivariateML.Family.GammaCheck"
    yield "import UnivariateML.Family.GammaCollapse"
    yield "open UnivariateML.Gamma.Check UnivariateML.Generic.RationalExp"
    for i, r in enumerate(rows):
        if r["status"] == "invalid_input":
            continue
        family, h = r["family"], r["held"]
        shape, other = PARAMS[family]
        n = len(r["inputs"])
        xs = vector(int(w, 16) for w in r["inputs"])
        yield f"private def x{i} : Fin {n} → ℕ := {xs}"
        if r["status"] == "unbounded":
            if h:
                b = int(h[other], 16)
                yield f"#guard decide (NakaConstant x{i} {b})"
                yield f"#guard !decide (NakaConstant x{i} {b ^ 1})"
            else:
                yield f"#guard decide (Constant .{family} x{i})"
                yield f"#guard !decide (Constant .{family} (fun _ : Fin {n} => 0))"
            continue
        with mp.workprec(320):
            yield f"private def w{i} : Witness {n} := {witness(r)}"
        mode = "heldShape" if shape in h else "heldOther" if other in h else "joint"
        if r["status"] == "out_of_range":
            # The sentinel denotes absence of a finite nearest-even result.
            a = int(bits(nearest(Q(r["bracket"][0]))), 16)
            b = int(h.get(other, bits(math.inf)), 16)
        else:
            a, b = (int(w, 16) for w in r["words"])
        degree = 80 if r["precision"] > 160 else 40
        pred = f"Accept .{family} .{mode} 16 {degree} x{i}"
        yield f"#guard decide ({pred} w{i} {a} {b})"
        if shape not in h:
            wrong = a - 1 if a == int(bits(math.inf), 16) else a ^ 1
            yield f"#guard !decide ({pred} w{i} {wrong} {b})"
            bad = f"({{w{i} with right := w{i}.left}})"
            yield f"#guard !decide ({pred} {bad} {a} {b})"
        if other not in h:
            wrong = b - 1 if r["status"] == "out_of_range" else b ^ 1
            yield f"#guard !decide ({pred} w{i} {a} {wrong})"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--output", type=Path)
    parser.add_argument("--lean", action="store_true")
    args = parser.parse_args()
    rows = list(check(args.exe.resolve()))
    print(len(rows), Counter(r["status"] for r in rows))
    if args.lean:
        source = "\n".join(guards(rows))+"\n"
        subprocess.run(["lean", "--stdin"], text=True, input=source, check=True,
                       cwd=HERE.parents[2]/"lean")
        print("Lean:", source.count("#guard decide"), "accepted,",
              source.count("#guard !decide"), "rejected")
    if args.output:
        args.output.write_text("".join(json.dumps(r, sort_keys=True)+"\n" for r in rows))
