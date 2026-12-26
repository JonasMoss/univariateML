"""Compare native Pareto and power fits with Arb and replay C++ witnesses."""
import argparse
from collections import Counter
from fractions import Fraction
import json
import math
from pathlib import Path
import random
import subprocess
import sys

from flint import arb, ctx

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from held import dyadic
from transformed import verify
from verifier import bits, cell, decode

PARAMETERS = {"pareto": ("b", "a"), "power": ("alpha", "beta")}
TINY, LAST = math.ulp(0.), sys.float_info.max


def samples():
    for xs in ([1.], [1., 1.], [2., .5, 1.], [TINY, LAST], [LAST, TINY],
               [TINY, 2*TINY], [math.nextafter(LAST, 0.), LAST],
               [math.nextafter(1., 0.), 1.], [1., math.nextafter(1., 2.)]):
        yield "edge", xs
    rng = random.Random(902)
    for n in (2, 4, 10, 24):
        for _ in range(3):
            yield "ordinary", [rng.uniform(.125, 4.) for _ in range(n)]
            yield "wide", [math.ldexp(rng.uniform(.5, 1.), rng.randint(-1073, 1024))
                           for _ in range(n)]


def cases(family):
    endpoint, shape = PARAMETERS[family]
    extreme = min if family == "pareto" else max
    outward = 0. if family == "pareto" else math.inf
    for group, xs in samples():
        bound = extreme(xs)
        v = math.nextafter(bound, outward)
        yield group, xs, {}
        yield group, xs, {endpoint: bound}
        if 0 < v < math.inf:
            yield group, xs, {endpoint: v}
        yield group, xs, {shape: TINY if xs[0] <= 1. else LAST}
    yield "invalid", [], {}
    yield "invalid", [.5, 2.], {endpoint: 1.}
    for bad in (0., -0., -.5, math.inf, math.nan):
        yield "invalid", [1., bad], {}
        yield "invalid", [1.], {endpoint: bad}
        yield "invalid", [1.], {shape: bad}


def check_logs(xs, bound, shape, precision, logs):
    # Arb checks each emitted integer enclosure independently of the
    # transformed model oracle. Exact fractions check the aggregate cell.
    if not precision or len(logs) != 2*len(xs):
        raise AssertionError((precision, logs))
    with ctx.workprec(precision + 128):
        for x, lo, hi in zip(xs, logs[::2], logs[1::2], strict=True):
            a, b = sorted((Fraction(x), Fraction(bound)))
            z = (dyadic(b)/dyadic(a)).log()
            if not arb((lo, -precision)) <= z <= arb((hi, -precision)):
                raise AssertionError((x, bound, lo, hi, z))
    n = len(xs) << precision
    if cell(shape).decide(Fraction(n, sum(logs[1::2])),
                          Fraction(n, sum(logs[::2]))) != "certified":
        raise AssertionError((xs, bound, shape))


def check(exe):
    items = [(family, *case) for family in PARAMETERS for case in cases(family)]
    lines = []
    for family, _, xs, h in items:
        key, v = next(iter(h.items()), ("joint", 0.))
        lines.append(" ".join([family, key, bits(v), *map(bits, xs)]))
    out = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (family, group, xs, h), raw in zip(items, out.splitlines(), strict=True):
        status, endpoint, shape, precision, *bounds = raw.split()
        precision, logs = int(precision), list(map(int, bounds))
        reference = verify(xs, family, held=h)
        expected = reference.get("decision", reference["outcome"])
        names = PARAMETERS[family]
        words = ["-", "-"]
        if expected == "certified":
            words = [bits(h[k]) if k in h else reference["coefficients"][k]["candidate"]
                     for k in names]
        if (status, [endpoint, shape]) != (expected, words) or status == "inconclusive":
            raise AssertionError((raw, reference))
        if status == "certified" and names[1] not in h:
            check_logs(xs, decode(endpoint), decode(shape), precision, logs)
        elif precision or logs:
            raise AssertionError(raw)
        yield dict(group=group, family=family, inputs=list(map(bits, xs)),
                   held={k: bits(v) for k, v in h.items()}, status=status, words=words,
                   precision=precision, logs=logs)


def vector(items):
    return "fun i => #[" + ", ".join(map(str, items)) + "][i.val]'i.isLt"


def guards(rows):
    yield "import UnivariateML.Family.ParetoPowerCheck"
    yield "open UnivariateML.Endpoint.ParetoPower.Check UnivariateML.Generic.RationalExp"
    for i, r in enumerate(rows):
        if r["status"] == "invalid_input":
            continue
        family, h = r["family"], r["held"]
        endpoint, shape = PARAMETERS[family]
        n = len(r["inputs"])
        xs = f"x{i}"
        words = vector(int(w, 16) for w in r["inputs"])
        yield f"private def {xs} : Fin {n} → ℕ := {words}"
        if r["status"] == "unbounded":
            w = int(h.get(endpoint, r["inputs"][0]), 16)
            yield f"#guard decide (Unbounded {xs} {w})"
            yield f"#guard !decide (Unbounded {xs} {w ^ 1})"
            continue
        e, s = (int(w, 16) for w in r["words"])
        mode = "heldEndpoint" if endpoint in h else "heldShape" if shape in h else "joint"
        z = "(fun _ => ⟨0,0⟩)"
        if r["precision"]:
            q = 1 << r["precision"]
            bounds = r["logs"]
            z = vector(f"⟨{lo}/{q},{hi}/{q}⟩" if lo or hi else "⟨0,0⟩"
                       for lo, hi in zip(bounds[::2], bounds[1::2], strict=True))
            yield f"private def z{i} : Fin {n} → Box := {z}"
            z = f"z{i}"
        pred = f"Accept .{family} .{mode} 16 40 {xs}"
        yield f"#guard decide ({pred} {z} {e} {s})"
        if endpoint not in h:
            yield f"#guard !decide ({pred} {z} {e ^ 1} {s})"
        if shape not in h:
            yield f"#guard !decide ({pred} {z} {e} {s ^ 1})"
            yield f"#guard !decide ({pred} (fun _ => ⟨0,0⟩) {e} {s})"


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
        subprocess.run(["lean", "--stdin"], input=source, text=True, check=True,
                       cwd=HERE.parents[2]/"lean")
        print("Lean:", source.count("#guard decide"), "accepted,",
              source.count("#guard !decide"), "rejected")
    if args.output:
        args.output.write_text("".join(json.dumps(r, sort_keys=True)+"\n" for r in rows))
