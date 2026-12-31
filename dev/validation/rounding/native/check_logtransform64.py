"""Check log-normal and logit-normal C++ coefficients and replay in Lean."""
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
from verifier import bits

PARAMETERS = {"lnorm": ("meanlog", "sdlog"), "logitnorm": ("mu", "sigma")}
TINY, LAST = math.ulp(0.), sys.float_info.max
BELOW = math.nextafter(1., 0.)


def samples(odds):
    zero, high = (.5, BELOW) if odds else (1., LAST)
    for xs in ([zero], [zero, zero], [.25, .25], [TINY, high], [high, TINY],
               [TINY, 2*TINY], [math.nextafter(high, 0.), high],
               [math.nextafter(zero, 0.), zero], [zero, math.nextafter(zero, 2.)],
               [.25, .5, .75] if odds else [.25, 2., 2.],
               [.25, math.nextafter(.75, 1.)] if odds else [.5, math.nextafter(2., 1.)]):
        yield "edge", xs
    if not odds:
        # The product is 1 - 2^-104. The exact mean is nonzero.
        yield "cancellation", [1. - 2.**-52, 1. + 2.**-52]
    rng = random.Random(913)
    for n in (2, 4, 10, 24):
        for _ in range(2):
            yield "ordinary", [rng.uniform(.001, .999 if odds else 4.) for _ in range(n)]
            yield "wide", [math.ldexp(rng.uniform(.5, 1.), rng.randint(-1073, 0 if odds else 1024))
                           for _ in range(n)]


def cases(family):
    loc, sd = PARAMETERS[family]
    odds = family == "logitnorm"
    zero = .5 if odds else 1.
    for group, xs in samples(odds):
        yield group, xs, {}
        yield group, xs, {loc: -.875}
        yield group, xs, {sd: TINY if xs[0] <= .25 else LAST}
    for c in (0., -0., TINY, -TINY, LAST, -LAST):
        yield "hold", [zero], {loc: c}
    yield "hold", [.25], {loc: math.log(1./3. if odds else .25)}
    yield "invalid", [], {}
    for bad in (0., -0., -.5, math.inf, math.nan):
        yield "invalid", [.5, bad], {}
        yield "invalid", [.5], {sd: bad}
    for bad in (math.inf, math.nan):
        yield "invalid", [.5], {loc: bad}
    if odds:
        yield "invalid", [.5, 1.], {}


def check_logs(xs, odds, precision, logs):
    if not precision or len(logs) != 2*len(xs):
        raise AssertionError((precision, logs))
    with ctx.workprec(precision + 128):
        for x, lo, hi in zip(xs, logs[::2], logs[1::2], strict=True):
            q = Fraction(x)
            z = (dyadic(q)/dyadic(1-q)).log() if odds else dyadic(q).log()
            if not arb((lo, -precision)) <= z <= arb((hi, -precision)):
                raise AssertionError((x, lo, hi, z))


def check(exe):
    items = [(family, *case) for family in PARAMETERS for case in cases(family)]
    lines = []
    for family, _, xs, h in items:
        key, v = next(iter(h.items()), ("joint", 0.))
        lines.append(" ".join([family, key, bits(v), *map(bits, xs)]))
    out = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (family, group, xs, h), raw in zip(items, out.splitlines(), strict=True):
        status, loc, sd, precision, *bounds = raw.split()
        precision, logs = int(precision), list(map(int, bounds))
        reference = verify(xs, family, held=h)
        expected = reference.get("decision", reference["outcome"])
        words = ["-", "-"]
        if expected == "certified":
            words = [bits(h[k]) if k in h else reference["coefficients"][k]["candidate"]
                     for k in PARAMETERS[family]]
        if (status, [loc, sd]) != (expected, words) or status == "inconclusive":
            raise AssertionError((raw, reference))
        if status == "certified":
            check_logs(xs, family == "logitnorm", precision, logs)
        elif precision or logs:
            raise AssertionError(raw)
        yield dict(group=group, family=family, inputs=list(map(bits, xs)),
                   held={k: bits(v) for k, v in h.items()}, status=status, words=words,
                   precision=precision, logs=logs)


def vector(items):
    return "fun i => #[" + ", ".join(map(str, items)) + "][i.val]'i.isLt"


def guards(rows):
    yield "import UnivariateML.Family.LogTransformCheck"
    yield "open UnivariateML.LogTransformCheck UnivariateML.Generic.RationalExp"
    for i, r in enumerate(rows):
        if r["status"] == "invalid_input":
            continue
        family, h = r["family"], r["held"]
        loc, sd = PARAMETERS[family]
        n = len(r["inputs"])
        xs = f"x{i}"
        words = vector(int(w, 16) for w in r["inputs"])
        yield f"private def {xs} : Fin {n} → ℕ := {words}"
        mode = "heldLoc" if loc in h else "heldScale" if sd in h else "joint"
        if r["status"] == "unbounded":
            w = int(h.get(loc, "0"), 16)
            yield f"#guard decide (Collapse .{family} .{mode} {xs} {w})"
            yield f"#guard !decide (Collapse .{family} .heldScale {xs} {w})"
            continue
        mu, sigma = (int(w, 16) for w in r["words"])
        q = 1 << r["precision"]
        bounds = r["logs"]
        z = vector(f"⟨{lo}/{q},{hi}/{q}⟩" if lo or hi else "⟨0,0⟩"
                   for lo, hi in zip(bounds[::2], bounds[1::2], strict=True))
        yield f"private def z{i} : Fin {n} → Box := {z}"
        pred = f"Accept .{family} .{mode} 16 40 {xs}"
        yield f"#guard decide ({pred} z{i} {mu} {sigma})"
        if loc not in h:
            yield f"#guard !decide ({pred} z{i} {mu ^ 1} {sigma})"
        if sd not in h:
            yield f"#guard !decide ({pred} z{i} {mu} {sigma ^ 1})"
        yield f"#guard !decide ({pred} (fun _ => ⟨1,0⟩) {mu} {sigma})"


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
