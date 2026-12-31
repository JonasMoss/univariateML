"""Cross-check the held Lomax pilot and replay native words in Lean."""
import argparse
from collections import Counter
from fractions import Fraction
import json
import math
from pathlib import Path
import random
import subprocess
import sys

from mpmath import mp

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from replay_kumar import box, vector
from transformed import verify
from verifier import bits, cell, decode, OVERFLOW


def cases():
    rng = random.Random(912)
    for key in ("lambda", "kappa"):
        for xs in ([1.], [.5, .5], [.125, .25, 4.], [1., math.nextafter(1., 2.)]):
            yield "small", xs, {key: .75}
        for n in (1, 2, 4, 10, 24):
            for _ in range(8):
                yield "ordinary", [rng.random()*10 for _ in range(n)], {key: rng.random()*4}
                def wide():
                    return math.ldexp(rng.uniform(.5, 1.), rng.randint(-1073, 1024))
                yield "wide", [wide() for _ in range(n)], {key: wide()}
        tiny, last = math.ulp(0.), sys.float_info.max
        for v in (tiny, last):
            for xs in ([tiny], [1.], [last], [tiny, last], [last, tiny]):
                yield "extreme", xs, {key: v}
        for x in (2.**-1024, math.nextafter(2.**-1024, 1.)):
            yield "overflow", [x], {key: 1.}
        yield "invalid", [], {key: 1.}
        for bad in (0., -0., -.5, math.inf, math.nan):
            yield "invalid", [1., bad], {key: 1.}
            yield "invalid", [1.], {key: bad}
    x = 2.**52
    for v in (math.nextafter(x, 0.), x, math.nextafter(x, math.inf)):
        yield "tie", [v], {"kappa": 2.**1023}


def exact_rate(xs, kappa, word):
    def score(cut):
        return len(xs) - (1 + Fraction(kappa))*sum(
            cut*Fraction(x)/(1 + cut*Fraction(x)) for x in xs)
    if word == "-":
        return score(OVERFLOW) >= 0
    c = cell(decode(word))
    return c.compare(score(c.lower), score(c.upper))


def check(exe):
    items = list(cases())
    requests = [" ".join([k, bits(v), *map(bits, xs)]) for _, xs, h in items
                for k, v in h.items()]
    out = subprocess.check_output([exe], input="\n".join(requests)+"\n", text=True)
    for (group, xs, held), raw in zip(items, out.splitlines(), strict=True):
        status, word, domain = raw.split()
        ref = verify(xs, "lomax", held=held)
        expected = ref.get("decision", ref["outcome"])
        free = "lambda" if "kappa" in held else "kappa"
        target = ref["coefficients"][free]["candidate"] if expected == "certified" else "-"
        valid = expected == "certified" and ref["candidate_in_domain"]
        if (status, word, domain) != (expected, target, str(int(valid))) or status == "inconclusive":
            raise AssertionError((group, xs, held, raw, ref))
        if "kappa" in held and group != "invalid" and not exact_rate(xs, held["kappa"], word):
            raise AssertionError((xs, held, raw))
        yield dict(group=group, inputs=list(map(bits, xs)), status=status, word=word,
                   held={k: bits(v) for k, v in held.items()}, in_domain=valid)


def guards(rows):
    yield "import UnivariateML.Family.LomaxHeldCheck"
    yield "open UnivariateML.Lomax.Check UnivariateML.Generic.RationalExp"
    for row in rows:
        if row["status"] == "invalid_input":
            continue
        key, v = next(iter(row["held"].items()))
        # Array lookup avoids elaborating deeply nested Fin.cons terms.
        words = [str(int(w, 16)) for w in row["inputs"]]
        xs = f"(fun i : Fin {len(words)} => #[{', '.join(words)}][i.val]'i.isLt)"
        if row["status"] == "out_of_range":
            pred = "RateOverflow" if key == "kappa" else "ShapeOverflow"
            yield f"#guard decide ({pred} {xs} {int(v, 16)})"
            continue
        held, free = int(v, 16), int(row["word"], 16)
        if key == "lambda":
            if row["group"] != "small":
                continue
            with mp.workprec(200):
                z = vector(box(mp.log1p(mp.mpf(decode(v))*decode(w)), 100)
                           for w in row["inputs"])
            pred = f"HeldRate 6 36 {xs} {z} {held}"
            yield f"#guard !decide (HeldRate 6 36 {xs} (fun _ => ⟨0,0⟩) {held} {free})"
            yield f"#guard decide ({pred} {free})"
            yield f"#guard !decide ({pred} {free ^ 1})"
        else:
            yield f"#guard decide (HeldShape {xs} {free} {held})"
            yield f"#guard !decide (HeldShape {xs} {free ^ 1} {held})"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--lean", action="store_true")
    parser.add_argument("--output", type=Path)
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
