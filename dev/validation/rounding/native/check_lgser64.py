"""Check native logarithmic-series fits and replay their witnesses in Lean."""
import argparse
from collections import Counter
import json
from pathlib import Path
import random
import subprocess
import sys

from flint import arb, ctx

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from held import dyadic
from transformed import verify
from verifier import cell, decode


def cases():
    for xs in ([], [0], [-1], [2, 0], [1, -(2**63)]):
        yield "invalid", xs
    for n in (1, 2, 7, 64):
        yield "ones", [1]*n
        yield "near_one", [1]*(n-1)+[2]
    for x in (2**31-1, 2**53, 2**63-1):
        yield "large", [x]
        yield "large", [1, x, x, x]
    # For n = 21 these adjacent totals straddle the model mean times n
    # at 1-2^-54. Even the two differing observations coincide as doubles.
    for total in (10106943542199463, 10106943542199464):
        yield "transition", [1]*20+[total-20]
    for x in range(481283025819018, 481283025819027):
        yield "transition", [x]
    rng = random.Random(909)
    for n in (1, 2, 5, 17, 32):
        for _ in range(6):
            yield "ordinary", [rng.randrange(1, 64) for _ in range(n)]
            yield "wide", [rng.randrange(1, 2**rng.randrange(1, 64)) for _ in range(n)]


def check_cut(xs, cut, p, lower):
    bits, lo, hi = p
    if cut >= 1 and not lower and p == [0, 0, 0]:
        return
    if not (bits and 0 < cut < 1):
        raise AssertionError((cut, p))
    with ctx.workprec(bits+128):
        u = -dyadic(1-cut).log()
        if not arb((lo, -bits)) <= u <= arb((hi, -bits)):
            raise AssertionError((cut, p, u))
    k = (len(xs)*cut.numerator) << bits
    scale = sum(xs)*(cut.denominator-cut.numerator)
    if not (lo*scale > k if lower else hi*scale < k):
        raise AssertionError((xs, cut, p))


def check(exe):
    items = list(cases())
    lines = [" ".join(map(str, xs)) for _, xs in items]
    out = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (group, xs), line in zip(items, out.splitlines(), strict=True):
        status, *data = line.split()
        ref = verify(xs, "lgser")
        if status != ref.get("decision", ref["outcome"]) or status == "inconclusive":
            raise AssertionError((line, ref))
        row = dict(group=group, inputs=xs, status=status)
        if status == "certified":
            word, valid, *probes = data
            if (word != ref["coefficients"]["theta"]["candidate"] or
                    valid != str(int(ref["candidate_in_domain"]))):
                raise AssertionError((line, ref))
            c = cell(decode(word))
            left, right = list(map(int, probes[:3])), list(map(int, probes[3:]))
            check_cut(xs, c.lower, left, True)
            check_cut(xs, c.upper, right, False)
            row.update(word=word, in_domain=bool(int(valid)), lower=left, upper=right)
        elif data:
            raise AssertionError(line)
        yield row


def box(p):
    bits, lo, hi = p
    return f"⟨{lo}/{1 << bits}, {hi}/{1 << bits}⟩"


def guards(rows):
    yield "import UnivariateML.Family.LogSeriesCheck"
    yield "open UnivariateML.LogSeries.Check"
    for j, r in enumerate(rows):
        if r["status"] == "invalid_input":
            continue
        xs = r["inputs"]
        vector = "fun i => #[" + ", ".join(map(str, xs)) + "][i.val]'i.isLt"
        yield f"private def x{j} : Fin {len(xs)} → ℕ := {vector}"
        if r["status"] == "unattained":
            yield f"#guard decide (Boundary x{j})"
            yield f"#guard !decide (Accept 16 40 x{j} 0 ⟨0,0⟩ ⟨0,0⟩)"
            continue
        w = int(r["word"], 16)
        pred = f"Accept 16 40 x{j}"
        l, u = box(r["lower"]), box(r["upper"])
        yield f"#guard decide ({pred} {w} {l} {u})"
        for bad in (w-1, w+1):
            yield f"#guard !decide ({pred} {bad} {l} {u})"
        yield f"#guard !decide ({pred} {w} ⟨0,0⟩ {u})"
        if r["upper"][0]:
            yield f"#guard !decide ({pred} {w} {l} ⟨0,0⟩)"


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
