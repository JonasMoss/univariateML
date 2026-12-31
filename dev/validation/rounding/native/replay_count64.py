"""Feed native coefficient words and their neighbours to Lean cut checks."""
from fractions import Fraction
import math
from pathlib import Path
import subprocess
import sys

from check_count64 import HERE, line, variants
from count_nb import _log_bounds
from verifier import bits, cell, decode


def boxes(xs, pair):
    # Generate rational proposals. Lean checks each one by Taylor bounds
    # for exp, independently of Python's atanh and the C++ logarithm.
    mean = Fraction(sum(xs), len(xs))
    for i, z in enumerate(pair):
        for cut in (cell(z).lower, cell(z).upper):
            r = mean*cut/(1-cut) if i else cut
            lo, hi = _log_bounds(1+mean/r, 96)
            yield f"⟨{lo-1}/2^96, {hi+1}/2^96⟩"


def replay(exe):
    cases = [(family, xs) for family in ("pig", "nbinom")
             for xs in [(0, 4), (0,)*13+(2,)*3, (0,)*13+(3,)*7,
                        *((0, 1, 2, k) for k in (4, 8, 16, 32))]]
    raw = subprocess.check_output([exe], text=True,
                                  input="".join(line(f, xs, (0., 0.)) for f, xs in cases))
    source = ["import UnivariateML.Family.PigJoint",
              "import UnivariateML.Family.NegBinomialCut", "open UnivariateML"]
    for j, ((family, xs), response) in enumerate(zip(cases, raw.splitlines(), strict=True)):
        _, first, second = response.split()
        pair = decode(first), decode(second)
        if not all(0 < z < math.inf for z in pair):
            raise AssertionError(response)
        source.append(f"private def x{j} : Fin {len(xs)} → ℕ := !{list(xs)}")
        for candidate in list(variants(pair))[1:]:
            a, b = (int(bits(z), 16) for z in candidate)
            if family == "pig":
                check = f"PigCut.Joint x{j} {a} {b}"
            else:
                check = f"NegBinomial.Cut.Accept x{j} 8 36 {a} {b} " + " ".join(boxes(xs, candidate))
            negate = "" if candidate == pair else "!"
            source.append(f"#guard {negate}decide ({check})")
    subprocess.run(["lean", "--stdin"], input="\n".join(source)+"\n", text=True,
                   cwd=HERE.parents[2]/"lean", check=True)
    print("Lean accepted", len(cases), "pairs and rejected", 4*len(cases), "alterations")


if __name__ == "__main__":
    replay(Path(sys.argv[1]).resolve())
