"""Check native Gumbel and fixed-threshold Fréchet pairs in Lean.

Use the binary64 driver and LEAN_PATH in profiles.md. Python proposes
boxes and probes. Lean checks them on the original input words.
"""
import subprocess
import sys
from decimal import Decimal as D, localcontext
from fractions import Fraction as Q

from check_weibull import GRID, LEAN, box, bracket, logbox, powerbox, probe, vector
from verifier import bits, cell

GUMBEL = [(1., 2., 3.), (-2., 0., 2.), (-1., -1., 0., 1.), (-3., -2., -1.)]
FRECHET = [
    (0., (1., 2., 3.)),
    (-.5, (0., 1., 2., 3.)),
    (1., (2., 3., 4.)),
    (-1., (2.**-53, 1., 2.)),  # rounding the first excess changes the fitted shape
]


def decimal(q):
    return D(q.numerator) / q.denominator


def gumbel_probe(k, zs, cut):
    # In Weibull coordinates the log observations and the log scale
    # cuts are exact negatives. Only their exponentials need witnesses.
    t = D(k) / GRID

    def weight(y):
        return box(powerbox(t, (y * GRID, y * GRID)))

    ws = vector(weight(y) for y in zs)
    c = f"(({cut.numerator} : ℚ) / {cut.denominator})"
    return f"⟨{k} / grid, {ws}, ⟨{c}, {c}⟩, {weight(decimal(cut))}, 0⟩"


def witness(index, family, mu, sample, first, second):
    w, v = int(bits(first), 16), int(bits(second), 16)
    n = len(sample)
    if family == 1:
        logs = [-D(x) for x in sample]
        ka, kb = bracket(logs)
        a = gumbel_probe(ka, logs, -cell(first).upper)
        b = gumbel_probe(kb, logs, -cell(first).lower)
        setup = ""
        call = "UnivariateML.Gumbel.Check.check 6 34 xs"
        bad = f"{call} {{ a with cutLog := box 0 0 }} b"
    else:
        ys = [decimal(1 / (Q(x) - Q(mu))) for x in sample]
        logs = [logbox(y) for y in ys]
        ka, kb = bracket([y.ln() for y in ys])
        a = probe(ka, logs, 1 / cell(second).upper)
        b = probe(kb, logs, 1 / cell(second).lower)
        setup = f"def zs : Fin {n} → Box := {vector(map(box, logs))}"
        base = "UnivariateML.Frechet.Check.check 6 34 xs"
        call = f"{base} {int(bits(mu), 16)} zs"
        # Moving the threshold to the smallest observation breaks support.
        bad = f"{base} {int(bits(min(sample)), 16)} zs a b"
    constant = call.replace(" xs", f" (fun _ : Fin {n} ↦ xs 0)")
    nonfinite = call.replace(" xs", f" (Function.update xs 0 {int(bits(float('inf')), 16)})")
    return f"""
namespace Sample{index}
def xs : Fin {n} → ℕ := {vector(int(bits(x), 16) for x in sample)}
{setup}
def a : Probe {n} := {a}
def b : Probe {n} := {b}
def test := {call} a b
#guard test {w} {v}
#guard !test {w-1} {v}
#guard !test {w+1} {v}
#guard !test {w} {v-1}
#guard !test {w} {v+1}
#guard !{call} b a {w} {v}
#guard !{call} {{ a with w := fun _ ↦ box 0 0 }} b {w} {v}
#guard !{bad} {w} {v}
#guard !{constant} a b {w} {v}
#guard !{nonfinite} a b {w} {v}
end Sample{index}
"""


def main(exe):
    cases = [(1, 0., xs) for xs in GUMBEL] + [(2, mu, xs) for mu, xs in FRECHET]
    rows = [f"{f} {mu} {len(xs)} " + " ".join(map(str, xs)) for f, mu, xs in cases]
    result = subprocess.run([exe, "binary64"], input="\n".join(rows) + "\n",
                            text=True, capture_output=True, check=True)
    source = f"""import UnivariateML.Family.GumbelCheck
import UnivariateML.Family.FrechetCheck
open UnivariateML.Weibull.Check UnivariateML.Generic.RationalExp
def grid : ℚ := {GRID}
def box (l h : ℤ) : Box := ⟨l / grid, h / grid⟩
"""
    shapes = []
    with localcontext() as ctx:
        ctx.prec = 90
        for i, (case, row) in enumerate(zip(cases, result.stdout.splitlines(), strict=True)):
            status, first, second, *_ = row.split()
            if status != "0":
                raise AssertionError((case, row))
            if case[0] == 2:
                shapes.append(int(bits(float.fromhex(first)), 16))
            source += witness(i, *case, float.fromhex(first), float.fromhex(second))
    # The last sample has exact excesses (1 + 2^-53, 2, 3). Rounding
    # them first would give the same shape as the zero-threshold sample.
    if shapes[0] != shapes[2] or shapes[3] != shapes[0] + 1:
        raise AssertionError(shapes)
    subprocess.run(["lean", "--stdin"], cwd=LEAN, input=source, text=True, check=True)
    print(f"{len(GUMBEL)} Gumbel and {len(FRECHET)} Fréchet pairs accepted, "
          f"{9*len(cases)} negative checks passed")


if __name__ == "__main__":
    main(sys.argv[1])
