"""Replay C++ Weibull pairs through the rational Lean checker.

Run with LEAN_PATH set as in native/exact64.md. Decimal only proposes
witnesses. Lean checks the original words and all transcendental bounds.
"""
import subprocess
import sys
from decimal import Decimal as D, ROUND_FLOOR, localcontext
from pathlib import Path

from verifier import bits, cell

LEAN = Path(__file__).resolve().parents[2] / "lean"
GRID = 10**26
SAMPLES = [(1., 2., 3.), (.5, 1., 1.5), (.25, .25, 1., 2.), (1., 2., 3., 5., 7.)]


def floor(x):
    return int((x * GRID).to_integral_value(rounding=ROUND_FLOOR))


def logbox(x):
    i = floor(x.ln())
    return i - 1, i + 2


def powerbox(k, z):
    # Cover the entire proposed log box, including its endpoints.
    a, b = z
    return floor((k * a / GRID).exp()) - 1, floor((k * b / GRID).exp()) + 2


def box(z):
    return f"box ({z[0]}) ({z[1]})"


def vector(elements):
    return "![" + ", ".join(map(str, elements)) + "]"


def probe(k, logs, cut):
    k = D(k) / GRID
    z = logbox(D(cut.numerator) / cut.denominator)
    ws = vector(box(powerbox(k, t)) for t in logs)
    return f"⟨{int(k * GRID)} / grid, {ws}, {box(z)}, {box(powerbox(k, z))}, 0⟩"


def bracket(zs):
    # Independent bisection for the probes. No C++ error estimate is trusted.
    lo, hi = D(0), D(32)
    for _ in range(100):
        k = (lo + hi) / 2
        weights = [(k * z).exp() for z in zs]
        score = 1 / k + sum(zs) / len(zs) - sum(
            w * z for w, z in zip(weights, zs, strict=True)) / sum(weights)
        if score > 0:
            lo = k
        else:
            hi = k
    return floor(lo) - 10000, floor(hi) + 10000


def witness(index, sample, shape, scale):
    logs = [logbox(D(x)) for x in sample]
    ka, kb = bracket([D(x).ln() for x in sample])
    a = probe(ka, logs, cell(scale).lower)
    b = probe(kb, logs, cell(scale).upper)
    w, v = int(bits(shape), 16), int(bits(scale), 16)
    n = len(sample)
    return f"""
namespace Sample{index}
def xs : Fin {n} → ℕ := {vector(int(bits(x), 16) for x in sample)}
def zs : Fin {n} → Box := {vector(map(box, logs))}
def a : Probe {n} := {a}
def b : Probe {n} := {b}
def test := check 6 34 xs zs a b
#guard test {w} {v}
#guard !test {w-1} {v}
#guard !test {w+1} {v}
#guard !test {w} {v-1}
#guard !test {w} {v+1}
#guard !check 6 34 xs (fun _ ↦ box 0 0) a b {w} {v}
#guard !check 6 34 xs zs b a {w} {v}
#guard !check 6 34 xs zs {{ a with w := fun _ ↦ box 0 0 }} b {w} {v}
end Sample{index}
"""


def main(exe):
    rows = [f"0 0 {len(xs)} " + " ".join(map(str, xs)) for xs in SAMPLES]
    result = subprocess.run([exe, "binary64"], input="\n".join(rows) + "\n",
                            text=True, capture_output=True, check=True)
    source = f"""import UnivariateML.Family.WeibullCheck
open UnivariateML.Weibull.Check UnivariateML.Generic.RationalExp
def grid : ℚ := {GRID}
def box (l h : ℤ) : Box := ⟨l / grid, h / grid⟩
"""
    with localcontext() as ctx:
        ctx.prec = 90
        for i, (xs, row) in enumerate(zip(SAMPLES, result.stdout.splitlines(), strict=True)):
            status, k, s, *_ = row.split()
            if status != "0":
                raise AssertionError((xs, row))
            source += witness(i, xs, float.fromhex(k), float.fromhex(s))
    subprocess.run(["lean", "--stdin"], cwd=LEAN, input=source, text=True, check=True)
    print(f"{len(SAMPLES)} Weibull pairs accepted, {7*len(SAMPLES)} negative checks passed")


if __name__ == "__main__":
    main(sys.argv[1])
