"""Check all ten native held fits in Lean on the original binary64 words.

Decimal proposes rational exponential and log boxes. Lean verifies the
bounds and signs at the exact public cuts. Optional reflection checks
use an exact rational center even when the native pilot defers.
"""
import argparse
import math
import subprocess
from decimal import localcontext
from fractions import Fraction as Q

from check_logistic_pair import decimal, exps, interval, scaled, word
from check_weibull import GRID, LEAN, box, logbox, vector
from verifier import cell

# Order matches held64::Family. Free 0 denotes the center, 1 spread, 2 shape.
FAMILIES = ("weibull", "gumbel", "frechet", "logistic", "loglogistic")
REAL = {"gumbel", "logistic"}
REVERSE = {"gumbel", "frechet"}
UP = math.nextafter(1., 2.)
REFLECTION = [(1., UP), (UP, math.nextafter(UP, 2.)), (-1., 0., 1.), (-1., -1., 1., 1.)]


def samples():
    for family in FAMILIES:
        data = [(0., (1., 2., 3.)), (0., (.5, .5, 2.)), (0., (1., 1.))]
        if family in REAL:
            data[1] = 0., (-2., 0., 1.)
        elif family == "frechet":
            # The first excess is exactly 1 + 2^-53.
            data[0] = -1., (2.**-53, 1., 2.)
            data[2] = -.25, (1., 1.)
        for free, fixed in [(0, 1.25), (1 if family in REAL else 2, 1.5)]:
            for mu, xs in data:
                yield family, free, fixed, mu, xs


def native(exe, cases):
    rows = [" ".join(map(str, (FAMILIES.index(f), mode, fixed, mu, len(xs), *xs)))
            for f, mode, fixed, mu, xs in cases]
    result = subprocess.run([exe], input="\n".join(rows) + "\n", text=True,
                            capture_output=True, check=True)
    for case, row in zip(cases, result.stdout.splitlines(), strict=True):
        status, value = row.split()
        yield case, int(status), float.fromhex(value)


def axis(q, real):
    return (q, q) if real else scaled(logbox(decimal(q)))


def probe(family, free, fixed, z, cut):
    center, other = (cut, fixed) if free == 0 else (fixed, cut)
    c = axis(center, family in REAL)
    k = 1 / other if family in REAL else other
    # The two reversed predictors use exp(k*(center - observation)).
    if family in REVERSE:
        k = -k
    return c, vector(map(box, exps(z, c, (k, k))))


def witness(index, case, candidate):
    family, free, fixed, mu, xs = case
    z = [axis(Q(x) - Q(mu), family in REAL) for x in xs]
    cuts = cell(candidate)
    lo, el = probe(family, free, Q(fixed), z, cuts.lower)
    hi, eu = probe(family, free, Q(fixed), z, cuts.upper)
    n = len(xs)
    w = word(candidate)
    extra = []
    if family == "frechet":
        extra.append(f"#guard !run xs fixed {word(min(xs))} cert {w}")
    if family not in REAL:
        # Zero is an exact log witness on the all-ones samples.
        if all(Q(x) - Q(mu) == 1 for x in xs):
            extra.append(f"#guard run xs fixed mu {{ cert with z := fun _ ↦ box 0 0 }} {w}")
        extra.append(f"#guard !run xs fixed mu {{ cert with z := fun _ ↦ box 1 1 }} {w}")
    if free != 0:
        # Every residual vanishes, so there is no finite maximizing shape or spread.
        assert Q(fixed + mu) - Q(mu) == Q(fixed)
        extra.append(f"#guard !run (fun _ ↦ {word(fixed + mu)}) fixed mu cert {w}")
    checks = "\n".join(extra)
    return f"""
namespace HeldSample{index}
def xs : Fin {n} → ℕ := {vector(map(word, xs))}
def fixed : ℕ := {word(fixed)}
def mu : ℕ := {word(mu)}
def cert : Witness {n} := ⟨{vector(map(interval, z))},
  {interval(lo)}, {interval(hi)},
  {el}, {eu}⟩
def run (data : Fin {n} → ℕ) (hold threshold : ℕ) (r : Witness {n}) :=
  UnivariateML.Held.check 6 34 .{family} {str(free == 0).lower()} data hold threshold r
def test := run xs fixed mu cert
#guard test {w}
#guard !test {word(math.nextafter(candidate, -math.inf))}
#guard !test {word(math.nextafter(candidate, math.inf))}
#guard !run xs fixed mu {{ cert with eLower := fun _ ↦ box 0 0 }} {w}
#guard !run xs fixed mu {{ cert with eUpper := fun _ ↦ box 0 0 }} {w}
#guard !run xs {word(math.inf)} mu cert {w}
#guard !run (Function.update xs 0 {word(math.nan)}) fixed mu cert {w}
{checks}
end HeldSample{index}
"""


def reflection(index, xs, center):
    n = len(xs)
    wrong = list(reversed(range(n)))
    # On duplicates the wrong pairing preserves sums but reuses a partner.
    wrong[-1] = wrong[-2]
    zero = f"#guard !test {word(-0.)}" if center == 0. else ""
    return f"""
namespace Reflected{index}
def xs : Fin {n} → ℕ := {vector(map(word, xs))}
def pairs : Fin {n} → Fin {n} := {vector(reversed(range(n)))}
def test := UnivariateML.Held.reflection xs {word(1.25)} pairs
#guard test {word(center)}
#guard !test {word(math.nextafter(center, -math.inf))}
#guard !test {word(math.nextafter(center, math.inf))}
#guard !UnivariateML.Held.reflection xs {word(1.25)} {vector(wrong)} {word(center)}
#guard !UnivariateML.Held.reflection xs 0 pairs {word(center)}
{zero}
end Reflected{index}
"""


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("exe")
    parser.add_argument("--reflection", action="store_true")
    args = parser.parse_args()
    source = f"""import UnivariateML.Family.HeldCheck
open UnivariateML.Held UnivariateML.Generic.RationalExp
def grid : ℚ := {GRID}
def box (l h : ℤ) : Box := ⟨l / grid, h / grid⟩
"""
    cases = list(samples())
    with localcontext() as ctx:
        ctx.prec = 90
        for i, (case, status, value) in enumerate(native(args.exe, cases)):
            if status != 0:
                raise AssertionError((case, status))
            source += witness(i, case, value)

    deferred = 0
    if args.reflection:
        symmetric = [("logistic", 0, 1.25, 0., xs) for xs in REFLECTION]
        for i, (case, status, value) in enumerate(native(args.exe, symmetric)):
            xs = case[-1]
            center = float((Q(xs[0]) + Q(xs[-1])) / 2)
            if status == 1:
                deferred += 1
            elif status != 0 or word(value) != word(center):
                raise AssertionError((case, status, value, center))
            source += reflection(i, xs, center)

    subprocess.run(["lean", "--stdin"], cwd=LEAN, input=source, text=True, check=True)
    print(f"{len(cases)} native held fits accepted across ten configurations, "
          f"{source.count('#guard !')} negative checks passed")
    if args.reflection:
        print(f"{len(REFLECTION)} exact logistic centers accepted, {deferred} native deferrals")


if __name__ == "__main__":
    main()
