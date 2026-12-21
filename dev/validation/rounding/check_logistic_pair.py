"""Replay logistic and log-logistic native pairs in Lean.

Python supplies rational witnesses for the score rectangle. Lean checks
the original sample, each exponential enclosure and both public words.
"""
import math
import operator
import subprocess
import sys
from decimal import Decimal as D, localcontext
from fractions import Fraction as Q

from check_weibull import GRID, LEAN, box, floor, logbox, powerbox, vector
from verifier import bits, cell

UP = math.nextafter(1., 2.)
LOGISTIC = [
    (1., 2., 4.), (-2., -1., 0., 2.), (-1., 0., 1.), (-1., -1., 1., 1.),
    (1., UP), (UP, math.nextafter(UP, 2.)),  # both halfway parities
]
LOG_LOGISTIC = [
    (1., 2., 3.), (1., 2., 3., 4.), (1., 2., 4.), (1., 2., 3., 6.), (1., 1., 4., 4.),
]


def decimal(x):
    return D(x.numerator) / x.denominator


def rational(q):
    return f"(({q.numerator} : ℚ) / {q.denominator})"


def interval(z):
    return f"⟨{rational(z[0])}, {rational(z[1])}⟩"


def scaled(z):
    return tuple(Q(v, GRID) for v in z)


def newton(x, c, k):
    # A few high-precision corrections from the native proposal. Even
    # the accuracy of the starting values is outside the trust boundary.
    for _ in range(4):
        f = g = fc = fk = gc = gk = D(0)
        for y in x:
            z = y - c
            p = 1 - 2 / (1 + (k * z).exp())
            dp = (1 - p * p) / 2
            f += p
            g += z * p - 1 / k
            fc -= k * dp
            fk += z * dp
            gc -= p + k * z * dp
            gk += z * z * dp + 1 / (k * k)
        det = fc * gk - gc * fk
        c, k = c - (f * gk - g * fk) / det, k - (g * fc - f * gc) / det
    return c, k


def enclose(y, radius):
    return scaled((floor(y - radius), floor(y + radius) + 1))


def exps(x, c, k):
    # Extremes of k * (x_i - c) over a face occur at corners.
    for lo, hi in x:
        products = [t * z for t in k for z in (lo - c[1], hi - c[0])]
        yield powerbox(1, (decimal(min(products)) * GRID, decimal(max(products)) * GRID))


def rectangle(sample, first, second, logged):
    ys = list(map(D, sample))
    if logged:
        ys = [y.ln() for y in ys]
        c, k = D(second).ln(), D(first)
        x = [scaled(logbox(D(v))) for v in sample]
    else:
        c, k = D(first), 1 / D(second)
        x = [(Q(v), Q(v)) for v in sample]
    # At a location midpoint the rounded location can be far away on
    # the scale of the data. Use the exact pairing before refinement.
    op = operator.mul if logged else operator.add
    pairs = {op(Q(a), Q(b)) for a, b in zip(sample, reversed(sample))}
    pair = pairs.pop() if len(pairs) == 1 else None
    if pair is not None:
        if logged:
            cb = tuple(v / 2 for v in scaled(logbox(decimal(pair))))
            c = decimal(pair).ln() / 2
        else:
            cb = (pair / 2, pair / 2)
            c = decimal(pair) / 2
    c, k = newton(ys, c, k)
    # Heuristic aspect ratio for these examples. The interval score
    # signs on the four faces independently validate the rectangle.
    radius = D("1e-21")
    if pair is None:
        cb = enclose(c, D("1.4") * radius / k)
    kb = enclose(k, radius * k)
    faces = [((v, v), kb) for v in cb] + [(cb, (v, v)) for v in kb]
    es = [list(exps(x, cface, kface)) for cface, kface in faces]
    return x, cb, kb, pair, es


def word(value):
    return int(bits(value), 16)


def witness(index, sample, logged, first, second):
    x, c, k, pair, es = rectangle(sample, first, second, logged)
    n = len(sample)
    w, v = word(first), word(second)
    faces = ",\n  ".join(vector(map(box, face)) for face in es)
    reverse = vector(reversed(range(n)))
    # For duplicate samples, send two indices to the same opposite
    # observation. Pair values still agree but this is not an involution.
    wrong = "id"
    if pair is not None and sample[0] == sample[1]:
        indices = list(reversed(range(n)))
        indices[-1] = indices[-2]
        wrong = vector(indices)
    if logged:
        scale = cell(second)
        lo, hi = [box(logbox(decimal(q))) for q in (scale.lower, scale.upper)]
        setup = f"""def zs : Fin {n} → Box := {vector(map(interval, x))}
def lower : Box := {lo}
def upper : Box := {hi}
def run (data : Fin {n} → ℕ) (r : Witness {n}) (p : Option ((Fin {n} → Fin {n}) × ℚ)) :=
  UnivariateML.LogLogistic.Check.check 6 34 data zs r lower upper p"""
        pairing = f"(some ({reverse}, {rational(pair)}))" if pair is not None else "none"
        invalid_pair = f"(some ({wrong}, {rational(pair if pair is not None else Q(1))}))"
    else:
        setup = f"""def run (data : Fin {n} → ℕ) (r : Witness {n}) (p : Option (Fin {n} → Fin {n})) :=
  UnivariateML.Logistic.Check.check 6 34 data r p"""
        pairing = f"(some {reverse})" if pair is not None else "none"
        invalid_pair = f"(some {wrong})"
    extra = []
    for towards in (-math.inf, math.inf):
        extra.append(f"#guard !test {word(math.nextafter(first, towards))} {v}")
        extra.append(f"#guard !test {w} {word(math.nextafter(second, towards))}")
    if first == 0.:
        extra.append(f"#guard !test {word(-0.)} {v}")
    if logged:
        extra.append(f"#guard !run (Function.update xs 0 0) rect {pairing} {w} {v}")
        extra.append(f"#guard !UnivariateML.LogLogistic.Check.check 6 34 xs zs rect "
                         f"(box 0 0) upper {pairing} {w} {v}")
    checks = "\n".join(extra)
    return f"""
namespace Sample{index}
def xs : Fin {n} → ℕ := {vector(map(word, sample))}
def rect : Witness {n} := ⟨{interval(c)}, {interval(k)},
  {faces}⟩
{setup}
def test := run xs rect {pairing}
#guard test {w} {v}
{checks}
#guard !run xs {{ rect with bottom := fun _ ↦ box 0 0 }} {pairing} {w} {v}
#guard !run xs {{ rect with k := box 0 0 }} {pairing} {w} {v}
#guard !run xs rect {invalid_pair} {w} {v}
#guard !run (fun _ ↦ xs 0) rect {pairing} {w} {v}
#guard !run (Function.update xs 0 {word(math.inf)}) rect {pairing} {w} {v}
end Sample{index}
"""


def batch(exe, logged, samples):
    rows = [" ".join(map(str, (len(sample), *sample))) for sample in samples]
    args = [exe, "llogis"] if logged else [exe]
    result = subprocess.run(args, input="\n".join(rows) + "\n", text=True,
                            capture_output=True, check=True)
    for sample, row in zip(samples, result.stdout.splitlines(), strict=True):
        status, first, second, *_ = row.split()
        if status != "0":
            raise AssertionError((sample, row))
        yield sample, logged, float.fromhex(first), float.fromhex(second)


def main(exe):
    cases = [*batch(exe, False, LOGISTIC), *batch(exe, True, LOG_LOGISTIC)]
    source = f"""import UnivariateML.Family.LogisticCheck
import UnivariateML.Family.LogLogisticCheck
open UnivariateML.Logistic.Check UnivariateML.Generic.RationalExp
def grid : ℚ := {GRID}
def box (l h : ℤ) : Box := ⟨l / grid, h / grid⟩
"""
    with localcontext() as ctx:
        ctx.prec = 90
        for i, case in enumerate(cases):
            source += witness(i, *case)
    subprocess.run(["lean", "--stdin"], cwd=LEAN, input=source, text=True, check=True)
    print(f"{len(LOGISTIC)} logistic and {len(LOG_LOGISTIC)} log-logistic pairs accepted, "
          f"{source.count('#guard !')} negative checks passed")


if __name__ == "__main__":
    main(sys.argv[1])
