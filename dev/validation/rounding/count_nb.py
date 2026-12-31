"""Joint negative binomial rounding cuts for the count pilot (#96).

The caller checks integer support, work limits and variance > mean > 0
(divisor n). On this domain the profiled score is strictly positive before
its unique zero and strictly negative after it, as proved in the nbinom
dossier. The score itself need not be decreasing.
"""

from collections import Counter
from fractions import Fraction
from functools import lru_cache


PRECISIONS = (96, 192, 384, 768, 1536, 3072)


def _log_unit(x: Fraction, bits: int) -> tuple[int, int]:
    """Enclose 2**bits * log(x) for 1 <= x <= 2 by integer endpoints."""
    if not 1 <= x <= 2:
        raise ValueError("expected a reduced argument in [1, 2]")
    if x == 1:
        return 0, 0
    # log x = 2 sum_{odd j>0} z**j/j, with z = (x-1)/(x+1) <= 1/3.
    a = x.numerator - x.denominator
    b = x.numerator + x.denominator
    power = (a << bits) // b
    aa, bb = a*a, b*b
    lo = hi = 0
    j = 1
    while power:
        # power <= 2**bits * z**j < power+2. Multiplication by z**2
        # contracts the error to < 2/9, then flooring adds < 1.
        lo += power // j
        hi += (power + 2 + j - 1) // j
        power = (power * aa) // bb
        j += 2
    # The first omitted power is < 2 units. Even without the odd
    # denominators the omitted sum is < 2/(1-1/9) < 3 units.
    return 2*lo, 2*(hi+3)


@lru_cache(maxsize=len(PRECISIONS))
def _log_two(bits):
    return _log_unit(Fraction(2), bits)


def _log_bounds(x: Fraction, bits: int) -> tuple[int, int]:
    """Enclose 2**bits * log(x) for rational x >= 1."""
    if x < 1:
        raise ValueError("expected a log argument of at least one")
    e = x.numerator.bit_length() - x.denominator.bit_length()
    if x.numerator < x.denominator << e:
        e -= 1
    lo, hi = _log_unit(x / (1 << e), bits)
    if e:
        l2, h2 = _log_two(bits)
        lo += e*l2
        hi += e*h2
    return lo, hi


def _harmonic(xs: tuple[int, ...], size: Fraction) -> tuple[int, int]:
    """Exact sum of 1/(size+j) over observations and 0 <= j < x_i."""
    p, q = size.numerator, size.denominator
    # At j, the reciprocal occurs once per observation strictly above j.
    hist = Counter(xs)
    tail = len(xs)
    terms = []
    for j in range(max(hist)):
        tail -= hist[j]
        terms.append((tail*q, p + j*q))
    # Balanced rational addition. Compare by cross multiplication below
    # so the cost of reducing the final fraction is unnecessary.
    while len(terms) > 1:
        pairs = iter(terms)
        sums = [(a*d + b*c, b*d) for (a, b), (c, d) in zip(pairs, pairs)]
        if len(terms) % 2:
            sums.append(terms[-1])
        terms = sums
    return terms[0]


def size_sign(xs: tuple[int, ...], cut: Fraction) -> int:
    """Sign of joint size MLE minus a rational rounding cut."""
    if cut <= 0:
        return 1
    cut = Fraction(cut)
    a, b = _harmonic(xs, cut)
    n = len(xs)
    x = 1 + Fraction(sum(xs), n) / cut
    for bits in PRECISIONS:
        lo, hi = _log_bounds(x, bits)
        # Profile score = a/b - n log(x). Only strict signs decide.
        if a << bits > b*n*hi:
            return 1
        if a << bits < b*n*lo:
            return -1
    raise ArithmeticError("negative binomial log precision exhausted")


def prob_sign(xs: tuple[int, ...], cut: Fraction) -> int:
    """Sign of the fitted probability minus cut, using unrounded size."""
    if cut <= 0:
        return 1
    if cut >= 1:
        return -1
    # p(r) = r/(r+mean) is strictly increasing.
    cut = Fraction(cut)
    return size_sign(xs, Fraction(sum(xs), len(xs)) * cut / (1-cut))
