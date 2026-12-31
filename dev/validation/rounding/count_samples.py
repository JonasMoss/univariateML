"""Exact dispersion decisions and paired PIG/negative-binomial samples."""


def classify(xs: tuple[int, ...]) -> str:
    """Classify the joint MLE with both parameters free.

    The all-zero maximizing set depends on the family. At positive mean,
    variance at or below the mean gives an unattained Poisson supremum.
    Strict overdispersion gives a unique finite fit in both families.
    """
    if not isinstance(xs, tuple) or not xs:
        raise ValueError("expected a nonempty tuple of counts")
    total = squares = 0
    for x in xs:
        if type(x) is not int or x < 0:
            raise ValueError("expected nonnegative integer counts")
        total += x
        squares += x*x
    if not total:
        return "zero"
    # n² times (variance with divisor n minus mean), without conversion to float.
    gap = len(xs)*(squares - total) - total*total
    return "finite" if gap > 0 else "poisson"


def _near(n):
    # For n = 64² ± 1, sum x = n − 64 and sum x(x−1) = n − 127.
    # Thus n² times the dispersion gap is n − 64², exactly ±1.
    twos = (n - 127)//2
    return (0,)*(n - 63 - twos) + (1,)*63 + (2,)*twos


def samples():
    """Yield named, deterministic integer tuples for both joint fits."""
    yield "zero", (0, 0, 0, 0)
    yield "constant", (7, 7, 7, 7)
    yield "under", (0, 1, 1, 2)
    yield "near_below", _near(4095)
    yield "equal", (0, 2)*2048
    yield "near_above", _near(4097)

    # Hold the empirical distribution fixed while increasing sample size.
    for n in (128, 4096):
        yield f"repeat_{n}", (0, 1, 2, 4)*(n//4)

    # Hold sample size and the first three observations fixed. The last
    # fixture deliberately exceeds the pilot's maximum-count budget.
    for k in (4, 8, 16, 32, 64, 128, 256, 257):
        yield f"max_{k}", (0, 1, 2, k)
