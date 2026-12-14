"""Deterministic checks for examples in gaussian.md and stability.md (Python 3)."""
from fractions import Fraction
from math import cos, exp, expm1, log, pi, sin, sqrt


def coin(n, fair):
    # One unit of magnified Hellinger distance, using the chord identity.
    q = (2 - 1 / n) / n
    p0, p1 = (0.5, 0.5 - sqrt(q * (1 - q))) if fair else (0.0, q)
    pairs = [(p0, p1), (1 - p0, 1 - p1)]
    energy = n * sum((sqrt(a) - sqrt(b)) ** 2 for a, b in pairs)
    assert abs(energy - 2) < 1e-10
    fourth = n * sum((a ** 0.25 - b ** 0.25) ** 4 for a, b in pairs)
    assert 0 <= fourth <= energy + 1e-10
    return fourth


def rotating(phase):
    # Use real scales with phase = log(log(sqrt(n))).
    u = exp(phase)
    inv_n = exp(-2 * u)
    angle = pi / 4 * (1 + sin(phase))

    def delta(s):
        return pi / 4 * (sin(phase + log(1 - log(s) / u)) - sin(phase))

    grid = (0.125, 0.25, 0.5, 1.0, 1.5, 2.0, 3.0)
    error = 0.0
    for s in grid:
        for t in grid:
            # Law of cosines, avoiding cancellation for nearby radii.
            d2 = (s - t) ** 2 + 4 * s * t * sin((delta(s) - delta(t)) / 2) ** 2
            # Use the continuous extension if the reciprocal scale underflows.
            radius = sqrt(-expm1(-d2 * inv_n) / inv_n) if inv_n else sqrt(d2)
            error = max(error, abs(radius - abs(s - t)))
    singular = -expm1(-2 * sin(angle) ** 2)

    def exponent(a):
        # Negative log affinity, with weight a on s=1 and 1-a on zero.
        return 4 * a * (1 - a) * cos(angle) ** 2 + 2 * a * sin(angle) ** 2

    assert abs(exponent(0.5) - 1) < 1e-12
    assert abs(exponent(0.25) - (0.75 - 0.25 * sin(angle) ** 2)) < 1e-12
    return error, singular, exponent(0.25)


def bump_integral(t):
    """Integral of the disjoint trapezoids in stability.md, for rational t."""
    if t <= 0:
        return Fraction(0)
    s = Fraction(1, 2)
    area = Fraction(0)
    while True:
        r = s * s / 8
        if t >= s + r:
            # All remaining bumps fit, with areas in a geometric series.
            return area + 2 * r
        if t > s - r:
            x = t - s
            if x < -r / 2:
                area += (x + r) ** 2 / r
            elif x <= r / 2:
                area += 3 * r / 4 + x
            else:
                area += 3 * r / 2 - (r - x) ** 2 / r
        s /= 2


def moving_centers(j):
    n = 2 ** (3 * j)
    delta = Fraction(1, n)
    s = Fraction(1, 2 ** j)
    masses = []
    for center in (Fraction(0), s):
        interval = n * (bump_integral(center + delta) - bump_integral(center))
        gaussian = n * delta - interval
        assert 0 <= interval <= 1
        assert abs(exp(-interval) * exp(-gaussian) - exp(-1)) < 1e-15
        masses.append(-expm1(-interval))
    assert abs(masses[0] - (-expm1(-5 / (32 * n)))) < 1e-15
    assert abs(masses[1] - (-expm1(-1))) < 1e-15  # j >= 4
    return n, *masses



if __name__ == "__main__":
    print("n   coin fourth-root remainders at all tails and fair coin")
    for n in (64, 4096, 262144, 16777216):
        tails, fair = coin(n, False), coin(n, True)
        # Heads contribute 2 - 1/n exactly. The tail term is at most n*q**4.
        # At large n that correction falls below floating point precision.
        correction = tails - (2 - 1 / n)
        assert -2e-15 <= correction <= 16 / n**3 + 2e-15
        assert fair < 1 / n
        print(n, "%.9g %.9g" % (tails, fair))
    print("log(log(sqrt(n)))   max grid error   singular mass   quarter exponent")
    for j in range(4):
        phase = (j + 1) * pi / 2
        values = rotating(phase)
        assert values[0] < 0.002
        print("%.5g   %.6g   %.6g   %.6g" % (phase, *values))
    print("n   singular mass at fixed and moving centers for h=1")
    for j in (4, 6, 8, 10):
        print("%d   %.8g   %.8g" % moving_centers(j))
