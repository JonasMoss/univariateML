"""Deterministic checks for the two examples in gaussian.md (Python 3)."""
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
