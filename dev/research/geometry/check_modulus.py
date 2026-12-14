"""Deterministic examples for modulus.md. Standard library only."""

from math import exp, expm1, log, log1p, sqrt


def u(r):
    """Mean displacement at Hellinger radius r for unit normals."""
    return sqrt(-8 * log1p(-r * r))


def check_square():
    # Standardized displacements, including the inner minimum at zero.
    count = 0
    for n in (100, 10_000, 10**6, 10**8):
        delta = u(1 / sqrt(n))
        for i in range(-100, 101):
            mu = i / 100
            lo, hi = max(-1, mu - delta), min(1, mu + delta)
            values = [lo**2, hi**2]
            if lo <= 0 <= hi:
                values.append(0.0)
            exact = max(abs(v - mu**2) for v in values)
            candidate = (1 + abs(mu) * sqrt(n)) / n
            assert 2 < exact / candidate < 9
            count += 1
    print("Squared-mean checks including clipped balls:", count)


def check_flat():
    print("n    log10 of flat-target modulus ratio at twice the radius")
    for n in (100, 10_000, 10**6):
        r = 1 / sqrt(n)
        # Avoid underflow in exp(-1/u).
        ratio = (1 / u(r) - 1 / u(2*r)) / log(10)
        assert ratio > 0.075 * sqrt(n)
        print(f"{n:<9d}{ratio:.5f}")


def cantor_floor(x):
    """Largest Cantor mean at most x in [0,1], to floating point precision."""
    left, width = 0.0, 1.0
    for _ in range(65):
        width /= 5
        if x >= left + 4 * width:
            left += 4 * width
        elif x >= left + width:
            return left + width
    return left


def averaged(r, factor, pieces):
    # Midpoint quadrature in log radius for the Cantor mean at zero.
    return sum(cantor_floor(u(r * factor ** ((i + 0.5) / pieces)))
               for i in range(pieces)) / pieces


def check_cantor():
    print("j    raw normalization ratio    averaged ratio (doubling n)")
    for j in (2, 4, 8):
        n = 2 * 25**j
        r, s = 1 / sqrt(n), 1 / sqrt(2 * n)
        raw = cantor_floor(u(r)) / cantor_floor(u(s))
        assert abs(raw - 1) < 1e-12
        # At zero w(r) lies between u(r)/3 and u(r). L=5 thus works.
        values = [averaged(r, 5, m) / averaged(s, 5, m) for m in (2048, 8192)]
        assert abs(values[0] - values[1]) < 0.002
        assert values[1] > 1.1
        print(f"{j}    {raw:.9f}                {values[1]:.6f}")


if __name__ == "__main__":
    # Upper bound on alpha for the high-confidence converse, not an optimum.
    threshold = (1 - sqrt(-expm1(-2))) / 2
    assert 0.035 < threshold < 0.036
    print(f"Affinity threshold: {threshold:.8f}")
    check_square()
    check_flat()
    check_cantor()
