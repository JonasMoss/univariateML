"""Check local target coordinates and power-beta constants in functionals.md."""

from fractions import Fraction
from math import exp, expm1, isclose, log, sqrt
from statistics import NormalDist


def check_square():
    count = 0
    for root_n in (8, 32, 128):
        for i in range(-root_n // 2, root_n // 2 + 1):
            mu = Fraction(i, root_n)
            for h in (Fraction(-2), Fraction(-1, 3), Fraction(0), Fraction(3, 2)):
                other = mu + h / root_n
                scale = root_n**2 / (1 + root_n * abs(mu))
                other_scale = root_n**2 / (1 + root_n * abs(other))
                assert scale * (other**2 - mu**2) == (2 * i * h + h**2) / (1 + abs(i))
                assert other_scale / scale == (1 + abs(i)) / (1 + abs(i + h))
                count += 1
    print(f"Exact squared-mean coordinates checked on {count} pairs")


def rate(n, q):
    z = (q - 2) * log(n) / q
    return sqrt(n * log(n) * (-expm1(-z) / z if z else 1))


def check_endpoint():
    # Compare with a separate evaluation of q * integral_s^1 x^(q-3) dx.
    for n in (100, 10000, 10**8):
        for q in (1.25, 1.8, 1.99, 2, 2.01, 2.2, 3, 5):
            s = n ** (-1 / q)
            j = q * ((1 - s ** (q - 2)) / (q - 2) if q != 2 else -log(s))
            r = rate(n, q)
            assert isclose(r * r, n * j, rel_tol=1e-12)
            assert rate(2 * n, q) >= sqrt(2) * r * (1 - 1e-14)
            dq = 1 / sqrt(n)
            assert abs(log(rate(n, q + dq) / r)) <= dq * log(n) / q**2

    normal = NormalDist()
    z = normal.inv_cdf(0.975)
    radius = sqrt(-2 * log(0.05))
    assert isclose(1 - exp(-radius**2 / 2), 0.95)
    print("q   direct 95% length   projected length  (in r_n units)")
    for q in (2, 2.01, 2.5, 3, 4):
        # Information in local log-endpoint and shape coordinates.
        cross = -sqrt((q - 2) / q) / (q - 1)
        var = (1 / q**2) / (1 / q**2 - cross**2)
        assert isclose(var, (q - 1)**2, rel_tol=1e-12)
        sigma = sqrt(var)
        assert isclose(2 * normal.cdf(z * (q - 1) / sigma) - 1, 0.95)
        print(f"{q:<5g}  {2*z*sigma:10.6f}       {2*radius*sigma:10.6f}")
    print(f"Projection adds {100 * (radius / z - 1):.3f}% in the plane")


if __name__ == "__main__":
    check_square()
    check_endpoint()
