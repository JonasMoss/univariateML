"""Numerical checks for scores.md. Only the standard library is needed."""

from math import cos, exp, expm1, fsum, log, pi, sin, sqrt


def moving_unit(s, gamma):
    k = int(s)
    angle = (s-k)*pi/2
    c = sqrt(1-gamma**2)
    return {0: gamma, k+1: c*cos(angle), k+2: c*sin(angle)}


def dot(x, y):
    return fsum(v*y.get(i, 0.0) for i, v in x.items())


def mixed_gram(s, t, cosine):
    # Stable even when s and t differ by many orders of magnitude.
    return (expm1(-s*s/8)*expm1(-t*t/8)
            + exp(-(s*s+t*t)/8)*expm1(s*t*cosine/4))/(s*t)


def check_moving(gamma):
    print(f"fixed signal amplitude {gamma:g}")
    for k in range(6):
        s, t = exp(-exp(k)), exp(-exp(k+1))
        cosine = dot(moving_unit(k, gamma), moving_unit(k+1, gamma))
        g = mixed_gram(s, t, cosine)
        if k == 0:
            affinity = exp(-(s*s+t*t-2*s*t*cosine)/8)
            direct = (1-exp(-s*s/8)-exp(-t*t/8)+affinity)/(s*t)
            assert abs(g-direct) < 1e-13
        assert abs(g-gamma**2/4) <= s*s/8
    assert abs(g-gamma**2/4) < 1e-14
    print(f"  mixed Gram / (s t) = {g:.8f}")
    # Work with log(sqrt(n)) to avoid overflow. Compare the normalized
    # mean chord to the fixed Gaussian shift at each sample size.
    grid = [-3, -1.1, -0.25, -0.001, 0, 0.07, 0.5, 1, 2, 4]
    for scale in (5, 50, 500, 5000):
        def shift(h):
            if not h:
                return {}
            return {j: h*v for j, v in
                    moving_unit(log(scale-log(abs(h))), gamma).items()}

        x = {h: shift(h) for h in grid}
        err = max(abs(dot(x[h], x[k])-h*k) for h in grid for k in grid)
        assert err <= 120/(scale*scale)
        print(f"  log(sqrt(n)) = {scale:4d}  max absolute Gram error {err:.3g}")


def check_support():
    # Bernoulli(t^2) against all tails. The P projection tends to zero
    # though the full normalized chord has norm one.
    for t in (0.1, 1e-3, 1e-6, 1e-9):
        h2 = t*t/(1+sqrt(1-t*t))
        projected = h2/2
        singular = t*t/(2*h2)
        assert abs(projected + singular - 1) < 1e-14
        assert projected <= t*t/2
    assert singular > 0.999999
    print("singular support identity verified")


if __name__ == "__main__":
    for amplitude in (0.0, 0.5, 1.0):
        check_moving(amplitude)
    check_support()
