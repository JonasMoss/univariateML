"""Deterministic numerical examples for symmetry.md and precision.md. Standard library only."""

from math import exp, expm1, fsum, gamma


def integrate(f, left, right, n=4096):
    """Composite Simpson quadrature on one smooth interval."""
    dx = (right-left)/n
    interior = fsum((2 if i % 2 == 0 else 4)*f(left+i*dx)
                    for i in range(1, n))
    return dx*(f(left)+interior+f(right))/3


def check_interval():
    for r in (0.05, 0.25, 0.5, 1, 2):
        # For conditional width s, the largest covered fraction is min(1,2r/s).
        coverage = integrate(lambda s: s*exp(-s), 0, 2*r)
        coverage += integrate(lambda s: 2*r*exp(-s), 2*r, 48)
        assert abs(coverage + expm1(-2*r)) < 2e-10
    mse = integrate(lambda s: s**3*exp(-s)/12, 0, 48)
    assert abs(mse-0.5) < 1e-9
    print("Interval midpoint coverage and squared risk verified")


def check_exponential():
    def covered(a, r):
        return exp(-max(0, a-r)) - exp(-max(0, a+r))

    for r in (0.25, 1.0):
        assert abs(covered(r, r)+expm1(-2*r)) < 1e-14
        assert max(covered(j/100, r) for j in range(-100, 301)) == covered(r, r)
    # Equal weights on the two radii. Only their left-support contacts
    # can maximize the sum, since between contacts it is
    # constant plus a multiple of exp(-a).
    def reward(a):
        return (covered(a, 0.25)+covered(a, 1))/2
    best = max(reward(0.25), reward(1))
    assert max(reward(j/100) for j in range(-100, 301)) == best
    gap = (covered(0.25, 0.25)+covered(1, 1))/2 - best
    assert abs(gap - (exp(-1.25)-exp(-2))/2) < 1e-13
    print(f"Exponential, two-radius minimax gap {gap:.8f}")


def check_poisson(a, d=1.0):
    # C=a so the cumulative intensity is x**a. Integrate with x=u**2
    # to remove the square-root singularity when a=3/2.
    def joint(u, empty):
        x = u*u
        return 2*a*u**(2*a-1)*exp(-(x+(d if empty else 0))**a)

    p = integrate(lambda u: joint(u, True), 0, 8)
    first = integrate(lambda u: u*u*joint(u, True), 0, 8)
    mean = gamma(1+1/a)
    var = gamma(1+2/a)-mean**2
    b1, b0 = first/p, (mean-first)/(1-p)
    risk = var-p*(1-p)*(b1-b0)**2

    # Cross-check by directly integrating squared errors against the
    # first-arrival cumulative intensity v, which is unit exponential.
    def loss(w):
        x = w**6
        v = x**a
        prob = exp(v-(x+d)**a)
        return (6*a*w**(6*a-1)*exp(-v)
                * (prob*(x-b1)**2+(1-prob)*(x-b0)**2))

    assert abs(integrate(loss, 0, 2)-risk) < 1e-9
    if a == 1:
        assert abs(p-exp(-d)) < 1e-10 and abs(b1-b0) < 1e-9
    else:
        assert b1 < mean < b0 and risk < var
    if a == 1.5 and d == 1:
        assert abs(var-0.37569028) < 1e-8 and abs(risk-0.36600728) < 1e-8
    print(f"a={a:g}  P(gap>d)={p:.8f}  corrections={b1:.8f}, {b0:.8f}"
          f"  MSE={var:.8f} -> {risk:.8f} ({100*(1-risk/var):.3f}% less)")


if __name__ == "__main__":
    check_interval()
    check_exponential()
    check_poisson(1)
    check_poisson(1.5)
