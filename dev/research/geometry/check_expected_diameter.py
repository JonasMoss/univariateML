"""Deterministic checks for expected-diameter.md, standard library only."""

from fractions import Fraction as F
from math import exp, fsum, log1p, pi, sqrt
from statistics import NormalDist

N = NormalDist()


def integrate(f, lo, hi, pieces=2048):
    """Composite Simpson rule on one smooth piece."""
    step = (hi - lo) / pieces
    total = fsum((4 if j % 2 else 2) * f(lo + j * step)
                 for j in range(1, pieces))
    return step * (f(lo) + total + f(hi)) / 3


def direct_length(h, z):
    # Integrate the endpoint difference directly over the noise variable.
    def integrand(g):
        x = abs(g + h)
        return ((x + z)**2 - max(0, x - z)**2) * exp(-g*g/2) / sqrt(2*pi)

    edges = [-11] + [t-h for t in (-z, 0, z) if -11 < t-h < 11] + [11]
    return fsum(integrate(integrand, a, b) for a, b in zip(edges, edges[1:]))


def check_normal():
    print("coverage   ratio at zero    ratio at infinity   image minimax (b=sqrt(8))")
    for level in (0.90, 0.95, 0.99, 0.999, 0.9999):
        z = N.inv_cdf((1 + level)/2)
        a = (1 + z*z)*level + 4*z*N.pdf(0) + 2*z*N.pdf(z)
        assert abs(a - direct_length(0, z)) < 1e-8
        b = sqrt(8)
        assert (a <= 2*z*b) == (level < 0.9999)
        print(f"{level:8.4f}   {a/8:13.8f}   {2*z/b:17.8f}   {a <= 2*z*b}")
        for h in (0, z/4, z/2, z, 2*z, 10, 20, 100):
            length = direct_length(h, z)
            assert length <= a + 4*z*h + 1e-8
            for n in (2, 10, 1000, 10**8):
                bn = sqrt(-8*n*log1p(-1/n))
                assert bn >= b
                ratio = length / (bn*bn + 2*bn*h)
                assert ratio <= max(a/(bn*bn), 2*z/bn) + 1e-8
            if h > 15:
                assert abs(length - 4*z*h) < 1e-6
        # Check the coverage slack used to trim (8) when zero dominates.
        for i in range(101):
            h = z*(0.25 + i/200)
            prob = N.cdf(z) - N.cdf(-z-2*h)
            assert prob - level >= N.cdf(1.5*z) - N.cdf(z) - 1e-14


def check_tail():
    c = 2*N.inv_cdf(0.975)/sqrt(8)
    assert 3.5**2 - 1 > 8*c
    # Integrate overlap directly and transfer the 95% two-truth bound.
    overlap = integrate(lambda x: min(N.pdf(x-1), N.pdf(x-3.5)), -10, 2.25)
    overlap += integrate(lambda x: min(N.pdf(x-1), N.pdf(x-3.5)), 2.25, 14)
    q = overlap - 0.10
    assert abs(q - (1.9 - 2*N.cdf(1.25))) < 1e-10
    lower = N.cdf(N.inv_cdf(q) - 1)
    assert 0.01322 < lower < 0.01323
    print(f"95% oversize lower bound at zero: {lower:.8f}")


def check_dual(t, weight):
    # Laws have a common symbol with probabilities t_i, and otherwise
    # give a private symbol revealing the truth. Target distance is 1.
    alpha = F(1, 20)
    laws = ((t[0], 1-t[0], F(0)), (t[1], F(0), 1-t[1]))
    actions = ((), (0,), (1,), (0, 1))
    # On the shared symbol omit label i alone with probability alpha/t_i.
    omit = [alpha/x for x in t]
    both = 1-sum(omit)
    assert both >= 0
    for i in range(2):
        assert (1-t[i]) + t[i]*(both + omit[1-i]) == 1-alpha
    primal = max(weight[i]*t[i]*both for i in range(2))
    worst = max(range(2), key=lambda i: weight[i]*t[i])
    u = [weight[worst]*t[worst]/x for x in t]
    # Equation (7) using counting measure and a point mass at worst.
    dual = (1-alpha)*sum(u)
    for y in range(3):
        charge = weight[worst]*laws[worst][y]
        dual -= max(sum(u[i]*laws[i][y] for i in report)
                    - charge*(len(report) == 2) for report in actions)
    assert dual == primal
    print("two-label primal = dual =", primal)


if __name__ == "__main__":
    check_normal()
    check_tail()
    check_dual((F(1, 4), F(1, 2)), (F(1), F(3, 2)))
    check_dual((F(1), F(1)), (F(1), F(1, 3)))
