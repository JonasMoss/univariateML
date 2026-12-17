"""Exact checks for the three-observation Lomax crossing. Python 3 and SymPy."""
from fractions import Fraction as Q
from math import prod
from pathlib import Path
from runpy import run_path

import sympy as sp

helpers = run_path(str(Path(__file__).resolve().parents[1]
                       / "2026-11-25-lomax-uniq-math-data" / "exact_checks.py"))
log_bounds = helpers["log_bounds"]
score_polynomial = helpers["score_polynomial"]
left, right, high = Q("0.010"), Q("0.014"), Q("3.82")


def check(test):
    if not test:
        raise ArithmeticError("failed exact inequality")


def signs():
    a, r = sp.symbols("a r")
    d = (1+a*r)*(1+r)*(1+sp.Rational(high)*r)
    n = d - r*sp.diff(d, r)/3
    poly = score_polynomial(r, d, n)
    check(poly.degree() == 8 and poly.nth(0) == poly.nth(1) == 0)
    for j, sign in ((2, 1), (4, -1), (5, -1), (6, 1), (7, -1), (8, -1)):
        # Termwise lower bound on the signed coefficient throughout [left,right].
        terms = sp.Poly(sign*poly.nth(j), a).terms()
        bound = sum(c*(left if c > 0 else right)**i for (i,), c in terms)
        check(bound > 0)
    print("P/r^2 coefficient signs: + ? - - + - -")


def at(a, r):
    """Enclose H and the cube of exp(profile log likelihood + 1)."""
    v = [1 + r*x for x in (a, 1, high)]
    d = prod(v)
    u = sum(Q(1)/z for z in v)/3
    lo, hi = (z/3 for z in log_bounds(d))
    return lo+1-1/u, hi+1-1/u, (r/hi)**3/d, (r/lo)**3/d


def losing_peak(a, l, u, ceiling):
    l, u = Q(l), Q(u)
    lo, _, _, upper = at(a, l)
    check(lo > 0 and at(a, u)[1] < 0)
    check((u/l)**3*upper < Q(ceiling)**3)


def main():
    signs()
    check(at(left, 1)[1] < 0 and at(right, 10)[0] > 0)
    losing_peak(left, "0.0888", "0.0890", "0.624")
    check(at(left, 40)[2] > Q("0.638")**3)
    losing_peak(right, "18.55", "18.56", "0.616")
    check(3/(right+1+high) > Q("0.620"))
    print("score signs, both losing peak bounds and both witnesses verified")

    # Repeat the strict ordering much closer to the crossing.
    l, u = Q("0.01280221156"), Q("0.01280221157")
    losing_peak(l, "0.05373482256655", "0.05373482256656", "0.62079883904")
    check(at(l, Q("23.551595"))[2] > Q("0.62079883904")**3)
    losing_peak(u, "23.55159493983", "23.55159493984", "0.62079883903")
    check(at(u, Q("0.05373482"))[2] > Q("0.62079883903")**3)
    print("0.01280221156 < a_* < 0.01280221157")


if __name__ == "__main__":
    main()
