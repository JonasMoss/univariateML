"""Even samples with two distinct middle logs and a nearly flat location score."""
from functools import lru_cache

from mpmath import mp

from check_six import request, word


def samples():
    for family in ("gb2", "fpareto"):
        mu = 0. if family == "gb2" else -0.5
        for design, top in [("reflected", 8.), ("skew", 16.)]:
            # Scramble the order. For F-Pareto the shift is exact in binary64.
            data = tuple(x+mu for x in (4., 1., top, 2.))
            for e in (-5, -8, -32, -100, -1000):
                if e == -100 and design == "reflected":
                    continue
                a = 2.**e
                holds = (a, a) if family == "gb2" else (a, a, mu)
                yield (e, design), request(family, data, *holds), (a, a, data, mu)


@lru_cache(None)
def reference(a, b, data, mu, digits=100):
    """Factor out the common exponentially small response correction."""
    with mp.workdps(digits):
        a, b = mp.mpf(a), mp.mpf(b)
        m = min(a, b)
        z = sorted(mp.log(mp.mpf(x)-mu) for x in data)
        n = len(z)
        split = next((j for j in range(1, n) if j*b == (n-j)*a), None)
        if split is None:
            raise ValueError("expected an exact quantile split")
        left, right = z[split-1], z[split]
        if left == right:
            raise ValueError("quantile logs coincide")
        gap = (right-left)/2
        sides = [(-1, left-x) for x in z[:split]] + [(1, x-right) for x in z[split:]]

        def scores(d, h):
            # h = m*k, d = k*((left+right)/2-c). In the gap the saturated
            # -b and +a terms cancel. Divide their corrections by
            # (a+b)*exp(-k*gap). The spread uses the gap midpoint as
            # origin since the location score vanishes at the root.
            k = h/m
            f, g = 0, -n
            for sign, distance in sides:
                u = k*distance + sign*d
                v = k*gap + u
                if v <= 0:
                    raise ArithmeticError("location outside middle gap")
                # Below 1e-868 even after removing the common factor.
                e = 0 if v > 2000 else mp.exp(-v)
                f += sign*(0 if u > 2000 else mp.exp(-u))/(1+e)
                weight, other = (a, b) if sign > 0 else (b, a)
                g += h*(gap+distance)*(weight-other*e)/(m*(1+e))
            return f, g

        h0 = n*m/sum((gap+distance)*(a if sign > 0 else b) for sign, distance in sides)
        d, h = mp.findroot(scores, (0, h0), tol=mp.power(10, 20-digits))
        if h <= 0 or max(map(abs, scores(d, h))) > mp.power(10, 12-digits//2):
            raise ArithmeticError("unresolved split reference")
        k = h/m
        c = (left+right)/2-d/k
        peak = max(abs(k*(x-c)) for x in z)
        return (word(float(k)), word(float(mp.exp(c)))), peak >= 64
