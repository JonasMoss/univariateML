"""Order derivatives for the independent symbolic likelihood harness.

SymPy differentiates polylog in its argument but leaves its order derivative
unevaluated. The reference uses mpmath's polylog and numerical order
derivatives. Each evaluation is shared across the sample at fixed precision.
"""
from functools import lru_cache

import mpmath as mp
import sympy as sp


@lru_cache(maxsize=4096)
def _value(s, omega, j, precision):
    if omega == 0:
        return mp.zeta(s, derivative=j)
    return mp.diff(lambda a: mp.polylog(a, mp.exp(-omega)), s, j)


def _evaluate(s, omega, j):
    native = isinstance(s, mp.mpf) or isinstance(omega, mp.mpf)
    ans = _value(mp.mpf(s), mp.mpf(omega), int(j), mp.mp.prec)
    return ans if native else float(ans)


class PolylogMoment(sp.Function):
    """d^j/ds^j Li_s(exp(-omega))."""
    _imp_ = staticmethod(_evaluate)

    def fdiff(self, argindex=1):
        s, omega, j = self.args
        if argindex == 1:
            return PolylogMoment(s, omega, j+1)
        if argindex == 2:
            return -PolylogMoment(s-1, omega, j)
        raise ValueError("Only the exponent and cutoff are differentiable")


def log_density(symbols, x):
    s, omega = symbols['s'], symbols['omega']
    return -s*sp.log(x) - omega*x - sp.log(PolylogMoment(s, omega, 0))
