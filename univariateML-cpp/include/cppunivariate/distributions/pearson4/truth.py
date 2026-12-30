"""An incomplete beta integral for the reflected Pearson IV angular tail.

If z >= 0, u = pi/2 - atan(z) and a = 2m-1, integrate
sin(t)^(a-1) exp(nu*t) from 0 to u by w = 1-exp(-2it).
This uses mpmath's complex hypergeometric functions independently
of the real quadrature and tail expansion in dpqr.hpp.
"""
from functools import lru_cache
import mpmath as mp
from quality.truth_reference import Reference, complement, pair


def build(t):
    loc, scale, m, nu = (t[k] for k in ('location', 'scale', 'm', 'nu'))
    a = 2*m-1
    lc = (2*mp.re(mp.loggamma(m+mp.j*nu/2))+(a-1)*mp.log(2)
          -mp.log(mp.pi)-mp.loggamma(a))

    def right(z, v):
        if z == 0:
            if not v:
                return -mp.log(2)
            # Use the upper lip of the cut at w=2.
            z = mp.eps
        arg = 2/(z+mp.j)
        w = mp.j*arg
        b = (1-a+mp.j*v)/2
        val = (arg/2)**a * mp.hyp2f1(a, 1-b, a+1, w)/a
        if abs(val.imag) > abs(val.real)*mp.mpf('1e-45') or val.real <= 0:
            raise ArithmeticError('angular integral lost precision')
        return lc-v*mp.pi/2+mp.log(val.real)

    def standard(z):
        return pair(right(-z, -nu), True) if z < 0 else pair(right(z, nu), False)

    ref = Reference(lambda x: standard((x-loc)/scale))
    # The two half-line integrals include the full normalizing constant.
    ref.normalization_identity = mp.exp(right(0,nu))+mp.exp(right(0,-nu))
    ref.numerical_tails = True

    @lru_cache(maxsize=None)
    def quantile(lp, lower):
        if lp == -mp.inf:
            return -mp.inf if lower else mp.inf
        if lp == 0:
            return mp.inf if lower else -mp.inf
        if lp > -mp.log(2):
            return quantile(complement(lp), not lower)
        if nu == 0 and lp == -mp.log(2):
            return loc
        side = -1 if lower else 1
        bound = (abs(lp)+abs(lc)+abs(nu)*mp.pi+abs(mp.log(a))+50)/a+8
        lo, hi = -bound, bound
        u = side*max(mp.mpf(0), (lc-side*nu*mp.pi/2-mp.log(a)-lp)/a+mp.log(2))
        for _ in range(180):
            z = mp.sinh(u)
            val = standard(z)[0 if lower else 1]
            gap = side*(lp-val)
            if abs(gap) < mp.mpf('1e-56'):
                return loc+scale*z
            if gap < 0:
                lo = u
            else:
                hi = u
            logh = lc-a*mp.log(mp.cosh(u))-nu*mp.atan(z)
            proposal = u-gap*mp.exp(val-logh)
            u = proposal if lo < proposal < hi else (lo+hi)/2
        raise ArithmeticError('Pearson IV reference quantile did not converge')

    ref.quantile = quantile
    return ref


def make_curated(folder):
    from quality.truth import make, read
    meta, golden = read(folder)
    default = {p['name']: float(p['simulate']) for p in meta['params']}
    grid = [default, golden['estimates']]
    for m, nu, loc, scale in [(1,0,0,1), (.625,-1,2,.25), (1,3,-1,2),
                               (3,-6,0,1), (15,2.25,1,1e-8), (2.5,1.25,-1,1e8)]:
        grid.append(dict(location=loc,scale=scale,m=m,nu=nu))
    return make(folder, grid)
