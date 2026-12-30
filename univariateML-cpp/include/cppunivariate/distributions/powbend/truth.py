"""Independent probability checks by the polylogarithm and positive sums."""
from functools import lru_cache
import mpmath as mp
from quality.truth_reference import Reference, pair


def boundary_adjust(t):
    # omega=0 requires s>1. Use a finite-mean zeta member.
    return dict(t, s=3.) if t['omega'] == 0 else t


def build(t):
    s, w = t['s'], t['omega']
    if w == 0:
        z = mp.zeta(s)
        ref = Reference(lambda k: pair(mp.log(mp.zeta(s, k+1)/z), False),
                        1, mp.inf, True, log_density=lambda k: -s*mp.log(k)-mp.log(z))
        ref.normalization = (mp.fsum(mp.mpf(k)**-s for k in range(1, 65))+mp.zeta(s, 65))/z
        return ref

    r = mp.exp(-w)
    lz = mp.log(mp.polylog(s, r))

    def logd(k):
        return -s*mp.log(k)-w*k-lz

    # The negative-binomial slice includes both extreme cutoff grids.
    if s == -1:
        def tails(k):
            return pair(-w*k+mp.log1p(k*(-mp.expm1(-w))), False)
        ref = Reference(tails, 1, mp.inf, True, log_density=logd)
        ref.normalization = mp.exp(-w-2*mp.log(-mp.expm1(-w))-lz)
        return ref

    # Sum from the queried point, bounding the omitted series by the
    # ratio at the truncation for s<0, or by exp(-w) otherwise.
    @lru_cache(maxsize=4096)
    def tails(k):
        a = k+1
        if a > mp.mpf('1e50'):
            # The logarithmic correction to the first term is O(1) here.
            return pair(logd(a)-mp.log1p(-r), False)
        values = []
        for j in range(20000):
            i = a+j
            weight = mp.power(i/a, -s)*mp.exp(-w*j)
            values.append(weight)
            ratio = r*mp.power(1+1/i, -s) if s < 0 else r
            if ratio < 1 and weight*ratio < (1-ratio)*mp.mpf('1e-55'):
                break
        else:
            raise ArithmeticError('power-bend tail did not converge')
        upper = logd(a)+mp.log(mp.fsum(values))
        if upper > -mp.log(2):
            return pair(mp.log(mp.fsum(mp.exp(logd(j)) for j in range(1, int(k)+1))))
        return pair(upper, False)

    ref = Reference(tails, 1, mp.inf, True, log_density=logd)
    ref.normalization = mp.fsum(mp.exp(logd(k)) for k in range(1, 65))+mp.exp(tails(mp.mpf(64))[1])
    return ref


special_points = {'s': [0., 2.25]}
