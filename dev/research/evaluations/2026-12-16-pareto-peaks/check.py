"""Numerical illustration of adding levels, in log coordinates. Requires mpmath.
The existence and exact multiplicity proofs do not rely on this computation.
"""
from mpmath import mp


def example(uniform):
    weights = [mp.mpf(1)]
    levels, rates = [], []
    for denominator in (10, 1000, 100000):
        eps = 1 / mp.mpf(denominator)
        g = -mp.fdot(weights, [0] + levels)
        target = 1 + g + (0 if uniform else -1-mp.log(
            mp.fdot(weights, [1]+[mp.exp(-x) for x in levels])))
        K = mp.findroot(lambda k: k-mp.log(k/eps)-target, -mp.log(eps))
        weights = [(1-eps)*w for w in weights] + [eps]
        levels.append(K/eps)
        rates.append(K/eps + mp.log(K))
        n = len(levels)

        def equations(*params):
            T = [0] + list(params[:n])
            endpoint = 0 if uniform else -1-mp.log(mp.fdot(
                weights, [mp.exp(-x) for x in T]))
            values = []
            for z in params[n:]:
                A = mp.fdot(weights, [mp.log1p(mp.exp(z-x)) for x in T])
                U = mp.fdot(weights, [1/(1+mp.exp(z-x)) for x in T])
                values.extend([z-1-A-mp.log(A)-endpoint, (A+1)*U-1])
            return values

        roots = list(mp.findroot(equations, levels+rates, tol=mp.mpf('1e-57')))
        levels, rates = roots[:n], roots[n:]
        err = max(map(abs, equations(*roots)))
        assert err < mp.mpf('1e-50')
        assert all(a < b for seq in (levels, rates)
                   for a, b in zip([0]+seq, seq))
        print(n+1, 'levels, max residual', mp.nstr(err, 3))
        print('  negative log observations', mp.nstr([0]+levels, 10))
        print('  log rates', mp.nstr(rates, 10))


if __name__ == '__main__':
    mp.dps = 80
    for uniform in (False, True):
        print('GPD with uniform' if uniform else 'Lomax with exponential limit')
        example(uniform)
