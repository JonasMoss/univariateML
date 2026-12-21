"""Independent numerical comparison against both unprofiled scores."""
import math
import random
import sys

from mpmath import mp
from rounded import fit


def reference(x, family, mu, pair):
    with mp.workprec(320):
        if family == 'gumbel':
            y = [-mp.mpf(v) for v in x]
            k, b = 1/mp.mpf(pair[1]), -mp.mpf(pair[0])
        else:
            sign = 1 if family == 'weibull' else -1
            y = [sign*mp.log(mp.mpf(v)-mu) for v in x]
            k, b = mp.mpf(pair[0]), sign*mp.log(pair[1])
        # Refine in dimensionless coordinates, including the location.
        def scores(r, h):
            z = [r*(k*(v-b)-h) for v in y]
            w = [mp.exp(t) for t in z]
            return sum(w)-len(y), len(y)+sum(t*(1-a) for t,a in zip(z,w))

        r, h = mp.findroot(scores, (1, 0), tol=mp.mpf('1e-72'))
        b, k = b+h/k, r*k
        result = (-b, 1/k) if family == 'gumbel' else (k, mp.exp(sign*b))
        return tuple(map(float, result))


if __name__ == "__main__":
    rng = random.Random(47)
    tiny, huge = math.ulp(0.), sys.float_info.max
    count = 0
    for family in ('weibull', 'invweibull', 'frechet', 'gumbel'):
        samples = [[1., 2., 3.], [1., math.nextafter(1., 2.)], [1.]*30+[10.],
                   [tiny, huge], [tiny, 2*tiny]]
        samples += [[2**rng.uniform(-40, 40) for _ in range(rng.randint(2, 20))]
                    for _ in range(20)]
        if family == 'gumbel':
            samples += [[-huge, huge], [-3., 0., 1.]]
        for x in samples:
            mu = -0.125 if family == 'frechet' and min(x) > tiny else 0.
            pair = fit(x, family, mu=mu)
            assert pair == fit(reversed(x), family, mu=mu)
            # Subnormal outputs can be too coarse for a Newton seed.
            if min(map(abs, pair)) >= sys.float_info.min:
                assert pair == reference(x, family, mu, pair), (x, family, pair)
                count += 1

    assert fit([1., 2., 3.], 'invweibull') == fit([2., 3., 4.], 'frechet', mu=1.)
    for sample, error, options in [([], ValueError, {}), ([0., 1.], ValueError, {}),
                                   ([2., 2.], ValueError, {}), ([math.inf], ValueError, {}),
                                   ([1., 2.], ArithmeticError, {'precisions': (32,)})]:
        try:
            fit(sample, **options)
        except error:
            continue
        raise AssertionError(sample)
    print(count, 'joint score comparisons passed')
