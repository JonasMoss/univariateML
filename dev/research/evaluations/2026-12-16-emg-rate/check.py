"""Numerical checks of the EMG profiles. No global certification."""
from mpmath import mp

mp.dps = 55


def test(free):
    levels = [-1, -1, 2] if free else [-2, 2]

    def mean(f):
        return sum(map(f, levels)) / len(levels)

    def profile(h, t):
        k = (h + mp.sqrt(h*h + 4))/2 if free else h

        def residual(y):
            return t*y + 1/k if free else t + y

        def term(y):
            z = residual(y)
            normal = t*y if free else z
            return (mp.log(k) + k*k/2 - k*z + mp.log(mp.ncdf(z-k))
                    - mp.log(mp.npdf(normal)))

        def mills(y):
            s = residual(y) - k
            return mp.npdf(s) / mp.ncdf(s)

        return mean(term), (k if free else 1/h + h - t) - mean(mills)

    h, t = mp.findroot(profile, (6, .69) if free else (2.8, -.19))
    assert max(map(abs, profile(h, t))) < mp.mpf('1e-45')
    assert t < (1/mp.sqrt(2) if free else 0)
    assert mp.diff(lambda x: profile(x, t)[0], h, 2) < 0
    assert mp.diff(lambda x: profile(h, x)[0], t) > 0
    print('free' if free else 'held', 'location', mp.nstr((h, t), 11))
    for h in map(mp.mpf, ([0, 2, 6] if free else [1, 2, 3])):
        for t in map(mp.mpf, ([.4, 1] if free else [-1, 1])):
            derivative = mp.diff(lambda x: profile(x, t)[0], h)
            assert abs(derivative - profile(h, t)[1]) < mp.mpf('1e-45')
            assert mp.diff(lambda x: profile(h, x)[1], t) < 0


if __name__ == '__main__':
    test(False)
    test(True)
