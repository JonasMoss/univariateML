"""Independent high-precision check of the contact fit from contact_sweep.R."""
from pathlib import Path
import struct
import sys

import mpmath as mp

mp.mp.dps = 50
data = Path(sys.argv[1]).read_bytes()
values = list(map(mp.mpf, struct.unpack(f'{len(data)//8}d', data)))
_, scale, a, b = values[:4]
lower, upper = values[4:8], values[8:12]
x = values[14:]
flip = b == 1
if flip:
    x = [-v for v in x]
    b = a
low = min(x)
distances = [v-low for v in sorted(x)[1:]]


def evaluate(s, b, likelihood=False):
    """Differentiate the contact quantile numerically and solve both scores."""
    u, v = -len(x)/s, 0
    ll = -len(x)*mp.log(s)-mp.log(2)

    def q(p, shape):
        return p + (1-(1-p)**shape)/shape

    for distance in distances:
        z = distance/s
        left, right = mp.mpf(0), mp.mpf(1)
        for _ in range(16):
            mid = (left+right)/2
            if q(mid, b) < z:
                left = mid
            else:
                right = mid
        p = mp.findroot(lambda t: q(t, b)-z, (left, right))
        d = mp.diff(q, (p, b), (1, 0))
        g = mp.diff(q, (p, b), (2, 0))/d**2
        u += g*z/s
        v += g*mp.diff(q, (p, b), (0, 1))-mp.diff(q, (p, b), (1, 1))/d
        ll -= mp.log(d)
    return ll if likelihood else (u, v)


if b == -1:
    shape = b
    s = mp.findroot(lambda t: evaluate(t, b)[0], scale, tol=mp.mpf('1e-32'))
    inward = evaluate(s, b)[1]
    assert inward < 0
    print('Inward score', mp.nstr(inward, 12))
else:
    s, shape = mp.findroot(evaluate, (scale, b), tol=mp.mpf('1e-32'))
fit = (-(low+s), s, shape, 1) if flip else (low+s, s, 1, shape)
assert all(l <= t <= h for l, t, h in zip(lower, fit, upper))
assert values[12] <= evaluate(s, shape, True) <= values[13]
print('Independent contact replay passed for', len(x), 'observations')
