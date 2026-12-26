"""Independent replay for the all-free strict local FKML maximum."""
import math
from pathlib import Path
from random import Random
import struct
import subprocess
import sys
import tempfile

import mpmath as mp

HERE = Path(__file__).resolve().parent
mp.mp.dps = 55


def score(x, mu, scale, a, b, likelihood=False):
    """Differentiate the quantile numerically at the inverse probabilities."""
    def quantile(p, l=a, r=b):
        return mp.expm1(l*mp.log(p))/l - mp.expm1(r*mp.log1p(-p))/r

    g = [0, -len(x)/scale, 0, 0]
    ll = -len(x)*mp.log(scale)
    for v in x:
        z = (v-mu)/scale
        lo, hi = mp.mpf(0), mp.mpf(1)
        for _ in range(24):
            mid = (lo+hi)/2
            if quantile(mid) < z:
                lo = mid
            else:
                hi = mid
        p = mp.findroot(lambda t: quantile(t)-z, (lo, hi))
        d = mp.diff(quantile, p)
        ll -= mp.log(d)
        if likelihood:
            continue
        # Partial log density derivatives at fixed p and implicit dp.
        slope = mp.diff(quantile, p, 2)/d**2
        g[0] += slope/scale
        g[1] += slope*z/scale
        for j, shape in enumerate([a, b]):
            def q(t, h):
                return quantile(t, h, b) if j == 0 else quantile(t, a, h)
            g[j+2] += (slope*mp.diff(q, (p, shape), (0, 1))
                       -mp.diff(q, (p, shape), (1, 1))/d)
    return ll if likelihood else g


def run(tmp):
    exe = tmp/'local'
    flags = ['c++', '-std=c++17', '-O3', '-ffp-contract=off', '-Wall', '-Wextra', '-Werror']
    subprocess.run([*flags, HERE/'local_fit.cpp', '-o', exe], check=True)
    rng = Random(114)
    x = []
    for _ in range(50):
        u = rng.random()
        rng.gauss(0, 1)
        x.append(math.log(u/(1-u)))
    # A deliberately rounded starting point, with opposite signs for the tails.
    start = [-.42706, 1.18974, .22652, -.10828]
    data = [len(x), 1e-10, *start, 100000, *x]
    (tmp/'in').write_bytes(struct.pack(f'{len(data)}d', *data))
    subprocess.run([exe, tmp/'in', tmp/'out'], check=True)
    res = struct.unpack('27d', (tmp/'out').read_bytes())
    assert res[14] == 1 and res[15]+res[17] <= 100000
    p = list(map(mp.mpf, res[8:12]))
    fit = mp.findroot(lambda *theta: score(x, *theta), p, tol=mp.mpf('1e-35'))
    assert all(res[2*i] <= v <= res[2*i+1] for i, v in enumerate(fit))
    ll = score(x, *p, likelihood=True)
    assert res[12] <= ll <= res[13]
    print('Independent local score replay passed, maximum error',
          mp.nstr(max(abs(v-w) for v, w in zip(fit, p)), 4))


def replay(path):
    """Independently solve the four scores and replay the optimum from peaks_sweep.R."""
    data = path.read_bytes()
    values = list(map(mp.mpf, struct.unpack(f'{len(data)//8}d', data)))
    x = values[14:]
    root = mp.findroot(lambda *theta: score(x, *theta), values[:4], tol=mp.mpf('1e-35'))
    assert all(values[4+i] <= root[i] <= values[8+i] for i in range(4))
    ll = score(x, *root, likelihood=True)
    assert values[12] <= ll <= values[13]
    print('Independent interior replay passed for', len(x), 'observations')


if __name__ == '__main__':
    if len(sys.argv) == 2:
        replay(Path(sys.argv[1]))
    else:
        with tempfile.TemporaryDirectory() as tmp:
            run(Path(tmp))
