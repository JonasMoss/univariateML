"""Re-solve the fixed-shape likelihood equations as a coupled system."""
from pathlib import Path
import subprocess
import tempfile

import mpmath as mp

mp.mp.dps = 60
sample = list(map(mp.mpf, [-2, -1, -.25, 0, .5, 1, 3]))
here = Path(__file__).resolve().parent


def reference(a, b, mu, sigma):
    # Eliminate a contact observation and recover its location exactly.
    shift = int(a == 1) - int(b == 1)
    free = sample[int(a == 1):len(sample)-int(b == 1)]
    anchor = sample[0] if a == 1 else sample[-1]

    def q(u):
        def t(x, k):
            return (x**k-1)/k if k else mp.log(x)
        return t(u, a) - t(1-u, b)

    def params(args):
        s = args[0]
        return (anchor+shift*s if shift else args[1]), s, args[2-abs(shift):]

    def equations(*args):
        m, s, us = params(args)
        loc = mp.mpf(0)
        scale = -len(sample)
        values = []
        for x, u in zip(free, us):
            z = q(u)
            g = -mp.diff(q, u, 2)/mp.diff(q, u)**2
            loc -= g
            scale -= (z+shift)*g
            values.append(m+s*z-x)
        return [scale] + ([] if shift else [loc]) + values

    initial = [sigma] + ([] if shift else [mu])
    for y in free:
        lo, hi = mp.mpf(0), mp.mpf(1)
        for _ in range(60):
            p = (lo+hi)/2
            if mu+sigma*q(p) < y:
                lo = p
            else:
                hi = p
        initial.append((lo+hi)/2)
    roots = mp.findroot(equations, tuple(initial), tol=mp.mpf('1e-40'))
    m, s, us = params(list(roots))
    assert max(map(abs, equations(*roots))) < mp.mpf('1e-34')
    assert s > 0 and all(0 < u < 1 for u in us)
    ll = -len(sample)*mp.log(s)-abs(shift)*mp.log(2)-sum(mp.log(mp.diff(q,u)) for u in us)
    return m, s, ll


with tempfile.TemporaryDirectory() as tmp:
    exe = Path(tmp)/'joint'
    subprocess.run(['c++', '-std=c++17', '-O2', '-I', here.parents[2]/'univariateML-cpp/include',
                    here/'joint_probe.cpp', '-o', exe], check=True)
    rows = subprocess.check_output([exe], text=True).splitlines()
assert len(rows) == 24
worst, count = 0, 0
for line in rows:
    *values, status = line.split()
    if status == 'uncertified':
        continue
    assert status == 'certified'
    a, b, mu, sigma, ll = [mp.mpf(float(z)) for z in values]
    m, s, height = reference(a,b,mu,sigma)
    error = max(abs(m-mu)/min(1,s), abs(sigma-s)/s, abs(ll-height))
    assert error < 1e-10, (line, error)
    worst = max(worst, error)
    count += 1
print(f'Joint fits compared at 60 digits: {count}/24, maximum scaled discrepancy {float(worst):.3g}')
