"""Independent FKML likelihood challenges with SciPy, not global certificates."""
from fractions import Fraction
import math
import os
from pathlib import Path
import subprocess
import tempfile

for name in ('OPENBLAS_NUM_THREADS', 'MKL_NUM_THREADS', 'OMP_NUM_THREADS'):
    os.environ[name] = '1'

import numpy as np
from scipy import optimize, special

HERE = Path(__file__).resolve().parent


def loglik(x, mu, sigma, a, b):
    """Invert in log odds with Brent's method. The C++ kernel bisects log tails."""
    result = -len(x)*math.log(sigma)
    for y in x:
        z = (y-mu)/sigma
        if a == 1 and y == x[0] and abs(z+1) <= 1e-12:
            result -= math.log(2)
            continue
        if b == 1 and y == x[-1] and abs(z-1) <= 1e-12:
            result -= math.log(2)
            continue
        if (a > 0 and z <= -1/a) or (b > 0 and z >= 1/b):
            return -math.inf

        def residual(t):
            return (special.boxcox(special.expit(t), a) -
                    special.boxcox(special.expit(-t), b) - z)

        if residual(-80) > 0 or residual(80) < 0:
            return -math.inf
        t = optimize.brentq(residual, -80, 80, xtol=2e-14)
        result -= math.log(special.expit(t)**(a-1) + special.expit(-t)**(b-1))
    return result


def challenge(x, fit):
    """Independent feasible candidates, including both positive-density contacts."""
    left, right = x[0], x[-1]
    width = right-left
    best = -len(x)*math.log(width)
    mu, scale, a, b = fit
    q1, median, q3 = np.quantile(x, [.25, .5, .75])
    iqr = q3-q1

    def inner(z):
        loc, log_slack, l, r = z
        s = max(l*(loc-left) if l > 0 else 0, r*(right-loc) if r > 0 else 0)
        s += math.exp(log_slack)
        return min(1e10, -loglik(x, loc, s, l, r))

    # The logarithmic slack chart enforces both finite support constraints.
    # Optimise from empirical quartiles and separately refine the C++ fit.
    starts = [[median, math.log(iqr/3), 0, 0]]
    if a < 1 and b < 1:
        slack = scale-max(0, a*(mu-left) if a > 0 else 0, b*(right-mu) if b > 0 else 0)
        if slack > 0:
            starts.append([mu, math.log(slack), a, b])
    for start in starts:
        res = optimize.minimize(inner, start, method='L-BFGS-B',
                                bounds=[(left-width, right+width),
                                        (math.log(width)-30, math.log(width)+2),
                                        (-1, .99999), (-1, .99999)],
                                options={'ftol': 1e-11})
        best = max(best, -res.fun)
    for data in (x, -x[::-1]):
        def contact(z):
            log_slack, shape = z
            s = width*max(0, shape/(1+shape) if shape > 0 else 0)
            s += math.exp(log_slack)
            return min(1e10, -loglik(data, data[0]+s, s, 1, shape))
        res = optimize.minimize(contact, [math.log(iqr/3), 0], method='L-BFGS-B',
                                bounds=[(math.log(width)-30, math.log(width)+2),
                                        (-1, .99999)], options={'ftol': 1e-11})
        best = max(best, -res.fun)
    return best


def samples():
    rng = np.random.default_rng(114)
    for name, l, r in [('left-heavy', -.65, .4), ('right-heavy', .6, -.5),
                       ('two-heavy', -.45, -.3), ('logistic', 0., 0.),
                       ('bounded', .4, .75), ('left-contact', 1., -.3),
                       ('right-contact', .4, 1.)]:
        u = np.sort(rng.random(24))
        yield name, 2.5+1.7*(special.boxcox(u, l)-special.boxcox(1-u, r))
    # Mixed clusters and a possible remote observation.
    rng = np.random.default_rng(24)
    for i in range(3):
        x = np.r_[rng.normal(0, 1, 4), rng.normal(rng.uniform(-3, 3), .05, 4),
                  rng.normal()*20]
        yield f'mixture-{i}', np.sort(x)
    yield 'secondary', np.array([0., 1e-14, 1-1e-14, 1.])
    yield 'clumps', np.array([-1.0001, -.9999, .9999, 1.0001])


def main():
    cases = list(samples())
    data = ''.join(f'{len(x)} ' + ' '.join(map(str, x))+'\n' for _, x in cases)
    with tempfile.TemporaryDirectory() as tmp:
        exe = Path(tmp) / 'mle_probe'
        subprocess.run(['c++', '-std=c++17', '-O2', '-Wall', '-Wextra',
                        '-I', HERE.parents[2] / 'univariateML-cpp/include',
                        HERE / 'mle_probe.cpp', '-o', exe], check=True)
        rows = subprocess.check_output([exe], input=data, text=True).splitlines()
        from corner_replay import replay
        replay(exe)
    assert len(rows) == len(cases)
    for (name, x), row in zip(cases, rows):
        status, *args = row.split()
        assert status == ('exact_uniform' if name in ('secondary','clumps') else 'uncertified')
        mu, sigma, a, b, ll, calls = map(float, args)
        # Check support exactly before accepting any nearly contacting replay.
        assert 0 < calls <= 5000 and sigma > 0 and max(abs(a), abs(b)) <= 1
        if a > 0:
            assert Fraction(mu)-Fraction(sigma)/Fraction(a) <= Fraction(x[0])
        if b > 0:
            assert Fraction(mu)+Fraction(sigma)/Fraction(b) >= Fraction(x[-1])
        check = loglik(x, mu, sigma, a, b)
        assert abs(ll-check) < 1e-8
        best = challenge(x, (mu, sigma, a, b))
        assert best-ll <= 1e-6, (name, best-ll)
        if name == 'secondary':
            # Explicit nonoptimal contact witness from TASK-276. The two
            # samples on the boundary of the left cluster are 1e-14 apart.
            v = 1e-5
            scale = v/(1-v*v)
            secondary = loglik(x, scale, scale, 1, -1)
            assert abs(secondary-math.log(.25)) < 1e-7 and ll-secondary > 1
        print(f'{name:16s} calls={int(calls):4d} replay={check-ll:+.3g} '
              f'challenge={best-ll:+.5g}')


if __name__ == '__main__':
    main()
