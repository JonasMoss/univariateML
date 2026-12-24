"""Independent 80-digit checks at rounded binary64 inputs."""
import itertools
import math
from pathlib import Path
import re
import subprocess
import tempfile

import mpmath as mp

HERE = Path(__file__).resolve().parent
mp.mp.dps = 80


def box(t, u):
    return (u**t - 1) / t if t else mp.log(u)


def case(a, b, lp, lower):
    # Reflect first so the target is a small lower probability.
    l, r = map(mp.mpf, (a, b) if lower else (b, a))
    sign = 1 if lower else -1

    def q(p):
        return box(l, p) - box(r, 1 - p)

    value = q(mp.exp(lp))
    x = float(value)
    if l > 0 and x <= -1/l:
        logp = -mp.inf
        logd = -mp.log(2) if l == 1 and x == -1 else -mp.inf
    else:
        def residual(z):
            return q(mp.exp(z)) - x
        logp = mp.findroot(residual, mp.mpf(lp), solver='newton', verify=False)
        assert abs(residual(logp)) < mp.mpf('1e-48') * max(1, abs(x))
        u = mp.exp(logp)
        logd = -mp.log(u**(l-1) + (1-u)**(r-1))
    draw = .75 + sign*2.5*(q(mp.mpf(.375 if lower else .625))-q(mp.mpf(.5))) / (
        q(mp.mpf(.75))-q(mp.mpf(.25)))
    return (a, b, lp, int(lower), sign*x), (
        sign*value, logp, logd, mp.exp(logp) if lower else -mp.expm1(logp),
        mp.exp(logd), draw, .75, 2.5, sign*value, -sign*value)


def extremes(tmp):
    # Source-level emulation avoids the long-double libm ABI mismatch
    # that -mlong-double-64 would introduce on an x86 Linux host.
    for narrow in (False, True):
        for name in ('dpqr.hpp', 'coordinates.hpp', 'extremes.cpp'):
            core = HERE.parents[2] / 'univariateML-cpp/include/cppunivariate/distributions/fkml'
            source = ((HERE if name.endswith('.cpp') else core) / name).read_text()
            if narrow:
                source = re.sub(r'(?<=\d)L\b', '', source.replace('long double', 'double'))
            (tmp / name).write_text(source)
        exe = tmp / 'extremes'
        subprocess.run(['c++', '-std=c++17', '-O2', '-Wall', '-Wextra', '-Werror',
                        tmp / 'extremes.cpp', '-o', exe], check=True)
        subprocess.run([exe], check=True)
    print('Extreme and invalid inputs passed in native and emulated binary64 modes')


def main():
    shapes = [-1, -.5, -1e-12, 0, 1e-12, .14, .5, 1]
    cases = [case(*args) for args in itertools.product(
        shapes, shapes, (-.7, -2, -12, -50), (True, False))]
    cases.extend(case(a, .5, -1000, True) for a in (0, -.25))
    data = ''.join(' '.join(map(str, args))+'\n' for args, _ in cases)
    with tempfile.TemporaryDirectory() as tmp:
        extremes(Path(tmp))
        exe = Path(tmp) / 'probe'
        subprocess.run(['c++', '-std=c++17', '-O2', '-Wall', '-Wextra',
                        '-I', HERE.parents[2] / 'univariateML-cpp/include',
                        HERE / 'probe.cpp', '-o', exe], check=True)
        rows = subprocess.check_output([exe], input=data, text=True).splitlines()
    assert len(rows) == len(cases)
    names = 'q logp logd p d draw median iqr diagonal reflection'.split()
    errors = []
    for (args, expected), row in zip(cases, rows):
        fields = row.split()
        assert len(fields) == len(names)
        for name, actual, ref in zip(names, fields, expected):
            atol = 0 if name in ('p', 'd') else 2e-13
            if not math.isclose(float(actual), float(ref), abs_tol=atol, rel_tol=2e-12):
                errors.append((args, name, actual, float(ref)))
    if errors:
        raise AssertionError((len(errors), errors[:10]))
    print(f'{len(rows)} cases passed, {len(names)} comparisons each')


if __name__ == '__main__':
    main()
