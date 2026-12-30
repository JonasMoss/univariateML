"""Independently solve the free score equations for all FKML hold patterns."""
from pathlib import Path
from random import Random
import subprocess
import tempfile

import mpmath as mp
from local_check import score

HERE = Path(__file__).resolve().parent


def check(mask, row, data):
    key, *values = row.split()
    assert int(key) == mask and len(values) == 15
    # Import the exact binary64 numbers, including every enclosure endpoint.
    mu, scale, a, b, ll, *bounds = [mp.mpf(float(s)) for s in values]
    theta = [mu, scale, a, b]
    free = [i for i in range(4) if not mask & (1 << i)]
    for i, held in enumerate([0, 1, -.125, -.25]):
        if i not in free:
            assert theta[i] == held

    def lift(args):
        p = theta.copy()
        for i, t in zip(free, args):
            p[i] = t
        return p

    def equations(*args):
        gradient = score(data, *lift(args))
        return tuple(gradient[i] for i in free)

    root = mp.findroot(equations, tuple(theta[i] for i in free), tol=mp.mpf('1e-32'))
    solution = lift(root)
    optimum = score(data, *solution, likelihood=True)
    for j, x in enumerate([*solution, optimum]):
        assert bounds[2*j] <= x <= bounds[2*j+1], (mask, j, x, bounds[2*j:2*j+2])
    assert abs(ll-optimum) <= mp.mpf('1e-10') * max(1, abs(optimum))
    return max(abs(theta[i] - solution[i]) / max(abs(solution[i]), solution[1] if i < 2 else 1)
               for i in free)


def main():
    rng = Random(114)
    data = [rng.gauss(0, 1) for _ in range(40)]
    with tempfile.TemporaryDirectory() as tmp:
        exe = Path(tmp) / 'mask_probe'
        subprocess.run(['c++', '-std=c++17', '-O2', '-Wall', '-Wextra', '-Werror',
                        '-ffp-contract=off', '-I', HERE.parents[2] / 'univariateML-cpp/include',
                        HERE / 'mask_probe.cpp', '-o', exe], check=True)
        rows = subprocess.check_output([exe], input=' '.join(map(str, data)), text=True).splitlines()
    assert len(rows) == 15
    sample = list(map(mp.mpf, data))
    error = max(check(mask, row, sample) for mask, row in enumerate(rows))
    assert error <= mp.mpf('1e-10')
    print('15 FKML masks passed at', mp.mp.dps, 'digits. Maximum scaled error', mp.nstr(error, 5))


if __name__ == '__main__':
    main()
