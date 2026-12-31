"""Independently solve the free score equations for all FKML hold patterns."""
from pathlib import Path
from random import Random
import subprocess
import tempfile

import mpmath as mp
from local_check import score

HERE = Path(__file__).resolve().parent


def check(mask, row, data, contacts):
    key, *values = row.split()
    assert int(key) == mask and len(values) == 15
    # Import the exact binary64 numbers, including every enclosure endpoint.
    mu, scale, a, b, ll, *bounds = [mp.mpf(float(s)) for s in values]
    theta = [mu, scale, a, b]
    free = [i for i in range(4) if not mask & (1 << i)]
    holds = [1, 1, 1, -.25] if contacts else [0, 1, -.125, -.25]
    for i, held in enumerate(holds):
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

    if contacts:
        # Two exact minima at zero. Only scale and the opposite shape
        # can move on the face. Reconstruct mu=scale, then differentiate
        # the interior data and add the exact contact terms.
        rest = data[2:]
        assert data[:2] == [0, 0] and min(rest) > 0 and a == 1
        assert b != 1
        movable = 0 in free and 1 in free
        shape = 3 in free and b != -1
        assert not (movable and shape)  # This sample selects the lower shape face here.

        def gradient(s, t):
            g = score(rest, s, s, mp.mpf(1), t)
            g[1] -= 2/s
            return g

        s = mp.findroot(lambda u: sum(gradient(u, b)[:2]), scale) if movable else mp.mpf(1)
        t = mp.findroot(lambda v: gradient(s, v)[3], b) if shape else b
        g = gradient(s, t)
        if 0 in free:
            assert g[0] > 0
        elif 1 in free:
            assert g[1] < 0
        if 3 in free and not shape:
            assert t == -1 and g[3] < 0
        solution = [s, s, mp.mpf(1), t]
        optimum = score(rest, *solution, likelihood=True) - 2*mp.log(2*s)
    else:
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
        for contacts, values in [(False, data), (True, [0, 0, .1, .2, .5, 2, 4, 5])]:
            cmd = [exe, 'contacts'] if contacts else [exe]
            rows = subprocess.check_output(cmd, input=' '.join(map(str, values)),
                                           text=True).splitlines()
            assert len(rows) == 15
            sample = list(map(mp.mpf, values))
            error = max(check(mask, row, sample, contacts) for mask, row in enumerate(rows))
            assert error <= mp.mpf('1e-10')
            print('Tied contact' if contacts else 'Interior', '15 FKML masks passed at',
                  mp.mp.dps, 'digits. Maximum scaled error', mp.nstr(error, 5), flush=True)


if __name__ == '__main__':
    main()
