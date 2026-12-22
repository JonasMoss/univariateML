"""Internal driver for mlfkml_certified. All observations are binary64."""
from fractions import Fraction as F
from math import inf, isfinite, nextafter
from pathlib import Path
import struct
import subprocess
import sys
import tempfile

from rank_box import outer
from global_bound import log_supremum


def estimate(bounds, edge, flip, x, tol):
    """Choose a supported representative and check the contract exactly."""
    values = [lo/2 + hi/2 for lo, hi in bounds]
    if edge:
        # An independently rounded location could exclude the minimum.
        values[0] = x[0] + values[1]
        if not isfinite(values[0]):
            return None
        if F(values[0]) > F(x[0]) + F(values[1]):
            values[0] = nextafter(values[0], -inf)
    mu, sigma, a, b = map(F, values)
    if sigma <= 0 or (mu-F(x[0]))*a > sigma or (F(x[-1])-mu)*b >= sigma:
        return None
    for i, (value, (lo, hi)) in enumerate(zip(values, bounds)):
        error = max(abs(F(value)-F(lo)), abs(F(value)-F(hi)))
        floor = bounds[1][0] if i < 2 else 1
        if error > F(tol)*max(floor, lo, -hi):
            return None
    if flip:
        values = [-values[0], values[1], values[3], values[2]]
        bounds = [(-bounds[0][1], -bounds[0][0]), bounds[1], bounds[3], bounds[2]]
    return values + [v for pair in bounds for v in pair]


def certify(x, tol, budget, worker):
    """Prove global uniqueness and coefficient bounds or give a failure stage."""
    x = sorted(x)
    if not 1000 <= len(x) <= 10000000:
        return 'size', 0, None
    region = outer(x)
    if region is None:
        return 'rank', 0, None
    edge, flip, bounds = region
    if flip:
        x = [-v for v in reversed(x)]
    lines = [len(x), int(edge), budget] + [v for pair in bounds for v in pair] + x
    response = subprocess.run([worker()], input=' '.join(map(str, lines)), text=True,
                              stdout=subprocess.PIPE, check=True).stdout.split()
    stage, nodes = response[:2]
    if stage != 'unique':
        return stage, int(nodes), None
    if len(response) != 10:
        raise ValueError('incomplete FKML certificate')
    bounds = list(zip(map(float, response[2::2]), map(float, response[3::2])))
    result = estimate(bounds, edge, flip, x, tol)
    return ('unique' if result else 'precision'), int(nodes), result


def compile_worker(directory):
    exe = Path(directory)/'certify'
    subprocess.run(['c++', '-std=c++17', '-O3', '-ffp-contract=off',
                    Path(__file__).with_suffix('.cpp'), '-o', exe], check=True)
    return exe


if __name__ == '__main__':
    _, path, limit = sys.argv
    data = Path(path).read_bytes()
    tol, *sample = struct.unpack(f'<{len(data)//8}d', data)
    with tempfile.TemporaryDirectory() as tmp:
        stage, nodes, result = certify(sample, tol, int(limit), lambda: compile_worker(tmp))
    limits = log_supremum(sample)
    values = list(limits or []) + (result or [])
    Path(path).write_bytes(struct.pack(f'<{len(values)}d', *values))
    print(stage, nodes)
