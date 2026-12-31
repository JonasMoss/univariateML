"""Compare free-size bbinom results with independent short profiles (#124).

Run with Python 3, NumPy, SciPy and a C++17 compiler with Boost headers.
The grid checks individual inequalities. See the companion note for the
argument covering sizes outside the grid.
"""
from collections import Counter
import os
from pathlib import Path
import shlex
import subprocess
import tempfile

import numpy as np
from scipy.special import betaln, digamma, gammaln
from scipy.stats import nbinom


ROOT = Path(__file__).resolve().parents[3]
PROBE = r"""
#include "cppunivariate/distributions/bbinom/mle.hpp"
#include <iomanip>
#include <iostream>
int main() {
  std::cout << std::setprecision(17);
  int h;
  double a, b;
  while (std::cin >> h >> a >> b) {
    std::vector<int> x(h);
    for (auto& v : x) std::cin >> v;
    const auto f = cppunivariate::bbinom_mle({x.data(),x.size()},NAN,1e-10,500,
                                              a ? a : NAN,b ? b : NAN);
    const auto o = cppunivariate::outcome(f);
    if (!o.certified) return 1;
    if (o.kind == cppunivariate::OutcomeKind::Estimate)
      std::cout << "finite " << f.size << " " << f.logLik << "\n";
    else if (o.kind == cppunivariate::OutcomeKind::Limit &&
             f.stop_detail.limit_model == cppunivariate::StopModel::Nbinom)
      std::cout << "limit 0 " << f.stop_detail.limit_loglik << "\n";
    else return 2;
  }
}
"""


def samples():
    rng = np.random.default_rng(241229)
    for _ in range(180):
        n = rng.integers(2, 31)
        x = rng.integers(0, n + 1, size=rng.integers(3, 13))
        if min(x) != max(x):
            a, b = np.exp(rng.uniform(-3, 4, size=2))
            yield x, a, 0
            yield x, 0, b
            yield x, a, b
    for x in [[0, 0, 0, 2], [7, 8, 13], [0, 3, 10, 48], [0, 100],
              [1, 1, 2], [0, 1], [0, 5, 10, 15, 20]]:
        for held in [.01, .1, .4, .9, 1., 1.2, 2.1, 5., 70]:
            yield np.array(x), held, 0
            yield np.array(x), 0, held


def profile(x, n, a, b):
    if not (a and b):
        y = n - x if a else x
        held = a + b

        def score(s):
            return (np.mean(digamma(y + s), axis=1, keepdims=True) - digamma(s)
                    - digamma(s + held + n) + digamma(s + held))

        lo, hi = np.full_like(n, 1e-12), np.full_like(n, 1e7)
        assert np.all(score(lo) > 0) and np.all(score(hi) < 0)
        for _ in range(48):
            mid = np.sqrt(lo * hi)
            up = score(mid) > 0
            lo, hi = np.where(up, mid, lo), np.where(up, hi, mid)
        a, b = (a, mid) if a else (mid, b)
    return np.sum(gammaln(n+1) - gammaln(x+1) - gammaln(n-x+1)
                  + betaln(x+a, b+n-x) - betaln(a, b), axis=1)


def main():
    cases = list(samples())
    data = ''.join(' '.join(map(str, [len(x), a, b, *x])) + '\n' for x, a, b in cases)
    with tempfile.TemporaryDirectory() as work:
        exe = Path(work) / 'probe'
        flags = shlex.split(os.environ.get('CPPFLAGS', ''))
        cmd = shlex.split(os.environ.get('CXX', 'c++'))
        subprocess.run([*cmd, *flags, '-std=c++17', '-O1', '-IunivariateML-cpp/include',
                        '-x', 'c++', '-', '-o', exe], cwd=ROOT, input=PROBE, text=True, check=True)
        results = subprocess.check_output([exe], input=data, text=True).splitlines()
    assert len(results) == len(cases)
    counts = Counter()
    for (x, a, b), line in zip(cases, results):
        kind, size, value = line.split()
        size, value = float(size), float(value)
        counts[kind] += 1
        grid = np.arange(max(x), max(x) + 251, dtype=float)
        if size > grid[-1]:
            grid = np.r_[grid, size-1, size, size+1]
        heights = profile(x, grid[:, None], a, b)
        assert max(heights) <= value + 1e-6, (x, a, b, line)
        if kind == 'finite':
            assert abs(heights[grid == size].item() - value) < 1e-6, (x, a, b, line)
        else:
            assert a and not b
        if a and not b:
            face = nbinom.logpmf(x, a, a / (a + x.mean())).sum()
            assert face <= value + 1e-8, (x, a, b, line)
            if kind == 'limit':
                assert abs(face - value) < 1e-8, (x, a, b, line)
    print(dict(counts))


if __name__ == '__main__':
    main()
