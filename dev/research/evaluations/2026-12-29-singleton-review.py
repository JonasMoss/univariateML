"""Check q-Gaussian two-level location decisions by exact arithmetic (#159)."""
from collections import Counter
from fractions import Fraction
from math import inf, ldexp, nextafter, sqrt
import os
from pathlib import Path
from random import Random
import shlex
import subprocess
import tempfile


ROOT = Path(__file__).resolve().parents[3]
PROBE = r"""
#include "cppunivariate/distributions/qgauss/mle.hpp"
#include <cstdio>
int main() {
  namespace q = cppunivariate;
  double lo, hi, eta, sigma;
  while (std::scanf("%la%la%la%la",&lo,&hi,&eta,&sigma)==4) {
    const double x[]{lo,hi};
    const auto fit = q::qgauss_fixed({x,2},eta,NAN,sigma,1e-10,200);
    if (fit.status==q::QgaussStatus::OutsideSupport) std::puts("outside");
    else if (fit.status==q::QgaussStatus::NumericalFailure) std::puts("stop");
    else {
      const auto out = q::outcome(fit);
      if (fit.status!=q::QgaussStatus::Ok || !out.certified || !out.uniqueness_known ||
          out.unique==bool(fit.maximizers.size) || fit.maximizers.singleton()) return 1;
      std::puts(out.unique ? "single" : "set");
    }
  }
}
"""


def cases():
    rng = Random(159)
    for _ in range(1200):
        exponent = rng.randint(-890, 890)
        hi = ldexp(rng.uniform(1, 2), exponent)
        lo = (-hi * rng.random() if rng.randrange(2) else
              ldexp(hi * rng.choice([-1, 1]), -rng.randint(2, 240)))
        for eta in (-1., 1., rng.uniform(.25, 4)):
            s = (hi - lo) / 2 * sqrt(abs(eta))
            for sigma in (nextafter(s, 0.), s, nextafter(s, inf)):
                yield lo, hi, eta, sigma


def expected(sample):
    lo, hi, eta, sigma = map(Fraction, sample)
    half = (hi - lo) / 2
    if eta == -1:
        if half > sigma:
            return 'outside'
        return 'single' if half == sigma else 'set'
    radius2 = half**2 - sigma**2 / eta
    if radius2 <= 0:
        return 'single'
    # Both real roots round to the same location if the entire interval
    # between them lies strictly inside one rounding cell.
    center = (hi + lo) / 2
    mid = float(center)
    left = (Fraction(mid) + Fraction(nextafter(mid, -inf))) / 2
    right = (Fraction(mid) + Fraction(nextafter(mid, inf))) / 2
    if radius2 < min(center - left, right - center)**2:
        return 'stop'
    return 'set'


def main():
    samples = list(cases())
    data = ''.join(' '.join(x.hex() for x in row) + '\n' for row in samples)
    with tempfile.TemporaryDirectory() as tmp:
        binary = Path(tmp) / 'probe'
        compiler = shlex.split(os.environ.get('CXX', 'c++'))
        flags = shlex.split(os.environ.get('CPPFLAGS', ''))
        subprocess.run([*compiler, *flags, '-std=c++17', '-O1', '-IunivariateML-cpp/include',
                        '-x', 'c++', '-', '-o', binary], input=PROBE, text=True, cwd=ROOT, check=True)
        results = subprocess.check_output([binary], input=data, text=True).splitlines()
    assert len(results) == len(samples)
    for row, result in zip(samples, results):
        want = expected(row)
        assert result == want, (row, result, want)
    print(len(results), Counter(results))


if __name__ == '__main__':
    main()
