# How far are d/p/q from correct rounding?

Stage 1 of the d/p/q rounding question, 2026-12-22: measure how many ulps the
functions miss by, then remove the avoidable error. The first pass changed no
library code. The second fixed the shared causes it found, and corrected
defects in the truth tables that it had mistaken for library errors.

## Method

A truth table should store the **nearest binary64** to a high-precision mpmath
value ([truth generator](../quality/truth.py)). Where it does, a function that
returns exactly the stored value is correctly rounded, and a distance of $k$
representable doubles means an error between $k-\tfrac12$ and $k+\tfrac12$
ulps. Evidence class: comparison against an independent high-precision oracle,
at the tabulated points only (about 71,000 log densities, 142,000 log
probabilities and 61,000 quantiles over 104 truth tables, counting modifier
variants). The points are the existing truth grids, with their deliberate
extremes. They are not a random sample of inputs.

Measured: log density, log lower and upper probability, and quantiles on the
natural and log scales. Not measured: natural-scale densities and
probabilities (the tables store only logs), and samplers.

Log probabilities are split by $|v|$, the magnitude of the true value:
`near0` for $|v|<10^{-3}$, `mid` for $10^{-3}\le|v|<1$ and `big` for
$|v|\ge1$. The contract's absolute floor, $10^{-10}\max(1,|v|)$, lets `near0`
values lose all relative accuracy. 360 discrete quantile rows that sit on a
jump, where the table accepts two lattice points, are excluded.

## Reproduce

```bash
cmake -S univariateML-cpp -B build-ulp -DCPPUNIV_TEST_OPTIMIZE=ON
nice -n 10 cmake --build build-ulp --target distribution_tests -j4
cd univariateML-cpp/tests && mkdir -p /tmp/ulp-dump && \
  MLTEST_TRUTH_DUMP_DIR=/tmp/ulp-dump nice -n 10 ../../build-ulp/tests/distribution_tests \
  --test-case="*truth table*,gengamma: high precision*"
cd ../.. && python3 dev/validation/dpqr-ulp/analyse.py /tmp/ulp-dump dev/validation/dpqr-ulp/results
```

"Before" is commit `1bcaae76`, dumped the same way and scored against the
corrected tables with `analyse.py --truth-from NEW_DUMP OLD_DUMP OUT_DIR`. Both
runs used g++ 13, `-O2 -DNDEBUG` and Ubuntu's Boost 1.83 headers. The R package
uses the BH headers, whose version may differ.

Outputs: [summary.csv](results/summary.csv),
[by-family.csv](results/by-family.csv) (bins and the worst row per family and
kind) and [max-ulps.csv](results/max-ulps.csv), with the earlier
[summary](results/before/summary.csv) and
[maxima](results/before/max-ulps.csv) alongside.

## Results

Cumulative share of values within $k$ ulps of the stored truth, before → after.
"0" means correctly rounded.

| kind | n | 0 | ≤1 | ≤64 | ≤2²⁰ |
|---|---|---|---|---|---|
| log density, continuous | 40,956 | 54.0 → 55.4% | 86.0 → 87.2% | 98.8 → 98.9% | 99.6 → 99.6% |
| log density, discrete | 30,167 | 56.5 → 65.1% | 81.0 → 87.9% | 99.9 → 99.9% | 100 → 100% |
| log probability, $\lvert v\rvert\ge1$, continuous | 38,127 | 62.8 → 67.4% | 89.2 → 91.7% | 99.5 → 99.6% | 100 → 100% |
| log probability, $\lvert v\rvert\ge1$, discrete | 28,764 | 59.5 → 72.7% | 80.1 → 90.8% | 97.7 → 99.7% | 100 → 100% |
| log probability, mid, continuous | 11,610 | 48.1 → 52.7% | 72.6 → 77.4% | 99.3 → 99.5% | 100 → 100% |
| log probability, mid, discrete | 7,380 | 30.8 → 35.6% | 56.1 → 65.9% | 90.8 → 96.7% | 100 → 100% |
| log probability, near 0, continuous | 32,175 | 24.8 → 29.3% | 27.4 → 33.4% | 74.1 → 77.7% | 99.5 → 100% |
| log probability, near 0, discrete | 24,190 | 36.1 → 44.9% | 39.1 → 50.6% | 75.5 → 86.4% | 95.6 → 99.2% |
| quantile, continuous | 51,944 | 61.1 → 67.1% | 72.1 → 79.6% | 94.4 → 96.6% | 100 → 100% |
| quantile, discrete | 8,738 | 97.7 → 97.7% | 97.8 → 97.8% | 98.3 → 98.3% | 100 → 100% |

Of 274,051 values, 26,089 moved closer to the truth and 2,738 moved away, 566 of
those by more than 4 ulps. The largest error among these 566 is
$1.0\times10^{-11}$ relative (a `bnbinom` quantile that was already 49,085 ulps
off), so none comes near the contract. Many of the rest are power and gamma
quantiles where both versions carry the same amplified error.

## What was wrong, and what changed

1. **Exp of a sum of logs.** $\exp(\log a+\log b)$ multiplies the rounding error
   by the size of the logs. `exp`, `gamma`, `weibull` and `unif` all missed the
   lower quantile at $p=10^{-300}$ by the same 547 ulps for this reason. The
   elementary families now use natural-scale quotients, powers and roots with an
   `fma` residual correction, and go through logs only outside the normal range
   (`special/tails.hpp`).
2. **Solvers that stopped early.** The `slash`, `bhatt` and `nig` quantiles ended
   a bisection at a bracket worth thousands of ulps. They now finish with Newton
   or Halley steps. They are also several times faster.
3. **Recurrences in logs.** `pig` accumulated $k$ rounded logs. It now runs the
   ratio recurrence in two-word arithmetic.
4. **Lost tails next to probability 1.** `dlaplace`, `gev`, `unif`, `cmb`,
   `sgomp` and `naka` returned a log probability of exactly 0 at about 590 rows
   whose truth is a tiny negative number. They now use the complementary tail.
5. **Cancellation in products of parameters.** `lomax` with $\lambda=10^{-8}$,
   $\kappa=10^{8}$ at $x=10^{-30}$ has log density $2.09\times10^{-17}$, because
   the exact binary product $\lambda\kappa$ is $1+2.1\times10^{-17}$. The first
   pass returned the wrong sign.

### Corrections to the first pass

The first version of this note blamed the near-0 losses on code that takes the
log of a probability near 1. Mostly that was wrong. The shared code already used
`log1mexp`, and many of the misses were **defects in the truth tables**: 4,327
stored log probabilities were 0 although the exact value is a tiny negative
number, and 588 more had lost digits. They lie in 24 tables and are now
corrected. The test had not caught them because both values meet the contract's
absolute floor. The truth check now also rejects a positive log probability.

[refresh_tails.py](refresh_tails.py) recomputes stored log tails at a table's own
points and reports or writes the differences:

```bash
python3 dev/validation/dpqr-ulp/refresh_tails.py --digits 250 pig binom
```

Eighty digits are not always enough. Routes that sum to a point and subtract
from 1 have an absolute error near $10^{-80}$, which already spoils tails around
$10^{-70}$. `pig`, `binom`, `bbinom` and `tpois` needed 250 digits. Rows that
store `-Inf` are left alone, and `zipf`, `zib`, `zmbinom` and `ztbinom` are
skipped because their fixtures need a dossier density.

## What remains

- **Near-0 log probabilities.** About a fifth of the continuous rows are still
  more than 64 ulps off. These are values such as $-10^{-300}$, a natural-scale
  tail in disguise: an error in its exponent is multiplied by about 690. Removing
  it takes the exponent in two words, as `nig` now does.
- **`skellam`** has 194 near-0 rows with no correct digits, for example
  $-1.1\times10^{-16}$ against $-6\times10^{-17}$. This is inside the absolute
  floor, but it is the largest gap left in the library.
- **`zmbinom`** has three stored log probabilities of $+4\times10^{-81}$. The
  library's 0 is not the error there; the table is.
- **Densities crossing zero on the log scale** (`betapr`, `gompertz`,
  `invburr` and others) cancel, which leaves a small absolute error
  ($2\times10^{-13}$ in the worst `invburr` row) on a value near 0. That is why
  0.4% of continuous log densities exceed $2^{20}$ ulps.
- **Ill-conditioned quantiles.** `nig` quantiles near $10^{-9}$ beside a center of
  order 1 still miss by up to $3.9\times10^{8}$ ulps, with an absolute error near
  $10^{-16}$. Fixing them needs the CDF beyond double precision.
- **Untouched solvers**: the quantiles of `ht`, `invgauss`, `sn`, `gpd`,
  `yulesimon` and `bnbinom` miss by about $10^{4}$ to $4\times10^{5}$ ulps at
  worst, inside the contract. Whether they share the early stopping of item 2
  has not been checked.

## What this says about correct rounding

The simplest families are now close to faithful: every tabulated `exp` log
probability and quantile is within 1 ulp. Correct rounding itself still needs a rounding test and a fallback, as in the
[MLE work](../../correct-rounding/README.md): rigorous enclosures for log
density and probability, and the two midpoint signs of $F-p$ for quantiles. The
ill-conditioned quantiles show where that fallback will be expensive. Natural
candidates are the elementary CDFs (`exp`, `weibull`, `pareto`, `logis`,
`gumbel`, `laplace`).
