# How far are d/p/q from correct rounding?

How many ulps the d/p/q functions miss by, before and after the work that removed
avoidable error. Measured 2026-12-22 at commit `2aad06b49`. "Before"
is commit `1bcaae76`, the last one ahead of that work.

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

The "before" dump is scored against the corrected tables with
`analyse.py --truth-from NEW_DUMP OLD_DUMP OUT_DIR`. Both runs used g++ 13,
`-O2 -DNDEBUG`, 80-bit long double and Ubuntu's Boost 1.83 headers. The R package
uses the BH headers, whose version may differ.

Outputs: [summary.csv](results/summary.csv),
[by-family.csv](results/by-family.csv) (bins and the worst row per family and
kind) and [max-ulps.csv](results/max-ulps.csv), with the earlier
[summary](results/before/summary.csv) and
[maxima](results/before/max-ulps.csv) alongside.

## Results

Cumulative share of values within $k$ ulps of the stored truth, before → now.
"0" means correctly rounded. Modifier variants count as discrete, except `tnorm`.

| kind | n | 0 | ≤1 | ≤64 | ≤2²⁰ |
|---|---|---|---|---|---|
| log density, continuous | 19,181 | 54.2 → 55.7% | 81.1 → 82.8% | 97.5 → 97.7% | 99.1 → 99.1% |
| log density, discrete | 51,942 | 55.4 → 60.8% | 84.9 → 89.9% | 99.9 → 99.9% | 100 → 100% |
| log probability, $\lvert v\rvert\ge1$, continuous | 18,147 | 55.2 → 74.1% | 80.3 → 90.7% | 98.9 → 99.4% | 100 → 100% |
| log probability, $\lvert v\rvert\ge1$, discrete | 48,744 | 63.7 → 79.7% | 87.1 → 97.4% | 98.7 → 100% | 100 → 100% |
| log probability, mid, continuous | 6,010 | 35.6 → 52.4% | 59.6 → 78.7% | 98.7 → 99.6% | 100 → 100% |
| log probability, mid, discrete | 12,980 | 44.1 → 54.1% | 69.3 → 85.5% | 94.8 → 99.8% | 100 → 100% |
| log probability, near 0, continuous | 14,205 | 35.8 → 54.9% | 37.2 → 63.6% | 68.4 → 84.4% | 99.0 → 100% |
| log probability, near 0, discrete | 42,160 | 27.6 → 37.1% | 30.8 → 46.2% | 76.9 → 86.7% | 97.5 → 100% |
| quantile, continuous | 44,190 | 54.3 → 87.3% | 67.2 → 97.1% | 93.4 → 99.9% | 100 → 100% |
| quantile, discrete | 16,492 | 98.8 → 99.1% | 98.8 → 99.2% | 99.1 → 99.6% | 100 → 100% |

Tables whose worst quantile is more than 64 ulps off fell from 69 of 104 to 13.
Of 274,051 values, 57,710 are closer to the truth than before and 7,130 are
further away, 960 of those by more than 4 ulps.

### What got worse

The [silent-failure fixes](../silent-failures/README.md) removed wrong finite
answers at extreme parameters and cost some digits at tabulated points. All of
these stay inside the contract, whose floor on log values is absolute.

- `pareto4` log densities that are nearly 0 lose relative accuracy. One row
  returns $-1.0\times10^{-100}$ for $-2\times10^{-100}$; 17 rows are more than 64
  ulps off.
- `bnbinom` log densities near $-10^{-8}$ are off by up to $4\times10^{-8}$
  relative, and its worst quantile went from 511 to 711 ulps (it was
  120,627 before the first round).
- `skellam` log densities went from at most 1 ulp to at most 12.
- `nhyper` has 21 near-0 log probabilities beyond 64 ulps.

## What removed the error

1. **No exp of a sum of logs.** $\exp(\log a+\log b)$ multiplies the rounding error
   by the size of the logs, 547 ulps at $p=10^{-300}$. The elementary families use
   natural-scale quotients, powers and roots with an `fma` residual correction, and
   go through logs only outside the normal range (`special/tails.hpp`).
2. **Exponents in two words.** An error in an exponent of $-690$ is multiplied by
   690. The extreme-value, Pareto and Burr quantiles, `nig` tails and `skellam`
   tails carry a second word (`special::two_word`). For `skellam` that took the
   near-0 values beyond 64 ulps from 755 of 2,447 to none; the worst is now 6.
3. **A last Newton step against the caller's own $p$.** Gamma, beta and Student
   quantiles end with a residual formed from $p$ as supplied
   (`special/gamma_inverse.hpp`, `special/beta_tails.hpp`). `slash`, `bhatt` and
   `nig` no longer stop at a bisection bracket.
4. **The complementary tail.** Log probabilities whose truth is a tiny negative
   number come from the other tail, not from a probability already rounded to 1.
5. **Recurrences on ratios.** `pig` runs its recurrence in two-word arithmetic
   instead of accumulating rounded logs.
6. **Direct integration for two large beta shapes** (`special/beta_large.hpp`,
   [references](../beta-large/references.py)). Boost's incomplete beta passes the
   contract near shapes of $10^{10}$ with no error signal.
7. **The tie fuzz on discrete quantiles** moves an answer by at most one above
   $2^{53}$ ([decision](../../roadmap/decisions.md), 2026-12-22).

## Counts beyond the tables

The truth tables hold few large counts, so these laws were also compared with
independent mpmath sums at random parameters, old code against new (evidence class:
independent numerical). "Old" is commit `a34204873`. Errors are relative; logs are
measured against $\max(1,|v|)$, except in the `skellam` row, where they are relative
too. The results were the same without 80-bit long double.

| law | draws | old | new |
|---|---|---|---|
| `skellam`, rates $10^{-3}$ to $10^{15}$, near-0 logs | 1,500 | median 49, worst 2,700 machine epsilons | median 0.7, worst 26 |
| `tpois`, `tbinom`, counts $10^8$ to $10^{16}$ | 150 | NaN for 194 of 403 values, 110 ms per call | no NaN, worst $1.9\times10^{-13}$, 0.14 ms |
| `tpois`, `tbinom`, counts 10 to $10^8$ | 200 | worst $7\times10^{-14}$, 1.3 ms | worst $1.1\times10^{-13}$, 0.2 ms |
| `cmb`, sizes $10^3$ to $2\times10^4$ | 200 | worst $5.5\times10^{-12}$, 0.72 ms | worst $1.8\times10^{-13}$, 0.05 ms |
| `cmb`, sizes $2\times10^4$ to $10^7$ | 80 | worst $1.35\times10^{-10}$, 259 ms | worst $2.1\times10^{-13}$, 0.1 ms |

Truncated log probabilities at ordinary counts got slightly worse: the worst error
went from $5.5\times10^{-16}$ to about $8\times10^{-14}$, because wide windows are now
integrated instead of added cell by cell. The `cmb` tables are unchanged up to size
1000. At $10^4$ a quantile of a nearly flat law ($\nu=10^{-3}$) takes 1.4 ms
instead of 1.2. Every other case timed above that size limit was faster.

[count_references.py](count_references.py) prints the mpmath values stored in the
regression tests for these laws.

## The truth tables

The first pass found 4,327 stored log probabilities equal to 0 where the exact value
is a tiny negative number, and 588 more with lost digits, in 24 tables. They are
corrected, and the truth check now rejects a positive log probability.
[refresh_tails.py](refresh_tails.py) recomputes stored log tails at a table's own
points and reports or writes the differences:

```bash
python3 dev/validation/dpqr-ulp/refresh_tails.py --digits 250 pig binom
```

Eighty digits are not always enough. Routes that sum to a point and subtract
from 1 have an absolute error near $10^{-80}$, which already spoils tails around
$10^{-70}$. `pig`, `binom`, `bbinom` and `tpois` needed 250 digits. Where one
tail is exactly 0 the tool leaves it and sets the other to exactly 1. Rows of
`zipf`, `zib`, `zmbinom` and `ztbinom` that need a dossier density are otherwise
skipped.

## What remains

- **Near-0 log probabilities.** 16% of the continuous and 13% of the discrete rows
  are more than 64 ulps off. These are values such as $-10^{-300}$, a natural-scale
  tail in disguise, and need the exponent in two words. `pois`, `binom` and
  `nbinom` still exponentiate a rounded log, and their modifier variants inherit it.
- **Densities crossing zero on the log scale** (`betapr`, `gompertz`,
  `invburr` and others) cancel, which leaves a small absolute error
  ($2\times10^{-13}$ in the worst `invburr` row) on a value near 0. That is why
  0.9% of continuous log densities exceed $2^{20}$ ulps.
- **Ill-conditioned quantiles.** `nig` quantiles near $10^{-9}$ beside a center of
  order 1 still miss by up to $3.9\times10^{8}$ ulps, with an absolute error near
  $10^{-16}$. Fixing them needs the CDF beyond double precision.
- **Heavy-tailed discrete quantiles** (`zeta`, `yulesimon`, `bnbinom`) miss by up
  to 711 ulps, mostly for log inputs. The computed log probability moves in steps of
  about $\varepsilon\lvert\log p\rvert$, which spans many doubles in $x$. The
  `bnbinom` CDF also still exponentiates logs unless one shape is 1.
- **Quantiles beside a cancelling center** (`sged`, `emg`, `sn`, `st`, `sstd`)
  keep a small absolute error, up to 354 ulps in one `sged` row.
- **A few closed forms at extreme log inputs**, such as `rayleigh` at
  $\log p=-800$ (423 ulps), still go through one-word logs.
- **Wide windows and flat laws** are integrated to about $10^{-13}$ relative. That
  is the floor for `tpois`, `tbinom` and large `cmb` sums.

## What this says about correct rounding

Most continuous quantiles are now close to faithful: 97.1% of the tabulated ones
are within 1 ulp, and in the simplest families, such as `exp`, all log
probabilities are too. Correct rounding itself still needs a rounding test and a fallback, as in the
[MLE work](../../correct-rounding/README.md): rigorous enclosures for log
density and probability, and the two midpoint signs of $F-p$ for quantiles. The
ill-conditioned quantiles show where that fallback will be expensive. Natural
candidates are the elementary CDFs (`exp`, `weibull`, `pareto`, `logis`,
`gumbel`, `laplace`).
