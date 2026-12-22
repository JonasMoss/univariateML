# How far are d/p/q from correct rounding?

Stage 1 of the d/p/q rounding question, 2026-12-22: measure how many ulps the
functions miss by, then remove the avoidable error. The first pass changed no
library code. Round 1 fixed the shared causes it found, and corrected defects in
the truth tables that it had mistaken for library errors. Round 2 went through
the remaining quantiles.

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
| log probability, $\lvert v\rvert\ge1$, continuous | 38,127 | 62.8 → 71.7% | 89.2 → 94.0% | 99.5 → 99.7% | 100 → 100% |
| log probability, $\lvert v\rvert\ge1$, discrete | 28,764 | 59.5 → 80.2% | 80.1 → 93.7% | 97.7 → 100% | 100 → 100% |
| log probability, mid, continuous | 11,610 | 48.1 → 56.7% | 72.6 → 82.6% | 99.3 → 99.8% | 100 → 100% |
| log probability, mid, discrete | 7,380 | 30.8 → 49.3% | 56.1 → 84.6% | 90.8 → 98.7% | 100 → 100% |
| log probability, near 0, continuous | 32,175 | 24.8 → 33.1% | 27.4 → 38.7% | 74.1 → 80.9% | 99.5 → 100% |
| log probability, near 0, discrete | 24,190 | 36.1 → 55.9% | 39.1 → 65.5% | 75.5 → 90.5% | 95.6 → 100% |
| quantile, continuous | 51,944 | 61.1 → 89.0% | 72.1 → 97.6% | 94.4 → 99.9% | 100 → 100% |
| quantile, discrete | 8,738 | 97.7 → 98.4% | 97.8 → 98.6% | 98.3 → 99.4% | 100 → 100% |

After round 1 alone, 67.1% of continuous quantiles were correctly rounded and
79.6% were within 1 ulp. Tables whose worst quantile is more than 64 ulps off
fell from 69 of 104 to 13 over both rounds.

Of 274,051 values, 49,901 moved closer to the truth over both rounds and 2,869
moved away, 223 of those by more than 4 ulps. The largest quantile among these
223 went from 18 to 150 ulps ($3\times10^{-14}$ relative, `bnbinom` at
$p=10^{-300}$). In round 2 alone 27,189 moved closer and 48 moved away by more
than 4 ulps. Eight of those 48 are quantiles, the worst at 22 ulps; the others
are log probabilities, mostly near 0.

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

Round 2 took the quantiles one group at a time.

6. **One more Newton step, against the caller's own $p$.** Gamma, beta and
   Student quantiles were solved in $\log x$ or the log odds from a rounded
   $\log p$, then exponentiated. They now end with a Newton step whose residual
   is formed from $p$ as supplied, and the step is kept as a second word until
   the last rounding (`special/gamma_inverse.hpp`, `special/beta_tails.hpp`).
7. **Closed forms in two words.** The extreme-value, Pareto, Burr and related
   quantiles compute their exponents in two-word arithmetic
   (`special::two_word`). They cost 3 to 5 times more, about a microsecond.
8. **The tie fuzz on discrete quantiles.** Above $2^{53}$ the 64-epsilon band
   spanned up to $1.2\times10^{5}$ neighbouring doubles. It now moves the answer
   by at most one ([decision](../../roadmap/decisions.md), 2026-12-22).
9. **Discrete tails.** The `skellam` log probabilities near 0 with no correct
   digits took the log of a probability already rounded to 1. `zeta` stopped its
   Euler–Maclaurin series early, and `lgser` summed the wrong tail.
10. **Two large beta shapes.** Boost's incomplete beta loses accuracy as
    $\sqrt{\text{shape}}$ grows: past the contract near $10^{10}$, and 0.007
    instead of 0.5 at $x=1/2$ with both shapes $10^{20}$, with no error signal.
    With both shapes at least $10^5$ the tail is now a direct integral in log odds
    (`special/beta_large.hpp`). The truth tables have few such shapes, so this gain
    hardly shows above; see the [references](../beta-large/references.py).

Three groups also became much faster: gamma quantiles went from about 12 ms to
5 µs per call, `sn` from 1.1 ms to 4 µs, and `zeta` from 4.4 to 0.2 ms.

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
$10^{-70}$. `pig`, `binom`, `bbinom` and `tpois` needed 250 digits. Where one
tail is exactly 0 the tool leaves it and sets the other to exactly 1; this
removed three impossible positive log probabilities from `zmbinom`. Rows of
`zipf`, `zib`, `zmbinom` and `ztbinom` that need a dossier density are otherwise
skipped.

## What remains

- **Near-0 log probabilities.** About a fifth of the continuous rows are still
  more than 64 ulps off. These are values such as $-10^{-300}$, a natural-scale
  tail in disguise: an error in its exponent is multiplied by about 690. Removing
  it takes the exponent in two words, as `nig` now does.
- **Densities crossing zero on the log scale** (`betapr`, `gompertz`,
  `invburr` and others) cancel, which leaves a small absolute error
  ($2\times10^{-13}$ in the worst `invburr` row) on a value near 0. That is why
  0.4% of continuous log densities exceed $2^{20}$ ulps.
- **Ill-conditioned quantiles.** `nig` quantiles near $10^{-9}$ beside a center of
  order 1 still miss by up to $3.9\times10^{8}$ ulps, with an absolute error near
  $10^{-16}$. Fixing them needs the CDF beyond double precision.
- **Heavy-tailed discrete quantiles** (`zeta`, `yulesimon`, `bnbinom`) miss by up
  to 541 ulps for log inputs. The computed log probability moves in steps of
  about $\varepsilon\lvert\log p\rvert$, which spans many doubles in $x$. The
  `bnbinom` CDF also still exponentiates logs unless one shape is 1.
- **Quantiles beside a cancelling center** (`sged`, `emg`, `sn`, `st`, `sstd`)
  keep a small absolute error, up to 354 ulps in one `sged` row.
- **A few closed forms at extreme log inputs**, such as `rayleigh` at
  $\log p=-800$ (423 ulps), still go through one-word logs.
- **Slow quantiles, as before.** `qst` with $10^6$ to $10^8$ degrees of freedom at
  extreme $p$ takes up to 0.9 s to refuse, and `qpig` with extreme parameters
  can take several seconds.

## What this says about correct rounding

Most continuous quantiles are now close to faithful: 97.6% of the tabulated ones
are within 1 ulp, and in the simplest families, such as `exp`, all log
probabilities are too. Correct rounding itself still needs a rounding test and a fallback, as in the
[MLE work](../../correct-rounding/README.md): rigorous enclosures for log
density and probability, and the two midpoint signs of $F-p$ for quantiles. The
ill-conditioned quantiles show where that fallback will be expensive. Natural
candidates are the elementary CDFs (`exp`, `weibull`, `pareto`, `logis`,
`gumbel`, `laplace`).
