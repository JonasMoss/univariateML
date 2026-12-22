# How far are d/p/q from correct rounding?

Experiment of 2026-12-22, stage 1 of the d/p/q rounding question: before
building correctly rounded d/p/q, measure how many ulps the current functions
miss by. No library code changed. The only edit is an opt-in dump in the
truth checker (`univariateML-cpp/tests/test_support.hpp`), which is off unless
`MLTEST_TRUTH_DUMP_DIR` is set.

## Method

Every family's truth table stores the **nearest binary64** to an 80-digit
mpmath value ([truth generator](../quality/truth.py)). So if a function returns
exactly the stored value it is correctly rounded, and a distance of $k$
representable doubles means an error between $k-\tfrac12$ and $k+\tfrac12$
ulps. Evidence class: comparison against an independent high-precision oracle,
at the tabulated points only (about 70,000 log densities, 135,000 log
probabilities and 60,000 quantiles over 103 truth tables, counting modifier
variants). The points are the existing truth grids, with their deliberate
extremes. They are not a random sample of inputs.

Measured: log density, log lower and upper probability, and quantiles on the
natural and log scales. Not measured: natural-scale densities and
probabilities (the tables store only logs, and exponentiating a rounded log
is not correctly rounded), and samplers.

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
  MLTEST_TRUTH_DUMP_DIR=/tmp/ulp-dump nice -n 10 ../../build-ulp/tests/distribution_tests --test-case="*truth table*"
cd ../.. && python3 dev/validation/dpqr-ulp/analyse.py /tmp/ulp-dump dev/validation/dpqr-ulp/results
```

The run here used g++ 13, `-O2 -DNDEBUG` and Ubuntu's Boost 1.83 headers. The
R package uses the BH headers, whose version may differ. The truth cases take
about two minutes on one core. Outputs: [summary.csv](results/summary.csv),
[by-family.csv](results/by-family.csv) (bins and the worst row per family and
kind) and [max-ulps.csv](results/max-ulps.csv).

## Results

Cumulative share of values within $k$ ulps of the correctly rounded result.
"0" means correctly rounded.

| kind | n | 0 | ≤1 | ≤4 | ≤64 | ≤2²⁰ |
|---|---|---|---|---|---|---|
| log density, continuous | 40,577 | 54.0% | 86.0% | 95.2% | 98.8% | 99.6% |
| log density, discrete | 30,167 | 56.5% | 81.0% | 92.6% | 99.9% | 100% |
| log probability, $\lvert v\rvert\ge1$, continuous | 37,770 | 63.1% | 89.4% | 95.5% | 99.5% | 100% |
| log probability, $\lvert v\rvert\ge1$, discrete | 28,764 | 59.5% | 80.1% | 90.6% | 97.7% | 100% |
| log probability, mid, continuous | 11,494 | 48.3% | 73.0% | 89.2% | 99.3% | 100% |
| log probability, mid, discrete | 7,380 | 30.8% | 56.1% | 73.7% | 90.8% | 100% |
| log probability, near 0, continuous | 31,890 | 24.4% | 27.0% | 34.5% | 70.3% | 88.7% |
| log probability, near 0, discrete | 24,190 | 36.5% | 39.4% | 45.9% | 74.8% | 91.6% |
| quantile, continuous | 51,108 | 61.6% | 72.6% | 80.2% | 94.4% | 100% |
| quantile, discrete | 8,738 | 97.7% | 97.8% | 97.8% | 98.3% | 100% |

Families whose every tabulated value is correctly rounded: log density `dunif`,
`emg`, `unif`; quantiles in 28 discrete families (integer answers). Families
within 1 ulp everywhere: 9 of 103 for log density, 12 for large log
probabilities, 29 for quantiles.

## Findings

1. **Roughly faithful, not correctly rounded.** Outside the near-0 band,
   80 to 90% of values are within 1 ulp and about 55 to 60% are correctly
   rounded. The contract asks for about 33 bits; most values carry 52.
2. **Log probabilities near 0 lose relative accuracy.** Below $|v|=10^{-3}$,
   30% are more than 64 ulps off and about 10% more than $2^{20}$. Of these
   rows, 592 come back as exactly 0 against a nonzero truth: the code forms
   the probability near 1 and then takes its log, instead of `log1p` of the
   complementary tail. This is inside the contract's absolute floor and
   harmless in a summed likelihood. It is the largest gap to correct
   rounding.
3. **Exp-of-log amplification is shared.** `exp`, `gamma`, `weibull` and
   `unif` all miss the lower quantile at $p=10^{-300}$ by exactly 547 ulps.
   That is the signature of a shared tail path that evaluates
   $\exp(\log p-\log\text{rate})$, which multiplies the rounding error by
   $|\log p|\approx690$. Weibull's log density at $x=10^{100}$ (740 ulps)
   shows the same pattern in a power term.
4. **Cancellation hides in products of parameters.** `lomax` with
   $\lambda=10^{-8}$, $\kappa=10^{8}$ at $x=10^{-30}$: the exact binary product
   $\lambda\kappa$ is $1+2.1\times10^{-17}$, so the log density is about
   $2.09\times10^{-17}$. The code returns $-1.0\times10^{-30}$, with the wrong
   sign. It meets the absolute contract.
5. **Ill-conditioned quantiles are the hard case for any rounding test.** NIG
   quantiles near $10^{-9}$ next to a center at 0 miss by up to $1.5\times10^{9}$
   ulps (relative $3\times10^{-7}$). The contract's backward test accepts them
   correctly. A correctly rounded answer would need the CDF at the two cell
   midpoints to about 80 bits, because they differ from $p$ by about
   $10^{-25}$.
6. **Discrete quantiles are already decided exactly** away from jumps.

## What this says about correct rounding

Items 3 and 4 are numerical hygiene: computing powers without going through
exp of a log, and taking logs of exact two-products. Item 2 needs the
complementary tail. None needs new mathematics, and fixing them would move
the elementary families close to faithful rounding. Correct rounding itself
still needs a rounding test and a fallback, as in the
[MLE work](../../correct-rounding/README.md): rigorous enclosures for log
density and probability, and the two midpoint signs of $F-p$ for quantiles.
Item 5 shows where that fallback will be expensive.

Natural candidates for stage 2 are the elementary CDFs (`exp`, `weibull`,
`pareto`, `logis`, `gumbel`, `laplace`). Their current worst cases are listed
in [max-ulps.csv](results/max-ulps.csv).
