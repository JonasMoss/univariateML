# Randomized held-shape tests

After the [normal build](README.md#reproduce), run from this directory
with mpmath and the built Lean modules available.

```sh
nice -n 10 python3 stress_random.py /tmp/u-produce --jobs 3 --jsonl /tmp/random.jsonl
nice -n 10 python3 stress_random.py /tmp/u-produce --edges --jsonl /tmp/edges.jsonl
nice -n 10 python3 check_random_tail.py /tmp/u-produce
nice -n 10 python3 stress_random.py /tmp/u-produce --jobs 3 --seed 6001 --count 96
nice -n 10 python3 stress_random.py /tmp/u-produce --jobs 3 --seed 6101 --count 240
nice -n 10 python3 check_random_limits.py /tmp/u-produce
```

The [runner](stress_random.py) assigns consecutive seeds to three cohorts.
Each JSON row records the original request, zero-based index, producer stage,
proposed words, numerical control and optional Lean verdict. It checks
canonical U1 encoding and pins all ten request digests. It exits
nonzero for disagreements, unresolved controls, unexpected Lean verdicts
and any deferral in a pinned cohort. A defer has no certificate and must be
rejected. The [third command](check_random_tail.py) checks three genuine
records alongside four alterations. It restores the old inverse Burr
radius, tries both adjacent Pareto IV words and substitutes the original
incorrect F-Pareto scale.

## Replay of the default seeds and the endpoint variant

| Seed and design | Finite pairs | Power overflow | Scale overflow | Scale to zero | Deferred | Lean accepted |
|---|---:|---:|---:|---:|---:|---:|
| 5901 [shape pairs](random_shapes.py) | 16 | 19 | 6 | 7 | 0 | 48 |
| 5902 [quantile splits](random_gaps.py) | 27 | 9 | 6 | 6 | 0 | 48 |
| 5903 [extreme data](random_data.py) | 37 | 0 | 4 | 7 | 0 | 48 |
| 5902 splits with `--edges` | 27 | 12 | 0 | 9 | 0 | 48 |

The four result columns count C++ proposals. Power overflow makes no
scale claim. Lean accepted all 192 proposals, and all agree with the
numerical controls. Before the fixes, commit `a0e5c98b1` had 184
acceptances, seven rejected proposals and one deferral. The data
cohort cycles through
Burr, inverse Burr, Pareto IV, GB2 and F-Pareto. The other cohorts use
GB2 and F-Pareto. Shape exponents range from −1074 to 1023 in the
generator, with extra weight on subnormals, the highest binades and
extreme ratios. Each quantile triple has an exact integer split and both
one-word neighbours. The endpoint variant draws only the two ends of
each exponent band.

The controls solve the scores at 100 and 180 decimal digits, with extra
digits for shifted extreme data. Near a split they can retry from the
middle of the gap. At exact splits with tiny shapes they factor out
the common exponential correction. Agreement is numerical evidence.
Only a successful Lean replay certifies a record.

## Exact splits

Before the fix, Lean rejected endpoint rows 3, 6, 15, 18, 27 and 39. All six are exact
splits using `asymtail`. Five agreed with the controls, but
**F-Pareto row 3 had an incorrect proposed scale**. C++ returned word
4631749411791063142, 343 steps above 4631749411791062799. Both give
power word 4650808327186235823. A [separate calculation](test_random_stress.py)
solves the original, unscaled scores at 1,000 decimal digits and agrees
with the factored calculation. The [fallback](asymmetric.hpp) now tries
the exact gap before the ordinary tail solver. The [gap proposal](asymmetric_even.hpp)
weights observations near each edge by their exponential corrections
and recenters each face at its own power. Even a correction of order
exp(−22) matters in row 3. The checker accepted all six corrected records.

## Two different failures on large, tightly clustered data

**Pareto IV, seed 5903, row 17.** The original producer deferred. The ordinary
solver reported `initial-intercept` with no candidate. The smallest
exact excess M occurs twice and is the midpoint between binary64 words
8703520143847712261 and 8703520143847712262. At both 100 and 180 digits
the original control picked the upper word. Adding 231 guard digits
for the small shape A ≈ 3.887 × 10⁻²³¹ gives the lower word.

Write y for an excess, s for scale, k for power, t = k log(y/s) and
ψ(t) = (A exp(t) − 1)/(1 + exp(t)). If s ≥ M, the two minima contribute
at most (A − 1)/2 each, and the other three at most A each. The sum
is at most 4A − 1 < 0, contradicting balance.

Let u be the spacing of these words. The largest excess is M + 12u.
Balance and the power score give
5 = k ∑ log(y/M) ψ(t) ≤ 5k A log(1 + 12u/M).
If s ≤ M − u, then every t ≥ k log(M/(M − u)) ≥ 1/(12A) > log(1/A).
Every response would be positive. Thus M − u < s < M, strictly inside
the lower cell. The [regression](test_random_stress.py)
checks the midpoint with exact fractions and both guarded numerical solutions.

Lean verifies a more general sufficient condition. For 2nA < B the
[location score](../../../lean/UnivariateML/Family/AsymmetricMidpoint.lean)
alone implies s < M. The [pivoted profile](../../../lean/UnivariateML/Family/AsymmetricTailProfile.lean)
already bounds log(s/M) below by d, so s ≥ M(1+d). These bounds
certify the lower word without having to resolve a tiny correction in
an absolute logarithm. See the [wire format](FORMAT.md#pivoted-profiles-and-large-equal-shapes).

**Inverse Burr, seed 5903, row 21.** Lean rejected the original
`asymtail` proposal. The [producer](asymmetric_tail.hpp) now propagates
the log intervals through multiplication by the power. Twenty exponential
boxes grow to a radius of about 1.1 × 10⁻³¹. Four pivot boxes keep their
original radius of 10⁻³⁴. Lean certifies the same power and scale words
4827939802228429621 and 9034358596374780056 and rejects the old radius.

## Two larger sweeps

The next two campaigns use fresh seeds. Each index below is zero-based.
The baseline is commit `00b9a9958`. Its 15 deferrals had no candidate
words from the ordinary solver.

| Seed | Requests | Previously deferred indices | Finite pairs | Power overflow | Scale overflow | Scale to zero |
|---|---:|---|---:|---:|---:|---:|
| 6001 | 96 | 81 | 31 | 35 | 18 | 12 |
| 6002 | 96 | 24, 25, 26 | 48 | 24 | 9 | 15 |
| 6003 | 96 | 29, 54, 89 | 75 | 3 | 12 | 6 |
| 6101 | 240 | 68, 215 | 71 | 92 | 42 | 35 |
| 6102 | 240 | 36, 37, 38, 99 | 132 | 51 | 30 | 27 |
| 6103 | 240 | 142, 203 | 176 | 3 | 35 | 26 |

Lean accepted all 288 and 720 requests. All 1,008 proposals agree with
both numerical controls on the claims made. In the fresh sweep, 712
records were byte-identical to the baseline. The other eight replaced
deferrals. The fourth and fifth commands reproduce the two sweeps.
Pass `--producer-only` to skip replay. The [sixth](check_random_limits.py) isolates
all 15 prior deferrals. For each of the three finite fits it tests the two
adjacent scale words and a false power overflow claim as negative controls.
Lean accepted all 15 genuine records and rejected all nine alterations.
These finite, deliberately biased draws do not estimate a population failure rate.

### Twelve power overflows

For the smaller shape m, reciprocal power is bounded by m times the log
range. The [proof](../../../lean/UnivariateML/Family/AsymmetricPairOverflow.lean)
now checks the global bound 4096m, a bound of 6m for ratios up to 64,
and a weighted sum of rational bounds around a pivot. The latter accounts
for multiplicities. For instance, seed 6102 row 36 has excesses 52,
four copies of 68, three copies of 114 and 119. The full log range times
m exceeds twice the target reciprocal. Choosing 68 as pivot brings the
weighted bound below 0.82 times the target. The neighbouring shape words
also pass. This certifies power overflow at the unique maximum and makes
no scale claim. See the [derivation](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#arbitrary-pairs-and-the-overflow-cut).

### Three finite F-Pareto fits

- Seed 6001 row 81 has shapes near 3.94 and 7.88 × 10¹⁷². Transporting the
  wider power bracket crosses a scale cut. The producer retries with relative
  radius 10⁻²⁴. Both score checks and both rounding checks still apply.
- Seed 6003 row 29 is the reflection of the earlier Pareto IV problem.
  The largest exact excess M is the midpoint just below word
  8899398192317633250. With 2nB < A the fitted scale s satisfies M < s.
  The upper bound on log(s/M) then places s below the upper cut.
- Seed 6102 row 99 has one observation at the left edge of the gap and
  three at the right. The log count correction has magnitude log 3 > 1.
  The [gap proof](../../../lean/UnivariateML/Family/AsymmetricGap.lean)
  now covers signed gaps up to magnitude 2 using argument reduction.
