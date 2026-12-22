# Randomized held-shape tests

After the [normal build](README.md#reproduce), run from this directory
with mpmath and the built Lean modules available.

```sh
nice -n 10 python3 stress_random.py /tmp/u-produce --jobs 3 --jsonl /tmp/random.jsonl
nice -n 10 python3 stress_random.py /tmp/u-produce --edges --jsonl /tmp/edges.jsonl
nice -n 10 python3 check_random_tail.py /tmp/u-produce
nice -n 10 python3 stress_random.py /tmp/u-produce --jobs 3 --seed 6001 --count 96 --producer-only
```

The [runner](stress_random.py) assigns consecutive seeds to three cohorts.
Each JSON row records the original request, zero-based index, producer stage,
proposed words, numerical control and optional Lean verdict. It checks
canonical U1 encoding and pins the default request digests. It exits
nonzero for disagreements, unresolved controls, unexpected Lean verdicts
and any default deferral. A defer has no certificate and must be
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

## Additional producer sweep

The fourth command tests 288 further requests, without Lean replay.
All 281 proposals agree with the controls. Seven deferred without
candidate words. The stage names describe the ordinary solver, even
when other proposal strategies were subsequently attempted.

| Seed | Proposals | Deferred indices | Stage |
|---|---:|---|---|
| 6001 | 95 | 81 | initial-intercept |
| 6002 | 93 | 24, 25, 26 | newton-argument |
| 6003 | 93 | 29, 54, 89 | initial-intercept |

The new pivot check recovered seed 6003 rows 7, 9, 57 and 77. Separate
Lean replay accepted these four proposals. To replay the whole additional
sweep, omit `--producer-only`. Five remaining controls indicate power
overflow (the split triple and rows 54 and 89 of seed 6003). The other
two predict finite F-Pareto fits. These are numerical predictions only.

Two additional controls needed different starts or coordinates. Seed 6001
row 71 has equal minimum subnormal shapes and an even sample. Seed
6003 row 36 needed the quadratic start for an inverse Burr fit on
subnormal data. These finite, deliberately biased draws do not estimate
a population failure rate.
