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
and new default deferrals. **The first two commands currently exit nonzero**
because of the failures below. A defer has no certificate and must be
rejected. The third command isolates one rejection without changing the producer.

## Replay of the default seeds and the endpoint variant

| Seed and design | Finite pairs | Power overflow | Scale overflow | Scale to zero | Deferred | Lean accepted |
|---|---:|---:|---:|---:|---:|---:|
| 5901 [shape pairs](random_shapes.py) | 16 | 19 | 6 | 7 | 0 | 48 |
| 5902 [quantile splits](random_gaps.py) | 27 | 9 | 6 | 6 | 0 | 48 |
| 5903 [extreme data](random_data.py) | 36 | 0 | 4 | 7 | 1 | 46 |
| 5902 splits with `--edges` | 27 | 12 | 0 | 9 | 0 | 42 |

The four result columns count C++ proposals. Power overflow makes no
scale claim. Of 191 proposals, 190 agree with the numerical controls.
Lean accepted 184, all in agreement. The data cohort cycles through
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

Lean rejected endpoint rows 3, 6, 15, 18, 27 and 39. All six are exact
splits using `asymtail`. The other five agree with the controls, but
**F-Pareto row 3 has an incorrect proposed scale**. C++ returned word
4631749411791063142, 343 steps above 4631749411791062799. Both give
power word 4650808327186235823. A [separate calculation](test_random_stress.py)
solves the original, unscaled scores at 1,000 decimal digits and agrees
with the factored calculation. In [the fallback](asymmetric.hpp) a tail
proposal can preempt the exact gap method. Test that dispatch order next.

## Two different failures on large, tightly clustered data

**Pareto IV, seed 5903, row 17.** The producer deferred. The ordinary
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
the lower cell. This argument has not been formalized in Lean.
The [regression](test_random_stress.py) checks the midpoint with exact
fractions and both guarded numerical solutions.

**Inverse Burr, seed 5903, row 21.** Lean rejected the original
`asymtail` proposal. The [paired replay](check_random_tail.py) expands
each of the 24 reduced exponential boxes by 10⁻³¹ on either side.
Lean accepts the resulting record with the same power and scale words
4827939802228429621 and 9034358596374780056. This isolates a witness
problem. A general fix should propagate log enclosure widths through
multiplication by k before bounding the reduced exponential.

## Additional producer sweep

The fourth command tests 288 further requests, without Lean replay.
All 277 proposals agree with the controls. Eleven deferred without
candidate words. The stage names describe the ordinary solver, even
when other proposal strategies were subsequently attempted.

| Seed | Proposals | Deferred indices | Stage |
|---|---:|---|---|
| 6001 | 95 | 81 | initial-intercept |
| 6002 | 93 | 24, 25, 26 | newton-argument |
| 6003 | 89 | 7, 9, 29, 54, 57, 77, 89 | initial-intercept |

The entire deferred split triple has numerical power overflow. Two
additional controls needed different starts or coordinates. Seed 6001
row 71 has equal minimum subnormal shapes and an even sample. Seed
6003 row 36 needed the quadratic start for an inverse Burr fit on
subnormal data. These finite, deliberately biased draws do not estimate
a population failure rate.
