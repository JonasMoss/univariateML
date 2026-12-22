# Stress cases for six joint U1 fits

The [generator](stress_six.py) sends 432 finite requests per family to
the standalone C++ producer. It checks that the response repeats the
original request, round-trips through the codec, and matches simple
expected outcomes on atom, endpoint and symmetric Cauchy cases. It pairs
every response with its independent request for [Lean replay](Verify.lean).
A `defer` must be rejected. Every other response must be accepted.
These deliberately skewed strata measure coverage on a fixed set of
inputs. Their proportions do not estimate population frequencies.

## Reproduction

Build the producer and set `LEAN_PATH` as in the [replay guide](README.md#reproduce).
From the repository root run

```sh
export LEAN_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
nice -n 10 python3 dev/validation/rounding/certificates/stress_six.py --jobs 4 /tmp/u-produce
```

The baseline used revision `67865cb85`. All runs used CPython 3.12.14 and seed 4516973.
SHA-256 of the concatenated U1 requests, including LF terminators, was
`c2cdd234a2ec69ac693a638cdee5211e3b44ac6189f2f0fdffe96169e5703884`.
There were 2,592 requests and 2,591 distinct request lines. The Pareto IV
adjacent-word group drew the same request twice. Both occurrences count.

## Results

| Family | Rounded pairs | Other outcomes | Deferred | Proposals rejected |
|---|---:|---:|---:|---:|
| Cauchy | 216 | 216 | 0 | 0 |
| GB2 | 240 | 192 | 0 | 0 |
| F-Pareto | 240 | 192 | 0 | 0 |
| Burr | 240 | 192 | 0 | 0 |
| Inverse Burr | 240 | 192 | 0 | 0 |
| Pareto IV | 240 | 192 | 0 | 0 |
| **Total** | **1,416** | **1,176** | **0** | **0** |

Lean accepted all 2,592 responses with the producer and proofs at
`da1f86238`. Each accepted pair certifies nearest-even rounding of both
coordinates. The other responses classify the likelihood or input domain.

* Cauchy used shuffled signed zeros and adjacent positive words across
  many binades. All 72 strict majorities, 72 balanced pairs of atoms and
  72 half-mass samples with two other levels gave `unbounded`, `multiple`
  and `unattained` respectively. All 72 ordinary samples and 72 samples
  symmetric about zero gave rounded pairs.
* The five held-shape models gave 720 `invalid` outcomes for observations
  on or below the minimum. These probe the strict fitting contract. All
  60 near-constant samples with adjacent words and all 60 two-level
  samples symmetric in log coordinates gave rounded pairs.
* All 120 ordinary held-shape samples gave rounded pairs.

## Changes across runs

Lean accepted 1,348 responses at `67865cb85` and 1,588 at `7b897b23c`.
The second run resolved 240 constant samples. At common positive
excess $y$, fix scale $s=y$ and take power $k$ to infinity. Each
log density is $\log k$ plus a constant. The
[Lean proof](../../../lean/UnivariateML/Family/AsymmetricLogisticPublic.lean)
constructs a power exceeding any proposed log-likelihood bound.
The input digest remained unchanged.

The third run resolved the remaining 1,004 requests in three groups.

* **68 Cauchy samples.** The 72 range tests use three levels
  $a,\operatorname{nextUp}(a),2a$ with random $a>0$ across binades.
  Four already passed. The [disk producer](cauchy.hpp) now scales the
  center and scale grid by a power of two. Lean checks the decoded
  rationals against the original observations.
* **935 held-shape samples.** Each model has 192 range probes with a large
  observation $2^e$ and a small observation $2^{-e}$ or $2^{-e-51}$.
  When shifted, the minimum is the negative of the small observation.
  Five per family already passed. The other 187 per family exceeded the
  previous log magnitude limit of 64. [Binary range reduction](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#binary-range-reduction)
  bounds the input logs and restores the fitted scale before rounding.
* **One ordinary GB2 sample.** For $5.625,6.5625,0.375$ with held shapes
  $A=2,B=3$, the [first-order width rule](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#producing-a-rectangle)
  asks for a ratio above 1.020132 and below 1.011568. Bisecting the
  precision interval lowers the first-order lower bound to about 0.710207.
  Lean verifies the score sign on each half of both vertical faces using
  the same transmitted exponential bounds.

The grid precision and iteration limits remain finite. In particular,
separate tests of adjacent words and extreme ranges leave open how often
the producer succeeds on nearly constant samples at extreme exponents.
