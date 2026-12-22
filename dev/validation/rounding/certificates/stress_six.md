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
nice -n 10 python3 dev/validation/rounding/certificates/stress_six.py /tmp/u-produce
```

The run used revision `67865cb85`, CPython 3.12.14 and seed 4516973.
SHA-256 of the concatenated U1 requests, including LF terminators, was
`c2cdd234a2ec69ac693a638cdee5211e3b44ac6189f2f0fdffe96169e5703884`.
There were 2,592 requests and 2,591 distinct request lines. The Pareto IV
adjacent-word group drew the same request twice. Both occurrences count.

## Results

| Family | Rounded pairs | Other outcomes | Deferred | Proposals rejected |
|---|---:|---:|---:|---:|
| Cauchy | 148 | 216 | 68 | 0 |
| GB2 | 52 | 144 | 236 | 0 |
| F-Pareto | 53 | 144 | 235 | 0 |
| Burr | 53 | 144 | 235 | 0 |
| Inverse Burr | 53 | 144 | 235 | 0 |
| Pareto IV | 53 | 144 | 235 | 0 |
| **Total** | **412** | **936** | **1,244** | **0** |

Lean accepted 1,348 proposals. Each accepted pair certifies nearest-even
rounding of both coordinates. Each of the 1,244 deferrals was rejected
as required. A deferral supplies no statistical classification.

* Cauchy used shuffled signed zeros and adjacent positive words across
  many binades. All 72 strict majorities, 72 balanced pairs of atoms and
  72 half-mass samples with two other levels gave `unbounded`, `multiple`
  and `unattained` respectively. All 72 ordinary samples and 72 samples
  symmetric about zero gave rounded pairs.
* The five held-shape models gave 720 `invalid` outcomes for observations
  on or below the minimum. These probe the strict fitting contract. All
  60 near-constant samples with adjacent words and all 60 two-level
  samples symmetric in log coordinates gave rounded pairs.
* Of the 120 ordinary held-shape samples, 119 gave rounded pairs. The
  remaining GB2 example is below.

## Remaining cases

**Extreme ranges account for 1,003 deferrals.** Cauchy used three levels
$a,\operatorname{nextUp}(a),2a$ with random $a>0$ across binades.
Four of 72 gave rounded pairs. For each held-shape model the 192 range
probes used a large observation $2^e$ and a small observation of
$2^{-e}$ or $2^{-e-51}$. When shifted, the minimum was the negative of
the small observation, keeping the smallest excess positive. Only five
per family fit the producer's log magnitude limit of 64. All five
gave rounded pairs. The other 187 per family hit the range guard.

**Constant excesses account for 240 deferrals.** The log data have zero
span, so the [rectangle search](asymmetric.hpp) stops. At common
positive excess $y$, fix scale $s=y$ and take power $k$ to infinity.
Then $t=k(\log y-\log s)=0$, so the [log density](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md)
is $\log k$ plus a constant. This gives a direct route to a future
`unbounded` certificate. The current run counted these as deferrals.

**One ordinary GB2 request missed the rectangle.** The observations were
$5.625,6.5625,0.375$ with shapes $A=2,B=3$. A numerical check of the
two scores gave $c\approx0.239082538$ and $k\approx0.708414568$.
The [first-order width rule](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#producing-a-rectangle)
asks for a ratio above 1.020132 and below 1.011568. The producer skips
this empty interval and the equal-shape pairing test does not apply.
This diagnoses the search rule only. Splitting the precision interval
on each vertical face at its midpoint could reduce the lower requirement
to about 0.710207 at first order, by taking the larger of the positive
and negative contributions instead of their sum. That suggestion still
needs verified face bounds.
