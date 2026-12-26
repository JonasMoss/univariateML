# Checking a C++ fit independently in Lean

[Rescaling](rescaling.md) · [Joint audit](joint-audit.md) · [Paired trial](improvements.md) · [Certification campaign](campaign.md) · [U1 format](FORMAT.md) · [Proof inventory](../../../correct-rounding/proof-status.md)

Keep the original sample words. Send a copy to [produce.cpp](produce.cpp)
and give [Verify.lean](Verify.lean) the original request followed by the
producer's response. Only use the outcome in the accepted record. The
verifier reads data from stdin and never evaluates generated source.

U1 covers **45 configurations** with samples of 1 to 64
observations. Supply the held parameter and any Fréchet threshold as
separate original words in the order given in the [format](FORMAT.md).

* The [Cauchy disk](cauchy.hpp) and [asymmetric rectangles](asymmetric.hpp)
  together with [Huber](huber.hpp) and [Gompertz](gompertz.hpp) add eight routes to the
  37 header-only fits. Only Lean replay certifies the two output words.
  See the [trial](#six-additional-joint-fits) and [stress report](stress_six.md).
* For all 14 fixed-width configurations Lean recomputes the full outcome,
  including any held parameter. [PortableExact](../../../lean/UnivariateML/Family/PortableExact.lean)
  handles 13 configurations alongside the original [normal checker](../../../lean/UnivariateML/Family/Certificate.lean).
  Inspect the status and domain flag. An accepted record may report an
  unbounded likelihood or a positive scale that rounds to zero.
* For [eight rational searches](../native/rational64.md),
  [PortableRational](../../../lean/UnivariateML/Family/PortableRational.lean)
  recomputes the outcome from the sample and holds. The half-law threshold
  is either held or the exact sample minimum. Birnbaum–Saunders subtracts
  the threshold in rational arithmetic. The typed proofs cover the searches
  on admissible samples. The status and domain flag are compared as part
  of the exact payload. A native deferral has no usable coefficients.
* For Weibull, Gumbel and fixed-threshold Fréchet, the producer uses
  Boost.Multiprecision to bisect a transformed score for 84 steps and
  propose bounds on logarithms and powers. [The transformations](inverse.hpp)
  reverse the appropriate cuts. Lean reconstructs Fréchet excesses from
  the original observation and threshold words. Where needed, the
  producer centers the exponents of both weights and cut powers.
  Lean verifies the common positive multiplier leaves the tests valid.
  If a residual bound crosses zero, the producer tries wider shape
  brackets inside the same rounding cell. Large shape values magnify
  log errors, while small values can leave little room inside a cell.
  The producer switches to 42 decimal places for a transformed shape
  bracket above 10⁶ or below 10⁻⁴. Logs of magnitude 6 or larger can
  use a reduction factor of 16. A Fréchet threshold can require both
  settings when the scale cuts are far apart relative to the excesses.
  The [grid checks](check_scalar_grids.py) include two adjacent data
  words whose exact excesses round to the same binary64 value.
* For logistic and log-logistic, [four Newton steps](rectangle.hpp) propose
  a rectangle in location and precision. Lean checks the face signs or
  uses exact symmetry to establish the center. The finer coordinate grid
  allows an exact midpoint between adjacent binary64 values near one.
  For unpaired data the producer can retry with a different center width.
* For the ten [held profile fits](../held.md#lean-held-replay),
  [the producer](held_cuts.hpp) proposes enclosures at both public cuts
  of the free word. Lean checks both signs with the same fixed parameter.
  For logistic location with scale fixed, [exact reflection](held_reflect.hpp)
  takes priority. If reversed pairs have a common sum, half that sum gives
  the center even at a rounding tie. Lean rechecks the pairing and rounding.

For nearly coincident observations or large logarithms, the producer
can request [additional precision or range](FORMAT.md) for a joint fit.
For extreme exponents it can also propose [scaled coordinates](rescaling.md)
or use a verified reduction of large logarithms.
The verifier allows a fixed set of settings and checks the same public
rounding cuts in each case.

For each profile the [typed checkers](../../../correct-rounding/proof-status.md)
verify the free words against the same global maximizer with rational
arithmetic. The fixed grids, exponential range and native fitter can limit
coverage. A deferred or rejected record leaves the result unverified.
The theorems exclude byte parsing, dispatch, rendering, IO, compilation and
the native implementation. This validation program adds no dependency to
the production fitter.

## Reproduce

From the repository root in the [cloud environment](../../../lean/README.md),
use C++17, Boost headers, Python 3.10 or later and Lean 4.36.0.

```sh
export LEAN_NUM_THREADS=1
python3 dev/tools/cloud-lean-check.py UnivariateML.Family.Certificate \
  UnivariateML.Family.CauchyDiskCheck UnivariateML.Family.AsymmetricTailProfile UnivariateML.Family.AsymmetricHuge UnivariateML.Family.AsymmetricPairOverflow \
  UnivariateML.Family.HuberCheck UnivariateML.Family.GompertzScaledCheck \
  UnivariateML.Family.PortableExact UnivariateML.Family.PortableRational UnivariateML.Family.ScaledCheck \
  UnivariateML.Family.FrechetCheck UnivariateML.Family.LogLogisticCheck UnivariateML.Family.HeldCheck
export LEAN_PATH="$(cd dev/lean && lake --packages=/workspace/lean-cloud/packages.json env printenv LEAN_PATH)"
dir=dev/validation/rounding/certificates
g++ -std=c++17 -O2 -fno-fast-math -ffp-contract=off -IunivariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include "$dir/produce.cpp" -o /tmp/u-produce
python3 "$dir/test_wire.py"
# check_joint.py uses python-flint for the independent Gompertz reference.
python3 "$dir/check_joint.py" /tmp/u-produce
python3 "$dir/check_six.py" /tmp/u-produce
python3 "$dir/trial_six.py" /tmp/u-produce
python3 "$dir/check_rational.py" /tmp/u-produce
python3 "$dir/compare_rational.py" /tmp/u-produce
python3 "$dir/check_bridge.py" /tmp/u-produce
python3 "$dir/check_scalar_grids.py" /tmp/u-produce
python3 "$dir/check_rectangle_modes.py" /tmp/u-produce
python3 "$dir/check_extended.py" /tmp/u-produce
python3 "$dir/check_held_bridge.py" /tmp/u-produce
```

For a single Weibull fit on 1, 2 and 3, the following prints `accept`.

```sh
request='U1 weibull 3 4607182418800017408 4611686018427387904 4613937818241073152'
{ printf '%s\n' "$request"; printf '%s\n' "$request" | /tmp/u-produce; } |
  (cd dev/lean && lean --run ../validation/rounding/certificates/Verify.lean)
```

For batches, alternate the original request and response for each sample,
close stdin and require exactly one verdict per pair and successful process
exit. [check_bridge.py](check_bridge.py) implements these checks.

## Huber and Gompertz

[Joint checks](check_joint.py) compare the original input words and C++
proposals against the [exact Python Huber solver](../huber.py) and
[Gompertz reference](../gompertz_witness.py) before independent Lean replay.

* Huber gave 1,600 rounded pairs, 129 nontrivial maximizing intervals
  and two unbounded outcomes. The 1,724-case grid includes all-tail
  equalities. Further samples cover signed zeros, subnormals and extreme
  finite exponents. The split search runs outside Lean.
* Gompertz gave seven rounded pairs, two exponential boundary suprema,
  two unbounded likelihoods and one invalid sample. The tests include
  rescaling by powers of two, adjacent inputs and a hazard that rounds
  to zero. A zero domain flag rules out using the pair in a density.
* Lean also checked the rejection of 16 altered claims, including
  adjacent output words, incorrect witnesses and malformed fields.

## Six additional joint fits

[Known-answer tests](check_six.py) covered 34 coefficient pairs, including
six paired log samples and eight rescaled fits. The producer rejected six
malformed requests. Lean accepted 34 expected pairs, 12 classifications and
one recovery pair. It rejected five deferrals and 224 altered or malformed
pairs, including incorrect classifications and corrupted exponents.

The [held-shape campaign](stress_shapes.md) covers 175 two-level fits
from the smallest subnormal held shape to the largest finite value.
Lean accepted 99 rectangles, 69 scalar pairs and seven verified power
overflows. The [general pair sweep](stress_pairs.py) changes both the
excesses and their order. Its 294 cases include power overflow and
both scale boundaries. The [weighted sweep](stress_shapes.md#repeated-levels)
adds 125 two-level samples with unequal counts. Run both using the same
mpmath environment. The [profile sweep](stress_profile.md) covers
106 samples with three or more levels. The [extreme shape sweep](stress_extreme.md)
covers 252 general samples, including 98 pivoted profiles and 16
equal-shape rectangles. It also checks rejection of five altered records.
The [126-case extension](stress_frontier.md) tests simultaneous extreme
holds, even samples and three-level multiplicities of 62, 1 and 1.
The [randomized sweep](stress_random.md)
now certifies all 192 requests. Exact gap centering corrected a
343-step F-Pareto scale error. Adaptive exponential boxes and a
one-sided midpoint check resolved the inverse Burr and Pareto IV cases.
Lean also accepted all 288 requests from the second sweep and 720
fresh requests. A weighted reciprocal-power bound, a reflected midpoint
check, tighter power brackets and an extended signed gap test resolved
15 deferrals across those two sweeps. All nine altered records were rejected.

The [completeness probes](check_asymmetric_completeness.py) cover
12 pair midpoints, 32 tiny shifted gaps, five larger symmetric samples
and two power overflows. The 24 unequal-shape finite fits span both
orders and both directions of shape imbalance at gaps of $2^{-200}$,
$2^{-500}$ and $2^{-1022}$. Independent log-odds controls agreed at
100 and 360 decimal digits. Run
`nice -n 10 python3 check_asymmetric_completeness.py /tmp/u-produce`
from this directory. Lean accepted all 51 and rejected 159 alterations,
including an involution with wrong products and a map that preserves
products but reuses a partner. The five-level example uses a center
$M=1+73\cdot 2^{-53}$ and pairs at ratios $5/3$ and $7/5$ from it.
The [analysis](../../../research/transcendence/asymmetric-rounding.md)
explains why exact differences recover the two earlier deferrals.

The [stress campaign](stress_six.md) verified 1,416 rounded pairs and
1,176 classifications across 2,592 requests with no deferrals. The
[follow-up](stress_six.md#adjacent-words-at-extreme-exponents) verified
72 pairs on nearly identical data at extreme exponents.
[Exact reflection tests](check_cauchy_ties.py) verified 64 Cauchy fits
and rejected all eight odd neighbors at exact ties. Run both from
this directory with the same producer and Lean environment.

```sh
nice -n 10 python3 stress_adjacent.py --jobs 4 --require-all /tmp/u-produce
nice -n 10 python3 check_cauchy_ties.py /tmp/u-produce
```

[The trial](trial_six.py) uses seed 6973 and eight inputs per family.
The first four are dyadic samples of sizes 3, 5, 8 and 12. The others
exercise symmetry, a five-level fit, nearly constant data and wide
exponents. These are targeted checks, not a population success estimate.

| Family | Requests | Rounded pairs | Unbounded | Invalid input | Accepted by Lean |
|---|---:|---:|---:|---:|---:|
| Cauchy | 8 | 7 | 1 | 0 | 8 |
| GB2 | 8 | 8 | 0 | 0 | 8 |
| F-Pareto | 8 | 7 | 0 | 1 | 8 |
| Burr | 8 | 8 | 0 | 0 | 8 |
| Pareto IV | 8 | 7 | 0 | 1 | 8 |
| Inverse Burr | 8 | 8 | 0 | 0 | 8 |
| **Total** | **48** | **45** | **1** | **2** | **48** |

Pairing log boxes raised the number of rounded pairs from 32 to 37.
The finer grid recovered five near-constant samples and three wide
samples. The remaining three requests now have verified classifications.
The Cauchy sample has a strict majority at one. In F-Pareto and Pareto IV,
binary64 rounds 2⁻⁸⁰ − ¼ to −¼, violating the positive-excess rule. Both
requests remain in the trial. Two separate controls with minimum −2⁻⁸¹
passed replay in the known-answer tests. A deferral gives no likelihood
classification.

The [disk argument](../../../research/evaluations/2026-12-21-rounding-frontier/cauchy.md)
and [rectangle argument](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md)
explain the different sufficient conditions.

## Recorded replay

[The rational fixtures](check_rational.py) gave 31 accepted outcomes,
one rejected deferral, 72 rejected alterations or malformed pairs and one
accepted recovery pair. The producer also rejected six malformed requests.
[The larger comparison](compare_rational.py) checked 206 additional
requests against Python fractions and Lean. All agreed, including 195 fits,
four unattained suprema, three unbounded cases, two overflows and two invalid
inputs. These counts describe separate test runs and can overlap.

The three original drivers checked 120 valid records, 386 negative cases and one
post-error recovery pair. The producer and verifier ran in batches.
All 105 malformed producer requests returned `error`.

| Driver | Accepted records | Negative cases | Production | Valid replay | Negative replay |
|---|---|---:|---:|---:|---:|
| [Original](check_bridge.py) | 21 normal, 4 Weibull | 46 plus recovery | 0.155 s | 29.207 s | 22.241 s |
| [Extension](check_extended.py) | 37 exact, 19 profile | 100 | 0.251 s | 22.493 s | 19.671 s |
| [Held profiles](check_held_bridge.py) | 28 cut witnesses, 11 reflections | 240 | 0.048 s | 9.217 s | 8.127 s |

Each of the ten held configurations has an accepted cut witness.
Reflection also handles both midpoint parities, signed underflow and sums
above binary64 range. Lean rejected a false symmetry whose unequal pair
sums round to the same binary64 value. The held negatives include three
producer deferrals for invalid or unbounded fits.

The extension includes signed integer endpoints, substituted holds, wrong
coefficient words, damaged probes and rectangle faces. Both logistic midpoint
cases reject the odd neighbor. In one Fréchet case the exact first excess
is 1 + 2⁻⁵³. Rounding that excess to one before fitting changes the rounded
shape by one word.

These single-core cloud timings include process startup and Lean imports,
with concurrent build work. They do not estimate steady-state fit latency.
