# Work plan for correctly rounded MLEs

[Handbook](README.md) · [GitHub umbrella #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Milestone 2](https://github.com/JonasMoss/univariateML/milestone/2)

## Beyond exponential families

The [six pilot results](../research/evaluations/2026-12-21-rounding-frontier/README.md#what-the-six-pilots-establish)
now include [eight native searches](../validation/rounding/native/rational64.md).
All 37 header-only configurations have portable replay. The eight
rational searches passed 206 cross-language comparisons.

The C++ producer now also proposes [five held-shape rectangles](../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md)
and a [joint Cauchy disk](../research/evaluations/2026-12-21-rounding-frontier/cauchy.md).
The [48-request trial](../validation/rounding/certificates/README.md#six-additional-joint-fits)
now verifies 45 rounded pairs, one unbounded Cauchy likelihood and two
violations of the strict fitting domain. The Cauchy checker also handles
the two exact-half outcomes in separate regression tests.
[Fixed-cutoff Huber and scaled Gompertz](../validation/rounding/certificates/README.md#huber-and-gompertz)
now have standalone C++ producers and Lean replay. Lean verified all 2,592 requests in the
[six-family stress campaign](../validation/rounding/certificates/stress_six.md)
after binary rescaling and bisection of the GB2 score bounds. A further
[72 fits](../validation/rounding/certificates/stress_six.md#adjacent-words-at-extreme-exponents)
combine adjacent observations with extreme exponents. All passed.

The [extreme held-shape sweep](../validation/rounding/certificates/stress_shapes.md)
certified all 168 finite pairs using 99 rectangles and 69 scalar
brackets. Lean also certified the seven power overflows. The scalar
proof now handles any two distinct positive excesses in either order.
The [general sweep](../validation/rounding/certificates/stress_shapes.md#general-pair-sweep)
adds 212 finite positive pairs, 56 power overflows, 18 scale overflows
and eight scales rounding to +0. The power test uses the relative range
of the excesses and applies beyond pairs. Both scale boundary checks
also certify the rounded power. The [weighted checker](../lean/UnivariateML/Family/AsymmetricLevels.lean)
extends the scalar proof to arbitrary multiplicities at two levels.
The [repeated-level sweep](../validation/rounding/certificates/stress_shapes.md#repeated-levels)
includes counts as unequal as 63 and 1. For three or more levels the
[profile sweep](../validation/rounding/certificates/stress_profile.md)
uses separate location intervals at two candidate powers. The original
rectangle checker remains available as a fallback.
The [extreme shape sweep](../validation/rounding/certificates/stress_extreme.md)
now covers all 252 requests. Pivoted profiles bound saturated responses
and equal-shape rectangles use rational exponential bounds near the
quadratic limit. The [next 126 cases](../validation/rounding/certificates/stress_frontier.md)
vary both unequal shapes together, include even samples with two distinct
middle log excesses and test 62 repeated values with two singletons.
This includes exact unequal quantile splits, repeated middle values
and simultaneous enormous holds. Unequal counts at opposite edges of
a gap now use a log count correction. Shifted rectangles cover
intermediate unequal holds and can verify finite scales too.
The [randomized sweep](../validation/rounding/certificates/stress_random.md)
now certifies all 192 requests. Exact gap centering corrected a
343-step F-Pareto scale error. Adaptive exponential boxes and a
one-sided midpoint check resolved the inverse Burr and Pareto IV cases.
Lean also accepted all 288 requests from the second sweep and 720
fresh requests. A weighted reciprocal-power bound, a reflected midpoint
check, tighter power brackets and an extended signed gap test resolved
15 deferrals across those two sweeps. All nine altered records were rejected.

### Completeness of the held-shape checks

The [midpoint analysis](../research/transcendence/asymmetric-rounding.md)
excludes power ties by Baker's theorem. Under real Schanuel, algebraic
scale requires equal shapes and multiplicative symmetry.
[Lean](../lean/UnivariateML/Family/AsymmetricRank.lean) proves the
conditional rank argument through the location identity for every power.
[Matching counts](../lean/UnivariateML/Family/AsymmetricCounts.lean)
now follow unconditionally from the identity. The
[Lean symmetry proof](../lean/UnivariateML/Family/AsymmetricSymmetry.lean)
handles arbitrary sample sizes at equal shapes. The
[scaled pair checker](../lean/UnivariateML/Family/AsymmetricScaledPair.lean)
uses exact excess differences to recover both earlier finite Pareto IV
deferrals. Neither certificate depends on Schanuel or Baker.
The [regression](../validation/rounding/certificates/check_asymmetric_completeness.py)
also covers F-Pareto, a five-level midpoint and unequal shapes in both
directions. The response zero bounds the scale correction using the
verified lower bound on power ([#120](https://github.com/JonasMoss/univariateML/issues/120)).

## Joint normal milestone

[WordFit.fit_correct](../lean/UnivariateML/Family/NormalFit.lean) now
composes A–C. Its only argument is the sample. See the [audit](../validation/rounding/Audit.lean)
and [cross-language replay](../validation/rounding/native/exact64.md#joint-normal-replay).
Proving correspondence to compiled C++ remains separate. [Ten further configurations](https://github.com/JonasMoss/univariateML/issues/102)
now have executable proofs. The [final three proofs](../validation/rounding/native/exact64.md#final-three-configurations) cover fixed-location
Laplace, fixed-location discrete Laplace and fixed-size negative binomial.
[ExactCapacity](../lean/UnivariateML/Family/ExactCapacity.lean) bounds the
scalar comparison operands in 72 limbs. [NativeWord](../lean/UnivariateML/Generic/NativeWord.lean)
proves field extraction, midpoint construction, parity and single-limb steps.
Connecting the complete native loops and signed buckets to those models remains open.

## Portable replay

The [U1 prototype](../validation/rounding/certificates/README.md) checks C++
output against independently supplied requests for all 45 configurations.
This includes ten single-free profile fits with the hold and any Fréchet
threshold bound to the request. The [first campaign](../validation/rounding/certificates/campaign.md)
separates producer deferrals from rejected witnesses by family and hold.
The [paired trial](../validation/rounding/certificates/improvements.md)
tests centered exponentials and adaptive rectangles on a second seed.
The [joint audit](../validation/rounding/certificates/joint-audit.md)
separates native failures from missing witnesses and rejected records.
[Verified rescaling](../validation/rounding/certificates/rescaling.md) covers
the 80 remaining extreme samples in that trial. Broader coverage still
needs tests of shifted Fréchet excesses, near-zero locations and scales
at the normal-to-subnormal transition.

### A. Binary search

[Search proof #99](https://github.com/JonasMoss/univariateML/issues/99)

Model `exact::nearest` over magnitude words. Assume the comparator gives
the exact sign of the target magnitude minus each probed cut.

- Prove that the answer remains between the inclusive bounds. A positive
  sign advances the lower bound, as does equality at an odd lower word.
- Prove termination in at most 63 comparisons for the binary64 interval.
  Bound the midpoint arithmetic and exclude a probe of the sentinel.
- Derive nearest-even rounding or the overflow sentinel. Cover both
  parities, binade transitions, signed underflow and positive exact zero.

### B. Fixed-width operations

[Arithmetic proofs #100](https://github.com/JonasMoss/univariateML/issues/100)

Relate [the word operations](../../univariateML-cpp/include/cppunivariate/core/fixed_uint.hpp)
to [the accumulator model](../lean/UnivariateML/Generic/ExactAccumulator.lean).
State each operation's capacity and ordering preconditions independently.

- Prove shifted deposits, carries, comparison and subtraction with borrow.
- Derive the two-word product from four half-word products. Prove that
  summing shifted partial products gives the full product when it fits.
- Discharge the [written bounds](../validation/rounding/native/exact64.md#bound-on-every-integer)
  for every normal intermediate, including both sides of squared cut tests.
  Check cancellation and a carry across the top occupied word.

### C. Compose the normal fit

[Composition #101](https://github.com/JonasMoss/univariateML/issues/101)

Use A and B to derive correct signs from integer operations for both mean
and sd. Keep the unrounded sum in the variance. Classify invalid samples
and constant data separately. For finite nonconstant samples of length
below 2⁶⁴, prove the resulting words round the same unique global maximum
and the domain flag reports whether the rounded sd is positive. Prove
that neither coefficient overflows on this domain.

Replay the native path against exact controls on subnormal, midpoint,
mixed-sign and near-maximum samples. Record any gap between the Lean
algorithm and compiled C++ separately. Agreement on fixtures cannot
establish source or machine-code equivalence.

## Beyond the normal fit

These are proposed stages. Existing pilots can supply evidence for later
stages while the arithmetic proofs are in progress.

| Stage | First work | Evidence needed to finish |
| --- | --- | --- |
| 1. Arithmetic foundations | A and B, then C above | Audited sample-to-result theorem and documented implementation assumptions |
| 2. Exact families | Reuse ratio and square-root comparisons for held normal, exponential, Rayleigh and counts. Handle discrete Laplace separately. | Each of the [14 exact calls](coverage.md) has a statistical argument, capacity proof, rounding proof and outcome tests |
| 3. Transcendental arithmetic | Audit log, exp and related enclosures, including input transformations. Plan refinement from original bits. | Reproducible error bounds under stated arithmetic assumptions and an explicit unresolved outcome when the budget ends |
| 4. Nonlinear fits | The [joint checkers](../validation/rounding/profiles.md#lean-gumbel-and-frechet-replay) cover Weibull, Gumbel and fixed-threshold Fréchet. The [rectangle checkers](../validation/rounding/logistic.md#lean-rectangle-replay) cover logistic and log-logistic. The [conditional checker](../validation/rounding/held.md#lean-held-replay) covers all ten holds. Investigate unresolved cuts and native arithmetic bounds. See the [paired count comparison](../validation/rounding/count_fit.md). | Justify global optimality and every public transformation. Separate per-sample certification from [general termination claims](../research/transcendence/rounding.md). |
| 5. Competing maxima | Use [Lomax](../research/lomax-rounding.md) to exercise multiple stationary points and a limiting model. Coordinate with [#80](https://github.com/JonasMoss/univariateML/issues/80) and [#84](https://github.com/JonasMoss/univariateML/issues/84). | Preserve each joint solution, distinguish unattained limits and document all conditional comparisons |
| 6. Package adoption | Review correctness, fallback and costs per family and held mask | Publish the #97 comparison and decide which calls can default to certification. A false acceptance blocks adoption. Package changes require a separate decision. |

## How this maps to GitHub

| Issue | Evidence here and remaining decision |
| --- | --- |
| [#91](https://github.com/JonasMoss/univariateML/issues/91) | [Contract and exact controls](../validation/rounding/README.md). Keep input bits, holds and statistical outcomes in every replay. |
| [#92](https://github.com/JonasMoss/univariateML/issues/92) | [Midpoint arguments](../research/transcendence/rounding.md). Keep conditional results explicit, particularly Weibull scale. |
| [#93](https://github.com/JonasMoss/univariateML/issues/93) | [Lean evidence](proof-status.md). A–C extend the original enclosure work. |
| [#94](https://github.com/JonasMoss/univariateML/issues/94) and [#95](https://github.com/JonasMoss/univariateML/issues/95) | [Scalar](../validation/rounding/profiles.md) and [joint](../validation/rounding/logistic.md) pilots exist. Audit native error bounds and unresolved cases by mask. |
| [#96](https://github.com/JonasMoss/univariateML/issues/96) | [Paired count comparison](../validation/rounding/count_fit.md) verified 20 joint fits and retained two work-limit deferrals. [Native joint search and Lean replay](../validation/rounding/native/count64.md) cover both families. Lean derives both unique joint maxima and all four rounding claims from accepted cells. |
| [#97](https://github.com/JonasMoss/univariateML/issues/97) | [Benchmark evidence](benchmarks.md). The [paired count study](../validation/rounding/native/count_pairs.md) includes proposal generation. Finish comparisons for other families and publish adoption decisions. |
| [#98](https://github.com/JonasMoss/univariateML/issues/98) | Defer faster accumulation until measurements justify it. Preserve exact comparisons and all outcomes. |
