# A verifier for binary64 MLE candidates

[Project handbook](../../correct-rounding/README.md) ·
[Issue 91](https://github.com/JonasMoss/univariateML/issues/91) ·
[Statistical outcomes](../../../univariateML-cpp/include/cppunivariate/core/outcome.hpp) ·
[Existing accuracy contract](../../design/accuracy-contract.md)

The [joint count pilot](count_fit.md) compares exact PIG and bounded-log
negative binomial cut checks on identical integer samples. The
[native pilot](native/count64.md) adds C++ search and Lean replay for both families.

[Urn fits](native/urn64.md) retain tied integer winners and replay fixed and unknown
populations in Lean. [Beta count fits](native/betacount64.md) use exact
trial comparisons with Lean replay and Arb enclosures for the real shapes.

[Fixed-shape GED](native/ged64.md), [folded normal](native/foldnorm64.md),
[triangular](native/triang64.md) and [GPD and GEV](native/extremevalue64.md)
add conditional searches and a two-point all-free GEV fit.
Lean checks all three triangular fits, including complete mode ties, endpoint overflow and width collapse.
Lean replays finite words for GEV at shape −1, the all-free two-level
GEV fit and GPD at arbitrary held shapes. [Skew-t](native/st64.md)
reuses the Student scale comparison and checks exact residual pairing.

[Generalized gamma](native/gengamma64.md) and [two Weibull extensions](native/weibullextra64.md)
include joint fits at fixed shape or exponent. [Skellam](native/skellam64.md)
and [shifted Gompertz](native/sgomp64.md) include restricted joint samples.

[Skew GED and skew normal](native/skewged64.md) and [skew Student](native/sstd64.md)
report standardized moments. Lean checks held-SD and joint fits for skew GED
at shape one and above, including standardized skew normal. The Azzalini [skew-normal](native/sn64.md)
and [skew-t](native/st64.md) pilots use location, scale and slant.

[Bhattacharjee](native/bhatt64.md), [EMG](native/emg64.md),
[NIG](native/nig64.md) and [slash](native/slash64.md) share scalar
rounding checks. [Tukey lambda](native/tlambda64.md) uses exact integers
and replays uniform and half-shape fits in Lean.

The [portable certificate replay](certificates/README.md)
covers **45 configurations** in a separate Lean process. These include
all 37 configurations in the header-only fitter. The standalone C++
producer adds joint Cauchy, fixed-cutoff Huber, joint Gompertz and five
models with held shapes. These eight
routes require Lean acceptance before either word can be used.
Replay uses the original sample and held words.
The producer can still defer on individual samples.
The [eight rational searches](native/rational64.md) matched independent Python arithmetic and Lean replay on 206 requests.

[Shared C++17 binary64 fits](native/certification64.md) return coefficients
only when certified. Five joint and ten held profile configurations
share the API with [14 exact fits](native/exact64.md) across ten more families.

The research verifier accepts a proposed result from any solver. A claim
covers only the named free coefficients on the specified family, fitting
domain and held mask. Treat input bits as exact. Keep integer parameters
exact. The fitted likelihood, inference and downstream distribution
functions are outside this contract. This adds no package status or default.

## Decision order

1. Classify the global maximizing set. Invalid data, unbounded likelihood,
   an unattained supremum and a named limit have no finite MLE to round.
   Retain the reason and evidence. A missing global argument leaves the
   result inconclusive. A local score zero alone is insufficient.
2. For multiple maxima retain the full set. Give each isolated solution
   its own joint identifier and verify its coordinates together. Never
   mix coordinates from different solutions. For a continuum, certify its
   defining data and endpoint inclusion rather than rounding a representative.
3. For each real free coordinate compare its exact value or a rigorous
   closed enclosure with the proposed finite binary64 rounding cell.
   **Certified** means containment. **Excluded** means disjointness.
   **Inconclusive** means the enclosure overlaps but is not contained,
   or a proof or work budget ran out. **Out of range** means the true
   answer provably rounds to infinity. Record it separately. Reject NaN
   and infinite proposals before checking a finite cell.
4. Report joint certification only if the statistical claim and all free
   coordinates are certified. Check the rounded parameter domain separately.
   For example, on [0, 2⁻¹⁰⁷⁴] the real normal MLE has positive standard
   deviation 2⁻¹⁰⁷⁵. Its correctly rounded scale is +0, unusable as a
   positive model parameter. Preserve the evidence and flag the domain
   failure. Do not move it to the smallest positive float.

## Exact cuts

Use the rational halfway points to each immediate neighbour, allowing
unequal spacings across powers of two. An even trailing significand bit
owns both ties. An odd bit owns neither. At the finite extremes use virtual
neighbours ±2¹⁰²⁴. Magnitudes at or above 2¹⁰²⁴ − 2⁹⁷⁰ round to infinity.
Exact zero maps to +0. The cells for −0 and +0 are respectively
[−2⁻¹⁰⁷⁵, 0) and [0, 2⁻¹⁰⁷⁵]. These conventions assume gradual underflow
and round-to-nearest, ties-to-even. A future finite-precision verifier
must enclose all input transforms, evaluation error and inverse transforms.

## Replay

Run from the repository root with standard CPython binary64 floats.

```sh
python3 -m unittest discover -s dev/validation/rounding -v
```

[verifier.py](verifier.py) implements exact cuts, a closed-interval decision
and the all-free [normal](../../../univariateML-cpp/include/cppunivariate/distributions/norm/README.md)
control. For nonconstant finite input, compute the rational mean and sum
of squared deviations divided by n. Compare the standard deviation against
a nonnegative cut by squaring the cut. Every negative cut is strictly below
the root. This needs no approximate square root.

Each [fixture](normal.jsonl) retains big-endian binary64 words, the held
mask, arithmetic and rounding assumptions, and outcome. Each active
coordinate stores the proposed bits, rational value or radicand, signs
of target minus lower and upper cuts, and decision. The replay recomputes
all fields from the inputs and proposals. Future interval witnesses should
also include precision, outward bounds, method version, work limit and
the reason for any unresolved comparison.

The tests replay six singleton samples and a constant, reject changed
witnesses and check every finite adjacent proposal. They also compare
1,000 seeded rational targets with CPython conversion and check signed
zero, subnormal transitions, exponent changes, overflow and tie parity.
These are regression checks. No implementation-level formal proof is claimed.

## Mathematical evidence

The [midpoint inventory](../../research/transcendence/rounding.md) covers
the written arguments and the exact logistic symmetry check for issue 92.
The [Lean pilot](https://github.com/JonasMoss/univariateML/issues/93)
proves real implications under the following hypotheses.

| Declaration in [Generic.Rounding](../../lean/UnivariateML/Generic/Rounding.lean) | Hypotheses and conclusion |
|---|---|
| `bracket` | Strictly decreasing score on the domain, a root and two weak endpoint signs imply a closed enclosure. Negate an increasing score to use this lemma. |
| `residual` | Continuous on a convex real domain, differentiable on its interior with derivative at least m > 0. The root lies between a and a − f(a)/m. |
| `increasing`, `decreasing` | A monotone or antitone reconstruction on a closed interval sends every enclosed point between the appropriate endpoint values. |
| `in_cell` | A closed enclosure lies inside the supplied cell when both endpoints belong, with either boundary independently owned or excluded. |

[Weibull.shape_certificate](../../lean/UnivariateML/Family/WeibullRounding.lean)
uses `Weibull.jointMLE` for existence and global uniqueness on nonconstant
strictly positive samples. Optimality at the maximizing shape and the
conditional scale theorem give a profile maximum. Its derivative vanishes,
and `score_strictAnti` turns the supplied signs into a bracket. Both positive
probes must belong to the supplied real cell. The [joint checker](../../lean/UnivariateML/Family/WeibullCheck.lean)
also verifies the score bounds, scale reconstruction and binary64 cells
using rational witnesses. See the [Weibull replay](profiles.md#lean-weibull-replay)
and the [Gumbel and fixed-threshold Fréchet replay](profiles.md#lean-gumbel-and-frechet-replay)
for the shared bracket and the public parameter transformations.

The [normal certificate](native/exact64.md#lean-coverage) connects the
integer moment tests to both coordinates of the unique joint MLE.
It constructs cells from binary64 words and proves nearest-even rounding
against all competing magnitudes, including the virtual overflow point.
[WordFit.fit_correct](../../lean/UnivariateML/Family/NormalFit.lean) now
proves the complete outcome from the sample alone. The [joint replay](native/exact64.md#joint-normal-replay)
compares both words, status and domain flag with C++ and Python.
[Ten more configurations](native/exact64.md#ten-additional-configurations)
cover real samples with holds, positive-support fits and integer counts.
The [final three](native/exact64.md#final-three-configurations) cover both
Laplace models with location held and negative binomial with size held.

From the repository root with the [cloud setup](../../lean/README.md)
and its default private root, run

```sh
python3 dev/tools/cloud-lean-check.py UnivariateML.Generic.Rounding UnivariateML.Family.WeibullRounding \
  UnivariateML.Generic.ExactAccumulator UnivariateML.Generic.Binary64 UnivariateML.Family.NormalRounding \
  UnivariateML.Generic.Binary64Search UnivariateML.Generic.FixedMagnitude \
  UnivariateML.Generic.FixedProduct UnivariateML.Family.NormalCapacity \
  UnivariateML.Family.NormalRange UnivariateML.Family.NormalOutcome UnivariateML.Family.NormalSigns \
  UnivariateML.Family.NormalCompare UnivariateML.Family.NormalFit \
  UnivariateML.Generic.ScalarFit UnivariateML.Family.NormalDistance UnivariateML.Family.NormalHeldFit \
  UnivariateML.Family.HalfNormalFit UnivariateML.Family.PositiveFit UnivariateML.Family.CountFit \
  UnivariateML.Family.LaplaceFit UnivariateML.Family.DiscreteLaplaceFit UnivariateML.Family.NegBinomialFit \
  UnivariateML.Generic.RationalExp UnivariateML.Family.WeibullCheck \
  UnivariateML.Family.GumbelCheck UnivariateML.Family.FrechetCheck UnivariateML.Family.ScaledCheck \
  UnivariateML.Family.LogisticRoot UnivariateML.Family.LogisticBracket UnivariateML.Family.LogisticInterval \
  UnivariateML.Family.LogisticSymmetry UnivariateML.Family.LogisticCheck UnivariateML.Family.LogLogisticCheck \
  UnivariateML.Family.WeibullHeld UnivariateML.Family.LogisticHeld UnivariateML.Family.GumbelHeld \
  UnivariateML.Family.FrechetHeld UnivariateML.Family.LogLogisticHeld UnivariateML.Family.HeldScores \
  UnivariateML.Family.HeldReflection UnivariateML.Family.WeibullHeldUnique UnivariateML.Family.LogisticHeldUnique \
  UnivariateML.Family.GumbelHeldUnique UnivariateML.Family.HeldCheck \
  UnivariateML.Family.PortableRational UnivariateML.Family.CauchyDisk UnivariateML.Family.CauchyDiskCheck UnivariateML.Family.AsymmetricTailProfile UnivariateML.Family.AsymmetricHuge UnivariateML.Family.AsymmetricPairOverflow \
  UnivariateML.Family.AsymmetricScaledPair UnivariateML.Family.AsymmetricSymmetry UnivariateML.Family.AsymmetricCounts UnivariateML.Family.AsymmetricRank \
  UnivariateML.Family.GammaProfiles UnivariateML.Family.GammaCheck UnivariateML.Family.GammaCollapse \
  UnivariateML.Family.BetaRectangle UnivariateML.Family.BetaCheck \
  UnivariateML.Family.BetaTransferLogs UnivariateML.Family.BetaTransferCheck UnivariateML.Family.TrGammaCheck \
  UnivariateML.Family.PowerGammaProfile UnivariateML.Family.PowerGammaCheck UnivariateML.Family.PowerGammaExact UnivariateML.Family.BurrRateCheck \
  UnivariateML.Family.GompertzGrowthCheck UnivariateML.Family.GompertzHazardCheck UnivariateML.Family.DoubleParetoRateCheck UnivariateML.Family.DoubleParetoScaleCheck \
  UnivariateML.Family.LogTransformCheck UnivariateML.Family.LogSeriesCheck UnivariateML.Family.DigammaBounds \
  UnivariateML.Family.InverseCheck UnivariateML.Family.UniformCheck \
  UnivariateML.Family.ParetoPowerCheck \
  UnivariateML.Family.CMPCheck UnivariateML.Family.CMBCheck UnivariateML.Family.UrnCheck \
  UnivariateML.Family.UrnPopulationCheck \
  UnivariateML.Generic.ArbReplay UnivariateML.Family.ShiftedGompertzCheck \
  UnivariateML.Family.GammaPrimitive UnivariateML.Family.GammaRatioShift \
  UnivariateML.Family.SGEDLaplaceCheck UnivariateML.Family.SGEDPowerCheck \
  UnivariateML.Family.GammaRatioCheck UnivariateML.Family.SkewGammaCheck UnivariateML.Family.GEDLossBox \
  UnivariateML.Family.GEDScaleCheck UnivariateML.Family.GEDJointCheck \
  UnivariateML.Family.GEDLocationCheck UnivariateML.Family.GEDMedianCheck UnivariateML.Family.GEDNormal \
  UnivariateML.Family.GenGammaLocationCheck UnivariateML.Family.PowerLocationZero \
  UnivariateML.Family.GEDKnotCheck UnivariateML.Family.GEDHalfCheck \
  UnivariateML.Family.GenGammaScaleCheck UnivariateML.Family.GenGammaProfile UnivariateML.Family.GenGammaJointCheck \
  UnivariateML.Family.BBinomTrials UnivariateML.Family.ExtremeValueCheck \
  UnivariateML.Family.GPDCheck \
  UnivariateML.Family.TriangularCheck UnivariateML.Family.TukeyCheck \
  UnivariateML.Family.ParetoIICheck \
  UnivariateML.Family.InvParetoCheck UnivariateML.Family.YuleSimonCheck UnivariateML.Family.ZetaCheck \
  UnivariateML.Family.LomaxHeldCheck UnivariateML.Family.LomaxMidpoint \
  UnivariateML.Family.KumaraswamyCheck UnivariateML.Family.KumaraswamyOverflow \
  UnivariateML.Family.PigProfile UnivariateML.Family.PigJoint \
  UnivariateML.Family.PigCut UnivariateML.Family.NegBinomialCut \
  UnivariateML.Family.HuberCheck UnivariateML.Family.GompertzScaledCheck \
  UnivariateML.Family.CauchyChord UnivariateML.Family.HuberActive \
  UnivariateML.Family.AsymmetricLogisticCheck UnivariateML.Family.GompertzCheck \
  UnivariateML.Family.StudentSkewCheck UnivariateML.Family.StudentScaleCheck UnivariateML.Family.FatigueCuts UnivariateML.Family.FatigueSearch \
  UnivariateML.Family.Huber UnivariateML.Generic.ScoreBracket UnivariateML.Family.AsymmetricLogisticBracket \
  UnivariateML.Generic.NativeWord UnivariateML.Family.ExactCapacity UnivariateML.Family.Certificate UnivariateML.Family.PortableExact
(cd dev/lean && LEAN_NUM_THREADS=1 lake --packages=/workspace/lean-cloud/packages.json env lean ../validation/rounding/Audit.lean)
(cd dev/lean && LEAN_NUM_THREADS=1 lake --packages=/workspace/lean-cloud/packages.json env lean ../validation/rounding/WordChecks.lean)
(cd dev/lean && LEAN_NUM_THREADS=1 lake --packages=/workspace/lean-cloud/packages.json env lean ../validation/rounding/StudentScaleChecks.lean)
(cd dev/lean && LEAN_NUM_THREADS=1 lake --packages=/workspace/lean-cloud/packages.json env lean ../validation/rounding/HuberActiveChecks.lean)
(cd dev/lean && LEAN_NUM_THREADS=1 lake --packages=/workspace/lean-cloud/packages.json env lean ../validation/rounding/ProfilePilotChecks.lean)
(cd dev/lean && LEAN_NUM_THREADS=1 lake --packages=/workspace/lean-cloud/packages.json env lean ../validation/rounding/AsymmetricPublicChecks.lean)
(cd dev/lean && LEAN_NUM_THREADS=1 lake --packages=/workspace/lean-cloud/packages.json env lean ../validation/rounding/CauchyDiskChecks.lean)
(cd dev/lean && LEAN_NUM_THREADS=1 lake --packages=/workspace/lean-cloud/packages.json env lean ../validation/rounding/NegBinomialCutChecks.lean)
```

The [inverse exponential and inverse Gaussian](native/inverse64.md),
[uniform and discrete uniform](native/uniform64.md) and
[Pareto and power](native/power64.md) pilots include separate C++ drivers
and Lean replays. Together they cover 16 configurations.

The [log-normal and logit-normal](native/logtransform64.md) and
[logarithmic-series](native/lgser64.md) pilots add seven configurations.
The [digamma checker](native/digamma.md) verifies positive-argument
enclosures independently of any specific fit. The
[gamma-family pilot](native/gamma64.md) uses these bounds in twelve
joint and single-hold configurations.
The [beta pilot](native/beta64.md) checks the joint fit and either single hold.
[Fixed beta transforms](native/betatransfer64.md) reuse that checker for
five more families. [Transformed gamma](native/trgamma64.md) uses a
digamma bracket when scale and power are fixed.
With [scale free](native/powergamma64.md) it uses the powered mean.
[Burr and inverse Burr](native/burrrate64.md) have a separate reciprocal mean check.
[Conditional Gompertz](native/gompertzheld64.md) checks both holds.
[Double Pareto](native/doublepareto64.md) checks rates at fixed scale and
returns the complete maximizing scale interval with both rates held.

The reproduction commands list 136 targets for Lean 4.36.0. The
[declaration audit](Audit.lean) reported only `propext`,
`Classical.choice` and `Quot.sound` for the 501 audited theorems.
The check did not rebuild the full root library.
[Executable checks](WordChecks.lean) exercise midpoint ties, signed underflow,
overflow, carries, borrows and full-width products independently of the audit.

The [logistic and log-logistic replay](logistic.md#lean-rectangle-replay)
checks a location and precision rectangle with optional exact symmetry.

The [held replay](held.md#lean-held-replay) checks all ten conditional
configurations and exact logistic reflection with spread held.

## Research pilots

The first six pilots below provide C++ fits with selected Lean replays.

- [Yule–Simon shape](native/yule64.md)
- [Untruncated Zeta exponent](native/zeta64.md)
- [Conditional inverse Pareto](native/invpareto64.md)
- [Conditional Pareto II](native/pareto264.md)
- [CMP with dispersion held](native/cmp64.md#lean-replay)
- [CMB with size and dispersion held](native/cmb64.md#lean-replay)

The [shared interval certificate](native/arb64.md#exponential-certificates)
checks exponentials, logarithms and powers. [GED](native/ged64.md)
and [generalized gamma](native/gengamma64.md) use powers for signed
location cuts. GED also uses shifted log gamma ratios for scale and joint
replay. Both have separate checks for special shapes. [Shifted Gompertz](native/sgomp64.md)
uses the exponential checker for both holds and exact comparisons for the joint subset.

The following C++ pilots use [FLINT Arb](native/arb64.md) without Lean numerical replay.

- [Joint discretized normal](native/dnorm64.md)
- [Joint discretized gamma](native/dgamma64.md)
- [Joint discrete Weibull](native/dweibull64.md)
- [Pareto III with threshold held](native/pareto364.md)
- [Paralogistic and inverse, joint and held shape](native/paralogis64.md)
- [Paralogistic and inverse with scale held](native/paralogis_shape64.md)

The Python implementations provide comparison cases for the discrete joint fits.

- [Joint discretized normal](dnorm_joint.md)
- [Joint discretized gamma](dgamma_joint.md)
- [Joint discrete Weibull](dweibull_joint.md)

The [six pilot results](../../research/evaluations/2026-12-21-rounding-frontier/README.md#what-the-six-pilots-establish)
extend the research checks beyond the native inventory. The Lean commands
above include the [Student scale checks](StudentScaleChecks.lean) and
two joint Birnbaum–Saunders examples in [WordChecks](WordChecks.lean).
Run the Python checks from the repository root.

```sh
cd dev/validation/rounding
python3 -m unittest test_fatigue test_huber test_cauchy
python3 check_gompertz_witness.py
# Optional proposal comparison with python-flint
python3 check_gompertz_witness.py --produce
```

## Profile verification

[The residual pilot](profiles.md) checks both public coefficients of
Weibull, Gumbel, inverse Weibull and fixed-threshold Fréchet fits.

The [binary32 C++ pilot](native/README.md) measures the cost of checking
both coefficients after a Newton proposal and reports fallback cases.

The [native binary64 pilot](native/binary64.md) uses double-double
weighted moments to correct the proposal and check both rounding cells.

[Logistic location and scale](logistic.md) uses a joint Krawczyk test,
an independent scalar profile enclosure and a native binary64 pilot.

[Log-logistic shape and scale](llogistic.md) transfers the joint test
through log ratios and checks multiplicative symmetry on the input bits.

[One-free-parameter certificates](held.md) cover ten conditional fits
across those five families, with the Fréchet threshold fixed.

[Exact closed-form certificates](exact.md) cover ten families in sixteen
configurations, including fixed-size counts and translated half-normal fits.

[Transformed families and gamma scores](transformed.md) cover log-normal,
logit-normal, Pareto, power, gamma, inverse gamma, log-gamma and Nakagami
with both coefficients free or either held.

[Beta, logarithmic series and Zeta](scores.md) covers both beta shapes,
either one held, and two positive-count fits that preserve exact integers.

[Fixed beta transformations](beta_transfers.md) cover beta prime,
nonstandard beta, generalized beta, GB2 and F-Pareto with the transform
held and either or both beta shapes free.

[Conditional fits](conditional.md) cover fixed-location Laplace models,
fixed-power transformed gamma models, Burr and inverse Burr, and either
coefficient held in Gompertz, Lomax and Kumaraswamy. The
[native Lomax pilot](native/lomax64.md) includes Lean checks for both holds and overflow.

[Joint profiles](../../research/joint-profiles.md) cover Gompertz and Kumaraswamy with
both coefficients free and transformed gamma in either direction with
only `shape1` held. [Kumaraswamy Lean replay](../../research/joint-profiles.md#lean-replay-for-both-shapes-and-each-hold)
checks the joint fit and each single hold. The [native Kumaraswamy pilot](native/kumar64.md)
also checks overflow and rounded domain failures. The [Lean overflow replay](../../research/joint-profiles.md#lean-overflow-replay)
checks every recorded second-shape overflow and nine nearby finite pairs.

[Joint Lomax](../../research/lomax-rounding.md) enumerates stationary
rates and compares all peaks with the optimized exponential limit.
