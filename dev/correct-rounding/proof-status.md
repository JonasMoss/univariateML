# What the rounding proofs establish

[Handbook](README.md) · [Configurations](coverage.md) · [Midpoint evidence](../research/transcendence/rounding.md) · [Lean tracker #93](https://github.com/JonasMoss/univariateML/issues/93)

**All 14 fixed-width configurations have executable Lean proofs.**
The sample and any held parameter determine the outcome, the free
coefficient words and the domain flag. For the five joint and ten held profile
fits, Lean checks rational witnesses for all free coefficient words. [Portable replay](../validation/rounding/certificates/README.md)
exercises 45 configurations, including exact reflection for logistic
location with fixed scale. The audit does not verify the execution of the C++ fitter.

Three questions need separate evidence for each family and held mask.

1. Which parameters globally maximize the likelihood? A supremum at an
   excluded limit leaves no finite MLE to round.
2. Do the proposed words round the coordinates of the same maximizer?
   Exact integer tests or rigorous enclosures can settle one sample.
3. Will the procedure always reach a decision? Even a proof excluding
   exact midpoints gives no uniform precision budget. A tie between
   likelihood heights raises a separate [global comparison problem](../research/transcendence/README.md).

## Lean certificate audit

[Audit.lean](../validation/rounding/Audit.lean) lists 501 declarations.
The [reproduction commands](../validation/rounding/README.md) build 136
targets and their imports and print axiom dependencies. The recorded
audit uses only subsets of `propext`, `Classical.choice` and `Quot.sound`.
This check concerns those declarations. Read the hypotheses as well as
the axiom list. An explicit assumption can appear as a theorem argument.

| Source under `UnivariateML` | Audited declarations | Scope |
|---|---|---|
| [StudentScaleCheck](../lean/UnivariateML/Family/StudentScaleCheck.lean) | `ordinary`, `standardized`, `boundary_cases` | Exact rational inputs with legal held shape and fixed center. Positive exponent gives a unique maximizer and its rounded scale or SD. Other branches classify the exponent. Half-law support and threshold reduction are external. |
| [ScoreBracket](../lean/UnivariateML/Generic/ScoreBracket.lean) and [AsymmetricLogisticBracket](../lean/UnivariateML/Family/AsymmetricLogisticBracket.lean) | `Score.bracket`, `existsUnique_mle`, `bracket` | Unique maximum for the transformed objective and localization given inequalities over four full sides. The numerical checker below uses these real inequalities. |
| [FatigueCuts](../lean/UnivariateML/Family/FatigueCuts.lean) and [FatigueSearch](../lean/UnivariateML/Family/FatigueSearch.lean) | `joint_score_sign`, `joint_shape_cut_rat`, `Search.fit_correct` | From positive nonconstant rational excesses to both nearest-even words of the unique Birnbaum–Saunders maximum, with overflow sentinels. |
| [Huber](../lean/UnivariateML/Family/Huber.lean) | `joint_of_scores` | At fixed cutoff any joint score zero is a global maximum. See the active-set results below. |
| [LogTransformCheck](../lean/UnivariateML/Family/LogTransformCheck.lean) | `Accept.joint`, `Accept.heldScale`, `Accept.heldLoc`, `Collapse.joint`, `Collapse.heldLoc` | Enclose transformed moments, certify rounded parameters and recognize unbounded fits. |
| [LogSeriesCheck](../lean/UnivariateML/Family/LogSeriesCheck.lean) | `Accept.certified`, `Boundary.unattained` | Compare the exact empirical mean to model means at the cuts and handle all ones. |
| [GammaProfiles](../lean/UnivariateML/Family/GammaProfiles.lean) | `joint`, `heldShape`, `heldOther` | Identify the unique maximum in public coordinates from strict score signs or a fixed shape. |
| [GammaCheck](../lean/UnivariateML/Family/GammaCheck.lean) | `Accept.joint`, `Accept.heldShape`, `Accept.heldOther` | Certify the public words or exclude finite rounding at overflow for four gamma families. |
| [BetaRectangle](../lean/UnivariateML/Family/BetaRectangle.lean) and [BetaCheck](../lean/UnivariateML/Family/BetaCheck.lean) | `rectangle`, `Accept.joint`, `Accept.heldFirst`, `Accept.heldSecond`, `Constant.unbounded` | Localize the maximizer, verify nearest-even words and prove joint divergence for constant data. |
| [BetaTransferLogs](../lean/UnivariateML/Family/BetaTransferLogs.lean) and [BetaTransferCheck](../lean/UnivariateML/Family/BetaTransferCheck.lean) | `Good.correct`, `Accept.joint`, `Accept.heldFirst`, `Accept.heldSecond`, `Constant.unbounded` | Verify transformed log statistics from the original words and certify the shape-dependent likelihood for five fixed maps. |
| [TrGammaCheck](../lean/UnivariateML/Family/TrGammaCheck.lean) | `Accept.correct` | Certify the free first shape or prove overflow with scale and power fixed in both transformed gamma models. |
| [PowerGammaProfile](../lean/UnivariateML/Family/PowerGammaProfile.lean), [PowerGammaCheck](../lean/UnivariateML/Family/PowerGammaCheck.lean) and [PowerGammaExact](../lean/UnivariateML/Family/PowerGammaExact.lean) | `joint`, `heldShape`, `constant_unbounded`, `Accept.joint`, `Accept.heldShape`, `Constant.unbounded`, `Exact.correct` | Verify free scales and joint fits at fixed power, including exact rational midpoint witnesses. |
| [BurrRateCheck](../lean/UnivariateML/Family/BurrRateCheck.lean) | `Accept.correct` | Verify free shape1 for Burr or inverse Burr from the reciprocal mean. |
| [GompertzGrowthCheck](../lean/UnivariateML/Family/GompertzGrowthCheck.lean) and [GompertzHazardCheck](../lean/UnivariateML/Family/GompertzHazardCheck.lean) | Both `Accept.correct` theorems, `Face.correct`, `Flat.correct`, `Zero.correct` | Check the free coefficient or prove nonattainment, a flat likelihood or divergence. |
| [DoubleParetoRateCheck](../lean/UnivariateML/Family/DoubleParetoRateCheck.lean) and [DoubleParetoScaleCheck](../lean/UnivariateML/Family/DoubleParetoScaleCheck.lean) | Both `Accept.correct` theorems, `Missing.correct`, `Boundary.pareto`, `Boundary.power`, `Boundary.unbounded` | Verify the two rate words, identify a missing optimum, or prove the full maximizing scale interval. |
| [GammaCollapse](../lean/UnivariateML/Family/GammaCollapse.lean) | `Constant.joint`, `NakaConstant.unbounded` | Prove unbounded likelihood for constant joint samples and for a held Nakagami scale equal to all squared observations. |
| [DigammaBounds](../lean/UnivariateML/Family/DigammaBounds.lean) | `gap_bounds`, `shift_eq`, `enclosure_correct`, `Accept.correct` | Prove global positive-argument bounds and verify rational enclosures. |
| [InverseCheck](../lean/UnivariateML/Family/InverseCheck.lean) | `InvExp.certified`, `Joint.certified`, `HeldMean.certified`, `HeldShape.certified`, `Constant.unbounded` | Check exact inverse exponential and inverse Gaussian fits, including shape range and zero residuals. |
| [UniformCheck](../lean/UnivariateML/Family/UniformCheck.lean) | `Bounds.discrete`, `Candidates.continuous`, `Candidates.collapse`, `Excludes.discrete`, `Excludes.continuous` | Verify integer extrema, continuous endpoint words, collapse and incompatible holds. |
| [ParetoPowerCheck](../lean/UnivariateML/Family/ParetoPowerCheck.lean) | `Accept.certified`, `Unbounded.certified` | Establish unique optimality and both rounded words or an unbounded likelihood with free shape. |
| [LomaxHeldCheck](../lean/UnivariateML/Family/LomaxHeldCheck.lean) | `HeldRate.certified`, `HeldShape.certified`, `RateOverflow.certified`, `ShapeOverflow.certified` | Prove unique optimality and rounding or overflow with one coefficient held. |
| [LomaxMidpoint](../lean/UnivariateML/Family/LomaxMidpoint.lean) | `tie_dvd`, `no_normal_tie` | With shape held, a tie forces the odd midpoint factor to divide the sample size. |
| [KumaraswamyOverflow](../lean/UnivariateML/Family/KumaraswamyOverflow.lean) | `Tail.overflow`, `Tail.held_overflow`, `Tail.certified` | Prove that no finite word rounds the second shape, or certify both finite words near the transition. |
| [KumaraswamyCheck](../lean/UnivariateML/Family/KumaraswamyCheck.lean) | `certified`, `held_a_certified`, `held_b_certified` | Check both free shapes or either single hold using rational log and power bounds. |
| [HuberCheck](../lean/UnivariateML/Family/HuberCheck.lean) | `certified`, `multiple`, `unbounded` | Recompute the scale quadratic from tagged observations and prove both words for a unique fit, or classify a flat interval or divergence. |
| [GompertzScaledCheck](../lean/UnivariateML/Family/GompertzScaledCheck.lean) | `endpoint`, `certified`, `invalid`, `unbounded`, `unattained` | Scaled exponential bounds, nearest-even hazard and growth, and exact boundary outcomes. |
| [HuberActive](../lean/UnivariateML/Family/HuberActive.lean) | `joint_all_tail`, `joint_active`, `joint_active_singleton`, `quadratic_cut`, `Active.test_correct`, `Active.word_correct` | Maximizing intervals, sufficient split conditions and nearest-even signed affine comparisons given the quadratic root. The standalone C++ search constructs the split. |
| [CauchyChord](../lean/UnivariateML/Family/CauchyChord.lean) | `joint_of_scores`, `joint_of_moment_zero`, `radial_bound`, `disk_gap_iff` | Score sufficiency, strict half-mass exact center, radial bound and radical elimination. See the rational center checks below. |
| [AsymmetricLogisticCheck](../lean/UnivariateML/Family/AsymmetricLogisticCheck.lean) | `bounds`, `correct`, `words` | Bounds over all four faces with optional bisection of the precision and location intervals and nearest-even checks for exponential location and precision given transformed observations in boxes. |
| [GompertzCheck](../lean/UnivariateML/Family/GompertzCheck.lean) | `endpoint`, `bracket`, `correct`, `certified` | For rational interior samples, direct Taylor bounds at both growth endpoints certify the unique maximum and both finite words. |
| [PortableRational](../lean/UnivariateML/Family/PortableRational.lean) | `excess_cast`, `fatigue_correct`, `ordinary`, `standardized`, `half_joint`, `support`, `boundary`, `half_held` | Exact decoding and subtraction, half-law minimum and scale rounding, fixed-center reductions and collapse exponent. The wire dispatcher and rendering remain external. |
| [CauchyDisk](../lean/UnivariateML/Family/CauchyDisk.lean) and [CauchyDiskCheck](../lean/UnivariateML/Family/CauchyDiskCheck.lean) | `scores`, `localized`, `box`, `Check.mass`, `Check.reflection`, `Check.certified`, `Check.unbounded`, `Check.multiple`, `Check.unattained` | Positive-radius rational center, rational bounds on both moment lengths and strict half-mass imply localization and nearest-even rounding on acceptance. Reflection certifies the exact rational mean as location, including midpoint ties. Atom counts classify all cases at or above half mass. |
| [AsymmetricLogisticPublic](../lean/UnivariateML/Family/AsymmetricLogisticPublic.lean) | `density_eq`, `likelihood_eq`, `logs_vary`, `maximum`, `certified`, `wide_certified`, `invalid_excess`, `unbounded` | Unique public maximum and both words for five models with rational holds and positive nonconstant excesses. The wide check restores the public scale by an exact power of two. A nonpositive excess violates the fitting contract. Constant positive excesses give an unbounded likelihood. |
| [AsymmetricPairScore](../lean/UnivariateML/Family/AsymmetricPairScore.lean), [AsymmetricPairBracket](../lean/UnivariateML/Family/AsymmetricPairBracket.lean) and [AsymmetricPair](../lean/UnivariateML/Family/AsymmetricPair.lean) | `pair_scores`, `pair_location`, `Pair.checked`, `Pair.certified` | For exact ordered excesses 1/2 and 2, a scalar bracket and inverse response give both rounded public coefficients at the unique maximum. |
| [AsymmetricGeneralPair](../lean/UnivariateML/Family/AsymmetricGeneralPair.lean) | `general_pair_scores`, `general_pair_location`, `Pair.general_certified`, `Pair.extreme_certified` | Two distinct positive excesses in either order. A shared log enclosure verifies the power word and a finite scale word, rounding to +0, or scale overflow. |
| [AsymmetricProfile](../lean/UnivariateML/Family/AsymmetricProfile.lean) | `Profile.certified` | For arbitrary nonconstant samples, verified location roots at two powers and ordered spread signs enclose the unique maximum. Checks the rounded power and a scale word or boundary. |
| [AsymmetricTail](../lean/UnivariateML/Family/AsymmetricTail.lean) | `Tail.resp_has` | A checked binary shift or saturation bound encloses an individual response. |
| [AsymmetricGap](../lean/UnivariateML/Family/AsymmetricGap.lean) | `Gap.nonneg` | A rational bound on relative tail corrections proves a location score sign at an exact quantile split, including repeated endpoints. |
| [AsymmetricTailProfile](../lean/UnivariateML/Family/AsymmetricTailProfile.lean) | `TailProfile.certified` | A pivoted profile proves uniqueness, the rounded power and a scale word or boundary. |
| [AsymmetricHuge](../lean/UnivariateML/Family/AsymmetricHuge.lean) | `Huge.certified` | Shifting the response zero proves uniqueness, the finite power word and a scale word or boundary for an accepted rectangle. |
| [AsymmetricBalanced](../lean/UnivariateML/Family/AsymmetricBalanced.lean) | `Balanced.certified` | Exact rational face enclosures for small arguments verify a unique fit and both finite words. |
| [AsymmetricLevels](../lean/UnivariateML/Family/AsymmetricLevels.lean) | `Levels.scores`, `Pair.weighted_checked`, `Levels.certified` | At two distinct levels with arbitrary multiplicities, a weighted scalar bracket verifies the unique joint maximum, the rounded power and either the rounded scale or a scale boundary. |
| [AsymmetricPairOverflow](../lean/UnivariateML/Family/AsymmetricPairOverflow.lean) | `Pair.overflow` | Any nonconstant sample satisfying the excess bounds with minimum held shape 2⁻¹⁰⁷⁴ or passing the relative range test has a unique maximum whose power exceeds the final finite rounding cut. |
| [NativeWord](../lean/UnivariateML/Generic/NativeWord.lean) | `exponentBits_eq`, `fraction_eq`, `unpack_eq`, `cut_eq`, `midpoint`, `tie_bit`, `addStep_eq`, `subStep_eq`, `addStep_exact`, `subStep_exact` | Unsigned field extraction, midpoint, parity and one limb of carry or borrow. |
| [ExactCapacity](../lean/UnivariateML/Family/ExactCapacity.lean) | `bucket_exact`, `ratio_bounds`, `count_bounds`, `negative_binomial_bounds`, `int64_distance`, `discrete_laplace_bounds`, `spread_bounds`, `uncentered_bounds`, `expansion_eq`, `centered_bucket_bounds`, `centered_bounds` | Bounds for the scalar comparisons and sign buckets under the native input limits. |
| [PortableExact](../lean/UnivariateML/Family/PortableExact.lean) | `signedWord_correct` | Unique signed int64 representative of each input word. The dispatcher uses the typed exact fits below. Parsing and rendering are outside this theorem. |
| [Certificate](../lean/UnivariateML/Family/Certificate.lean) | `normal_correct`, `weibull_correct` | Acceptance of typed data implies the joint normal outcome or the unique joint Weibull MLE with both words correctly rounded and in domain. [Portable replay](../validation/rounding/certificates/README.md) tests decoding separately. |
| [Generic.Rounding](../lean/UnivariateML/Generic/Rounding.lean) | `bracket`, `residual`, `increasing`, `decreasing`, `in_cell` | Localize a known root by strict decrease and signs or a positive derivative lower bound. Propagate enclosures through monotone maps and supplied cells. |
| [Generic.ExactAccumulator](../lean/UnivariateML/Generic/ExactAccumulator.lean) | `add_exact`, `accumulate_exact`, `total_exact`, `moments` | Carry model and signed sum and sum of squares on 72 base-2⁶⁴ digits per magnitude, for fewer than 2⁶⁴ observations with grid magnitudes below 2²⁰⁹⁸. |
| [Generic.ExactAccumulator](../lean/UnivariateML/Generic/ExactAccumulator.lean) | `prefer_upper`, `linear_cell`, `square_cell` | Nearest-even decision between consecutive grid points. Clear positive denominators and square nonnegative cuts for nonnegative targets. |
| [Generic.Binary64](../lean/UnivariateML/Generic/Binary64.lean) | `unpack`, `parity`, `successor`, `midpoint`, `overflow`, `coord_bound` | Fields, spacing, cuts and input bounds for natural-number words. The infinity sentinel represents the virtual successor of the largest finite magnitude. |
| [Generic.Binary64](../lean/UnivariateML/Generic/Binary64.lean) | `cell_nearest`, `signed_cell` | Cell membership implies nearest-even selection among competing magnitudes, with the sign of the exact target and positive zero for exact zero. |
| [Normal](../lean/UnivariateML/Family/NormalRounding.lean) | `scaled_sd`, `joint_cells`, `joint_binary64` | Both coordinates of the unique joint MLE. The last theorem constructs cells from words. |
| [Weibull](../lean/UnivariateML/Family/WeibullRounding.lean) | `shape_certificate` | Positive nonconstant data, two positive probes in one supplied cell, nonnegative score at the first and nonpositive at the second. |
| [Weibull pair](../lean/UnivariateML/Family/WeibullCheck.lean) | `scale_mono`, `joint_certificate`, `bracket_correct`, `accept_correct`, `check_correct` | The bracket permits independent rational shifts in the two probes. One bracket encloses the global shape and its power mean scale. Accepted witnesses certify both words from the original sample. |
| [Gumbel](../lean/UnivariateML/Family/GumbelCheck.lean) | `logLik_weibull`, `jointMLE`, `Check.check_correct` | Exact negative observations give the transformed log sample. Negated location cuts and reciprocal shape probes certify both words. |
| [Fixed-threshold Fréchet](../lean/UnivariateML/Family/FrechetCheck.lean) | `Check.check_correct` | Exact reciprocal excesses and reversed reciprocal scale cuts certify shape and scale, including threshold zero. |
| [Logistic scores](../lean/UnivariateML/Family/LogisticRoot.lean) and [rectangle](../lean/UnivariateML/Family/LogisticBracket.lean) | `scores`, `bracket` | Signs along the four sides localize the maximizing location and precision. |
| [Intervals](../lean/UnivariateML/Family/LogisticInterval.lean) and [pairings](../lean/UnivariateML/Family/LogisticSymmetry.lean) | `Bounds.correct`, `Sym.add_correct`, `Sym.mul_correct` | Rational enclosures verify both scores. Exact reflection can settle location at every precision. |
| [Logistic](../lean/UnivariateML/Family/LogisticCheck.lean) and [log-logistic](../lean/UnivariateML/Family/LogLogisticCheck.lean) | `Check.check_correct` in each namespace | Both public words on acceptance, including logistic location ties and log-logistic product symmetry. |
| [Held scores](../lean/UnivariateML/Family/HeldScores.lean) and [checker](../lean/UnivariateML/Family/HeldCheck.lean) | `Held.test_correct`, `localize`, `unique`, `check_correct` | Two strict signs at public cuts, a unique global maximizer on the full conditional domain and nearest-even rounding. |
| [Held logistic reflection](../lean/UnivariateML/Family/HeldReflection.lean) | `Held.reflection_correct` | Exact center with a positive held spread, including midpoint ties. |
| [ScaledCheck](../lean/UnivariateML/Family/ScaledCheck.lean) | `gumbel_correct`, `logistic_correct` | Restore rational coordinates and certify the original location and spread words at one global maximum. |
| [RationalExp](../lean/UnivariateML/Generic/RationalExp.lean) | `bounds_correct`, `reduced_correct`, `log_correct`, `power_correct` | Scaled Taylor bounds check log and power intervals, including log reduction by any integer power of two. |
| [Generic.Binary64Search](../lean/UnivariateML/Generic/Binary64Search.lean) | `probe_bounds`, `loop_spec`, `run_spec`, `bracket_cell`, `sentinel_iff`, `overflow_iff`, `result_rounds` | At most 63 probes. An exact comparator decides overflow and the correct sign gives nearest-even finite output. |
| [Generic.FixedMagnitude](../lean/UnivariateML/Generic/FixedMagnitude.lean) | `carry_eq`, `addAt_length`, `addAt_valid`, `addAt_zero`, `addAt_no_overflow`, `addAt_exact`, `split_word`, `deposit_exact`, `compare_exact`, `subWord_exact`, `difference_exact` | Carry, word offsets, shifted deposits, comparison and subtraction under size and ordering bounds. |
| [Generic.FixedProduct](../lean/UnivariateML/Generic/FixedProduct.lean) | `cross_exact`, `half_product`, `product_exact`, `partial_bounds`, `terms_exact`, `multiply_exact` | Four half-word products, cross terms and a fixed-width schoolbook product when the result fits. |
| [Family.NormalCapacity](../lean/UnivariateML/Family/NormalCapacity.lean) | `unpack_bounds`, `cut_bound`, `variance_order`, `normal_bounds` | Cut and input sizes, variance subtraction order and 72-word bounds for both normal comparisons. |
| [NormalRange](../lean/UnivariateML/Family/NormalRange.lean) | `range_bounds`, `positive_iff` | Neither real coefficient reaches the overflow cut. A nonnegative target rounds to a positive value exactly when the output word is nonzero. |
| [NormalSigns](../lean/UnivariateML/Family/NormalSigns.lean) | `signs` | Derive cut signs, mean sign and the zero-variance criterion from the sample. |
| [NormalCompare](../lean/UnivariateML/Family/NormalCompare.lean) | `encode_exact`, `sparseMultiply_eq`, `wordCmp_exact`, `comparisons` | Encode 72-word operands and prove sparse products and comparisons exact. |
| [NormalOutcome](../lean/UnivariateML/Family/NormalOutcome.lean) | `solve_correct` | Return both coefficients of one unique global maximizer given valid nonconstant data and exact signs. |
| [NormalFit](../lean/UnivariateML/Family/NormalFit.lean) | `exact_comparators`, `fit_correct` | Supply all comparison hypotheses and prove the full outcome contract for every sample. |
| [ScalarFit](../lean/UnivariateML/Generic/ScalarFit.lean) | `positive_word`, `scaled_cmp`, `search_correct`, `ratio_correct`, `root_correct` | Exact nonnegative ratio and root decisions, including zero ownership and overflow. Requires the scaling identity and a positive denominator. |
| [NormalDistance](../lean/UnivariateML/Family/NormalDistance.lean) | `dist2_zero`, `rms_eq`, `coord_pos`, `rms_correct` | The squared grid distance vanishes exactly at a constant sample equal to the supplied center. Otherwise its RMS rounds correctly or overflows. |
| [NormalHeldFit](../lean/UnivariateML/Family/NormalHeldFit.lean) | `fitMean_correct`, `fitSd_correct` | Both one-free-parameter normal fits, including invalid holds and zero residual. |
| [HalfNormalFit](../lean/UnivariateML/Family/HalfNormalFit.lean) | `heldSpread_correct`, `heldCenter_correct`, `fit_correct` | Translated endpoint and scale, jointly and with either held. Includes support checks and canonical positive zero. |
| [PositiveFit](../lean/UnivariateML/Family/PositiveFit.lean) | `valid_iff`, `exponential_correct`, `rayleigh_correct`, `rayleigh_no_overflow` | Exponential rate and Rayleigh scale on nonnegative samples. Rayleigh cannot overflow. |
| [CountFit](../lean/UnivariateML/Family/CountFit.lean) | `fit_correct`, `domain_flag` | Poisson, geometric and fixed-size binomial with signed integer validation, maximizing sets and rounded domain flags. |
| [LaplaceFit](../lean/UnivariateML/Family/LaplaceFit.lean) | `distance_exact`, `scale_eq`, `fit_correct` | Held location, exact absolute deviations and scale rounding including overflow. |
| [DiscreteLaplaceFit](../lean/UnivariateML/Family/DiscreteLaplaceFit.lean) | `exact_cmp`, `fit_correct` | Held integer location, unattained boundary or unique scale with quadratic cut comparison. |
| [NegBinomialFit](../lean/UnivariateML/Family/NegBinomialFit.lean) | `fit_correct`, `domain_flag` | Held binary64 size, including zero size and the closed probability endpoint at one. |

### How the normal fit supplies its comparisons

Take a nonconstant finite binary64 sample with $0<n<2^{64}$. Write
$x_i=2^{-1074}z_i$, $S=\sum z_i$ and $Q=\sum z_i^2$. For finite
candidate words with a clear sign bit on sd, check both neighboring cuts
$K2^{-1075}$ for each coefficient, respecting endpoint ownership.

| Free coordinate | Integer comparison at each cut |
|---|---|
| Mean | $2S$ against $nK$ |
| Standard deviation | $4(nQ-S^2)$ against $n^2K^2$ |

This uses the exact mean in the variance. A positive true sd can still
round to zero. Check the rounded domain separately. The [native design](../validation/rounding/native/exact64.md)
specifies the operands. The capacity theorem bounds them, and the search
theorem assumes exact signs. The [composition](../lean/UnivariateML/Family/NormalFit.lean)
proves those hypotheses. Its [contract](../lean/UnivariateML/Family/NormalOutcome.lean)
rules out overflow, requires invalidity for a rejected sample, and requires
both constant data and unbounded likelihood for an unbounded result.
Correspondence to compiled C++ is a separate obligation.

## Family evidence beyond the word theorem

The following are joint fits unless a hold is named. **SC** denotes
[real Schanuel](../research/transcendence/README.md), an explicit hypothesis.
The [midpoint arguments](../research/transcendence/rounding.md) below are
written results. Their role is to explain possible failures of refinement.
A successful rigorous interval inclusion stands on its own.

| Family and public coordinates | Statistical evidence | Midpoint evidence and remaining work |
|---|---|---|
| Weibull shape and scale | [Weibull.jointMLE](../lean/UnivariateML/Family/Weibull.lean) for positive nonconstant data | On algebraic inputs shape is irrational. Scale is transcendental under SC. The joint witness checker uses no SC. A universal scale midpoint exclusion and a terminating native algorithm remain separate questions. |
| Gumbel location and scale | [LocScaleInstances.gumbel_existsUnique_mle](../lean/UnivariateML/Family/LocScaleInstances.lean) for nonconstant data | Both coordinates are irrational for rational observations. The [joint replay](../validation/rounding/profiles.md#lean-gumbel-and-frechet-replay) checks both reconstructions with rational witnesses. |
| Fréchet shape and scale with fixed threshold, including inverse Weibull at zero | [Positive excesses and reciprocal transformation](../validation/rounding/profiles.md), [Weibull.Inverse.jointMLE](../lean/UnivariateML/Family/Weibull.lean) | Reciprocal excesses preserve algebraicity. The shape transfers unchanged and the reciprocal scale preserves transcendence under SC. Rounding a reciprocal of a rounded scale can fail. The checker encloses the public scale directly. |
| Logistic location and scale | [LocScaleInstances.logistic_existsUnique_mle](../lean/UnivariateML/Family/LocScaleInstances.lean) for nonconstant data | On rational data scale is transcendental. Location is rational exactly for reflection symmetry, where the exact center can tie. The [Lean rectangle](../validation/rounding/logistic.md#lean-rectangle-replay) handles those ties. The native Krawczyk implementation remains outside the proof. |
| Log-logistic shape and scale | [LogLogistic.jointMLE](../lean/UnivariateML/Family/LogLogistic.lean) for positive nonconstant data | [Equal opposite-pair products](../validation/rounding/llogistic.md) give scale equal to their square root, excluding scale ties on binary64 data. Asymmetric scale and general shape ties remain open here. Log inputs need not be rational. |
| Joint Poisson–inverse Gaussian | [Profile concavity](../../univariateML-cpp/include/cppunivariate/distributions/pig/README.md#shape-profile-certificate) and the sample mean reduction | [Python cut tests](../validation/rounding/count_fit.md) use rational means and quadratic-field shape signs. [PigCut.certified](../lean/UnivariateML/Family/PigJoint.lean) proves strict global optimality over positive means and shapes and both nearest-even roundings from executable acceptance. |
| Negative binomial size and probability | [NegBinomial.jointMLE_iff](../lean/UnivariateML/Family/NegBinomial.lean) for positive mean requires variance with divisor $n$ above the mean | [Joint count checks](../validation/rounding/count_fit.md) use rational sums and log bounds at public cuts. [NegBinomial.Cut.certified](../lean/UnivariateML/Family/NegBinomialCut.lean) proves uniqueness and both roundings from executable acceptance. Both coordinates are transcendental by the written Hermite–Lindemann argument. The separate Lean theorem [transcendental_shape](../lean/UnivariateML/Family/TranscendenceNegBinomial.lean) takes SC explicitly. Holding size gives a different, rational probability test. |
| Kumaraswamy shapes | [Kumaraswamy.existsUnique_joint](../lean/UnivariateML/Family/Kumaraswamy.lean) for nonconstant samples in $(0,1)$ | [Profile checks](../research/joint-profiles.md) enclose both coordinates. [Lean replay](../research/joint-profiles.md#lean-replay-for-both-shapes-and-each-hold) proves unique optimality and rounding for accepted joint and single-hold fits. The [native pilot](../validation/rounding/native/kumar64.md) covers finite words and overflow. [Lean overflow replay](../research/joint-profiles.md#lean-overflow-replay) covers all 31 recorded overflows. General midpoint exclusion remains open. |
| Joint Lomax shape and rate | [LomaxPeaks.enumerate](../lean/UnivariateML/Family/LomaxEnumeration.lean) reduces positive samples to finitely many comparisons | [Peak comparison](../research/lomax-rounding.md) uses strict enclosures. For algebraic data, excluding ties between distinct stationary rates uses a two-exponent form of SC. Excluding a finite versus exponential tie is unconditional. Neither result excludes coefficient midpoints. |

### Positive counts and reciprocal data

[Yule–Simon](../validation/rounding/native/yule64.md) checks exact score signs.
[Zeta](../validation/rounding/native/zeta64.md) checks both infinite tails for
exponent brackets starting at or above three. The native Euler–Maclaurin
calculation uses separate bounds. [Inverse Pareto](../validation/rounding/native/invpareto64.md)
transfers both held fits using exact reciprocals and a constant Jacobian.
[Pareto II](../validation/rounding/native/pareto264.md) uses exact differences
and reciprocal scale cuts for positive excesses. Its native endpoint
classifications are outside the Lean checker. [CMP](../validation/rounding/native/cmp64.md#lean-replay)
uses rational sums and geometric tail bounds for positive integer dispersion.
[CMB](../validation/rounding/native/cmb64.md#lean-replay) uses finite sums for
signed integer dispersion. Its true endpoint check allows real dispersion.
These proofs concern the real maximum and the submitted word. They leave
the native search and noninteger interior comparisons outside the checker.

[Arb](../validation/rounding/native/arb64.md) supplies numerical verification
for the joint discrete, fixed-threshold Pareto III and paralogistic pilots.
Their numerical checks have no Lean replay. Joint paralogistic fits require a
proven spread bound. With scale held, the pilot covers all candidate peaks
and compares their likelihood heights.

[UrnCheck](../lean/UnivariateML/Family/UrnCheck.lean) proves that
`Accept.correct` identifies exactly the allowed maximizers of the real
likelihood in both fixed-population grids.
[UrnPopulationCheck](../lean/UnivariateML/Family/UrnPopulationCheck.lean)
checks the three unknown-population fits using adjacent ratios and exact
comparisons across stopping counts. It also checks all-zero population
rays and nonattainment. For [beta count fits](../validation/rounding/native/betacount64.md),
[BBinomTrials](../lean/UnivariateML/Family/BBinomTrials.lean) checks the
complete list of optimal integer sizes and signed 64-bit overflow.
The six real fits have no Lean replay. The joint beta-binomial argument uses a written
uniqueness theorem in addition to the numerical root enclosure.

The [folded normal](../validation/rounding/native/foldnorm64.md) uses
existing Lean global results for each hold. Its numerical cuts lack Lean replay.

[SkewGammaCheck](../validation/rounding/native/skew_gamma.md) verifies
standalone binary64 moments for SGED and SSTD and the skew-t slant
normalizer. These checks add no fitted configurations to the inventory.

[GED](../validation/rounding/native/ged64.md) checks location above shape
one by strict convexity, shape one by median ranks and exact squared
scale comparisons, and shape two by the normal likelihood identity.
Below one it compares [knot losses](../lean/UnivariateML/Family/GEDKnotCheck.lean)
and proves ties by reflection. At shape ½ the [scale proof](../lean/UnivariateML/Family/GEDHalfCheck.lean)
uses exact root bounds and the gamma recurrence.
At other positive shapes the [scale checker](../lean/UnivariateML/Family/GEDScaleCheck.lean)
bounds a shifted log gamma ratio and the loss across the entire location
bracket. [Joint replay](../lean/UnivariateML/Family/GEDJointCheck.lean)
checks the maximizing set and a shared finite positive scale with strict cuts.

[TriangularCheck](../lean/UnivariateML/Family/TriangularCheck.lean)
checks all [three triangular fits](../validation/rounding/native/triang64.md).
For a free mode it proves exact membership in the real maximizing set.
For a free endpoint it proves global uniqueness and signed rounding or
overflow. A separate check proves unbounded likelihood at width collapse.

[ExtremeValueCheck](../lean/UnivariateML/Family/ExtremeValueCheck.lean)
proves global uniqueness and checks signed binary64 words for three GEV
and two GPD fits at shape −1.
[GPDCheck](../lean/UnivariateML/Family/GPDCheck.lean) covers all other
held GPD shapes, using exact score comparisons for finite fits and separate
checks for unboundedness and finite nonattainment. For the all-free
[GEV two-point fit](../validation/rounding/native/extremevalue64.md),
`TwoLevel.correct` checks all three words using the [weighted pair bound](../research/gev-two-level.md)
over shapes from −1 to 1. `Majority.correct` proves unboundedness at shape
1 for a strict majority at the minimum. GEV location at other held shapes
still lacks numerical replay.

[Generalized gamma](../validation/rounding/native/gengamma64.md)
uses one scale bracket at fixed shape. Lean replays the lognormal
specialization for all three calls. At nonzero shape it checks location
at held scale using the exponential tangent inequality and signed cuts.
The [scale checker](../lean/UnivariateML/Family/GenGammaScaleCheck.lean)
uses a monotone inverse-scale score. The [joint checker](../lean/UnivariateML/Family/GenGammaJointCheck.lean)
uses a profile score and verifies location over the entire scale bracket. [Both Weibull extensions](../validation/rounding/native/weibullextra64.md)
use strict concavity and Krawczyk inclusion for a joint fit at held
exponent. [Skellam](../validation/rounding/native/skellam64.md) uses
existing Lean results for the held fits. [ArbReplay](../lean/UnivariateML/Generic/ArbReplay.lean)
checks exponential, logarithm and power enclosures and nonnegative binary64 results
by strict score signs. [ShiftedGompertzCheck](../lean/UnivariateML/Family/ShiftedGompertzCheck.lean)
uses it for both holds, including overflow. Lean also checks the half-zero
joint fit and the unbounded cases. The other 11
configurations in this group lack Lean numerical replay.

The [two-piece normal and GED](../validation/rounding/native/skewged64.md)
and [standardized skew Student](../validation/rounding/native/sstd64.md)
check public moments, including interval and isolated ties respectively.
[Azzalini skew normal](../validation/rounding/native/sn64.md) uses normal
tail bounds. [SGEDLaplaceCheck](../lean/UnivariateML/Family/SGEDLaplaceCheck.lean)
checks the full public mean interval at shape one for held SD and joint
fits, including the common fitted SD.
[SGEDPowerCheck](../lean/UnivariateML/Family/SGEDPowerCheck.lean) uses
three loss probes and shifted gamma ratios for both calls above one,
including the standardized skew normal. The other 10 configurations in
this group lack numerical Lean replay.
For [Azzalini skew-t](../validation/rounding/native/st64.md),
[StudentSkewCheck](../lean/UnivariateML/Family/StudentSkewCheck.lean)
checks scale at zero slant and paired joint fits, including collapse,
nonattainment and overflow. It also checks paired, one-sided and all-zero
slant-only cases. General mixed-sign slant fits without pairing still
depend on the Arb interval cover.

[Bhattacharjee](../validation/rounding/native/bhatt64.md),
[EMG](../validation/rounding/native/emg64.md),
[NIG](../validation/rounding/native/nig64.md) and
[slash](../validation/rounding/native/slash64.md) share the
[Arb midpoint search](../validation/rounding/native/arbsearch64.hpp)
for scalar scores. Family-specific arguments establish the required signs.
These 14 calls have no numerical Lean replay.

[TukeyCheck](../lean/UnivariateML/Family/TukeyCheck.lean) replays
finite words for the [Tukey lambda pilot](../validation/rounding/native/tlambda64.md)
at held shapes 1 and 2, at shape ½ (joint fits require reflection symmetry),
and with free shape when a unit-shape uniform covers the data at the held scale.
[TukeyHalf](../lean/UnivariateML/Family/TukeyHalf.lean) derives the half-shape
density from the quantile graph and proves strict score monotonicity.
With location held and all distances equal and positive, `Radius.correct`
checks the scale and shape words against the unique global optimum.
For two distinct values with equal counts, `Balanced.correct` checks the
all-free maximizer and its three words using the [pair bound](../research/tukey-pair.md).

### Held fits and exact controls

* [Ten single-free profile fits](../validation/rounding/held.md) share an
  [executable checker](../validation/rounding/held.md#lean-held-replay).
  The [Weibull and Fréchet](../lean/UnivariateML/Family/WeibullHeldUnique.lean),
  [Gumbel](../lean/UnivariateML/Family/GumbelHeldUnique.lean) and
  [logistic and log-logistic](../lean/UnivariateML/Family/LogisticHeldUnique.lean)
  proofs establish global uniqueness separately from cut membership. The joint
  midpoint arguments above do not automatically transfer when a parameter
  is fixed.
* [Exact formulas](../validation/rounding/exact.md) cover held normal,
  translated half-normal, exponential, Rayleigh, Poisson, geometric and
  fixed-size binomial and negative binomial, among others. [Fixed-location
  Laplace](../validation/rounding/conditional.md) uses an absolute-deviation
  sum. Discrete Laplace uses a quadratic sign test. Exact comparisons
  can decide equality directly. See the [three held fits and replay](../validation/rounding/native/exact64.md#final-three-configurations).
* The [native arithmetic assumptions](../validation/rounding/native/certification64.md)
  and family error budgets matter for every floating-point certificate.
  A successful replay tests the chosen inputs. It cannot establish the
  bounds for all inputs or guarantee termination of arbitrary refinement.

When adding a result, record the free coordinates, support, holds, exact
statement and remaining hypotheses. Add new rounding declarations to the
audit and update the evidence count after replay.
