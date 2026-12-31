# Transcendence and exact likelihood ties

The [GitHub milestone](https://github.com/JonasMoss/univariateML/milestone/1) tracks work.
This table records the evidence for each mathematical statement. A written proof is an
argument in a linked report. A Lean result requires a declaration for that precise claim.
“Pending” includes cases where only the analytic profile or a real crossing has been formalized.

**SC** means real Schanuel. For a finite family of real numbers linearly independent over
$\mathbb Q$, the field they generate together with their exponentials has transcendence
degree at least the size of the family over $\mathbb Q$. It
is the real case of Schanuel's conjecture, which has been proved
([OpenAI, December 2026](https://github.com/openai/math/tree/main/preprints/Schanuels-conjecture-December-11-2026)).
SC in the tables below names a result that uses this theorem, not an open
assumption. The proof is not copied into this repository, so each dependent
Lean theorem takes the real statement as an explicit hypothesis.

## FKML support and critical ties

[UnivariateML.FKML](../../lean/UnivariateML/Family/FKML.lean) proves the
rational support comparisons for held and free location, the fixed-scale
uniform interval and the unique narrowest uniform on a nonconstant sample
given its extreme levels. On occupied negative-shape sides, `collapse_signs`
proves the sign reduction. On the fitted square, `subhalf`, `critical_half`
and `two_candidates` justify pruning by multiplicity. These arithmetic
results require no SC. Given exact inputs on a common positive grid and
the stated size bounds, `scale_comparison` and `capacity` justify the signs
and 67-word capacity in [holds.hpp](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/holds.hpp). Decoder correctness,
machine arithmetic and the [likelihood implications](../fkml/subsets.md)
remain outside this arithmetic proof. The separate [analytic Lean results](../fkml/subsets.md#lean-coverage-of-existence)
establish boundedness exactly for samples without a strict majority in the
all-free model. The [half-tie proof](../fkml/subsets.md#exact-half-ties)
settles the all-free attainment criterion including equality at the ceiling.
The [held-coordinate modules](../fkml/subsets.md#held-coordinates-in-lean)
prove the real support and collapse criteria across all 15 subsets.
They do not certify floating-point comparisons at the critical height.

## Coefficient rounding

[Midpoint evidence by coordinate](rounding.md) records the written arguments for
logistic, Gumbel, Weibull, negative binomial and held Lomax.
For held Lomax shape, the unconditional
[Lean proof](../../lean/UnivariateML/Family/LomaxMidpoint.lean) excludes
rate ties above normal words for sample sizes up to $2^{53}$. The [held-shape classification](asymmetric-rounding.md)
covers the five asymmetric families and ordinary log-logistic. Both
the Weibull scale exclusion and the general necessity of multiplicative
symmetry for algebraic scale use SC.
[AsymmetricRank](../../lean/UnivariateML/Family/AsymmetricRank.lean)
uses `RealSchanuel` explicitly to derive equal shapes and a location identity
for every power from the two scores and algebraic scale. [AsymmetricCounts](../../lean/UnivariateML/Family/AsymmetricCounts.lean)
proves matching counts from the identity unconditionally and combines
the two directions in `algebraic_scale_iff` under SC.
The inequalities for a particular rounding certificate are
separate from these termination questions.

The [portable replay](../../validation/rounding/certificates/README.md)
uses no SC. The unsigned word identities and capacity bounds hold under
their stated arithmetic hypotheses. [Signed decoding](../../lean/UnivariateML/Family/PortableExact.lean)
is unconditional for words below 2⁶⁴. For all five joint profiles, acceptance
of the typed witness implies global optimality and correct rounding of both
coordinates. This gives no guarantee that the producer can find such a
witness on every sample.
[Centered exponentials](../../validation/rounding/certificates/improvements.md)
preserve the score and scale comparisons by cancellation of a positive
factor. The proof requires no new midpoint exclusion assumption.

The [normal rounding proof](../../validation/rounding/native/exact64.md#lean-coverage)
requires no transcendence assumption. Lean verifies the accumulator bounds
and the ties-to-even comparison for consecutive grid points. Given decoded
grid coordinates and successful integer tests with supplied endpoint flags,
`Normal.joint_cells` locates both coordinates of the unique joint MLE.
Exact ties are allowed. [Binary64](../../lean/UnivariateML/Generic/Binary64.lean)
proves the word and cell identities unconditionally and derives nearest-even
selection from cell membership. For nonconstant finite binary64 data,
`Normal.joint_binary64` derives both rounded coefficients from successful
integer tests on finite candidate words. No external cell data are needed.

The [search model](../../lean/UnivariateML/Generic/Binary64Search.lean)
uses at most 63 comparisons unconditionally. Correct overflow decisions
require exact comparisons, and finite rounding also requires the correct
sign. The [normal capacity proof](../../lean/UnivariateML/Family/NormalCapacity.lean)
uses only finite input and probe bounds and a sample size below 2⁶⁴.
The [word arithmetic proofs](../../correct-rounding/proof-status.md)
assume valid digits and the stated size and order conditions. None of
these results uses SC.

[Normal.WordFit.fit_correct](../../lean/UnivariateML/Family/NormalFit.lean)
is unconditional for the executable model. It supplies the comparison
hypotheses from the input words, including exact midpoint equalities.
Its [outcome contract](../../lean/UnivariateML/Family/NormalOutcome.lean)
classifies invalid, constant and nonconstant samples. No separation
assumption, proposed coefficients or externally supplied signs are needed.

[ScalarFit](../../lean/UnivariateML/Generic/ScalarFit.lean) proves
nonnegative ratio and square-root searches under exact scaling identities.
The [ten additional fit contracts](../../validation/rounding/native/exact64.md#ten-additional-configurations)
derive these identities or select an exact observed endpoint or signed
mean. They require no conjecture or external certificate. Their arithmetic
model uses mathematical integers, with fixed-width operations for the
signed mean comparator. Exact equalities are decided by parity.

The [final three held fits](../../validation/rounding/native/exact64.md#final-three-configurations)
also require no transcendence hypothesis. A binary64 location gives a
rational Laplace mean absolute deviation. A positive binary64 size gives
a rational negative binomial probability. The discrete Laplace scale
can be irrational, but its defining polynomial is strictly decreasing
on the positive axis, so evaluation at a rational cut settles even equality.

[Logarithm reduction](../../validation/rounding/certificates/rescaling.md)
also uses unconditional inequalities. For any integer e and positive
rational x, the checker can enclose log x by checking log 2 and
the logarithm of the exact rational $x/2^e$. The
[Lean proof](../../lean/UnivariateML/Generic/RationalExp.lean) checks
the offset in both directions, including negative e. This extends
the range of the comparison without a lower bound on the distance
to a rounding cut.

The [joint Weibull checker](../../validation/rounding/profiles.md#lean-weibull-replay)
uses no Schanuel hypothesis. Strict rational enclosures suffice on each
accepted input. The proof combines two score signs with Jensen’s inequality
for the conditional power mean. A general exclusion of scale midpoints
would address a different question about eventual separation from the cuts.

The [Gumbel and fixed-threshold Fréchet checkers](../../validation/rounding/profiles.md#lean-gumbel-and-frechet-replay)
inherit this unconditional implication. Gumbel uses the negated observations
as its Weibull log sample. Fréchet uses rational reciprocals
of exact excesses. Each checker maps the public cuts back to the
Weibull bracket before rounding.

The [logistic and log-logistic rectangle checkers](../../validation/rounding/logistic.md#lean-rectangle-replay)
also use no transcendence assumptions. A verified involution with constant
pair sums gives an exact logistic center, including midpoint ties. Constant
pair products give exact symmetry after taking logs. The scale check uses
strict bounds on the logs of the public cuts. For asymmetric log-logistic
samples the [rank argument](asymmetric-rounding.md) gives eventual
scale separation under SC. [Lean](../../lean/UnivariateML/Family/AsymmetricSymmetry.lean)
proves equal-shape ties directly from paired products for arbitrary sample sizes.

The [ten held profile fits](../../validation/rounding/held.md#lean-held-replay)
require no transcendence hypothesis on acceptance. The strict signs
prove separation at the two public cuts for that input. At held logistic
spread, an exact involution can instead certify the center even at a
midpoint. The [portable replay](../../validation/rounding/certificates/README.md)
uses reversal as this involution and checks the word directly in Lean.
General separation for other holds remains a separate question.

## Pointwise uniqueness and exact decisions

Nine base regimes have written uniqueness theorems under SC on specified
arithmetic inputs. Seven also have [unconditional multiplicity bounds
and an ordered classification](../evaluations/2026-12-16-pareto-peaks.md)
on arbitrary real samples, where several optima can occur.
For scores built from a gamma ratio $\Gamma(x+a)/\Gamma(x)$ with $a$ held, the
[root count note](../evaluations/2026-12-25-gamma-ratios.md) bounds the number of
candidates without any arithmetic hypothesis. Deciding exact ties stays open.
The [six Lomax regimes](../evaluations/2026-12-13-lomax-transfers.md) give
uniqueness **if attained** on positive algebraic data or excesses with
rational held powers. The other three give **existence and uniqueness**.

- [GPD](../evaluations/2026-12-13-gpd-uniqueness.md) with threshold held,
  shape at least $-1$ and strictly positive excesses with algebraic ratios.
- [Folded normal and shifted Gompertz](../evaluations/2026-12-13-interior-comparisons.md)
  with both coefficients free on nonconstant nonnegative algebraic data,
  also after common rescaling. On rational data SC through rank three suffices.

These strengthened statements have written proofs and no Lean proofs. The rows below for the
GPD, folded normal and shifted Gompertz faces cover only part of each result.

The [decision audit](exp-atlas.md) checks all 110 one-sided regimes.
It finds 27 reductions to the real exponential field, one to real closed
fields and six separate integer procedures. The all-free beta-binomial
procedure uses SC for the fitted NB comparison. The other five are unconditional. For some of these families
[scalar root isolation](../evaluations/2026-12-13-pointwise-decisions.md)
gives a direct way to compute the winning fit. In particular Lomax
attainment on positive algebraic data is decidable without SC.

## Evidence by comparison

| Claim and scope | Written evidence | Assumptions | Lean evidence or task |
|---|---|---|---|
| Positive-total count data, fitted Poisson ordinary likelihood is transcendental | [NB and Poisson faces](../evaluations/2026-11-25-bbinomfree-math-report.md#L134) | Unconditional | [D8ExpInteger.fitted_poisson_height_transcendental](../../lean/UnivariateML/Generic/D8ExpInteger.lean#L150) |
| Beta-binomial, each feasible finite size has algebraic optimized ordinary likelihood | [Compactification](../evaluations/2026-11-25-bbinomfree-math-report.md#L126) | Unconditional | [AlgebraicBBinomHeights.held_size_height_isAlgebraic](../../lean/UnivariateML/Family/AlgebraicBBinomHeights.lean#L58) ([#75](https://github.com/JonasMoss/univariateML/issues/75)) |
| Positive mean, positive finite stationary NB shape has transcendental ordinary likelihood | [NB height](../evaluations/2026-11-25-bbinomfree-math-report.md#L134) | SC | [NegBinomial.transcendental_exp_profile and transcendental_exp_sSup](../../lean/UnivariateML/Family/TranscendenceNegBinomial.lean#L102) ([#67](https://github.com/JonasMoss/univariateML/issues/67)) |
| GPD, rational observations strictly above a held rational threshold, exponential profile cannot tie the attained uniform | [Zero profile coordinate](../evaluations/2026-11-25-ties-math-report.md#L90) | Unconditional | None. The written proof stands ([#68](https://github.com/JonasMoss/univariateML/issues/68)) |
| Same GPD mask, no other interior stationary point ties the uniform | [Stationary profile](../evaluations/2026-11-25-ties-math-report.md#L88) | SC | None. The written proof stands ([#68](https://github.com/JonasMoss/univariateML/issues/68)) |
| Folded normal, both free, no positive-location stationary tie with the optimized half-normal on nonconstant nonnegative rational data | [Profile equality](../evaluations/2026-11-25-foldnorm-math-report.md#L51) | SC | None. The written proof stands ([#69](https://github.com/JonasMoss/univariateML/issues/69)) |
| Beta prime, held integer $p\ge2$, no finite stationary tie with gamma on positive algebraic data | [Integer shape](../evaluations/2026-11-25-betapr-math-report.md#L302) | SC | None. The written proof stands ([#70](https://github.com/JonasMoss/univariateML/issues/70)) |
| Lomax, no stationary tie with the optimized exponential on positive algebraic data | [Face comparison](../evaluations/2026-11-25-ties-math-report.md#L49) | Unconditional | None. The written proof stands |
| Lomax, distinct stationary rates on positive algebraic data have unequal heights | [Written proof](../evaluations/2026-12-13-lomax-transcendence.md) ([#61](https://github.com/JonasMoss/univariateML/issues/61)) | SC | None. The written proof stands ([#71](https://github.com/JonasMoss/univariateML/issues/71)) |
| Same Lomax scope, the ratio of the two log averages is irrational even without a tie assumption | [Stationarity alone](../evaluations/2026-12-13-lomax-transcendence.md#an-independent-strengthening) | Unconditional | None. The written proof stands ([#71](https://github.com/JonasMoss/univariateML/issues/71)) |
| Same Lomax scope, any two such rates are algebraically independent and their ordinary likelihood ratio is transcendental | [Corollary](../evaluations/2026-12-13-lomax-transcendence.md#an-independent-strengthening) | SC | None. The written proof stands ([#71](https://github.com/JonasMoss/univariateML/issues/71)) |
| Double Pareto, with algebraic sample ratios and one positive algebraic rate held, distinct observed knots have transcendental profiled likelihood ratio, including the one-sided face | [Polynomial proof](../evaluations/2026-12-13-dblpareto-transcendence.md) ([#62](https://github.com/JonasMoss/univariateML/issues/62)) | SC, at most four exponents | None. The written proof stands ([#72](https://github.com/JonasMoss/univariateML/issues/72)) |
| Shifted Gompertz, a positive-shape stationary point has transcendental likelihood ratio to the optimized exponential on nonnegative rational data of positive total, including common positive rescalings | [Field derivation proof](../evaluations/2026-12-13-sgomp-transcendence.md) ([#63](https://github.com/JonasMoss/univariateML/issues/63)) | SC, two exponents | None. The written proof stands ([#73](https://github.com/JonasMoss/univariateML/issues/73)) |
| Tukey lambda, free-scale U branch, no stationary tie at junction $J$ for algebraic normalized distances with contacts, one distinct interior distance and **no centers** | [Rank argument](../evaluations/2026-11-25-tlambda2-math-report.md#L106) | SC | None. The written proof stands ([#74](https://github.com/JonasMoss/univariateML/issues/74)) |
| Tukey lambda, general algebraic U-branch data, effective decisions for multiple roots, equal critical heights and junction equality | [First-order reduction](../evaluations/2026-11-25-tlambda2-math-report.md#L96) | Macintyre–Wilkie under SC | Deferred. Classical decidability alone does not give an algorithm. |

No row changes a fitter rule. Excluding equality gives no quantitative likelihood gap.
The [beta-binomial comparison proof](../evaluations/2026-12-13-bbinom-heights.md)
gives [all_free_criterion](../../lean/UnivariateML/Family/BBinomStrict.lean#L104)
unconditionally. The strict Poisson comparison needs no SC. For the fitted NB
the weak comparison is unconditional and the [strict upgrade](../../lean/UnivariateML/Family/BBinomStrict.lean#L91)
requires SC. The [new size-tail argument](../evaluations/2026-12-13-bbinom-tails.md)
gives the missing finite cutoff at exact equidispersion in writing.

## Shared Lean results

- [algebraic_of_derivations_zero](../../lean/UnivariateML/Generic/AlgebraicDerivations.lean)
  detects algebraic reals unconditionally using field derivations. Its
  [beta-binomial application](../../lean/UnivariateML/Family/BBinomCritical.lean)
  uses the directional derivative of the log likelihood at a maximum.

- [RealSchanuel](../../lean/UnivariateML/Generic/Schanuel.lean)
  ([#65](https://github.com/JonasMoss/univariateML/issues/65)) is a proposition.
  The upper bounds `trdeg_adjoin_le` and `trdeg_le_of_isAlgebraic` are unconditional.
  Given `hSC : RealSchanuel`, `transcendental_exp` covers nonzero algebraic exponents
  and `exists_rat_mul_of_isAlgebraic_pair` gives rational proportionality when two
  exponents and their exponentials are algebraic over a field generated by one real
  number and the second exponent is nonzero. The general tools are `finrank_span_le`,
  `algebraicIndependent_logs` and `mem_span_logs`.
- [AlgebraicSamples](../../lean/UnivariateML/Generic/AlgebraicSamples.lean)
  ([#66](https://github.com/JonasMoss/univariateML/issues/66)) is unconditional.
  `exists_grid` writes nonnegative rational samples as natural multiples of a
  positive rational step, including zeros. `RationalOn` tracks nonvanishing
  denominators on a specified domain. For two such functions that differ
  somewhere on the domain, `clear_denominators` produces a nonzero polynomial
  and `algebraic_of_eq` makes every point of equality there algebraic.

## Next steps

- Use the [remaining rank obstructions](../evaluations/2026-12-13-lomax-transfers.md#where-the-rank-argument-stops)
  from [#64](https://github.com/JonasMoss/univariateML/issues/64) to guide further work.
- No further Lean work on exact ties is planned. The written proofs stand
  ([decision of 2026-12-25](../../roadmap/decisions.md#2026-12-25)).
