# What Lean proves for the seven families in #167

[Tracking issue](https://github.com/JonasMoss/univariateML/issues/167) ·
[Implementation review](../evaluations/2026-12-30-seven-families.md) ·
[Free parameter subsets](../existence-atlas/supplement.csv) ·
[Lean audit](../../lean/SevenFamiliesAudit.lean)

The results below concern the mathematical likelihood for nonempty samples on
the model support. A hold fixes a parameter throughout maximization. At fixed
truth that parameter must have the specified value. The three questions are
whether a maximum exists on this sample, whether the estimate converges to
the truth, and what law describes the scaled error.

`Consistent` means convergence in probability. `Efficient` includes positive
definite information and the centered root-n Gaussian limit with inverse
information covariance. Results using `MaximizesInProbability` apply to
measurable sequences whose probability of failing to maximize goes to zero.
This premise requires separate evidence for a numerical search. A local optimum
or an uncertified optimizer return alone does not establish it.

The 65 nonempty sets of free parameters comprise three each for
power-bend and Poisson–lognormal, seven each for Sichel and finite
Zipf–Mandelbrot, and fifteen each for Pearson IV, g-and-k and Tukey
g-and-h. A fully held likelihood evaluates at a single parameter vector.
For unidentified coordinates the guide describes which quantities are
estimable. For an unbounded likelihood or persistent nonattainment
there is no sequence of global fits to which the usual MLE law applies.

## Power-bend

* [Finite fits](../../lean/UnivariateML/Family/Powbend.lean).
  Lean index zero is rank one. The joint fit is unique and attained exactly
  when the largest and smallest ranks differ by at least two. Constant and
  adjacent samples have no finite joint maximum. With either exponent or
  cutoff held, the remaining coordinate has a unique fit exactly when a rank
  exceeds one. The normalizer includes the zero-cutoff face for exponent
  greater than one.
* [Consistency](../../lean/Asymptotics/Families/PowbendConsistency.lean).
  Every sequence eventually matching or beating the true likelihood converges
  almost surely on a common event, including infinite-mean truths. There is a
  measurable selector on closed convex restrictions containing the truth.
  The probability statement allows any restriction containing the truth.
* [Regular limits](../../lean/Asymptotics/Families/Powbend.lean).
  A positive true cutoff gives the efficient joint and single-coordinate laws,
  including competition from the zero-cutoff face. A cutoff held at zero
  gives the regular zeta exponent law.
* [Fitted zero cutoff](../../lean/Asymptotics/Families/PowbendCutoff.lean).
  For held exponent above three, let I be the rank variance at zero cutoff.
  The limiting law of the exact cutoff times √n is max(0, −Z)/I with
  Z Gaussian of mean zero and variance I. The probability of fitting zero
  tends to one half. A finite maximizing pair on the zero face requires
  exponent above two. For true exponent strictly between one and two the
  joint cutoff is eventually positive almost surely.
* [Joint limit above three](../../lean/Asymptotics/Families/PowbendJoint.lean).
  At true cutoff zero and exponent s > 3, the two fitted coordinates have a
  projected Gaussian law at √n scale, with exact zero selection tending
  to probability one half. The proof includes the joint limit with the
  contact indicator.
* [Infinite rank variance](../../lean/Asymptotics/Families/PowbendSingular.lean).
  For 1 < s ≤ 3, the root-n cutoff error vanishes in probability, whether
  s is fitted or fixed. The joint exponent has the same first-order
  Gaussian law as if the cutoff were held at zero. The fitted cutoff is
  tight after multiplication by [n^(1/(s−1))](../../lean/Asymptotics/Families/PowbendRates.lean)
  for s < 3 or [√(n log n)](../../lean/Asymptotics/Families/PowbendCritical.lean)
  at three. See also the [joint rate argument](../../lean/Asymptotics/Families/PowbendJointScale.lean).
  The [joint probability of zero](../../lean/Asymptotics/Families/PowbendContact.lean)
  vanishes through s = 2. The [finite contact test](../../lean/Asymptotics/Families/PowbendFaceTest.lean)
  uses the zeta fit and rank mean. The following two results
  give the faster-scale limits.
* [At s = 3](../../lean/Asymptotics/Families/PowbendThreeLaws.lean) the
  cutoff times √(n log n) converges in law to max(0, Z), with Z centered
  Gaussian of variance twice the zero-cutoff normalizer at three.
  The probability of estimating exactly zero and the probability that a
  maximizer exists on the face both tend to one half, for fitted and
  held exponents. The [joint two-rate law](../../lean/Asymptotics/Families/PowbendJointThree.lean)
  gives independence of the clipped normal cutoff and the Gaussian
  exponent error. Even when restricting the root-n exponent error to
  any continuity set, exact contact accounts for half its limiting mass.
* [For 1 < s < 3](../../lean/Asymptotics/Families/PowbendStableLaws.lean)
  the cutoff times n^(1/(s−1)) converges to the same law whether the
  exponent is held or fitted. The [joint limit](../../lean/Asymptotics/Families/PowbendStableRates.lean)
  makes the root-n Gaussian exponent error independent of this cutoff.
  Write Z = Z(s,0) and set c(x) = x above exponent two, c(x) = x exp(−x)
  otherwise. The [atomless rank law](../../lean/Asymptotics/Families/PowbendStableAtomless.lean)
  Q has [characteristic function](../../lean/Asymptotics/Families/PowbendStableKernel.lean)

  $$
  \exp\left\{Z^{-1}\int_0^\infty
  (e^{itx}-1-itc(x))\,x^{-s}\,dx\right\}.
  $$

  For u > 0 the limiting cutoff CDF is Q([−D(u), ∞)), where

  $$
  D(u) = Z^{-1}\int_0^\infty (c(x)-xe^{-ux})\,x^{-s}\,dx.
  $$

  The limiting probability of **fitting exactly zero** is zero through
  exponent two and Q([0, ∞)) for 2 < s < 3. This also holds for the
  event that a joint maximum exists on the zero face. The proof uses
  [rank and log-rank independence in the limit](../../lean/Asymptotics/Families/PowbendStablePair.lean)
  and [uniform control of the fitted exponent](../../lean/Asymptotics/Families/PowbendStableUniform.lean).
  Lean verifies [affine stability of Q](../../lean/Asymptotics/Families/PowbendStableDilation.lean)
  with index s−1. The [cutoff law is nondegenerate](../../lean/Asymptotics/Families/PowbendStableSpread.lean)
  throughout this range. Its mass at zero equals the limiting contact
  probability, strictly between zero and one for 2 < s < 3.

## Poisson–lognormal

* A [positive count](../../lean/UnivariateML/Family/Poilog.lean) gives
  attainment on nonempty closed restrictions. The
  [location fit](../../lean/UnivariateML/Family/PoilogFixed.lean)
  is unique with log standard deviation held. With both coordinates free,
  data on one or two adjacent counts and a positive mean give the unique
  Poisson fit at that mean.
  With free log location, all-zero data have no finite maximum. The
  [held-location comparison](../../lean/UnivariateML/Family/PoilogZero.lean)
  puts the all-zero maximum at zero log standard deviation exactly for
  μ ≤ log(log 2). Above that threshold the unattained supremum has
  per-observation probability one half.
* [Consistency and eventual attainment](../../lean/Asymptotics/Families/Poilog.lean)
  include the Poisson boundary. Attainment holds eventually almost surely
  for closed nonempty restrictions. Consistency allows any admissible
  restriction containing the truth.
* [Held zero log standard deviation](../../lean/Asymptotics/Families/PoilogBoundary.lean)
  gives the efficient Poisson log-intensity law. For positive scale,
  [regularity](../../lean/Asymptotics/Families/PoilogRegular.lean) and
  [measurable selection](../../lean/Asymptotics/Families/CountSelection.lean)
  give efficiency with either or both coordinates free, allowing competition
  from the Poisson boundary when scale is fitted.
* **Fitting a scale whose true value is zero.** Write λ = exp μ for the
  Poisson intensity. With [μ held](../../lean/Asymptotics/Families/PoilogFixedFace.lean),
  the fitted standard deviation times n^(1/4) converges in distribution to
  √(2W), where W = max(0, Z)/(λ + 2λ²) and Z is centered normal with
  variance λ + 2λ². With [both free](../../lean/Asymptotics/Families/PoilogJointLimit.lean),
  the joint limit of the root-n log-location error and the fourth-root
  scale is (z₀ − W, √(2W)), with W = max(0, 2z₁)/(2λ²). The centered
  Gaussian vector z has diagonal covariance (1/λ, λ²/2).
  In both cases the probability
  of [selecting exactly zero](../../lean/Asymptotics/Families/PoilogJointFace.lean)
  tends to one half.

## Sichel

* [All-zero data](../../lean/UnivariateML/Family/Sichel.lean) have no finite
  fit when at least one parameter is free. For data on one or two neighboring
  integers with positive mean, the
  [Poisson supremum](../../lean/UnivariateML/Family/SichelLimit.lean) is
  unattained with at least two free parameters. The proof constructs
  concentrating mixing laws, including each possible single hold.
  With [only the index free](../../lean/UnivariateML/Family/SichelIndex.lean),
  a positive count gives attainment.
* [All holds with a positive count](../../lean/UnivariateML/Family/SichelExistence.lean).
  A maximum exists exactly when a finite admissible point matches or
  beats all accessible boundary log likelihoods. Include the gamma
  face (χ = 0, λ > 0) and inverse-gamma face (ψ = 0, λ < 0) if compatible
  with the holds. Also include every Poisson rate if at least two
  coordinates are free. On the [coordinate axes](../../lean/UnivariateML/Family/SichelAxes.lean),
  attainment is automatic with χ alone free and λ ≤ 0, or ψ alone free
  and λ ≥ 0. For the other sign only the corresponding face competes.
  This is a variational test. It does not resolve numerical equality.
* [Five count probabilities](../../lean/UnivariateML/Family/SichelRecovery.lean)
  give global separation. [Consistency](../../lean/Asymptotics/Families/Sichel.lean)
  holds for maximizers on admissible restrictions containing the truth.
  [Attainment](../../lean/Asymptotics/Families/SichelAttainment.lean)
  has probability tending to one on closed constraints intersected with the
  open model domain. This includes every coordinate hold.
* [Poisson–inverse Gaussian slice](../../lean/Asymptotics/Families/SichelPIG.lean).
  For fixed λ = −1/2, the mean is √(χ/ψ) and shape χ. The law and likelihood
  identities transfer efficiency to the two free coordinates, reported in
  (ψ, χ) order. The mean–shape chart includes the held-χ case. Holding ψ
  imposes a curved restriction in that chart.
* [Joint and coordinate laws](../../lean/Asymptotics/Families/SichelRegular.lean)
  use the original Sichel coordinates. All finite λ and positive χ and ψ
  are covered, including the held-ψ case. The
  [selection theorem](../../lean/Asymptotics/Families/CountSelection.lean)
  gives measurable estimators, consistency and efficiency for all seven
  nonempty choices of free parameters.

## Pearson type IV

* [Normalization and collapse](../../lean/UnivariateML/Family/PearsonIV.lean)
  use the kernel exp(−ν arctan z) times (1 + z²) to the power −m.
  The kernel is integrable throughout m > 1/2. The location-only fit
  always attains its maximum. If k observations equal the center and
  2m(n − k) < n, the likelihood is unbounded as scale collapses. For
  free location and scale and m ≥ 1, a strict majority tie suffices
  because m = 1 is allowed.
* [Location and scale held](../../lean/Asymptotics/Families/PearsonIV.lean).
  The full two-shape exponential family and any nonconstant affine line
  through the truth have almost-sure eventual attainment, consistency
  and efficient limits under the estimation premise. Coordinate lines
  give the two single-shape fits. The
  [finite-sample criteria](../../lean/UnivariateML/Family/PearsonIVShapeFit.lean)
  on m > 1/2 are nonconstant data for both free, at least one observation
  off center for m alone, and unconditional attainment for ν alone.
* [Shapes held](../../lean/UnivariateML/Family/PearsonIVScale.lean).
  With scale free, strict 2m(n − k) > n at every allowed center gives
  attainment. Only the held center matters if location is fixed. In that
  case and with ν = 0 the strict inequality is necessary as well.
  More generally the [exact test](../../lean/Asymptotics/Families/PearsonIVCollapseFit.lean)
  requires 2m(n − k) ≥ n at every allowed center and one finite trial
  at least as good as every limiting value for equality centers. In the
  limit the location offset divided by scale is zero with center held
  and ν/(2m) when free. The [sign tests](../../lean/Asymptotics/Families/PearsonIVCollapseSigns.lean)
  settle some ties without optimization. At a held center t with equality,
  ν(xᵢ − t) ≤ 0 throughout rules out attainment. A positive value of
  ν times the sum of reciprocal nonzero residuals guarantees attainment.
  For m = 1 and nonzero skew a [half-tie at an extreme](../../lean/Asymptotics/Families/PearsonIVCollapsePairs.lean)
  with the same sign condition rules out a joint location and scale maximum.
  With both shapes held and m > 1/2, the
  [location and scale theory](../../lean/Asymptotics/Families/PearsonIVLimit.lean)
  gives measurable estimators, consistency and efficient limits for either
  or both free coordinates.
* [Cauchy slice](../../lean/Asymptotics/Families/PearsonIVCauchy.lean).
  Holding m = 1 and ν = 0, the joint location and scale fit exists
  uniquely if every multiplicity is below n/2. Exactly two distinct
  equally frequent values give a nonunique maximum. All other samples
  have no maximum. A measurable maximizing sequence exists and has the
  efficient Gaussian law. Lean also characterizes the
  [entire maximizing set](../../lean/Asymptotics/Families/PearsonIVCollapseCauchy.lean)
  for a half-tie.
* With scale held, [location and power](../../lean/Asymptotics/Families/PearsonIVFixedScalePower.lean)
  attain exactly for nonconstant data when skew is held. With a fixed
  proper power, [location and skew](../../lean/Asymptotics/Families/PearsonIVFixedScale.lean)
  always attain. With location held, an observation at that location
  gives unbounded likelihood if power and scale are both fitted.
* [All coordinate fits](../../lean/Asymptotics/Families/PearsonIVCoordinates.lean).
  The injection of free coordinates uses the order location, scale, m, ν.
  When location, scale and m are all fitted the power domain is m ≥ 1.
  Otherwise m > 1/2 suffices. At every admissible truth, global
  [likelihood separation](../../lean/Asymptotics/Families/PearsonIVWald.lean)
  and [attainment](../../lean/Asymptotics/Families/PearsonIVAttainment.lean)
  give measurable selections maximizing eventually almost surely and
  converging almost surely. Every measurable sequence maximizing with
  probability tending to one is consistent.
* [Pointwise laws](../../lean/Asymptotics/Families/PearsonIVPointwise.lean).
  For an interior fit the covariance is the inverse of the free-coordinate
  information block. When the fitted lower bound m = 1 binds at truth,
  let Z be centered Gaussian with that covariance and w its covariance
  column for power, indexed by i. The root-n error has limit
  Z + max(0, −Zᵢ) w / wᵢ. Holding m at one or fixing location or scale
  leaves an interior problem. The proof includes the
  [information identities](../../lean/Asymptotics/Families/PearsonIVLocal.lean)
  and [constrained likelihood expansion](../../lean/Asymptotics/Families/PearsonIVPowerFace.lean).
* [Scale and skew with fixed power](../../lean/Asymptotics/Families/PearsonIVInverseFit.lean).
  Require 2m(n − k) ≥ n at every allowed center. A maximum then exists
  exactly when one finite point matches or beats all competing limits.
  With location held, compare finite-skew collapse at equality and the
  inverse-gamma laws when all data lie strictly on one side of the center.
  With location free, compare both orientations at every threshold, plus
  the simultaneous collapse and infinite-skew limits at equality centers.
  The proof includes the [normalizing integral](../../lean/Asymptotics/Families/PearsonIVInversePartition.lean).
* [Scale alone held](../../lean/Asymptotics/Families/PearsonIVPowerScale.lean).
  A finite fit exists exactly when one admissible trial matches or beats
  every normal likelihood with arbitrary location and positive scale.
  The [normal limits](../../lean/Asymptotics/Families/PearsonIVGaussianLimit.lean)
  allow skew and power to grow together.
* [Power and scale both free](../../lean/Asymptotics/Families/PearsonIVPowerCases.lean).
  The four tests require a single admissible trial matching or exceeding
  every listed limit. Equality at such a trial suffices. With location
  held there must be no observation at that location. Compare all normals
  centered there if skew is held. With skew free, allow any normal center
  and the two orientations of inverse gamma at the fixed location over
  all m > 1/2.
* With location, scale and power free, no tie may exceed half the sample.
  Compare all normals and finite-skew collapse at m = 1 at each half-tie,
  allowing precisely the permitted skew values. If skew is also fitted,
  compare all inverse-gamma limits for m ≥ 1 at every threshold and both
  orientations, including [simultaneous collapse](../../lean/Asymptotics/Families/PearsonIVPowerAttainment.lean)
  at a half-tie. These exact existence criteria do not decide numerical
  equality or assert uniqueness.

## Finite Zipf–Mandelbrot

* [Endpoint](../../lean/UnivariateML/Family/ZipfMandelbrot.lean).
  For every shape restriction the entire joint maximizing set is the
  sample maximum paired with the shape maximizers at that endpoint.
  An empty shape maximizing set is possible. The mathematical endpoint
  ranges over positive integers. The [interface ceiling](../../lean/Asymptotics/Families/ZipfMandelbrotCap.lean)
  of 2,147,483,647 leaves the entire maximizing set unchanged on
  admissible samples, almost surely at every positive sample size.
* [Exact sampling law](../../lean/Asymptotics/Families/ZipfMandelbrot.lean).
  With partial normalizers Z, the endpoint error probability is
  (Z(N−1)/Z(N))ⁿ. The sample maximum eventually equals N almost surely.
  Under any deterministic rescaling its centered error converges in law
  to zero.
* [Known shift](../../lean/UnivariateML/Family/ZipfMandelbrotExponent.lean).
  For N ≥ 2 the free power has a unique maximum except when all data are
  at the first rank or all are at the last rank, in which cases no finite
  maximizing power exists. There is a
  [measurable estimator with the efficient Gaussian limit](../../lean/Asymptotics/Families/ZipfMandelbrotExponent.lean).
  The information is the variance of the shifted log rank. This limit
  [also applies with endpoint estimated](../../lean/Asymptotics/Families/ZipfMandelbrotProfile.lean).
* [Both shapes](../../lean/Asymptotics/Families/ZipfMandelbrotRecovery.lean).
  For N ≥ 3 and nonzero power, both shapes converge almost surely whenever
  their fixed-endpoint likelihood eventually matches or beats the truth.
  Closed restrictions intersected with v > −1 give eventual attainment
  at both the fixed and profiled endpoints. The
  [mass consistency result](../../lean/Asymptotics/Families/ZipfMandelbrotMass.lean)
  also covers nonidentifiable shapes for eventual global fits.
* [Identification](../../lean/UnivariateML/Family/ZipfMandelbrotShape.lean).
  A nonzero held power permits shift recovery from two ranks. Zero power
  makes every shift equivalent. With one rank the law is constant.
  With [two ranks and both shapes free](../../lean/UnivariateML/Family/ZipfMandelbrotPair.lean)
  both ranks must occur. Then a whole curve maximizes, with constant
  s log((v + 2)/(v + 1)). For known N = 2, the [reference-shift
  exponent](../../lean/Asymptotics/Families/ZipfMandelbrotProfile.lean)
  has the efficient scalar limit for any measurable maximizing selection
  along that curve.
* [Known power](../../lean/UnivariateML/Family/ZipfMandelbrotShift.lean).
  For N ≥ 2, a finite shift maximizer exists exactly when some admissible
  shift matches or exceeds both endpoint likelihoods. At infinity the law
  is uniform. At −1 it concentrates at rank one for positive power, is
  uniform for zero power and has weights (rank − 1)^(−s) for negative power.
* [Joint finite comparison](../../lean/UnivariateML/Family/ZipfMandelbrotJoint.lean).
  For N ≥ 2 a maximum exists exactly when an admissible pair matches or
  beats all the limiting likelihoods for both signs of s. The
  [compactification](../../lean/UnivariateML/Family/ZipfMandelbrotCompact.lean)
  uses t = 1/(v+2), w = (1−t)^|s| and u = exp(−t|s|). The limiting sets
  in the closed unit cube are t = 0 with u = w, t = 1 with w = 0,
  t = 1 with u = 1, and w = u = 0. The comparison is over real numbers.
  Uniqueness and numerical decisions require additional work.
* [Pointwise laws with shift fitted](../../lean/Asymptotics/Families/ZipfMandelbrotLimit.lean).
  For nonzero true power the shift-only fit at N ≥ 2 and the joint
  shape fit at N ≥ 3 have measurable, strongly consistent selections
  and efficient limits with either known or profiled endpoint. At N = 2
  the reference-shift law also extends to a profiled endpoint. At zero
  power the shift is unidentified.
* [Uniform truth with N ≥ 3](../../lean/Asymptotics/Families/ZipfMandelbrotCone.lean).
  When both shapes are fitted, the probability that **neither** the
  fixed-endpoint nor the profiled likelihood has a maximum stays
  bounded away from zero. No estimator can maximize with probability
  tending to one in either problem. A fallback rule needs a separate
  limit theorem.
* [Indistinguishable truths](../../lean/Asymptotics/Families/ZipfMandelbrotFlat.lean).
  Identical laws preclude any one rule from consistently recovering two
  different shifts at zero power or two distinct points of a two-rank
  maximizing curve. With one rank all shape pairs induce the same law.
  At zero power the joint derivative fails the full-rank condition for
  every endpoint.

## g-and-k and Tukey g-and-h

The [quantile graph](../../lean/UnivariateML/Generic/GQuantile.lean)
uses the latent normal coordinates and the Jacobian. The omitted normal
constant is parameter independent. The proofs check derivatives and strict
monotonicity. A general change-of-variables theorem is outside the graph
argument.

* [g-and-k](../../lean/UnivariateML/Family/GK.lean) uses the implemented
  skew multiplier with c = 0.8 and k ≥ 0. The unrestricted likelihood and
  the fit holding only skew are unbounded on every nonempty sample. A
  held median at an observed value also permits collapse when scale and
  tail are free, including with skew held. For constant samples and a
  [held scale](../../lean/UnivariateML/Family/GKScale.lean), freeing
  median and skew gives nonattainment with tail held or free.
* With [both g-and-k shapes held](../../lean/UnivariateML/Family/GKFit.lean),
  a joint maximum exists exactly for nonconstant data. A median-only
  maximum always exists. A scale-only maximum exists exactly when some
  observation differs from the held median.
* [Tukey g-and-h](../../lean/UnivariateML/Family/Gandh.lean) has unbounded
  likelihood on every nonempty sample with all parameters free or with
  any single hold. Further cases include h = 0 with either scale or
  median fixed, a held tail with median at the sample minimum, and a held
  median at any observation with free scale and tail and skew fixed.
* [Global failure](../../lean/Asymptotics/Families/GQuantile.lean).
  In the unrestricted fits even finite-tolerance global maximization
  fails with probability one at every positive sample size. There is no
  global MLE for which to derive consistency or a weak law.
* [Zero shapes](../../lean/UnivariateML/Family/GQuantileNormal.lean)
  reduce to normal fits. [Measurable estimators](../../lean/Asymptotics/Families/GQuantileMLE.lean)
  exist with [joint](../../lean/Asymptotics/Families/GQuantileNormal.lean)
  and [single-coordinate](../../lean/Asymptotics/Families/GQuantileHeld.lean)
  consistency and efficient Gaussian limits in the reported location
  and scale coordinates.
* **Tukey g-and-h with both shapes held.** At
  [h = 0](../../lean/UnivariateML/Family/GandhZero.lean) the three existence
  tests are the same as for g-and-k with shapes held, including cases with
  one-sided support. For [h > 0](../../lean/Asymptotics/Families/GandhTies.lean)
  let m be the multiplicity of a candidate center. If m h < n − m at
  every such center the joint maximum exists. The opposite strict inequality
  at one center gives an unbounded likelihood. [Scale alone](../../lean/Asymptotics/Families/GandhSections.lean)
  uses only the held center in this comparison. Median alone always
  attains a maximum.
* [Symmetric Tukey ties](../../lean/Asymptotics/Families/GandhSymmetricFit.lean).
  With g = 0 and h > 0, equality m h = n − m gives
  [unbounded likelihood](../../lean/Asymptotics/Families/GandhSymmetric.lean)
  for h < 1. At h = 1 the [finite supremum](../../lean/Asymptotics/Families/GandhHalf.lean)
  is approached but never attained. For h > 1 a maximum exists if every
  allowed center satisfies the weak inequality m h ≤ n − m. These tests
  apply with location free or held.
* [Asymmetric Tukey ties](../../lean/Asymptotics/Families/GandhSkewTies.lean).
  For fixed g ≠ 0 and h > 0, each center t with multiplicity m at
  equality must satisfy g(xᵢ − t) ≤ 0 for every observation. If any
  observation violates this, the [likelihood diverges](../../lean/Asymptotics/Families/GandhDriftGain.lean)
  along a path with median t. If there is no strict violation m h > n − m
  and every tie at equality passes this sign test, a maximum exists.
  For a scale-only fit apply both tests just at the held median.
* **Statistical laws with both shapes held.** The
  [joint](../../lean/Asymptotics/Families/GQuantilePointwise.lean) and
  [single-coordinate](../../lean/Asymptotics/Families/GQuantileCoordinates.lean)
  results give measurable selection, consistency and efficiency for
  all g-and-k shapes with k ≥ 0 and Tukey shapes with h > 0. They use a
  [normal pushforward](../../lean/Asymptotics/Families/GQuantileTransport.lean).
  With h = 0 and nonzero skew the [one-sided model](../../lean/Asymptotics/Families/GandhZeroConsistency.lean)
  also has measurable selections and consistency for the three fits.
  Its [moving-support limits](../../lean/Asymptotics/Families/GandhZeroCoordinates.lean)
  are efficient as well. The proof controls the moving support in the
  [likelihood expansion](../../lean/Asymptotics/Families/GandhZeroExpansion.lean).
* [g-and-k with fixed skew and free tail](../../lean/UnivariateML/Family/GKTail.lean).
  If scale is held there is always a maximum with tail alone or median
  and tail free. With median held and scale and tail free there is a
  maximum precisely when no observation equals the median. All three
  have [measurable maximizers](../../lean/Asymptotics/Families/GKTailFit.lean)
  almost surely for every positive sample size and
  [consistency](../../lean/Asymptotics/Families/GKTailConsistency.lean)
  including at true k = 0. The [pointwise laws](../../lean/Asymptotics/Families/GKTailPointwise.lean)
  are efficient for k > 0. At true k = 0, Lean proves the Gaussian projection
  in the information metric jointly with the indicator of selecting zero.
  The selection probability tends to one half. The smooth extension to
  slightly negative k is used only for the derivatives.
* [Tukey g-and-h with fixed skew and free tail](../../lean/UnivariateML/Family/GandhTail.lean).
  The same three finite-sample tests hold. With scale held, h alone
  or median and h always attain. With median held, scale and h have a
  maximum exactly when no observation equals that median.
  All three admit [consistent measurable fits](../../lean/Asymptotics/Families/GandhTailFit.lean)
  including at h = 0. They attain almost surely for each positive sample
  size. At h > 0 the [pointwise laws](../../lean/Asymptotics/Families/GandhTailCoordinates.lean)
  are efficient, allowing h = 0 in the search. At true h = 0
  the [moving-support laws](../../lean/Asymptotics/Families/GandhBoundaryTaylor.lean)
  give the Gaussian projection in the information metric for the three
  fits, including every fixed skew. The limiting tail coordinate has half
  its mass at zero. This atom alone does not prove convergence of the
  exact selection probability.
* [g-and-k with only g free](../../lean/Asymptotics/Families/GKTailSkew.lean).
  A maximum exists exactly when some finite skew matches or exceeds the
  likelihood at both infinite-skew limits. Each limit uses zero skew
  with scale multiplied by 9/5 on one side and 1/5 on the other, reversing
  sides for the opposite limit. Observations at the median retain the
  original scale.
* [All other g-and-k fits with g free](../../lean/Asymptotics/Families/GKSkewFit.lean).
  In the six cases with at least one of median, scale or tail fixed and
  another fitted, the same comparison ranges over **all** allowed values
  of the other parameters. When the median moves, its limiting value can
  coincide with observations. For those observations the [extra term](../../lean/Asymptotics/Families/GKSkewMedian.lean)
  uses the slope of the skew transform at every possible limiting product
  of skew and latent coordinate. [Compact bounds](../../lean/Asymptotics/Families/GKSkewLevels.lean)
  justify the [comparison](../../lean/Asymptotics/Families/GKSkewComparison.lean).
  A free median requires nonconstant data. With median held and scale
  fitted at fixed tail, one observation off the median suffices to apply
  the comparison. With tail also fitted, every observation must be off
  the median. With median and scale held and all data at that median,
  the likelihood is constant.
* [Global g-and-k consistency](../../lean/Asymptotics/Families/GKSkewConsistency.lean)
  holds whenever at least one of median, scale and tail is held. Lean
  proves [strong exclusion](../../lean/Asymptotics/Families/GKSkewWald.lean)
  and constructs [measurable selections](../../lean/Asymptotics/Basic/StrongFit.lean)
  that maximize eventually almost surely and converge almost surely.
  The [jump at infinite skew](../../lean/Asymptotics/Families/GKSkewIdentify.lean)
  distinguishes each limiting density from a finite true density.
* [All seven viable g-and-k fits with free skew](../../lean/Asymptotics/Families/GKSkewPointwise.lean)
  have efficient Gaussian limits if k is held or its true value is
  positive. At a fitted k with true value zero the law is the Gaussian
  projection onto nonnegative tail displacement in the information
  metric. The limit includes the contact indicator, with asymptotic
  probability one half of choosing exactly zero. The reported order is
  median, scale, skew, tail, omitting held entries.
* [Tukey skew with fixed median and scale](../../lean/UnivariateML/Family/GandhSkew.lean).
  A maximum always exists when fitting skew alone or both shapes.
  The proof allows any nonempty closed restriction of the tail within
  h ≥ 0. An observation away from the median
  [bounds both shapes](../../lean/UnivariateML/Family/GandhSkewBounds.lean)
  on each likelihood level. With every observation at the median,
  the likelihood is constant.
* [Consistency with median and scale held](../../lean/Asymptotics/Families/GandhSkewShapes.lean)
  includes both shapes free or skew alone free, even at h = 0.
  Lean constructs a measurable fit maximizing eventually almost surely
  and converging almost surely. The [identification proof](../../lean/Asymptotics/Families/GandhSkewModel.lean)
  recovers exp(g) from the ratio of the two quantile spacings at latent
  coordinates 1 and −1 on either side of the median.
* [Tukey median and skew](../../lean/Asymptotics/Families/GandhLocationSkew.lean)
  with scale and h > 0 held. At each observed value, write m for the
  number of ties, L for the number strictly below and R for the number
  strictly above. Attainment is equivalent to both 2m ≤ R + L/h and
  2m ≤ L + R/h at every such value. Failure of either test makes the
  [likelihood unbounded](../../lean/Asymptotics/Families/GandhLocationSkewPath.lean).
  Equality passes because the peak is
  [strictly smaller in order](../../lean/Asymptotics/Families/GandhLocationSkewBounds.lean)
  than skew squared. A uniform [small interval bound](../../lean/Asymptotics/Families/GandhSkewWindows.lean)
  controls the sample fraction near the moving median.
* [Tukey scale and skew](../../lean/Asymptotics/Families/GandhScaleSkew.lean)
  with median and h > 0 held. Count the observations on each side of
  the median. Both counts must be at least h times the number equal to
  the median. At any observed value strictly below the median, the
  multiplicity must be no greater than the number of observations
  strictly above that value. Reverse this test for observed values
  above the median. Together these inequalities are necessary and
  sufficient. Failure makes the likelihood unbounded.
* For h > 0, [median and skew](../../lean/Asymptotics/Families/GandhLocationSkew.lean)
  and [scale and skew](../../lean/Asymptotics/Families/GandhScaleSkewConsistency.lean)
  have strongly consistent measurable selectors maximizing eventually
  almost surely. [Both limits](../../lean/Asymptotics/Families/GandhVariableFits.lean)
  are efficient. At held h = 0 both likelihoods are unbounded for
  every nonempty sample.
* [Free skew with median and scale held](../../lean/Asymptotics/Families/GandhVariableLimit.lean)
  gives efficient limits at true h > 0, whether h is held or fitted.
  At h = 0, [skew alone](../../lean/Asymptotics/Families/GandhVariableZero.lean)
  has a Gaussian limit. With both shapes fitted, the
  [joint law](../../lean/Asymptotics/Families/GandhVariableZero.lean)
  in tail, skew order is the Gaussian projection onto nonnegative tail
  displacement in the information metric. Half the limiting tail mass
  lies at zero.

## Verification

The [audit file](../../lean/SevenFamiliesAudit.lean) is the exact list of
new modules checked. It imports them together and rejects every theorem
or definition with transitive axioms outside `propext`, `Classical.choice`
and `Quot.sound`. With the [pinned setup](../../lean/README.md) and
compiled Mathlib imports, run from `dev/lean` on a private checkout.

```sh
export LEAN_NUM_THREADS=1
lake build $(awk '/^import (Asymptotics|UnivariateML)\./ {print $2}' SevenFamiliesAudit.lean)
lake env lean SevenFamiliesAudit.lean
```

Use the same Lake package overrides on both commands when working with
private paths. This focused audit does not require a rebuild of the
historical pointwise inventory. The coverage above is separate from the
existing board grades.
