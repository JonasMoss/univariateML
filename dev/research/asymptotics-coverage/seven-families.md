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
  joint cutoff is eventually positive almost surely. The joint weak law at
  zero and the held-exponent weak laws at or below three remain open under #167.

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
  gives the efficient Poisson log-intensity law. Positive-scale pointwise
  laws and a fitted scale at zero remain open under #167. Holding the
  scale at zero removes its estimation error from the experiment.

## Sichel

* [All-zero data](../../lean/UnivariateML/Family/Sichel.lean) have no finite
  fit when at least one parameter is free. For data on one or two neighboring
  integers with positive mean, the
  [Poisson supremum](../../lean/UnivariateML/Family/SichelLimit.lean) is
  unattained with at least two free parameters. The proof constructs
  concentrating mixing laws, including each possible single hold.
  With [only the index free](../../lean/UnivariateML/Family/SichelIndex.lean),
  a positive count gives attainment.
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
  imposes a curved restriction. That case, other free-parameter limit laws
  and the remaining finite-sample comparisons with boundary laws are open
  under #167.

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
  give the two single-shape fits.
* [Cauchy slice](../../lean/Asymptotics/Families/PearsonIVCauchy.lean).
  Holding m = 1 and ν = 0, the joint location and scale fit exists
  uniquely if every multiplicity is below n/2. Exactly two distinct
  equally frequent values give a nonunique maximum. All other samples
  have no maximum. A measurable maximizing sequence exists and has the
  efficient Gaussian law.
* The free-location and free-scale theory beyond these cases remains
  open under #167, including the fitted m = 1 boundary, ties at the
  collapse threshold, competing limiting families and the pointwise
  laws outside the proved submodels. Finite-sample shape attainment
  for arbitrary deterministic data is separate from eventual attainment.

## Finite Zipf–Mandelbrot

* [Endpoint](../../lean/UnivariateML/Family/ZipfMandelbrot.lean).
  For every shape restriction the entire joint maximizing set is the
  sample maximum paired with the shape maximizers at that endpoint.
  An empty shape maximizing set is possible. The mathematical endpoint
  ranges over positive integers without the numerical interface ceiling.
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
  along that curve. The general finite-sample shift comparison,
  weak laws with shift fitted and decisions between nonunique shape
  estimates remain open under #167.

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
* Other variable-shape holds, positive asymptotic results away from the
  normal sections, and the behavior of selected local solutions remain
  open under #167.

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
