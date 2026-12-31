# FKML fitting and theory

The [interactive atlas](atlas.html) compares support, pointwise MLE limits and
Lean coverage. Download the file and open it in a browser. Choose **Mixed**
to compare the fast shape with location free or scale free. The two displayed
Gaussian standard deviations use numerical quadrature of the
[squared scores](../../lean/Asymptotics/Families/FKMLPivotVariance.lean).
The browser integrates in log odds and adds the leading slow-tail contribution
near $r=1/2$. The [independent check](atlas_check.py) integrates both halves
of the probability interval using mpmath. Run it with Python 3.10 or newer
and Node.js from the repository root.

```sh
python3 dev/research/fkml/atlas_check.py
```

The [package fitter](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/mle.hpp)
and [dossier](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/README.md)
implement [#114](https://github.com/JonasMoss/univariateML/issues/114).
Use `mlfkml(x)` for the ordinary fit. A coefficient passed by name is held.
The [core comparison](peaks.md#library-implementation) uses a single work
budget and returns an estimate only after verifying coefficient accuracy.
The research programs here also expose raw candidates, proof enclosures,
experimental bounds and inference procedures for separate study.

The [lower shape proof](lower_face.md) certifies all five stress fits at −1,
including a simultaneous maximum contact. All five now finish within
the default 100,000 checks on the [fixed stress samples](shape_stress.md).

[Finite-sample inference](inference.md) covers the full shape square with
a simulation test for a specified pair and simultaneous confidence regions
for unknown location, scale and shapes. Both run in base R without a fit.

## Try it in R

From the repository root, with Rcpp installed, run

```r
source("dev/research/fkml/fkml.R")
z <- fkml_coordinates(median=0, iqr=2, a=-.5, b=.5)
set.seed(114)
x <- rfkml(15, z[1], z[2], a=-.5, b=.5)
mlfkml(x)                         # all four free
mlfkml(c(0,1e-14,1-1e-14,1))     # global uniform despite a secondary peak
mlfkml(c((0:11)*2^-21, 1, 2^40+(0:11)), tol=1e-10) # nonuniform corner
mlfkml(c(-2,-1,-.25,0,.5,1,3), a=.14, b=.5, tol=1e-10)
mlfkml(x, a=-.5, b=.5)           # hold the two shapes
mlfkml(c(-1,0,1), sigma=2)       # interval of maximizing locations
```

The functions `dfkml`, `pfkml`, `qfkml` and `rfkml` use scalar parameters
in the order mu, sigma, a, b. In `mlfkml` each NULL means free.
Leave at least one parameter free. The [C++ entry point](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/restricted.hpp)
is `cppunivariate::fkml::fit_restricted`.

For all four parameters free, [mlfkml_certified](certified.md) adds a
sample-dependent interval search and global log likelihood bounds.
Below 1,000 observations the default [tries shape-only first](affine_profile.md)
except at a simultaneous lower face and contact. If the proof stalls,
hybrid can use the remaining nodes.
Larger samples retain the hybrid search with its rank proof, as do
calls requesting a positive `sweep_limit`. Use `shape_only=FALSE` to
force hybrid or `shape_only=TRUE` for strictly shape-only
search without the Python likelihood and rank checks. See the [stress test](shape_stress.md) for the comparison.

[Interior checks](local_fit.md) can verify a strict local maximum and
exclude the shape boundary on ordinary samples. The [global search](peaks.md)
prioritizes shape rectangles by a bound on the best likelihood over
their remaining location and scale ranges. Where the worker verifies
[conditional log concavity](conditional.md), it can eliminate both
coordinates in one bound. All 15 seeded fits in the
[ordinary sweep](local_fit.md) certify within the default 100,000
nodes. Refinement inside the nonnegative quadrant uses shape splits
alone on those samples. For negative shapes, a
[joint quadratic](conditional.md#a-joint-bound-for-negative-shapes)
can eliminate both coordinates even when some observations are in
nonconcave tails. The [directional tangent](peaks.md#a-tangent-bound-including-heavy-tails)
applies down to −1. See the [paired fit timings](peaks.md#paired-fit-timings).
A
[conditional nonuniqueness example](conditional.md#multiple-conditional-maximizers)
shows why the worker must cover competing location-scale modes. An optional
[shape-only sweep](mode_profile.md) covers all such modes and proves
that two persist over a square of unequal and equal shapes. Enable it in the fitter with
`sweep_limit=12L`. See the [five heavy-tail examples](tail_sweep.R). A partial search can narrow
the likelihood interval before it proves uniqueness. For a maximum at a sample endpoint,
the [contact search](contact_fit.md) also checks competitors arbitrarily
close to the edge. It covers a negative shape opposite the contact
and [both contacts at once](contact_fit.md#both-endpoints-in-contact)
for a uniform on the sample span. Check
`fit$certified` before using the coefficients as a verified fit.

## Coordinates and support

The shape pair lies in [−1, 1]². In [the quantile formula](theory.md),
sigma multiplies the standardized quantile. For the atlas, pass
`{0, 2}` to `cppunivariate::fkml::from_median_iqr` and use the returned
location and scale in `cppunivariate::distributions::qfkml`. Holding the
median or IQR while changing shape generally changes the FKML location or
scale. The conversion routines return an empty optional for invalid or
out-of-range results.

[Distribution functions](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/dpqr.hpp) invert the smaller tail in log probability
by bisection. Separate extreme-input checks run natively and with emulated binary64
intermediates. This does not certify all rounding cases or platform math libraries.
[Sample decisions](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/sample.hpp) apply when all four parameters are free.
The classifier recognizes balanced two-level samples. The fitter also
checks [global uniform certificates](global_uniform.md) for samples
dominating the span uniform in convex order and for two tight clusters. For other half ties the sufficient spacing check compares
the sample-span uniform with the [collapse ceiling](../evaluations/2026-11-25-gld2-math-report.md).
If neither the spacing nor global tests decide the case, it remains open. Neither existence nor population
identification guarantees a unique finite-sample optimum.

## Interpreting results

[Held-coordinate decisions](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/holds.hpp) use integer arithmetic for support
and collapse signs at binary64 inputs. [The fitter](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/search.hpp) searches
the shape interior, four edges and four corners when both shapes are free
and the global uniform tests are inconclusive.
It uses probability gaps beyond the two extremes to recover location and
scale. With location or scale held, [restricted fits](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/restricted.hpp)
search using feasible location or scale slack. The [Newton shortcut](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/trial.hpp)
scores trial points with a fallback to the core density. The search rechecks
each stratum winner with the core density before comparing candidates.

* `certified` means the fit passed global coefficient and likelihood checks
  under the documented floating-point assumptions. With shapes free,
  the [nonuniform corner theorem](global_corner.md) applies to a narrow
  class of separated samples. After shifting the minimum to zero and
  scaling the middle observation to one, k observations must be within
  1/512 of zero with sum at most 1/32. The jth far observation must
  be at least 64 × 2ʲ for j from 1 through k, with k ≥ 10. Reflection is
  allowed. Both location and scale must be free. This gives the unique
  maximum at shapes (1, −1) or their reflection over the full square.
  For fixed shapes, the standalone R wrapper and C++
  `fit_restricted` attempt this for shapes in [0,1]² with either
  [one free coefficient](scalar_certificate.md) or
  [both location and scale free](joint_certificate.md).

* `exact_uniform` and `uniform_interval` are analytic solutions. For the
  full shape square the analytic uniform tests require exact support
  reconstruction. The interval worker can also certify a span uniform
  with outward rounding and report it as `certified` with `contact="both"`.
  For the interval each exact endpoint is the real sum of the corresponding
  entries of `mu_interval` and `mu_interval_error`.
* `uncertified` supplies one numerical candidate. Its likelihood,
  uniqueness and proximity to a global solution require separate checks.
  The tolerance controls a local mesh or simplex diameter. A competing
  mode can be missed. The evaluation budget applies across the whole fit.
* `infeasible` and `unbounded` describe mathematical obstructions.
  `unresolved` includes undecided collapse comparisons and exceptional
  sets of maximizers. No coefficients are returned on these exits or on
  `invalid`, `budget` or `failed`.

## Locating all competing maxima

The [shape cover](shape_cover.md) uses a feasible likelihood to bound
the ranks of distinct observations, then tests common scale across
quantile spacings. Run `python3 dev/research/fkml/shape_cover.py`.
For one dyadic sample, every global fit lies strictly inside the square.
For a second, only the interior and the left contact edge remain possible.
For the first sample the [endpoint and Hessian checks](interior.md)
refine both global shape bounds to [965/2048, 1084/2048] and verify a
strict local maximum in four dimensions. The [global exclusion](exclusion.md)
then confines every possible maximizer to that local box, proving
uniqueness for this symmetric sample. The proof checks all four
parameters and uses symmetry only to omit reflected duplicates.
For the asymmetric sample the [contact proof](edge.md) bounds the
minimum observation separately and excludes all interior competitors.
The unique global maximum has a = 1 and b within 1e−12 of 0.5021935451242.
Both proofs are standalone calculations. General numerical fits retain
their existing certification status.

## Mathematical results

* [Identification, consistency and joint sample extremes](theory.md)
* [All 15 free subsets, collapse and generic uniqueness](subsets.md)
* [Estimator and likelihood-gain laws below shape one](asymptotics.md)
* [Contact edges and the uniform corner](contact.md)
* [Exact uniqueness, shape selection and endpoint clearance](selection.md)
* [Moving shapes near one half and one](transitions.md)
* [Adversarial checks and proof review](review.md)
* [Actual uniform fits on paired samples](uniform_fit.md)

The notes include written proofs. Lean checks the
[integer spacing implication](../../lean/UnivariateML/Family/FKMLSpacing.lean)
and [selected arithmetic lemmas](../../lean/UnivariateML/Family/FKML.lean)
for support, collapse, capacity and the uniform plateau.
The [likelihood proofs](subsets.md#lean-coverage-of-existence) also cover
[exact half ties](subsets.md#exact-half-ties), the
[existence and failure criteria for all 15 free subsets](subsets.md#held-coordinates-in-lean)
and [generic uniqueness for FKML and Tukey lambda](subsets.md#generic-uniqueness-in-lean). None of the asymptotic
laws certifies the output of the numerical search.

## Lean coverage of estimator limits

* [Extreme spacings](../../lean/UnivariateML/Family/FKMLExtremes.lean)
  bounds the joint survival error and power-law gap correction.
* [Uniform spacings and FKML gaps](../../lean/Asymptotics/Families/FKMLWindows.lean)
  proves the independent exponential survival limit and the fixed and
  moving sample-gap transfers for a convergent probability spacing.
* [Fractional Poisson results](fractional_lean.md) cover the power likelihood,
  its maximizer and gain, independence of unequal endpoint roots and
  the [joint law of a measurable global four-parameter MLE](../../lean/Asymptotics/Families/FKMLJointTheorem.lean).
  The Gaussian shape vector is independent of both endpoint roots.
  The [likelihood-ratio law](fractional_lean.md#likelihood-ratio-limit)
  adds the two optimized Poisson gains to a Gaussian quadratic.
* [Strong consistency](../../lean/Asymptotics/Families/FKMLStrong.lean)
  holds at every fixed truth on the closed square. All correctly held
  fits attain a maximum almost surely for every $n\ge3$. Every sequence
  within $o(n)$ of the true total log likelihood converges almost surely.
* [Physical limits on the critical lines and contact edges](physical_limits.md)
  cover RC, CC, CF, RE, CE and FE in both orders. All 15 masks allow
  arbitrary true location, positive scale and measurable choices maximizing
  almost surely eventually. The guide gives coefficient rates, reflection
  signs and the [165-case Lean check](physical_limits.py).
* With a critical side and a fractional side, Lean proves the
  [joint endpoint optimizer, gain and shape-score law](../../lean/Asymptotics/Families/FKMLTransitionOracle.lean)
  for the separated criterion. The [hold geometry](../../lean/Asymptotics/Families/FKMLTransitionDirections.lean)
  covers the eleven fits with at least two free parameters. For each,
  Lean proves the [physical candidate limit](../../lean/Asymptotics/Families/FKMLTransitionCandidate.lean)
  and the [likelihood lower bound](../../lean/Asymptotics/Families/FKMLTransitionLower.lean)
  at that candidate. The [global MLE theorem](../../lean/Asymptotics/Families/FKMLTransitionGlobal.lean)
  and its [reflection](../../lean/Asymptotics/Families/FKMLTransitionRight.lean)
  give the same joint limit for measurable fits maximizing the held
  likelihood almost surely for every $n\ge 3$. The
  [joint likelihood-ratio law](../../lean/Asymptotics/Families/FKMLTransitionTotal.lean)
  covers all eleven patterns. The [four single-parameter laws](../../lean/Asymptotics/Families/FKMLTransitionOneRatio.lean)
  complete the joint estimator and likelihood-ratio limits for all 15
  fits in either orientation at location one and scale $1/2$.
  Lean also proves the
  [joint location-scale law](../../lean/Asymptotics/Families/FKMLTransitionFixed.lean)
  with both shapes held and all four
  single-parameter global laws, covering the
  [fractional shape](../../lean/Asymptotics/Families/FKMLTransitionFast.lean),
  [critical shape](../../lean/Asymptotics/Families/FKMLTransitionCritical.lean),
  [location and scale](../../lean/Asymptotics/Families/FKMLTransitionLinked.lean).
* At $(1/2,1/2)$ Lean proves [all 15 global MLE laws and their gains](../../lean/Asymptotics/Families/FKMLDoubleGlobal.lean).
  The two endpoint errors have rate $\sqrt{n\log n}$. Shape errors
  in the remaining directions have rate $\sqrt n$. The
  [physical laws](physical_limits.md#coefficient-rates) recover the faster
  coefficient rates for singletons and pairs. The [joint score law](../../lean/Asymptotics/Families/FKMLDoubleJoint.lean)
  gives independent Gaussian blocks before projection onto the directions
  allowed by the holds. The [shape gain bound](../../lean/Asymptotics/Families/FKMLDoublePath.lean)
  allows arbitrarily small positive fitted gaps. No preliminary rate
  assumption is needed.
* With one shape equal to $1/2$ and the other in $[-1,1/2)$, Lean proves
  [all 15 global MLE laws](../../lean/Asymptotics/Families/FKMLCriticalHeld.lean)
  in both orientations. A movable endpoint has a normal limit at rate
  $\sqrt{n\log n}$, independent of the projected root-n block. With only
  the opposite shape free, the critical endpoint stays fixed.
* In either mixed region, $-1\le r<1/2<t<1$, Lean proves all 15
  global MLE laws. These cover [location](../../lean/Asymptotics/Families/FKMLMixedLocation.lean),
  [scale](../../lean/Asymptotics/Families/FKMLScaleOnly.lean),
  [fast shape](../../lean/Asymptotics/Families/FKMLFastLimit.lean) and
  [slow shape](../../lean/Asymptotics/Families/FKMLSlowLimit.lean) separately,
  plus [location and scale](../../lean/Asymptotics/Families/FKMLScaleUnboundedJoint.lean),
  [location and slow shape](../../lean/Asymptotics/Families/FKMLShiftLimit.lean),
  [scale and slow shape](../../lean/Asymptotics/Families/FKMLStretchLimit.lean),
  [both shapes](../../lean/Asymptotics/Families/FKMLBothLimit.lean) and
  [the fast shape with either location or scale](../../lean/Asymptotics/Families/FKMLPivotLimit.lean).
  The [four triples and the full fit](../../lean/Asymptotics/Families/FKMLMultiReport.lean)
  have a joint endpoint and physical coefficient law, including the
  slow shape constraint at $r=-1$. See the [proof guide](mixed/README.md).
* [One contact side](contact.md#one-contact-side) covers all 15 nonempty
  free subsets in Lean for each regular, critical and fractional opposite
  side. The [physical transfer](physical_limits.md) applies to both orientations. The
  [regular projection](../../lean/Asymptotics/Families/FKMLContactVectorLimit.lean)
  includes the lower shape bound at $r=-1$. With both shapes and at least
  one of location and scale free, the [critical and fractional laws](../../lean/Asymptotics/Families/FKMLContactBothLimit.lean)
  separate the two endpoint fluctuations from the projected shape score.
* [Uniform truth with holds](contact.md#uniform-truth-with-holds)
  covers all 15 nonempty free subsets in Lean. The joint laws include both ends
  of the maximizing location interval when scale is held. With location
  held and [one shape and scale free](contact.md#one-free-shape-with-held-location-and-free-scale),
  Lean verifies the joint scale, radius, shape and likelihood gain limit.
  With both shapes free and location held, the
  [joint law](contact.md#joint-law-with-both-shapes-free-at-held-location)
  gives a common root-n limit and separates the shapes at rate $n$.
  The [two boundary fits](contact.md#comparing-the-two-boundary-fits-at-held-location)
  now have a joint law with the common score. Comparing them excludes
  the losing face. The [common-shape expansion](contact.md#common-shape-at-fixed-endpoints)
  localizes competitive trials at fixed endpoints and gives a sufficient
  condition for both shapes to move below one. A
  [moving trial](contact.md#moving-both-endpoints-at-held-location)
  cancels the boundary gain. The [positive-score proof](contact.md#positive-score-and-the-probability-of-leaving-both-upper-faces)
  controls the remainder and gives a lower limit of one half for the
  probability that both fitted shapes are below one.
  [Negative-score localization](contact.md#negative-score-and-localization-at-held-location)
  gives the two endpoint limits, vanishing root-n scale and shape
  displacements, and the finer shape difference for all global selections.
* With [location and scale free](contact.md#free-location-and-scale-in-lean),
  the [joint MLE law](../../lean/Asymptotics/Families/FKMLUniformFull.lean)
  covers every shape restriction. It includes the original parameter
  errors, the exact shape-one indicators, endpoint movements at rate $n$,
  clearances at rate $n^{3/2}$ and likelihood gains over both the
  sample-span uniform and truth.
* [Exact two-shape selection](contact.md#exact-shape-selection-with-both-shapes-free)
  at held location and free scale has limiting probabilities $1/2$ for
  both shapes below one and $1/4$ for each single upper face. Lean verifies
  the fixed-endpoint likelihood comparison and all three probabilities.
* [Exact uniform selection](contact.md#direct-test-of-uniform-selection-at-held-location)
  with held location and free scale has limiting probability one half
  with one shape free and zero with both free. Lean also verifies
  [measurable selection](../../lean/Asymptotics/Families/FKMLStrongSelection.lean)
  for every closed restriction containing truth on the fitted square.
* [Shape profiles and confidence sets](fractional_lean.md#shape-profiles-and-confidence-sets)
  cover either shape, both shapes and equality of shapes with free location
  and scale. Lean verifies the chi-square laws and pointwise coverage.
* [Fixed location and scale](fractional_lean.md#fixed-location-and-scale)
  covers either or both physical coordinates held with both shapes free.
  Lean verifies joint rates, Wilks laws and pointwise coverage.
* [Combined physical and shape holds](fractional_lean.md#combined-physical-and-shape-holds)
  complete the 15 nonempty free subsets for two fractional true shapes.
  Lean verifies endpoint and likelihood-ratio laws for all eight additional
  fits. [Linked inversion](fractional_lean.md#linked-inversion) completes
  pointwise coverage for location alone and scale alone at any positive
  scale, including reflected data and equal rates.
* [Gaussian terms](../../lean/UnivariateML/Family/FKMLGaussian.lean)
  verifies projection, optimal gain and stability for the cone and
  scalar quadratic problems, conditional on the limit experiment.
* [Contact terms](../../lean/UnivariateML/Family/FKMLContact.lean)
  verifies the one-sided optimum and the uniform quadrant selection
  criterion, including deterministic held-location reductions.

The [selection audit](selection.md#uniform-check-and-evidence) verifies
eventual uniqueness with the uniform interval exception, exact lower-face
selection at held location and scale, and the leading clearance at a moving
single contact. The [gain inventory](asymptotics.md#optimized-likelihoods-in-lean)
gives the joint regular, double-critical and critical–fractional
comparisons, their assumptions and audit. Moving
contact selection probabilities still need a separate argument. The main
verification script checks the Std modules. With the
[Lean dependencies](../../lean/README.md) installed, check these results with

```sh
python3 dev/tools/cloud-lean-check.py Asymptotics.Families.FKMLHalf Asymptotics.Families.FKMLWindows \
  Asymptotics.Families.FKMLHeldCoverage Asymptotics.Families.FKMLHeldRates \
  Asymptotics.Families.FKMLProfileCoverage Asymptotics.Families.FKMLFractionalCounts \
  Asymptotics.Families.FKMLUniformFaces Asymptotics.Families.FKMLUniformSlice \
  Asymptotics.Families.FKMLUniformMotion Asymptotics.Families.FKMLUniformRank \
  Asymptotics.Families.FKMLUniformPositive Asymptotics.Families.FKMLUniformUpper \
  Asymptotics.Families.FKMLUniformNegative Asymptotics.Families.FKMLUniformLift \
  Asymptotics.Families.FKMLUniformJoint \
  Asymptotics.Families.FKMLUniformFull Asymptotics.Families.FKMLUniformScore \
  Asymptotics.Families.FKMLUniformCone Asymptotics.Families.FKMLUniformLaw \
  Asymptotics.Families.FKMLUniformChoice \
  Asymptotics.Families.FKMLFractionalDensity Asymptotics.Families.FKMLUniformSingle \
  UnivariateML.Family.FKMLExtremes UnivariateML.Family.FKMLGaussian \
  UnivariateML.Family.FKMLContact
```

## Package validation

The [500-observation reference](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/golden.json)
keeps the sample frozen at [0276e047f](https://github.com/JonasMoss/univariateML/commit/0276e047f).
The [independent density](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/spec.py)
inverts the quantile at arbitrary precision and differentiates it implicitly.
The 50-digit fit agreed with the original four estimates to within
$6.1\times10^{-15}$ in relative error. Its observed Hessian was negative
definite. An eight-start numerical search found a log likelihood within
$4.6\times10^{-13}$ of the reference. These checks measure numerical
agreement on one sample. The [profile checks](peaks.md#library-implementation)
use interval exclusion to establish global results on separate samples.

The [C++ tests](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/test.cpp)
and [R tests](../../../bindings/r/distributions/fkml/test.R) exercise
conditional fits, budget stops, exact ties and local versus global results.

On Linux with the package compiled at `-O1`, all 163 C++ tests passed.
The R development tier passed 44,133 checks. Four warnings came from
GED fits at the lower shape bound. The tier skipped 156 full-tier cases
and one Zipf check without reference values. The filtered FKML run
passed 364 checks without a warning and skipped eight. These checks
cover the native package. They do not exercise the WebAssembly runtime.

To repeat the checks from the repository root, first run the two package
suites. The family filter includes the shared R checks. Omit it to test
all families. The last two commands leave the frozen sample unchanged.

```sh
just cpp-test
UMVL_TEST_FAMILIES=fkml just test
just quality fkml
just golden-reference fkml
```

## Reproduce from the repository root

Use C++17 with Boost.Math on the include path, Python with mpmath, SciPy
and NumPy, R with Rcpp, and Lean 4.36. Run `bash dev/research/fkml/verify.sh`.
The script includes [independent likelihood challenges](mle_check.py), [60-digit joint score checks](joint_check.py)
and [uniform score simulations](corner_check.py). The latter check the
Gaussian quadrant prediction without fitting a model.

The numerical check compares 514 cases with 80-digit calculations. It
re-inverts at the rounded observation before checking probabilities and
densities, and uses a fixed uniform draw for sampling. It checks the Tukey
diagonal, reflection, zero and near-zero shapes, both tails, endpoint
rounding and two log probabilities of −1000. Relative tolerance is 2e−12
with absolute tolerance 2e−13 except for ordinary probabilities and densities,
which use relative tolerance alone. The checks provide regression evidence only.
