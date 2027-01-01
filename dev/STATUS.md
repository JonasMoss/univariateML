# Status

Use the [completion rules](COMPLETION.md) to interpret this snapshot.
See [results and package support by hold set](REGIMES.md) for individual fits.
Open work and later
ideas are in [GitHub Issues](https://github.com/JonasMoss/univariateML/issues),
choices in the [decision log](roadmap/decisions.md) and background notes in the
[roadmap](roadmap/). `TASK-…` numbers refer to the former local board. Older
versions of this page are in its git history.

- **Existence and uniqueness.** [The board](BOARD.md) covers all 105 fitters.
  The [atlas](research/existence-atlas/overview.md) retains the 88 graded
  families. The [supplement](research/existence-atlas/README.md#supplement)
  records 17 families across 175 free subsets. Regeneration checks both
  inventories and the historical PGW path assignments
  ([#151](https://github.com/JonasMoss/univariateML/issues/151)).
- **Modifiers.** Full coverage of truncation and zero modification is a
  [goal](COMPLETION.md#coverage-goal), not yet reached. The
  [overview](research/existence-atlas/modifier-overview.md) covers the 88
  atlas families; the 17 later ones are missing. Asymptotics exist for
  [the normal and five count families](research/asymptotics-coverage/truncation.md)
  only ([#179](https://github.com/JonasMoss/univariateML/issues/179)).
  Missing fitters are in [#180](https://github.com/JonasMoss/univariateML/issues/180).
- **d/p/q.** Every family is checked against its truth table. A hunt away from
  the tables in December 2026 found errors that the tables had missed; see
  [what was wrong and what is still open](validation/silent-failures/README.md).
  [Distances to the correctly rounded values](validation/dpqr-ulp/README.md).
- **Correctly rounded MLEs.** An [opt-in verification layer](correct-rounding/README.md),
  tracked in [#90](https://github.com/JonasMoss/univariateML/issues/90).
- **Asymptotics.** The [coverage map](research/asymptotics-coverage/README.md)
  has the counts and verdicts, and the [law closure audit](research/law-closure/README.md)
  the masks outside the atlas. The [FKML applications](research/fkml/physical_limits.md)
  cover critical and contact cases in Lean. New written results include
  [GIG face selection](research/evaluations/2026-12-29-gig-faces.md),
  [variance-gamma location rates](research/evaluations/2026-12-29-vg-location.md) and
  [Ferguson under moving truths](research/evaluations/2026-12-29-ferguson-endpoint.md).
  The [sinh–arcsinh analysis](research/evaluations/2026-12-29-sas-geometry.md#what-an-exact-fit-selects)
  also gives limiting probabilities of finite attainment under each
  compatible hold pattern.
  The [q-Gaussian study](research/evaluations/2026-12-29-qgauss-geometry.md)
  covers all seven subsets including the uniform threshold and a
  logarithmic transition in endpoint information.
  For the [signed square and sine examples](research/evaluations/2026-12-29-singular-experiments.md)
  separate estimation procedures remain possible even though the
  unrestricted maximum likelihood estimate fails.
- **Intrinsic geometry and uniform inference.** Paused 2026-12-14.
  The [research overview](research/geometry/README.md) links the written
  results and reproducible checks. The [95 percent theorem](research/geometry/transfer.md#what-this-means-for-a-95-percent-confidence-set)
  characterizes attainable confidence diameter rates for real targets
  under the stated compactness, covering and oscillation assumptions.
  The [proof audit](research/geometry/transfer-audit.md) predates the
  [Tukey and beta procedures](research/geometry/endpoint-examples.md).
  These procedures and the [Ferguson endpoint interval](research/evaluations/2026-12-29-ferguson-endpoint.md#an-honest-interval-near-one)
  are research implementations. The [roadmap](roadmap/2026-12-14-intrinsic-geometry.md)
  keeps the beta width question and other deferred work.
- **Uniform Wilks sets.** A separate [paper folder](research/uniform-wilks/README.md) gives the cutoffs
  that keep coverage near model boundaries, with sharp constants by number of faces
  ([#181](https://github.com/JonasMoss/univariateML/issues/181)). Written proofs, reviewed by agents only.
- **Inference.** Percentile intervals for fitted endpoints (uniform, Pareto,
  power) have zero coverage by construction. `confint` warns there and in the
  other documented nonregular regimes
  ([#83](https://github.com/JonasMoss/univariateML/issues/83)).
  This includes a unique Ferguson estimate
  ([#152](https://github.com/JonasMoss/univariateML/issues/152)) and the
  variance-gamma location cusp through index three quarters.
- **Known wrong answers.** The list of the [strict layer](validation/README.md#strict-layer-checks-with-a-density-or-a-refinement)
  is empty.
- **Families.** 105, one folder each. The public fitters cover all 105 families,
  including [generalized inverse Gaussian](research/evaluations/2026-12-28-gig.md)
  and [power generalized Weibull](research/evaluations/2026-12-28-pgw-fit.md).
  The [generalized hyperbolic fitter](research/evaluations/2026-12-28-gh.md)
  reports unbounded likelihood for every unrestricted sample and supports conditional fits.
  The [31 conditional cases](research/evaluations/2026-12-29-gh-geometry.md)
  include a second spike at sample extremes and an exact test for
  the skew t limit when only tilt is free.
  The [variance-gamma fitter](research/evaluations/2026-12-28-vg.md) adds the gamma mixing face,
  including the asymmetric Laplace location interval. Below index one
  a one-sided limit can make the likelihood unbounded at a sample
  extreme even with a finite central density
  ([#153](https://github.com/JonasMoss/univariateML/issues/153)).
  The [sinh–arcsinh normal fitter](research/evaluations/2026-12-29-sas.md)
  detects the unrestricted spike, certifies shape fits at fixed location
  and scale, and reports fitted limits for selected held-location samples
  ([#154](https://github.com/JonasMoss/univariateML/issues/154)).
  The [classical hyperbolic fitter](../univariateML-cpp/include/cppunivariate/distributions/hyperbolic/README.md)
  uses a [global search](research/evaluations/2026-12-28-hyperbolic-global.md)
  for unrestricted fits. It distinguishes [proved conditional solutions](research/evaluations/2026-12-28-hyperbolic-theory.md)
  from [numerical fits with holds](research/evaluations/2026-12-28-hyperbolic-holds.md).
  Its [boundary analysis](research/evaluations/2026-12-29-hyperbolic-geometry.md)
  gives the sampling laws of exact optimizers near normal, asymmetric
  Laplace and one-sided GIG limits.
  [Seven additions](research/evaluations/2026-12-30-seven-families.md) cover
  power-bend, Poisson–lognormal, Sichel, finite Zipf–Mandelbrot, Pearson IV,
  g-and-k and Tukey g-and-h. Both quantile families require holds for a finite fit.
  The [FKML fitter](../univariateML-cpp/include/cppunivariate/distributions/fkml/README.md)
  distinguishes [profile certificates](research/fkml/peaks.md#library-implementation)
  from estimates with only a local proof. Zero modification
  and truncation are [settings of the base families](design/modifiers.md).
  [Three teaching examples](research/evaluations/2026-12-29-teaching.md)
  cover finite nonattainment (`sinexp`), inconsistent estimation
  (`ferguson`) and an unbounded likelihood at a density pole
  (`ssqnorm`). Each requires explicit selection in `model_select()`.
- **CI.** GitHub Actions have required manual dispatch since 2026-11-06
  after the quota was spent. [#127](https://github.com/JonasMoss/univariateML/issues/127)
  tracks the hosted results. All C++ groups pass on macOS arm64, Windows 2022 and
  Ubuntu in the [run at `f863dc6ed`](https://github.com/JonasMoss/univariateML/actions/runs/53067026861).
  The [R check at `46e8c497f`](https://github.com/JonasMoss/univariateML/actions/runs/53069824871)
  failed on all three. The `mlbnbinom` example, refused with BH 1.93, and the
  Windows `betapr` and `gh` tests, broken by MinGW's `fma`, are fixed since, but the
  check has not been rerun. Still open on macOS are the `nsbeta` golden and 57
  test failures.
- **Releases.** The last CRAN version is `1.5.0`. The
  [development check](../bindings/r/cran-comments.md) covers
  `1.5.0.9000`. The [package name and reverse dependencies](roadmap/2026-11-23-revdep-and-package-name.md)
  are tracked in [#128](https://github.com/JonasMoss/univariateML/issues/128)
  ahead of [#82](https://github.com/JonasMoss/univariateML/issues/82).
- **Upstream reports.** Drafts with verified reproducers for
  [extraDistr](research/upstream/extraDistr.md) and
  [actuar](research/upstream/actuar.md) have not been posted.
