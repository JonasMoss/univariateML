# univariateML 1.5.0.9000 (development version)

## Preparing for 2.0

The package has 105 base fitters, including `mlfkml()`, `mlqgauss()`,
`mlhyperbolic()` and `mlsas()`. With no data, a fitter constructs a
distribution using its documented defaults and any named coefficients.
For example, `rml(100, mlnorm())` draws 100 standard normal observations.
With data and every coefficient held, the fit evaluates the likelihood
with zero estimated parameters.

`ml_distributions` holds the density, distribution function, quantile
function, sampler and support of every family, for parameters you choose
and without fitting. For example, `ml_distributions$gumbel$d(1, mu = 0,
sigma = 1)` is a Gumbel density, and `ml_distributions$pois$d(0:3, lambda = 2,
zero = "inflated", pi = 0.3)` a zero-inflated Poisson probability. Each
entry also says which fits can exist for given holds (`can_fit`) and which
parameters move the support (`support_parameters`). See `?ml_distributions`.

`dfbeta()` gives the influence of each observation on the estimates, from one
fit or, with `type = "exact"`, from refits without each observation.

## Migrating from CRAN 1.5.0

* Building the package now requires C++17, Rcpp and BH. R must be at
  least 3.5. The package no longer includes the `abalone` data or
  the copula vignette. Use `dml()`, `pml()`, `qml()` and `rml()` with
  a fit. Changes to the underlying samplers can change simulated
  values even with the same seed.
* `mlgamma()`, `mlinvweibull()` and `mlllogis()` report `scale`.
  Convert a former rate with `scale = 1 / rate`. For example, read
  the gamma rate as `1 / fit[["scale"]]`. `mlexp()` still uses `rate`.
* `mlburr()`, `mlinvburr()`, `mlbetapr()` and `mlparalogis()` estimate
  an additional scale. Supply `scale = 1` to fit the previous
  unit-scale family. Use `mlfatigue(x, mu = 0)` for the previous
  threshold. The threshold must now be specified.
* For binomial data supply the number of trials, as in
  `mlbinom(x, size = 10)`. Use `size = NULL` to estimate the size.
  Check each fitter's help for required design parameters. With a
  coefficient held fixed, the fit includes it in the `fixed` attribute
  and excludes it from the parameter count for AIC and BIC.
* For downstream code, `univariateML_metadata[[id]]$density` and the
  `density` attribute of a fit name the density in `ml_distributions`, as in
  `"univariateML::ml_distributions$norm$d"`. They can be parsed and
  evaluated, but are no longer short labels. Use the `ml` column of `model_select(x, return = "all")` for the short
  model identifier. Read the support type and bounds from
  `univariateML_metadata[[id]]$support$type` and
  `univariateML_metadata[[id]]$support$bounds`, where `id` is the
  fitter name, such as `"mlnorm"`. Bounds can depend on coefficients.
  Check condition classes instead of matching the text of errors.

## Numerical controls

* Supply `tol` and `iterlim` by name where supported. Replace `reltol`,
  `abstol` and `gradtol` with `tol`. The new tolerance measures accuracy
  in each free coefficient. A previous gradient or objective tolerance
  need not give the same accuracy.
* The default target for coefficient `i` is an error at most
  `tol * max(abs(theta[i]), s[i])`, with `tol = 1e-10` and `theta` the
  maximizing vector. The scale floor `s[i]` is one unless the family
  uses a natural scale, such as a fitted scale for a location. Meeting
  the local accuracy target alone does not establish global optimality.
* `iterlim` sets the work budget and keeps its family-specific default.
  Some exact searches accept only `iterlim`. Closed-form fits may need
  neither control. Remove starting-value arguments such as `shape0`,
  `shape10`, `shape20`, `scale0`, `lambda0` and `a0`, and the obsolete
  `epsilon` argument to `mlpower()`. Supplying the coefficient name
  itself holds that coefficient fixed.
* `model_select()` forwards numerical controls only to fitters that
  accept them. A larger set of candidates can change the winning model.

## Fit results and failures

* Check `attr(fit, "certified")` for a global certificate and
  `attr(fit, "unique")` for uniqueness. An accurate candidate may be
  returned with `certified = FALSE` when a comparison is inconclusive.
  The two flags appear in printed summaries and model selection tables.
* `unique` is `TRUE` for a single maximizer, `FALSE` for proved
  multiplicity and `NA` when the answer is unknown. Even a certified
  likelihood value can have unknown multiplicity. Use
  `isTRUE(attr(fit, "unique"))` before inference. Model selection accepts
  all three values.
* For `unique = FALSE`, `attr(fit, "maximizer_set")` describes the full
  set, which can be infinite. The first row of `attr(fit, "maximizers")`
  repeats the returned coefficients. Further rows show representatives.
  `attr(fit, "candidates")` records comparison evidence.
* Catch `univariateML_stop` and inspect `kind` and `reason`. The fit
  kinds are `limit` (a limiting model), `nomle` (proved nonexistence),
  `budget` (work cap), `unresolved` (inconclusive comparison without
  a returnable estimate), `numerical`, `invalid` and `unsupported`.
  A limit decided by a likelihood margin has `certified = FALSE`.
  Numerical stops distinguish an unattainable tolerance from poor
  conditioning via `univariateML_tolerance` and
  `univariateML_conditioning`.
* When no model can be selected, `univariateML_select_failed` carries
  a named `failures` list. See `?univariateML_outcomes` for the
  condition classes and reasons.

## Migrating zero and truncation modifiers

Use the exact argument names `zero` and `truncate` on eligible base
fitters. The 16 former standalone names below have no aliases. Of
these, CRAN 1.5.0 exported `mlzip` and `mlzipf`. The other names were
used in development. In each replacement, `x` is the sample.

- `mltbinom`: `mlbinom(x, truncate = c(max(0, floor(a) + 1), floor(b)), size = ...)`.
- `mltnorm`: `mlnorm(x, truncate = c(a, b))`.
- `mltpois`: `mlpois(x, truncate = c(max(0, floor(a) + 1), floor(b)))`.
- `mlzipf`: `mlzeta(x, truncate = c(1, N))`.
- `mlzib`: `mlbinom(x, zero = "inflated", size = ...)`.
- `mlzinb`: `mlnbinom(x, zero = "inflated")`.
- `mlzip`: `mlpois(x, zero = "inflated")`.
- `mlzmbinom`: `mlbinom(x, zero = "modified", size = ...)`.
- `mlzmgeom`: `mlgeom(x, zero = "modified")`.
- `mlzmlogarithmic`: `mllgser(x, zero = "modified")`.
- `mlzmnbinom`: `mlnbinom(x, zero = "modified")`.
- `mlzmpois`: `mlpois(x, zero = "modified")`.
- `mlztbinom`: `mlbinom(x, zero = "truncated", size = ...)`.
- `mlztgeom`: `mlgeom(x, zero = "truncated")`.
- `mlztnbinom`: `mlnbinom(x, zero = "truncated")`.
- `mlztpois`: `mlpois(x, zero = "truncated")`.

The retained window is closed. Old strict integer bounds `(a,b]` map to
`[max(0,floor(a)+1),floor(b)]`. Infinite endpoints remain unbounded. Free
old bounds map to `NA` endpoints, and free binomial size requires explicit
`size = NULL`. Normal bounds keep their values. Old Zipf `N` becomes the upper
window endpoint (`NA` when estimated). The fit stores bounds as attributes.
For zero-modified logarithmic fits, old `prob` is now `theta`. All other parent
and zero-atom coefficient names are retained.

Finite zeta windows allow every finite real exponent, including negative `s`.
Uniformity is `s = 0`. Endpoint-only samples can have an infinite-exponent
point-mass supremum. The old nonnegative-shape Zipf boundary claim does not
apply to this wider domain. To reproduce the old data-free Zipf default use
`mlzeta(s = 1, truncate = c(1, 10))`.

## Further changes

* The set of base fitters grew from 42 to 105. Additions include
  generalized extreme value and Pareto models, discrete normal and
  gamma models, the Conway–Maxwell families and the generalized
  beta families. See `univariateML_models` for the full list.
* By default `model_select()` excludes the teaching counterexamples and
  families that can never be fitted with the coefficients you hold, such as
  g-and-k with nothing held. It tries them when you hold a coefficient that
  allows a fit, or name them in `models`.
* Fits on an imposed fitting boundary can raise
  `univariateML_restricted`. See the fitter's help for details.
  When several locations maximize the likelihood, for instance in
  some Cauchy samples, the returned coefficients give one representative.
* `mlpower()` places the upper endpoint at the sample maximum when
  estimated. `mllomax()` now checks for an interior maximum even when
  the moment test at the exponential limit would reject a fit.
* Two fits can change even under the old parameter restrictions.
  The unit-scale inverse Burr fit uses the reciprocal observations.
  The Birnbaum–Saunders shape estimate now includes the missing
  subtraction of two under the square root.
* `confint.univariateML()` warns when standard regularity conditions
  fail or have not been established at the fit. It now honours
  `Nreps` for bootstrap draws. The named `reps` alias takes precedence
  if both are supplied.

# univariateML 1.5.0

* Added distribution families, CDF and quantile plots, model
  attributes on fitted objects and table output in `model_select()`.
