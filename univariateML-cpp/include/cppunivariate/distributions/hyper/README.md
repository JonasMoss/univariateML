---
id: hyper
inference_numeric:
  - regime: unreviewed or unavailable
    available: false
    condition: "composition or design free"
    reason: "all coefficients are integer valued; there is no continuous free inference coordinate"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#discrete-coordinates"
regularity:
  - regime: integer coefficient
    when: "free(m) || free(N) || free(k)"
    affects: [m, "N", k]
    reason: "an integer coefficient has no root-n normal limit"
    source: "dev/roadmap/2026-10-30-inference-and-dqm.md#discrete-coordinates"
name: Hypergeometric
support: {type: integer, lower: "max(0, k - (N - m))", upper: "min(k, m)", closed: [true, true]}
params:
- name: m
  symbol: 'K'
  role: successes in the population
  domain: '[0, N]'
  simulate: 5
  integer: yes
  kind: regular
- name: "N"
  symbol: 'N'
  role: population size
  domain: '[0, inf)'
  simulate: 10
  integer: yes
  kind: design
  advice: Supply N to hold the population size, or set N = NULL to estimate it. A population search may return an uncertified finite urn when the tail comparison remains open.
- name: k
  symbol: 'n'
  role: draws
  domain: '[0, N]'
  simulate: 5
  integer: yes
  kind: design
r:
  density: core_dhyper
  args: {m: m, "n": "N - m", k: k}
  sampler: stats::rhyper
  control:
    k: "Number of draws per observation; explicit `NULL` estimates it."
    "N": "Population size; explicit `NULL` estimates it."
    m: "Number of successes `m` in the population; `NULL` (the default) estimates it."
log_density: "loggamma(m + 1) - loggamma(x + 1) - loggamma(m - x + 1) + loggamma(N - m + 1) - loggamma(k - x + 1) - loggamma(N - m - k + x + 1) - loggamma(N + 1) + loggamma(k + 1) + loggamma(N - k + 1)"
limits:
  - name: degenerate
    firmness: proved
    when: 'As $N\to\infty$ with positive $K$ and $n$ held, the law tends to a point mass at zero.'
    detect: All observations are zero, only $N$ is free, and the held counts $K$ and $n$ are positive.
    status: AllZero
    detect_firmness: proved
    proof: ["UnivariateML.Hypergeometric.population_zero_escape"]
    detect_proof: ["UnivariateML.Hypergeometric.population_zero_escape"]
    fixed: [k, m]
  - model: binom
    firmness: proved
    when: 'One design count stays fixed while $N$ grows and the other design count divided by $N$ tends to the fitted success probability'
    detect: The rational slice comparison proves a binomial face strictly exceeds every admissible finite urn and reaches the supremum
    status: Limit
    detect_firmness: proved
    proof: ["UnivariateML.HX1Hyper.all_free_comparison"]
    detect_proof: ["dev/research/evaluations/2026-11-30-hyper-cert-report.md#fixed-design-population-tail"]
  - model: pois
    firmness: proved
    when: 'Both design counts and $N$ diverge with $Kn/N$ tending to the fitted Poisson rate'
    detect: With all counts free, the growing corner and every retained design slice fall below the fitted Poisson height
    status: Limit
    detect_firmness: proved
    proof: ["UnivariateML.HX1Hyper.all_free_comparison"]
    detect_proof: ["dev/research/evaluations/2026-11-30-hyper-cert-report.md#poisson-corner"]
references:
  - "Johnson, N. L., Kemp, A. W., and Kotz, S. (2005). Univariate Discrete Distributions (3rd ed.). Wiley. doi:10.1002/0471715816."
  - "Wang, W. (2015). Exact optimal confidence intervals for hypergeometric parameters. Journal of the American Statistical Association, 110(512), 1491-1499. doi:10.1080/01621459.2014.966191."
fit_args:
  'N': 50
  k: 10
examples: |
  set.seed(1)
  x <- rml(200, mlhyper())
  mlhyper(x, N = 10L, k = 5L)

summary: The hypergeometric distribution counts marked items in sampling without replacement from a finite population.
existence:
  uniqueness: unknown
  statement: >-
    With all three counts free, constants attain likelihood one and
    mixed binary samples attain on two count-ratio relations.
    A finite comparison procedure determines the maximizing set for every
    other sample on the unrestricted integer model. With $N$ held, every
    feasible sample has a finite maximum, and distinct count vectors may tie. With $K$
    and $n$ held positive and only $N$ free, a finite maximum exists
    exactly when some observation is positive. With either held count
    zero, compatible all-zero data leave $N$ unidentified. With only
    $K$ or only $n$ held, a candidate strictly above the corresponding
    binomial supremum ensures finite attainment. With all counts held,
    there is only likelihood evaluation.
  reason: >-
    A held population gives a finite feasible integer grid. With positive
    $K,n$ held, the adjacent-population likelihood ratio is eventually
    below one if the empirical mean is positive. For all-zero data the
    likelihood instead increases strictly to one. Joint population
    searches use binomial and Poisson tail bounds to reduce the comparison
    to finitely many design slices. The fitter certifies the comparison
    when it closes within the work limit.
classification: classical
classification_reason: A standard model for success counts in finite-population sampling without replacement.
aliases: []
key_references:
- 1

group: finite sampling
construction:
- base
relations: {}
fit:
  method: integer-search
  certified: partial
  note: 'hyper/README.md, Details; hyper/mle.hpp (public fitter and held overloads); hyper/test.cpp: Supported one-coordinate
    integer fits use exact signs or enclosures; joint fits compare a finite
    profile grid with the relevant faces. A strict refutation survives an unfinished search.'
areas:
- sampling and quality control
---


The hypergeometric distribution counts successes in $n$ draws without
replacement from a population of $N$ items containing $K$ successes.
Observations are independent repetitions with the population restored
between repetitions.

## Correct rounding research

[Exact urn winners and Lean checks for all nine fits](../../../../../dev/validation/rounding/native/urn64.md)
describes a separate research pilot for [#90](https://github.com/JonasMoss/univariateML/issues/90).

## Details

Holding the population and draw count estimates its integer composition.
Holding the composition and draw count instead estimates population size,
as in capture-recapture sampling. The likelihood is symmetric in $K$ and
$n$, so holding composition and population gives the corresponding draw-count
fit. Each one-coordinate likelihood is unimodal on its feasible integers.
Two adjacent maxima can tie, and zero draws or zero successes can leave a
coefficient unidentified. A single draw gives a Bernoulli law on the grid
$K/N$.

A known population also permits joint estimation of composition and draw
count by finite enumeration. Holding only the draw count, or only the
composition, requires a population search with a binomial limiting model.
When all counts are free, Poisson limits must also be compared. The
[family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-binomial.md)
and the bounds below explain these distinctions. The exact grid-and-residue procedure classifies the unrestricted integer
model, including finite ties and escapes. The bounded fitter implements
the comparisons described below.
[Lean all-free comparison](../../../../../dev/lean/UnivariateML/Family/HX1Hyper.lean)

## R notes

The coefficients are `m` ($K$), `N` and `k` ($n$). Supply `N` and `k` for
the usual composition fit. Explicit `NULL` requests estimation of either
design count, including joint estimation of all three. Supplying all three
evaluates the likelihood. The `fixed` attribute records all supplied
coefficients, including designs; a one-coordinate fit has one degree of
freedom and a fully specified fit has zero. The reference receives
`n = N - m`, which is not a separate coefficient.

One-coordinate fits return the smaller count for an exact adjacent tie
and the lower endpoint of a flat count range. Certified finite joint
comparisons select the first maximizer lexicographically in `(m, N, k)`.
The typed set contains all certified co-winners, including both label
orientations. For mixed binary data with empirical success fraction `a/d`
in lowest terms the all-free set consists of `(1, jd, ja)` and
`(ja, jd, 1)`. With one draw held, the returned population on the
count-ratio relation is the sample size.
All counts must be below $2^{53}$, the exact whole-number range in double
precision. The support check uses integer counts and stops if the smallest
compatible population exceeds that range. With all observations zero,
holding either design count at $2^{53}-1$ forces the same population and
the other design count zero, giving a unique atom.
To hold the failure count instead of the success count, fit `k - x`
with `m` set to the known failure count. For the growing-population
binomial limit use `mlbinom(x, size = k)`; fully free designs may also
approach `mlpois`. A proved winning face gives the corresponding model
recommendation.

## Decision history

### Integer grids and population certificates (2026-11-01)

With `N` held, the feasible ordered grid has `m >= max(x)` and
`max(x) <= k <= N-m+min(x)`. Symmetry lets the fitter use one orientation
and restore its swap. A nonflat composition slice has at most two
adjacent winners. Grid heights use ordinary likelihoods. A near-full
design can be evaluated using the shorter product for the omitted draws.

### Growing-population bound (2026-11-01)

For fixed positive `k` (or fixed `m` by symmetry), put
`c_N(t) = sum_{j=0}^{t-1} log(1-j/N)` and `p=m/N`. For `N >= k`,
the hypergeometric mass divided by the binomial mass with size `k` and
probability `p` is
`exp(c_m(x)+c_{N-m}(k-x)-c_N(k))`, with zero factors interpreted by
continuity. Since each numerator correction is at most zero, for `h`
observations the profile at size `N` is at most
`B_k - h*c_N(k)`, where `B_k` is the maximised binomial log likelihood
at `p = mean(x)/k`. The correction is nonnegative, decreases in `N`,
and tends to zero. Thus a finite likelihood strictly above `B_k` gives
an eventual cutoff: enumerate every feasible smaller population and stop
when this upper bound is strictly below that candidate. For `k=0` the
model is the zero point mass; the symmetric statement holds for `m=0`.

With both design counts free and at least `S > max(x)`, the uniform
Poisson envelope is `Q - 3*sum(x)*log(1-max(x)/S)`, where `Q` is the
fitted Poisson log likelihood. The same bound covers binomial faces of
size at least `S`.
[Envelope derivation](../../../../../dev/research/evaluations/2026-11-01-hyper-free-report.md#uniform-poisson-envelope)

For an interior face probability `p=mean(x)/k`, the first-order coefficient
in `t=1/N` at the face is one half of the sum over observations of
`k*(k-1) - x*(x-1)/p - (k-x)*(k-x-1)/(1-p)`.
Its sign diagnoses the local direction at the face; it is not a global
search certificate. The symmetric formula applies with `m` held.

### Exact likelihood comparisons (2026-11-30)

The fitter profiles composition with the unimodal adjacent ratio.
It brackets log likelihoods and uses exact cross-products for overlapping
rational comparisons, including ties across different design orbits.
The closed-form fitted Poisson log likelihood is enclosed directly.

A fixed-size population slice uses the first-order coefficient above
and an explicit quadratic upper remainder. When the held-design slope
enclosure contains zero, the exploratory search looks for a finite point
above the face before the certificate starts the population scan.
The all-free comparison also
uses the signed growing-corner expansion at or above Poisson dispersion.
At exact equidispersion the normalized quadratic term is stationary at
the fitted Poisson rate. The fitter preflights the population work for the
last retained slice before starting an equidispersed Poisson comparison.
Constant, saturated two-cell and exactly binomial histograms have
direct certificates.

The certificate has a separate limit of `10^7` factor, profile and
integer-multiplication work units, with no fixed 100,000 observation or
design cutoff. The exploratory search supplies an uncertified result when
the comparison or its complete set exceeds the available work or
representation. A strictly better urn proved during the scan can replace
the exploratory choice. The large-count search can instead seed an
unvisited design when the certificate has excluded its first choice.
[Proofs and replay](../../../../../dev/research/evaluations/2026-11-30-hyper-cert-report.md)

## Exploring past the exact grids

When the exact grid or the certificate cannot finish, `explore.hpp` proposes
an urn. A good urn has fitted mean $mk/N$ near the sample mean, so the
search follows that ridge. It takes geometrically spaced populations up to
$10^{12}$, places the smaller design on the ridge, profiles the larger one by
its unimodal likelihood ratio and climbs from the separate local peaks. The
number of cell evaluations is bounded by a fixed limit. The same pass
evaluates the Poisson limit and the binomial limits along the ridge.

An urn from this pass is never certified. It is returned as an uncertified
estimate only when it beats the best limit visited or equals it to a relative
$10^{-9}$ in likelihood, with the limit listed beside it. If a limit is higher,
the fit stops with that limit and the urn as evidence, and an exhausted
certificate is reported as a budget stop.

## Stop details

Certified escapes carry the named face and its fitted coefficients. If the
certificate proves that the exploratory urn loses to a reachable face
before resolving the global comparison, the stop carries both the face
and the rejected urn. The global likelihood upper bound remains infinite.

### Extreme d/p/q arithmetic

The log mass is minus a sum of four nonnegative deviance terms with the common deviation $(xN-mk)/N$, plus half logs and Stirling remainders. Each tail is summed outward from the argument on its lighter side: exact mass ratios with a geometric bound, or Gauss quadrature with Euler-Maclaurin end corrections where the standard deviation is large. Cost no longer grows with the support, and tails far below the double range keep their logs. A symmetric law cut at its centre returns exactly one half. See the [table-law note](../../../../../dev/research/evaluations/2026-12-22-count-table-tails.md).

The quantile takes safeguarded Newton steps on the supplied probability scale and returns the first attained cell. The sampler retains its cumulative transform and primitive RNG stream.
