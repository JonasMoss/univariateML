# Native binary64 coverage

[Handbook](README.md) · [Roadmap](roadmap.md)

Across the C++ research pilots, **52 configurations across 31 families**
have native code and a Lean route for checking individual results.
Only the U1 rows use a common portable certificate format.

| Interface | Additional configurations | Cumulative configurations | Cumulative families |
| --- | ---: | ---: | ---: |
| [fit64.hpp](../validation/rounding/native/fit64.hpp) with U1 replay | 37 | 37 | 21 |
| [Standalone U1 producer](../validation/rounding/certificates/README.md) only | 8 | 45 | 28 |
| [count64.hpp](../validation/rounding/native/count64.md) | 2 | 47 | 29 |
| [kumar64.hpp](../validation/rounding/native/kumar64.md) | 3 | 50 | 30 |
| [lomax64.hpp](../validation/rounding/native/lomax64.md) | 2 | 52 | 31 |

The count pilot adds joint negative binomial (already present with size
held) and joint Poisson–inverse Gaussian. Its interior search limits the
count histogram and output range. The Kumaraswamy pilot fits both shapes
or holds either one. Its Lean checks use fresh Python witnesses for the
C++ words and include second-shape overflow. The Lomax pilot holds either
rate or shape and checks rate midpoints exactly with shape held. The [proof inventory](proof-status.md)
details what acceptance proves. No row establishes correctness of compiled
C++ or success within budget on every input.

## Common header and U1

The [C++17 research pilot](../validation/rounding/native/fit64.hpp) exposes
**37 fitting configurations across 21 families**. Each configuration fixes
a family and the set of coefficients to estimate. Changing the value of a
held parameter leaves that count unchanged. Calls through this header belong to
`certified64`. The installed C++ and R fitters retain their
[existing accuracy contract](../design/accuracy-contract.md).

The [portable certificate replay](../validation/rounding/certificates/README.md)
covers **45 configurations** in a separate Lean process. These include
all 37 configurations in the header-only fitter. The standalone C++
producer adds joint Cauchy, fixed-cutoff Huber, joint Gompertz and five
models with held shapes. These eight
routes require Lean acceptance before either word can be used.
Replay uses the original sample and held words.
The producer can still defer on individual samples.
The [eight rational searches](../validation/rounding/native/rational64.md) matched independent Python arithmetic and Lean replay on 206 requests.

| Method | Two free | One free, another held | Single-parameter family | Total |
| --- | ---: | ---: | ---: | ---: |
| Enclosures or signs at cuts | 5 | 10 | 0 | 15 |
| Fixed-width integer comparisons | 2 | 8 | 4 | 14 |
| [Rational score cuts](../validation/rounding/native/rational64.md) | 3 | 5 | 0 | 8 |
| **Total** | **10** | **23** | **4** | **37** |

The eight rational calls cover Cauchy, half-Cauchy, location-scale Student, standardized
Student, half-Student and Birnbaum–Saunders. Their exact arithmetic has
explicit work limits. A budget failure returns no coefficients.

## Additional standalone C++ certificate producers

The [U1 protocol](../validation/rounding/certificates/FORMAT.md) has eight
further two-free-parameter configurations. Joint Cauchy adds a second
configuration for an existing family. The other seven are new families.
This gives **45 U1 configurations across 28 families**. The table above
counts the header-only API separately.

| Request | Fixed words in order | Free words in order |
|---|---|---|
| `cauchy` | None | location, scale |
| `huber` | cutoff | location, scale |
| `gompertz` | None | initial hazard, growth |
| `gb2` | shape1, shape3 | shape2, scale |
| `fpareto` | shape1, shape3, minimum | shape2, scale |
| `burr`, `invburr` | shape1 | shape2, scale |
| `pareto4` | shape1, minimum | shape2, scale |

[Reproduce the trial](../validation/rounding/certificates/README.md#six-additional-joint-fits)
for the per-family results and limits.

## Calls using family and free-parameter selectors

Read each populated cell as one call. The pair column gives output order for
`fit(x, Family::F)`. For `fit_held(x, Family::F, Free::P, fixed)`, the column
names the **free** selector P. Each entry gives the returned coefficient
followed by the parameter whose value is passed in `fixed`. A dash means
the API has no such fit.

| Family F | Pair | Center | Spread | Shape |
| --- | --- | --- | --- | --- |
| [Weibull](../validation/rounding/profiles.md) | shape, scale | scale given shape | — | shape given scale |
| [Gumbel](../validation/rounding/profiles.md) | mu, sigma | mu given sigma | sigma given mu | — |
| [Frechet](../validation/rounding/profiles.md) | lambda, sigma | sigma given lambda | — | lambda given sigma |
| [Logistic](../validation/rounding/logistic.md) | location, scale | location given scale | scale given location | — |
| [LogLogistic](../validation/rounding/llogistic.md) | shape, scale | scale given shape | — | shape given scale |
| [Normal](../validation/rounding/exact.md) | mean, sd | mean given sd | sd given mean | — |
| [HalfNormal](../validation/rounding/exact.md) | mu, sigma | mu given sigma | sigma given mu | — |
| [Laplace](../validation/rounding/conditional.md#fixed-locations) | — | — | sigma given mu | — |

Fréchet always holds the threshold mu fixed. Append it as the last argument
to either call. The default zero gives inverse Weibull, already counted in
the Fréchet row. Here lambda means shape and sigma means scale. For the
translated half-normal, mu is the lower endpoint. No call estimates a
Fréchet threshold or a Laplace location.

The first five rows use [joint enclosures](../validation/rounding/native/certification64.md)
and [held-fit signs](../validation/rounding/held.md). The last three rows
use [integer comparisons](../validation/rounding/native/exact64.md), as do
all seven calls below.

## Dedicated calls

Real samples `x` and real holds use finite binary64 values. A count sample
`k` uses `Counts`, a span of signed 64-bit integers. Preserve the integers
even above the consecutive integer range of binary64.

| Call | Returned | Held |
| --- | --- | --- |
| `fit_exponential(x)` | rate | — |
| `fit_rayleigh(x)` | sigma | — |
| `fit_counts(k, CountFamily::Poisson)` | lambda | — |
| `fit_counts(k, CountFamily::Geometric)` | probability | — |
| `fit_binomial(k, size)` | probability | integer size |
| `fit_negative_binomial(k, size)` | probability | binary64 size, possibly fractional |
| `fit_discrete_laplace(k, location)` | scale | integer location |

The [implementation](../validation/rounding/native/exact64.hpp) accepts
signed discrete Laplace observations. All other count samples must be
nonnegative. Both binomial calls in this header require a fixed size.

## Evidence by configuration

Use the [proof inventory](proof-status.md) for the hypotheses behind
these entries and the [replay results](benchmarks.md) for observed outcomes.

| Native scope | How equality at a cut is handled | Lean rounding coverage |
| --- | --- | --- |
| Joint normal | Integer comparisons settle equality | Both words and outcome from the sample alone |
| Two held normal fits and three translated half-normal fits | Signed mean, observed minimum or squared cuts | Sample and holds determine the full outcome |
| Exponential and Rayleigh | Ratio and squared cuts | Unique fits, invalid inputs, exponential escape to infinite rate and Rayleigh ties |
| Poisson, geometric and held-size binomial | Ratios from integer counts | Full outcome including zero-size multiplicity and probability domain flags |
| Held-location Laplace, discrete Laplace and held-size negative binomial | Integer comparisons | [Executable Lean proofs and replay](../validation/rounding/native/exact64.md#final-three-configurations) |
| Joint Weibull | Enclosures can defer. The general scale midpoint exclusion uses real Schanuel. | [Joint binary64 witness checker](../validation/rounding/profiles.md#lean-weibull-replay) |
| Joint Gumbel and fixed-threshold Fréchet | Enclose both coordinates. An inconclusive cut can require refinement. | [Joint binary64 witness checkers](../validation/rounding/profiles.md#lean-gumbel-and-frechet-replay) |
| Joint logistic and log-logistic | Pair sums settle logistic location ties. Pair products can certify log sample symmetry. | [Joint rectangle checkers](../validation/rounding/logistic.md#lean-rectangle-replay) |
| Ten held profile fits | Strict signs at public cuts, plus exact reflection for logistic location | [All ten conditional checkers](../validation/rounding/held.md#lean-held-replay) |

## What a certified header result guarantees

Only [`Certified`](../validation/rounding/native/result64.hpp) carries
coefficients. The [pilot contract](../validation/rounding/README.md#decision-order)
requires nearest-even rounding of every free coordinate of the same global
fit. Check `in_domain` separately. A positive sd can round to zero.
An unsupported environment or inconclusive enclosure can give `Unresolved`.
The [exact-fit outcomes](../validation/rounding/native/exact64.md) also
distinguish ties, unattained limits and overflow. For example, a zero in
an otherwise positive Rayleigh sample gives `Multiple`.

Coverage records implemented calls. The [joint normal Lean certificate](../validation/rounding/native/exact64.md#lean-coverage)
covers the executable model, including the outcome and domain flag.
The theorem leaves compiled C++ execution, log likelihood rounding and
inference outside its scope.

## Where to extend coverage

The [base existence atlas](../research/existence-atlas/atlas.csv) lists
88 family IDs. In addition to the 31 above, `invweibull` uses the
zero-threshold Fréchet calls, leaving **56 IDs without a native route**
in this inventory. A family counts as soon as one configuration is covered.
For example, free-size binomial and free-threshold Fréchet remain outside
the pilot. The atlas includes all-held rows and uses different groupings
of holds, so its row count is unsuitable as a configuration denominator.

For [#90](https://github.com/JonasMoss/univariateML/issues/90), the
following order prioritizes reuse of existing arithmetic and evidence.
The linked Python verifiers provide reference cases and comparisons.

| Priority | Families or configurations | Main work |
| --- | --- | --- |
| Exact arithmetic | [Inverse exponential and inverse Gaussian](../validation/rounding/exact.md) | Four configurations share reciprocal sums. Bound denominator growth and test zero residuals before dividing. |
| Endpoints | [Uniform](../../univariateML-cpp/include/cppunivariate/distributions/unif/README.md) and [discrete uniform](../../univariateML-cpp/include/cppunivariate/distributions/dunif/README.md) | Return observed extremes where free. Equal endpoints are allowed only in the discrete law. Preserve integer endpoints exactly. |
| Logs and scalar cuts | [Pareto and power](../validation/rounding/transformed.md#pareto-and-power), [logarithmic series](../validation/rounding/scores.md#positive-integer-counts) | Combine exact endpoint or rational comparisons with bounded logarithms. Keep count inputs as integers. |
| Transformed moments | [Log-normal and logit-normal](../validation/rounding/transformed.md#normal-transforms) | Bound centered log gaps near coincident data and prove exact symmetry cases. Rounding transformed observations first changes the target. |
| Shared special functions | [Gamma, inverse gamma, log-gamma and Nakagami](../validation/rounding/transformed.md#four-gamma-fits), [transformed gamma](../validation/rounding/conditional.md), [beta](../validation/rounding/scores.md#beta) and [fixed beta transforms](../validation/rounding/beta_transfers.md) | A checked digamma enclosure would serve several shape scores. Joint beta further needs a two-dimensional inclusion argument. |

Some families need separate treatment even when a held fit is simple.
[Joint Lomax](../research/lomax-rounding.md) requires comparing all
stationary peaks and the exponential limit. A local root certificate
alone would leave global optimality unresolved. For other IDs, consult
the atlas for the specific holds before choosing a rounding method.

## Checking the inventory

Run `python3 dev/correct-rounding/inventory.py` from the repository root
to reproduce the totals and print the remaining IDs. It reads the U1
request table and atlas. The producer-only tokens and separate pilot
configurations are explicitly listed in the script. This is a documentation
cross-check, independent of the implementation tests.

When adding a mask, update the selector table or dedicated calls and the
totals above. Match the [profile dispatch tests](../validation/rounding/native/check_certification64.cpp)
and [exact test driver](../validation/rounding/native/check_exact64.cpp)
to the public calls. The latter uses IDs 0–13 for fits and ID 14 for
accumulator diagnostics. Replay the [profile checks](../validation/rounding/native/certification64.md#reproduce)
and [integer checks](../validation/rounding/native/exact64.md#reproduction)
under their stated compiler and arithmetic assumptions.
