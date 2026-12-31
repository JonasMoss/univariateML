# Native binary64 coverage

[Handbook](README.md) · [Roadmap](roadmap.md)

Across the C++ research pilots, **222 configurations across 87 families**
have native code. **167 configurations** have a Lean route for checking
individual results. For CMP and CMB the interior replay covers integer
dispersion; noninteger dispersion has none (#90). Both GPD fits support arbitrary held shapes. GEV location has replay only at shape −1.
All 55 configurations without Lean numerical replay use [FLINT Arb](../validation/rounding/native/arb64.md).
Only the U1 rows use a common portable certificate format.

| Interface | Additional configurations | Cumulative configurations | Cumulative families |
| --- | ---: | ---: | ---: |
| [fit64.hpp](../validation/rounding/native/fit64.hpp) with U1 replay | 37 | 37 | 21 |
| [Standalone U1 producer](../validation/rounding/certificates/README.md) only | 8 | 45 | 28 |
| [count64.hpp](../validation/rounding/native/count64.md) | 2 | 47 | 29 |
| [kumar64.hpp](../validation/rounding/native/kumar64.md) | 3 | 50 | 30 |
| [lomax64.hpp](../validation/rounding/native/lomax64.md) | 2 | 52 | 31 |
| [inverse64.hpp](../validation/rounding/native/inverse64.md) | 4 | 56 | 33 |
| [uniform64.hpp](../validation/rounding/native/uniform64.md) | 6 | 62 | 35 |
| [power64.hpp](../validation/rounding/native/power64.md) | 6 | 68 | 37 |
| [logtransform64.hpp](../validation/rounding/native/logtransform64.md) | 6 | 74 | 39 |
| [lgser64.hpp](../validation/rounding/native/lgser64.md) | 1 | 75 | 40 |
| [gamma64.hpp](../validation/rounding/native/gamma64.md) | 12 | 87 | 44 |
| [beta64.hpp](../validation/rounding/native/beta64.md) | 3 | 90 | 45 |
| [betatransfer64.hpp](../validation/rounding/native/betatransfer64.md) | 15 | 105 | 48 |
| [trgamma64.hpp](../validation/rounding/native/trgamma64.md) | 2 | 107 | 50 |
| [powergamma64.hpp](../validation/rounding/native/powergamma64.md) | 4 | 111 | 50 |
| [burrrate64.hpp](../validation/rounding/native/burrrate64.md) | 2 | 113 | 50 |
| [gompertzheld64.hpp](../validation/rounding/native/gompertzheld64.md) | 2 | 115 | 50 |
| [doublepareto64.hpp](../validation/rounding/native/doublepareto64.md) | 2 | 117 | 51 |
| [yule64.hpp](../validation/rounding/native/yule64.md) | 1 | 118 | 52 |
| [zeta64.hpp](../validation/rounding/native/zeta64.md) | 1 | 119 | 53 |
| [invpareto64.hpp](../validation/rounding/native/invpareto64.md) | 2 | 121 | 54 |
| [pareto264.hpp](../validation/rounding/native/pareto264.md) | 2 | 123 | 55 |
| [dnorm64.hpp](../validation/rounding/native/dnorm64.md) | 1 | 124 | 56 |
| [dgamma64.hpp](../validation/rounding/native/dgamma64.md) | 1 | 125 | 57 |
| [dweibull64.hpp](../validation/rounding/native/dweibull64.md) | 1 | 126 | 58 |
| [cmp64.hpp](../validation/rounding/native/cmp64.md) | 1 | 127 | 59 |
| [cmb64.hpp](../validation/rounding/native/cmb64.md) | 1 | 128 | 60 |
| [pareto364.hpp](../validation/rounding/native/pareto364.md) | 3 | 131 | 61 |
| [paralogis64.hpp](../validation/rounding/native/paralogis64.md) | 4 | 135 | 63 |
| [paralogis_shape64.hpp](../validation/rounding/native/paralogis_shape64.md) | 2 | 137 | 63 |
| [urn64.hpp](../validation/rounding/native/urn64.md) | 9 | 146 | 65 |
| [betacount64.hpp](../validation/rounding/native/betacount64.md) | 7 | 153 | 67 |
| [ged64.hpp](../validation/rounding/native/ged64.md) | 3 | 156 | 68 |
| [foldnorm64.hpp](../validation/rounding/native/foldnorm64.md) | 2 | 158 | 69 |
| [triang64.hpp](../validation/rounding/native/triang64.md) | 3 | 161 | 70 |
| [extremevalue64.hpp](../validation/rounding/native/extremevalue64.md) | 6 | 167 | 72 |
| [gengamma64.hpp](../validation/rounding/native/gengamma64.md) | 3 | 170 | 73 |
| [sgomp64.hpp](../validation/rounding/native/sgomp64.md) | 3 | 173 | 74 |
| [skellam64.hpp](../validation/rounding/native/skellam64.md) | 3 | 176 | 75 |
| [weibullextra64.hpp](../validation/rounding/native/weibullextra64.md) | 8 | 184 | 77 |
| [skewged64.hpp](../validation/rounding/native/skewged64.md) | 6 | 190 | 79 |
| [sstd64.hpp](../validation/rounding/native/sstd64.md) | 3 | 193 | 80 |
| [sn64.hpp](../validation/rounding/native/sn64.md) | 5 | 198 | 81 |
| [st64.hpp](../validation/rounding/native/st64.md) | 3 | 201 | 82 |
| [bhatt64.hpp](../validation/rounding/native/bhatt64.md) | 5 | 206 | 83 |
| [emg64.hpp](../validation/rounding/native/emg64.md) | 3 | 209 | 84 |
| [nig64.hpp](../validation/rounding/native/nig64.md) | 3 | 212 | 85 |
| [slash64.hpp](../validation/rounding/native/slash64.md) | 3 | 215 | 86 |
| [tlambda64.hpp](../validation/rounding/native/tlambda64.md) | 7 | 222 | 87 |

Bhattacharjee fits location or scale or both at fixed half-width and
covers two free-width cases where zero width wins. EMG frees a single
coordinate. NIG holds scale and location. Slash fits scale, location
for narrow samples, and both for balanced pairs. Tukey lambda has
restricted cases for every nonempty free subset. Lean covers all seven subsets
for finite outputs under the same sample and shape restrictions. The
all-free case requires two distinct values with equal counts.

The three standardized skew families hold skew and any shape parameter.
They free the public mean, SD or both, subject to the sample restrictions
in the linked notes. At shape one Lean verifies skew GED held-SD and
joint fits with finite words, including interval endpoints and midpoint ties.
Above one the same two calls have replay when three loss probes separate
and the moment enclosures resolve the words. This includes both calls
for standardized skew normal. Azzalini skew normal frees one parameter or holds
location or slant. Azzalini skew-t holds location and degrees of freedom
and fits slant, scale at zero slant, or scale and slant on paired data.
Lean covers the two scale calls and slant-only samples with paired,
one-sided or all-zero residuals. General unpaired slant fits still use Arb.

Prentice generalized gamma has Lean replay for both holds and joint fits
at nonzero shape and via lognormal at shape zero. The driver omits extreme
shapes for the nonzero scale and joint checks.
GED checks location below shape one with a single winning knot or a
reflected pair and above shape one with signed cuts or exact reflection.
Beyond the special checks at ½, 1 and 2, held-location and joint
fits use gamma ratios for finite positive scales with strict cuts.
These six configurations count restricted checks.
Shifted Gompertz has Lean replay
for both holds and the restricted joint fit. Shifted Gompertz and Skellam
each fit either parameter alone. Their joint fits cover samples with
at least half zeros and samples with one absolute count respectively.
Both Weibull extensions fit scale and shape at fixed exponent or any
single free coefficient.

GED holds shape, folded normal holds either parent parameter and triangular
holds any two coordinates. GPD holds shape with scale free and threshold
held or free. GEV fits location at held scale and shape, scale or both
nuisance parameters at shape −1, and all three parameters for two distinct
values with arbitrary multiplicities. Lean verifies the two-level optimum
or unboundedness for a strict majority at the minimum. These configurations
count once each. General all-free GEV searches remain outside the pilot.

Six urn fits have fixed population and three estimate it. Lean checks all nine,
including population rays and the unattained all-zero supremum. Beta-binomial
fits free either or both shapes at fixed size, or free only size.
Lean checks every maximizing trial count at held shapes, including ties
and signed 64-bit overflow.
Beta-negative-binomial fits free one real parameter at a time.

The count pilot adds joint negative binomial (already present with size
held) and joint Poisson–inverse Gaussian. Its interior search limits the
count histogram and output range. The Kumaraswamy pilot fits both shapes
or holds either one. Its Lean checks use fresh Python witnesses for the
C++ words and include second-shape overflow. The Lomax pilot holds either
rate or shape and checks rate midpoints exactly with shape held. The inverse
pilot uses exact reciprocal sums. Uniform fits use observed extrema and
retain integer endpoints for the discrete law. Pareto and power use observed
extrema and enclose the free shape using log ratios. Log-normal
and logit-normal share a transformed-moment checker. The logarithmic
series uses exact integer totals and compares model means at rounding
cuts. The four gamma fits use shared digamma bounds and one bracket
for the real shape to round both public coefficients. Beta uses signs at
two opposite corners to enclose both free shapes or the single free shape.
The same proof covers five fixed transformations. GB2 and F-Pareto already
have U1 routes with different holds. Both transformed gamma models use
a signed mean log ratio with power and scale fixed.
With scale free they use the powered mean and an unrounded shape.
Burr and inverse Burr use reciprocal means with scale and second shape fixed.
The [proof inventory](proof-status.md)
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

Every ID in the [base existence atlas](../research/existence-atlas/atlas.csv)
has at least one native research route. In addition to the 87 above,
[inverse Weibull](../../univariateML-cpp/include/cppunivariate/distributions/invweibull/README.md)
uses [Fréchet](../../univariateML-cpp/include/cppunivariate/distributions/frechet/README.md)
with threshold zero. Substituting zero leaves exactly the same positive
support, shape and scale likelihood on positive observations, with no
change to either reported coefficient. This adds one family ID and no
new calls.

A family counts when a single configuration is covered, even on a
restricted sample class. For [#90](https://github.com/JonasMoss/univariateML/issues/90),
the remaining gaps include numerical replay, general samples and more
holds. For example, free-size binomial and free-threshold Fréchet remain
outside the pilot. The atlas includes all-held rows and groups holds
differently, so its row count is unsuitable as a configuration denominator.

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
