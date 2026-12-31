# Correctly rounded maximum likelihood estimates

[Project issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Milestone 2](https://github.com/JonasMoss/univariateML/milestone/2) ·
[Work plan](roadmap.md)

[What it takes to round a maximum likelihood estimate](lessons.md) follows the project from a two-observation example through the joint audit and the lessons for new families.

The [native inventory](coverage.md) counts **222 configurations across 87 families**.
Inverse Weibull uses Fréchet with threshold zero, giving at least one
research route for **all 88 atlas families**. Coverage includes restricted
data and held parameters. See the inventory for the limits of each fit.

The pilots include separate count, Kumaraswamy, [held Lomax](../validation/rounding/native/lomax64.md),
[inverse](../validation/rounding/native/inverse64.md), [uniform](../validation/rounding/native/uniform64.md), [Pareto and power](../validation/rounding/native/power64.md),
[transformed normal](../validation/rounding/native/logtransform64.md),
[logarithmic series](../validation/rounding/native/lgser64.md),
[four gamma-family fits](../validation/rounding/native/gamma64.md),
[beta](../validation/rounding/native/beta64.md), [five fixed beta transforms](../validation/rounding/native/betatransfer64.md),
[transformed gamma with fixed scale](../validation/rounding/native/trgamma64.md),
[free-scale transformed gamma](../validation/rounding/native/powergamma64.md),
[Burr and inverse Burr with fixed scale](../validation/rounding/native/burrrate64.md),
[conditional Gompertz](../validation/rounding/native/gompertzheld64.md),
[double Pareto](../validation/rounding/native/doublepareto64.md),
[Yule–Simon](../validation/rounding/native/yule64.md),
[Zeta](../validation/rounding/native/zeta64.md),
[conditional inverse Pareto](../validation/rounding/native/invpareto64.md) and
[conditional Pareto II](../validation/rounding/native/pareto264.md).
[CMP](../validation/rounding/native/cmp64.md) and [CMB](../validation/rounding/native/cmb64.md)
have Lean replay for selected fixed dispersions. [Urn fits](../validation/rounding/native/urn64.md)
keep all integer winners, with Lean replay for fixed and unknown populations.
[Beta count fits](../validation/rounding/native/betacount64.md) include
Lean replay for exact trial counts and six real fits without replay. [Triangular](../validation/rounding/native/triang64.md) fits
replay complete mode sets and nearest-even endpoints in Lean. The [extreme-value pilot](../validation/rounding/native/extremevalue64.md)
covers fixed-shape GPD, conditional GEV and two-point all-free GEV.
Lean checks both GPD fits for arbitrary held shapes and three GEV fits
at shape −1, plus the all-free GEV fit on two levels.

[Tukey lambda](../validation/rounding/native/tlambda64.md) has restricted
cases for all seven free subsets using integer arithmetic. Lean checks
all seven, including the all-free fit for two distinct values with equal counts.

[Azzalini skew-t](../validation/rounding/native/st64.md) has Lean replay for
scale at zero slant, paired joint fits and selected slant-only cases.
General unpaired mixed-sign slant searches still rely on Arb.

The [shared interval checker](../validation/rounding/native/arb64.md#exponential-certificates)
replays exponential, logarithm and power proposals in Lean.
[Shifted Gompertz](../validation/rounding/native/sgomp64.md) uses it for
both holds. Lean also checks the joint fit with at least half zeros.

[Fixed-shape GED](../validation/rounding/native/ged64.md) has replay for
all three calls, using shifted gamma ratios for general positive shapes
and specialized checks at ½, 1 and 2.
[Prentice generalized gamma](../validation/rounding/native/gengamma64.md)
has replay for both holds and the joint fit, including the lognormal case.

[Skew GED](../validation/rounding/native/skewged64.md) at shape one and
above has Lean replay for the public mean at held SD and for joint fits.
This includes the standardized two-piece normal at shape two.

Fifty-five configurations
use [FLINT Arb](../validation/rounding/native/arb64.md) without Lean numerical
replay. These cover [Bhattacharjee](../validation/rounding/native/bhatt64.md),
[EMG](../validation/rounding/native/emg64.md),
[NIG](../validation/rounding/native/nig64.md),
[slash](../validation/rounding/native/slash64.md),
[held-mean standardized skew normal and skew GED](../validation/rounding/native/skewged64.md),
[standardized skew Student](../validation/rounding/native/sstd64.md),
[Azzalini skew normal](../validation/rounding/native/sn64.md),
[Skellam](../validation/rounding/native/skellam64.md),
[two Weibull extensions](../validation/rounding/native/weibullextra64.md),
[conditional folded normal](../validation/rounding/native/foldnorm64.md),
GEV location, the six real beta count fits, joint discretized normal, discretized gamma and discrete
Weibull, [Pareto III at fixed threshold](../validation/rounding/native/pareto364.md)
and both orientations of the [paralogistic model](../validation/rounding/native/paralogis64.md),
including [competing peaks at fixed scale](../validation/rounding/native/paralogis_shape64.md).
The [digamma bounds](../research/digamma-bounds.md) are a separate building block.

The [portable certificate replay](../validation/rounding/certificates/README.md)
covers **45 configurations** in a separate Lean process. These include
all 37 configurations in the header-only fitter. The standalone C++
producer adds joint Cauchy, fixed-cutoff Huber, joint Gompertz and five
models with held shapes. These eight
routes require Lean acceptance before either word can be used.
Replay uses the original sample and held words.
The producer can still defer on individual samples.
The [eight rational searches](../validation/rounding/native/rational64.md) matched independent Python arithmetic and Lean replay on 206 requests.

**The joint normal fit now runs from sample words alone in Lean.**
[WordFit.fit_correct](../lean/UnivariateML/Family/NormalFit.lean) proves
the outcome for every input. The algorithm rejects invalid data, detects
an unbounded likelihood on constant samples and otherwise computes both
nearest-even words of the unique global MLE. It also reports whether the
rounded sd is positive. The [replay](../validation/rounding/native/exact64.md#joint-normal-replay)
compares this executable model with C++ and exact rational controls.

**All 14 exact configurations now have executable Lean proofs.**
The [ten additional fits](../validation/rounding/native/exact64.md#ten-additional-configurations)
and [three held fits](../validation/rounding/native/exact64.md#final-three-configurations)
share the same nearest-even search. The [proof inventory](proof-status.md) separates
model guarantees from native evidence.

**All five joint profile fits have executable Lean certificate checkers.**
[Weibull](../validation/rounding/profiles.md#lean-weibull-replay),
[Gumbel and fixed-threshold Fréchet](../validation/rounding/profiles.md#lean-gumbel-and-frechet-replay)
share a bracket in shape and log scale. [Logistic and log-logistic](../validation/rounding/logistic.md#lean-rectangle-replay)
share a rectangle in location and precision. Each checker verifies both
proposed words on acceptance. Failed checks remain inconclusive.

**All ten held profile fits have a [shared Lean checker](../validation/rounding/held.md#lean-held-replay).**
Two strict score signs certify the single free word. A separate reflection
test handles exact logistic centers when spread is held.

The header-only API [fit64.hpp](../validation/rounding/native/fit64.hpp) covers **37 configurations across 21 families**.
The full [native inventory](coverage.md) has 222 across 87. In the API, five families have a joint fit and two one-free-parameter fits each. Ten
more families share 14 fixed-width fits. Six families share eight rational searches. The installed package retains its
[existing accuracy contract](../design/accuracy-contract.md).

| Question | Start here |
| --- | --- |
| Which parameters can I hold fixed? | [Coverage by family and free parameter](coverage.md) |
| Which results are machine checked? | [Proof status and assumptions](proof-status.md) |
| How do I call a fitter and interpret the result? | [Architecture](architecture.md) |
| How do we decide a rounding tie? | [Arithmetic](arithmetic.md) |
| How often did portable replay succeed? | [5,568-request campaign](../validation/rounding/certificates/campaign.md) |
| What has been measured, and how do I reproduce it? | [Benchmarks](benchmarks.md) |
| What can proceed in parallel? | [Roadmap and acceptance criteria](roadmap.md) |

## What a certificate promises

Treat the input words and held parameters as exact. Preserve integer counts.
First determine the global maximizing set in the stated domain. Then round
each free coefficient of the same solution, in its public parameterization,
to binary64 with ties to even. Only a certified result carries coefficients.
A precision budget can run out. A statistical boundary can rule out a
finite fit. Those outcomes require different explanations.

For example, take two observations, zero and the smallest positive subnormal
δ = 2⁻¹⁰⁷⁴. Both the exact normal mean and the maximum likelihood standard
deviation equal δ/2. Both round to +0 by ties to even. The exact fit exists,
and the two rounded coefficients are correct, yet the rounded standard
deviation is outside the model domain. Check `in_domain` before using them.

The [verifier contract](../validation/rounding/README.md) covers coefficients.
Log likelihood values, inference and distribution functions require separate
error analyses. The [existence atlas](../research/existence-atlas/overview.md)
and [likelihood tie inventory](../research/transcendence/README.md) address
the statistical questions that come before rounding.

## Keeping the record current

When a fit changes, update its coverage row and link its replay command.
When a proof changes, name the declaration, input restrictions and remaining
assumptions. Keep measured results tied to fixtures, build flags and sample
sizes. Track scheduled work on GitHub and close it after the evidence lands.
The source files and linked reports carry the detailed arguments.
