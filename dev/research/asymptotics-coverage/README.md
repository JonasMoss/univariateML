# Pointwise MLE asymptotics coverage

Global selection review · 2026-12-19 · original inventory TASK-635

[Global verdicts](global.csv) · [Evidence map](coverage.csv) · [Existence atlas](../existence-atlas/atlas.csv) ·
[Pointwise programme](../../roadmap/2026-11-30-pointwise-asymptotics.md) ·
[Lean routes](../../lean/Asymptotics/README.md) ·
[Common pointwise proofs in Lean](pointwise-tools.md) ·
[Formalization priorities and upstream code](../../roadmap/2026-12-14-pointwise-lean.md)

For pairs of drifting truths, local experiments and uniform confidence
sets see the [intrinsic geometry programme](../geometry/README.md).
The counts below concern the original pointwise inventory. For the
fuller list of possible truths see the [law closure chapters](../law-closure/README.md)
and [additional pointwise cases](../law-closure/review.csv).
For the 17 later families see the [supplement](../existence-atlas/README.md#supplement).
It separates fixed-truth evidence from open estimator laws. For FKML
the [15-mask guide](../evaluations/2026-12-30-fkml-geometry.md) links
the [pointwise laws](../fkml/physical_limits.md) and the separate
[exact selection results](../fkml/selection.md).
For the seven families in [#167](https://github.com/JonasMoss/univariateML/issues/167),
the [Lean coverage guide](seven-families.md) separates finite-sample
attainment, consistency and pointwise limits by parameter hold.

[Truncated models](truncation.md) are outside the counts below. That note covers the normal
and five count families, with a uniform Wilks result on half-lines.
[When does a Wilks set have uniform coverage?](wilks.md) gives the general criterion.

## What happens to the global fit?

Start with [global.csv](global.csv). It classifies all **1,049 inventoried
rows across 451 fitting regimes** for the ideal likelihood on the specified
domain. These are bookkeeping counts. Several paths can describe the same
law, and a single row can require different formulas at a bound.

| Global verdict | Rows | Meaning |
|---|---:|---|
| `law` | 842 | An estimator law in the stated model or closure, including exact, set-valued and identifiable-quotient results |
| `unbounded` | 178 | No finite global MLE. A local, restricted or conditional fit can still have a law |
| `incompatible` | 27 | No such fixed truth under the holds or fitted restrictions, or a sample trace rather than a law |
| `supremum` | 2 | Held-width Bhattacharjee at uniform truth. The positive smoothing scale never attains the finite supremum |

The last category singles out the two explicit nonattainment verdicts with
fixed width. Other laws for fits **in the closure** also allow escape from
the ordinary parameter space. A law for a quotient need not specify limits
for its unidentified coefficients. At a discrete atom the fitted law can
be deterministic for every sample size.

Join the files on family, held mask (`regime` in the evidence map) and
point. Read `scope` for exceptions and `global_source` for the argument.
A Markdown path is relative to this directory and supplies a written
proof or extension. For `coverage.csv` follow the matching evidence
cell. The `map_status` column in the global file describes the mapped
evidence, which can be local or concern a different estimator.
The current verdict takes precedence over historical predictions.
The 122 locally labelled rows are [resolved below](#what-remains-after-every-row-has-evidence).

The [audit of 46 qualified laws](qualifications.md) identifies four
existing direct results, two proofs for generalized beta with one factor
held, five [skew Student fits](gb2.md#a-single-active-bound-and-skew-student)
and eight Fréchet and GEV fits. Five use the [active bound](pointwise-tools.md#one-bound-with-moving-support)
and three use [fixed positive shape](pointwise-tools.md#fixed-positive-shape).
Eight additional [inclusive contact results](pointwise-tools.md#inclusive-contact)
cover six Pareto and two nonstandard beta fits.
The [full-sample proofs](pointwise-tools.md#full-sample-at-contact)
resolve all four estimator mismatches for nonstandard beta and Feller–Pareto.
The [four GPD transfers](pointwise-tools.md#gpd-at-and-above-the-uniform-boundary)
cover arbitrary widths and all maximizers at uniform truth.
The [held negative GEV result](pointwise-tools.md#unit-negative-shape)
supplies the exact fit and joint law through shape minus one.
[Held GEV scale](pointwise-tools.md#gev-with-scale-held) gives exact
fits for the fractional and critical laws. At minus one, the joint law
includes location, shape and endpoint clearance. Both contact and
selection of the shape bound have limiting probability one half.
[Held GEV location](pointwise-tools.md#gev-with-location-held)
gives the same two probabilities, with a different Gaussian score
driving the joint scale, shape and clearance law.
[All three GEV coefficients free](pointwise-tools.md#gev-with-all-coefficients-free)
gives exact fits almost surely from $n=2$. At shape minus one the
information projection determines the joint errors of all three
reported coefficients and the finer endpoint clearance.
[Joint GPD fitting](pointwise-tools.md#joint-gpd-at-uniform-truth) now
covers the fixed threshold with free scale and shape. Exact contact has
limiting probability one half at uniform truth.
The [six regular Tukey laws](qualifications.md#six-regular-tukey-laws)
complete the audit. The [four double Pareto laws](written.md#double-pareto)
now have a joint Lean proof for both orientations and rate choices.
The [translated exponential EMG law](written.md#emg-at-translated-exponential-truth),
[both skew-normal orientations](written.md#skew-normal-at-half-normal-truth),
[four skew-t half laws](written.md#skew-t-at-half-t-and-half-normal-truth),
[both Bhattacharjee fits at uniform truth](written.md#bhattacharjee-at-uniform-truth)
and [three half-t laws](written.md#half-t) cover any measurable global
choice with probability tending to one, including exact face selection.

**All 842 global estimator-law rows now have Lean-labelled evidence**
under the cited hypotheses. The last two rows share the generalized beta
ridge at unit upper shape. The [joint limit](marks.md) combines the
[selection proof](ridge.md) with the [Gumbel height](extremes.md).
The other 207 rows classify unboundedness, incompatibility or nonattainment.
The 34 written local results all concern fits with unbounded global likelihood.
See the [row-level qualifications](qualifications.csv) for the hypotheses,
especially the [corrected GEV sample-size condition](qualifications.md#correction-to-the-gev-fit-hypotheses).

The review retained earlier nonlocal results under their stated hypotheses,
including any assumptions on measurable maximizing sequences. It did not
reprove all inherited results. The [generator](global_map.py) checks the
key set, exact holds and free coordinates against the existence atlas,
the local counts, the qualified rows and their theorem references, and
the [written inventory](written.csv) against the [proof guide](written.md) and source files. Run
`python3 dev/research/asymptotics-coverage/global_map.py --check` from
the repository root, or omit `--check` to regenerate the table.
These checks concern the inventory. Mathematical validation requires reading the proofs.

## Reading the map

There are **1049 rows, covering all 88 dossier families and every base atlas
regime with at least one free coefficient**. Regimes with every coefficient
held are evaluation only and are not listed (72 such rows were removed on
2026-12-05). The moving-threshold edge rows are split at edge exponent 1
(below 1, equal to 1, between 1 and 2), so the row count is no longer one row
per atlas point.
PGW is dpqr-only in this snapshot. Generic zero-modification and truncation
operators belong to the separate modifier atlas, not to these 88 base families.
Their asymptotics require another product of parent masks and modifier masks.
The older 99-family DQM inventory includes historical named modifier wrappers;
it is used for local geometry, not as the current base-family denominator.

The regime key is the atlas **held** mask; `free` is copied verbatim. A named
point represents a stratum, not a single numerical parameter value. Integer
design values are not differentiable coordinates. For moving endpoints the
rates refer to endpoint functionals, not to all public coefficients. An edge
exponent is the exponent of small-edge *probability*, rather than the exponent
of the density itself. Specific strata override the generic interior entry.
Different held paths to the same law are combined where the names coincide;
special submodels and intersections can require separate charts. A held-mask
boundary row is conditional on compatibility with the held values; a path
listed in the atlas is not by itself a proof of an exhaustive probability-law
compactification.

In `coverage.csv`, evidence paths are repository-relative. A source line in a dossier documents
geometry, not an asymptotic proof. `lean` means an instantiated ideal-MLE
limit (standard iid sampling and measurable maximizing-sequence assumptions
remain). It also includes elementary marginals of the explicit sample-extreme
theorems. `lean-local` means a Lean theorem for a consistent local root (Cramér
type), without a global identification in that Lean theorem. `lean-rate` means a Lean rate or
localization theorem (or a limit for some coordinates only) with the full joint
estimator limit outstanding. Corrected, incompatible and nonexistence verdicts
proved in Lean are recorded as `lean` with a "Corrected (TASK-...)" note.
`written` means an applicable written MLE
derivation. `written-local` records a written local estimator theorem,
including a conditional law when the local maximum exists only on a
random branch. Its proof has not been formalized. `none` includes predictions, local experiments without an MLE
argmax proof, and existence results without asymptotics. Simulation is lower
evidence than a written or Lean result; it is not counted a second time.
No row claims a numerical fitter inherits the mathematical MLE limit merely
because the objective has that limit. Square-root rates multiply the error;
at an atom the leakage scale describes local alternatives, not a nondegenerate
distribution of the estimate under the deterministic truth.

## Counts

The table counts truth strata as of 2026-12-19. A theorem can cover several strata.

| Status | Rows |
|---|---:|
| lean | 927 |
| lean-local | 88 |
| lean-rate | 0 |
| written | 0 |
| written-local | 34 |
| none | 0 |

| Local type | Rows |
|---|---:|
| support-change | 471 |
| regular | 397 |
| face-finite-information | 68 |
| singular | 52 |
| lattice-cell | 28 |
| nonsmooth-DQM | 25 |
| lattice-face | 6 |
| incompatible | 2 |

The two GB2 and Feller–Pareto lognormal rows use the finite-information
face in signed skew and nonnegative height. The four scores in this
chart are linearly independent after the adjustment for location and scale.
Rank qualifications are grouped as singular. This includes both Huber
limits, where the shape perturbation has no fixed nonzero score. The
skew-t row at skew-normal truth is classified at nonzero slant. Its
symmetric point requires a separate singular chart.
The support-change group includes non-DQM moving cusps and non-Gaussian tail experiments.
**lattice-cell** denotes isolated integer cells, potentially with continuous nuisance and aliases; exact recovery requires separation.
**incompatible** denotes a held slice with no such truth or a sample-dependent non-law trace.
**lattice-face** denotes growing integer designs in the hypergeometric
and negative hypergeometric families. See the [mesh results](../evaluations/2026-12-05-asymp-disc2-report.md).

## Unit exponent with a free Pareto threshold

The [local maximum and saddle theorem](../evaluations/2026-12-13-pareto-unit.md)
covers twelve Feller–Pareto, four Pareto IV and two Pareto III masks.
When the edge exponent can vary through one, the global likelihood is
unbounded. A local maximum near truth exists with limiting probability
one half. The theorem gives the joint conditional law, including the
distance from the fitted endpoint to the minimum.

## One and two moving beta endpoints

The [beta endpoint theorem](../evaluations/2026-12-13-beta-edges.md)
covers the remaining 11 unit rows and 8 mixed critical or fractional
rows. Three fixed-shape rows give global fits and sixteen have local
results. The [fixed-shape global laws](two-endpoints.md#nonstandard-beta-with-two-free-endpoints)
have Lean evidence. The sixteen local laws retain written status.
At uniform truth, fitting both shapes and both endpoints gives a nearby
maximum with limiting probability 0.36156. Depending on the two shape
scores, one or three saddles accompany it.

For two moving endpoints apply the subunit rule first, then the unit
rule. With both exponents above one apply the theorem coordinate by
coordinate. An endpoint with exponent 2 and one with exponent strictly
between 1 and 2 can occur in the same sample model.

The [two-endpoint geometry study](../geometry/guide.md#two-moving-beta-endpoints)
adds a global theorem when both shapes are constrained to a fixed
compact box strictly above one and the truth stays away from the box
boundary. It allows both truths to drift through two. This restriction
changes the fitting problem, so the inventory labels here are unchanged.

## Counting nearby branches and varying the true shape

The [general counting theorem](../evaluations/2026-12-13-edge-counts.md)
uses the limiting equations from the two preceding sections. With at
least one free unit edge the generic count is even. For the centered
Gaussian limit the expected count is one, including saddles. The
[drifting-shape theorem](../evaluations/2026-12-13-edge-drift.md)
gives conditional estimator laws and peak probabilities under fixed-support
shape shifts of order $1/\sqrt n$. The Lean modules verify parts of the
deterministic argument. The sample limit theorems retain their written
status.

## Checking a density and comparing boundary fits

The [selection probability inventory](../evaluations/2026-12-29-edge-inventory.md)
groups the Poisson and Gaussian score decisions by their defining events.
The [Gaussian smoothing calculation](../evaluations/2026-12-29-hard-edge.md)
estimates sharp selection at 96.68% for one edge and 99.57% for two
edges with separate displacements and a shared width.

The [density theorem](../evaluations/2026-12-13-edge-density.md)
derives localization and the branch equations directly from the
log density. It recovers the unit-edge Pareto and beta results in
the cases described there. A [rising cusp](../evaluations/2026-12-13-rising-cusp.md)
shows why the slope matters. At a single free unit edge the limiting
probability of a nearby maximum can rise from one half to one.

The [boundary comparison](../evaluations/2026-12-13-soft-faces.md)
collects seven written global limits for exact maximizers in the closure.
The proofs cover [GED and constrained SGED at uniform truth](../evaluations/2026-12-13-ged-uniform.md),
[all-free SGED at uniform truth](../evaluations/2026-12-13-sged-uniform.md)
and [skew-normal at either translated half-normal](../evaluations/2026-12-13-sn-half.md).
All five GED and SGED rows now have Lean estimator laws.
For skew-normal, the [joint global law](../../lean/Asymptotics/Families/SkewNormalGlobal.lean)
and [finite-slant attainment probability](../../lean/Asymptotics/Families/SkewNormalFinite.lean)
are now proved in Lean.

## From rate bounds to global estimator laws

The [two-endpoint theorems](two-endpoints.md) give a common likelihood
argument and a score comparison for fits with moving support. Lean now
covers the fractional Tukey location MLE, the critical held-shape Tukey
gain and both moving beta endpoints with both held shapes in $(1,2)$.
The [critical Tukey expansion](two-endpoints.md#shape-with-both-tukey-endpoints-moving)
also allows both endpoints and shape to vary.
[Global uniqueness](two-endpoints.md#joint-concavity-and-global-uniqueness)
holds with probability tending to one for every compatible truth below
shape one and every fitting mask. The [critical global laws](two-endpoints.md#critical-tukey-global-laws)
now cover every shape-free fit at one half, including the likelihood gain.
For shapes in $(1/2,1)$, [finite lists of physical likelihood ratios](two-endpoints.md#fractional-tukey-likelihood-limits)
converge to two compensated Poisson factors times a Gaussian factor.
The [fractional global theorem](two-endpoints.md#fractional-tukey-global-laws)
transfers these ratios to the four joint fits, optimized gains and
the closest observations to both true endpoints.

For **Tukey lambda with only location free**, the
[fractional result](../evaluations/2026-12-13-tukey-fractional.md)
gives a unique Poisson score root for $1/2<\lambda<1$. The
[contact result](../evaluations/2026-12-13-tukey-contact.md)
gives a standard Laplace limit in $n/\sigma$ units for every fixed
$\lambda>1$ except the uniform representation at two. The likelihood
gap changes scale at $3/2$. The [Lean proof of the estimator law](two-endpoints.md#tukey-contact-competition)
uses reflection to bypass that transition in the U-shaped case.
The normalized gap laws remain written.

The [smoothing theorem](../evaluations/2026-12-13-smoothing.md)
establishes exact boundary selection and joint limits for EMG at a
translated exponential and Bhattacharjee at a uniform law. The
[normal convolution theorem](../evaluations/2026-12-13-normal-convolutions.md)
handles their normal truths with a cubic and a quartic shape coordinate,
respectively. These six results allow all parameters free and, for
Bhattacharjee, also the centre held.

The [double Pareto knot law](../evaluations/2026-12-13-dblpareto-faces.md)
covers four cases at Pareto and power truth. Holding the surviving
rate or fitting it gives the same limiting knot. The
[numerical checks](../evaluations/2026-12-13-boundary-checks.md)
include the slow approach to the critical Tukey limit and simulations
of the limiting comparisons at positive-density edges.

## Tukey lambda, half laws and GB2

The [Tukey guide and likelihood plots](../evaluations/2026-12-13-tukey-guide.md)
cover all 30 mapped rows and the additional shape-only fit outside
the count. The
[regular estimator theorems](pointwise-tools.md#tukey-estimator-laws)
cover every compatible truth below one half. The Gaussian law applies
through the logistic shape. At $-1$ projection occurs only when both
location and shape are free. The exact fit then selects $-1$ with
limiting probability one half. The doubled likelihood gain has a joint
limit with the estimator and the selection indicator. The
[written proof](../evaluations/2026-12-13-tukey-regular.md) additionally
gives almost sure eventual attainment and names the chi-square laws. The
[joint limits](../evaluations/2026-12-13-tukey-joint.md) cover seven
previously open critical and fractional cases. At uniform truth the
[fitted-branch proof](../evaluations/2026-12-13-tukey-branch.md)
and the [Lean global law](two-endpoints.md#global-clearance-limit)
give the joint limit of both sample gaps, the shape score, fitted shape,
likelihood gain, exact selection, endpoint displacements and clearances.
This completes the 27 compatible Tukey estimator laws. Three additional
rows are incompatible. Holding the original
scale of a shape-two uniform while estimating shape excludes the true
law from the fitted branch, as detailed in the guide.

The [two-piece half-law theorem](../evaluations/2026-12-13-twopiece-half.md)
and [global consistency proof](../evaluations/2026-12-13-half-consistency.md)
cover fourteen SGED and eight SSTD rows. The [held-shape Lean proof](written.md#global-fit-with-shape-held)
covers both SGED orientations and the SSTD row with only shape held.
It gives global attainment with probability tending to one and the joint
law of the fit, hard decision, first depth and likelihood gain in oriented
units. With all parameters free, the [interior](written.md#global-fit-with-interior-shape)
and [boundary](written.md#global-fit-at-the-shape-bound) theorems cover
four more rows. At the lower bound, exact shape selection has limiting
probability one half and is asymptotically independent of the width decision.
With [mean and shape held](written.md#global-fit-with-mean-and-shape-held),
three further rows have the same Poisson limit and a rate of $n$ for both
widths. [Holding SD and shape](written.md#global-fit-with-sd-and-shape-held)
covers another three rows. The broad width has rate $n^2$ at GED shape
one and Student df four, and rate $n$ elsewhere. Both width decisions have
[positive probability](written.md#both-width-decisions-have-positive-probability).
With [one moment held and shape free](written.md#global-fit-with-one-moment-held),
the regular Gaussian quadratic restricts to a line or an inward ray.
These six rows and the three with
[both moments held](written.md#global-fit-with-both-moments-held)
complete all **22 finite half-family rows** in Lean. At half-Laplace
truth with both moments held, the global fit is unique with probability
tending to one. It selects the shape bound, the sample minimum and
a positive narrow width. The [second-order theorem](written.md#half-laplace-selection)
gives the squared first arrival as the limit of the gain multiplied by $n$.
The [skew-t estimator laws](written.md#skew-t-at-half-t-and-half-normal-truth)
cover four more rows at translated and reflected half-t and
half-normal truths. At either inverse-df endpoint the fitted df
selects that endpoint with limiting probability one half, independently
of the limiting hard-slant decision. The [skew-normal limit](../evaluations/2026-12-14-st-global.md)
also covers the [symmetric point](../evaluations/2026-12-14-st-normal.md).

For all-free GB2 and Feller–Pareto with only the minimum held, the
[log gamma representation](../evaluations/2026-12-13-gb2-consistency.md)
gives a common compact shape space. The [lognormal proof](../evaluations/2026-12-13-gb2-normal.md)
and [one-sided and double Pareto proofs](../evaluations/2026-12-13-gb2-edges.md)
cover eight rows. At lognormal truth the [global Lean theorem](written.md#gb2-and-fellerpareto-at-lognormal-truth)
gives limiting selection probabilities of $1/2$ for a finite fit, $1/4$ for
each gamma orientation and zero for the lognormal. It uses a general
[separation theorem for log-concave fits](pointwise-tools.md#uniform-separation-for-log-concave-fits).
At Pareto and power truths the [standardized Lean laws](written.md#gb2-and-fellerpareto-at-pareto-or-power-truth)
give the joint likelihood gain, rate, minimum, widths, contact and hard
decision. The limiting winner is almost surely unique and the hard
selection probability lies in $(0,1-e^{-4}]$. These four rows now
have [exact selection laws](../evaluations/2026-12-13-gb2-edges.md#exact-decisions-on-both-open-axes-in-lean)
for both widths. The [attainment proof](../evaluations/2026-12-13-gb2-edges.md#attainment-and-selection-in-lean)
constructs a measurable estimator on the standardized log scale. It
attains the global maximum with probability tending to one. The chance
of global chart winners on different faces tends to zero. Finite GB2 selection has a
[strictly positive limit](../evaluations/2026-12-13-gb2-edges.md#strict-positivity-of-finite-gb2-selection-in-lean).
The [conditional physical laws](../evaluations/2026-12-13-gb2-edges.md#conditional-physical-laws-in-lean)
recover all four parameters, with the shapes exchanged at power truth.
On finite selection the estimator maximizes the likelihood on the original
sample over every positive tuple.

At double Pareto truth the reciprocal power has a cube-root rate.
Lean gives the [global width, gain over the best sharp fit and independent regular score](../evaluations/2026-12-13-gb2-edges.md#global-width-and-gain-in-lean).
The limiting width is the unique positive maximizer of a Gaussian
process with cubic drift. The [global attainment and rate theorems](../evaluations/2026-12-13-gb2-edges.md#global-attainment-at-double-pareto-truth-in-lean)
give a measurable choice. With probability tending to one it maximizes
over the closure and every winning density is finite GB2, allowing ties.
The [joint law on the original data](../evaluations/2026-12-13-gb2-edges.md#joint-estimator-and-gain-in-lean)
recovers the root-n join and rates, all four physical parameters and
the total gain over truth. The selector uses only the sample and the
held minimum. All eight GB2 and held-minimum Feller–Pareto rows at
lognormal, Pareto, power and double Pareto truth now have Lean evidence.

## Normal inverse Gaussian

The [NIG guide and numerical checks](../evaluations/2026-12-13-nig-guide.md)
cover twelve boundary rows and an additional inverse Gaussian case
with location held. A [global consistency proof](../evaluations/2026-12-13-nig-global.md)
applies to all five boundary laws. At [normal truth](../evaluations/2026-12-13-nig-normal.md)
the all-free fit escapes to a translated or reflected inverse Gaussian
with limiting probability one half. Holding location switches the
escape to a normal. Lean now proves [all three global laws](written.md#nig-boundaries),
including exact branch selection, the two shape triangle rates and
the likelihood ratio against the best compatible normal.
At [IG and Lévy truths](../evaluations/2026-12-13-nig-ig.md)
the limit gives equal probabilities to finite NIG and positive-rate IG.
The [Lean selection theorem](written.md#nig-boundaries) proves this
split at positive-rate IG truth with all coefficients free and with
[location held](../../lean/Asymptotics/Families/NIGIGHeldGlobal.lean).
Both reports include the likelihood ratio against a refitted IG. At Lévy truth the
[joint estimator law](../../lean/Asymptotics/Families/NIGLevyJointFit.lean)
proves the same split for free and held location. In the limit the
projected Gaussian fit and its branch are jointly independent of the
tempering rate scaled by the square of sample size.
At [Cauchy](../evaluations/2026-12-13-nig-cauchy.md) and
[skew-Cauchy](../evaluations/2026-12-13-nig-sides.md) truths the
finite fit wins with probability tending to one. The [Lean proofs](written.md#nig-boundaries)
include the joint estimator limits in both cases.

## Generalized beta with fixed upper endpoint

The [generalized beta guide](../evaluations/2026-12-13-genbeta-guide.md)
covers four boundary and singular rows. With all shapes free at
second shape one, the [joint estimator law in Lean](marks.md)
gives a uniform limit for log fitted power divided by log sample size
and a Gumbel limit for the centered log gain. The
[gamma face](../evaluations/2026-12-13-genbeta-gamma.md) away from one
wins with probability tending to one half. The
[joint Lean law](written.md#generalized-beta-at-gamma-truth)
covers both choices of hold away from one. The product limit at held
shape one completes the held row. The remaining free-shape case at one
coincides with the ridge. At a
[power law ending below the held endpoint](../evaluations/2026-12-13-genbeta-power.md)
Poisson spacings decide between a smaller endpoint and a finite fit.
The [joint Lean law](written.md#smaller-endpoint) includes exact
selection and the conditional distribution of all three finite shapes.
The [global proof](../evaluations/2026-12-13-genbeta-global.md)
covers three regular interiors. The [Lean transfers](pointwise-tools.md#regular-coordinate-fits)
give the global laws, including second shape one with the first shape held. The
[unshifted power law with second shape held away from one](../evaluations/2026-12-13-genbeta-held.md)
is an additional case outside the count.

## Half-t and Pareto IV

The [guide and numerical checks](../evaluations/2026-12-13-ht-pareto4-guide.md)
cover three rows in each family. The [half-t proof](../evaluations/2026-12-13-ht-fit.md)
gives a joint exponential endpoint and Gaussian shape and scale
limit with projection at either active bound. The
[subunit proof](../evaluations/2026-12-13-ht-subunit.md)
also establishes a finite-sample shape decision with scale held.
The [shifted Pareto proof](../evaluations/2026-12-13-pareto4-fit.md)
gives an exact expression for the limiting probability of sharp
selection when scale is free. The two held-scale rows coincide.
In that experiment the sharp Pareto wins almost surely at every
sample size. The corresponding Burr held-scale row now states
the same fixed-endpoint result, retaining its Lean evidence.
The [Lean proofs](written.md#pareto-iv-and-transformed-gamma) include the
exact Gamma pivot when scale is held and the probability of finite
attainment when scale is free.

## Huber, skew-t and the two transformed gamma families

The [guide and checks](../evaluations/2026-12-14-asymptotics-guide.md)
cover the last five rows previously labelled `none`. At both Huber
limits [Lean proves the global law](written.md#huber-likelihood-windows)
for the cutoff, gain over the best fitted face and nuisance estimates
at standardized truth. A finite fit wins with probability tending to one.

For skew-t at every finite skew-normal slant, [Lean proves the global
joint estimator and likelihood-ratio laws and exact selection](written.md#skew-t-at-skew-normal-truth).
Each branch wins with limiting probability one half. At symmetry,
location and slant have rate $n^{1/6}$, scale has rate $n^{1/3}$ and
reciprocal degrees of freedom have rate $\sqrt n$. With probability
tending to one, every global winner has finite degrees of freedom
exactly when the sample kurtosis exceeds three.

The transformed gamma power face
and inverse transformed gamma Pareto face share a Poisson likelihood
comparison with estimated sharp selection probability 0.9630.
[Lean proves the joint law](written.md#pareto-iv-and-transformed-gamma)
for both orientations. The decimal comes from simulation.

## Joint estimator laws at normal and uniform truth

The [normal convolution proofs](written.md#normal-convolution-decisions)
cover EMG and both Bhattacharjee masks. The [uniform GED and fixed-skew
SGED proofs](written.md#uniform-ged-and-fixed-skew-sged) cover GED and both
SGED masks with skew held. These six rows have joint laws in Lean for the
reported estimates, exact decisions and likelihood gains. The [all-free SGED law](written.md#free-skew-sged-at-uniform-truth)
also has a Lean proof, including conditional laws on each of four
components and the probability of ordinary attainment. With [only the mean
held](written.md#sged-with-mean-held-at-uniform-truth), Lean proves the joint
law including the skew fraction at zero limiting temperature. The exact
half-family decision and logarithmic refinement remain written.

## What remains after every row has evidence

All **63 rows** originally labelled local Lean with a global law now
have a global Lean proof. In all **122 remaining local rows**, the
unrestricted likelihood on the stated slice is unbounded. Their local
limits describe other estimators. The individual Lean results retain
their stated hypotheses and coordinate restrictions.

| Family | Local Lean | Local written | Global law | Unbounded |
|---|---:|---:|---:|---:|
| Feller–Pareto | 39 | 12 | 0 | 51 |
| Nonstandard beta | 15 | 13 | 0 | 28 |
| Generalized beta | 12 | 3 | 0 | 15 |
| Pareto IV | 15 | 4 | 0 | 19 |
| Pareto III | 6 | 2 | 0 | 8 |
| Fatigue life | 1 | 0 | 0 | 1 |

The [18 endpoint-only rows](pointwise-tools.md#one-free-endpoint),
[nine Pareto scale rows](pointwise-tools.md#pareto-threshold-and-scale),
[six Pareto upper-shape rows](pointwise-tools.md#pareto-threshold-and-upper-shape)
and [15 joint beta rows](pointwise-tools.md#one-beta-endpoint-with-free-nuisance-parameters)
now have global Lean evidence. The [regular coordinate fits](pointwise-tools.md#regular-coordinate-fits)
complete the transfers with five Feller–Pareto, three generalized beta
and one two-endpoint beta row. The [mixed endpoint theorem](two-endpoints.md#nonstandard-beta-with-two-free-endpoints)
covers both remaining superunit beta rows, including unequal rates in
either orientation.

### How the transfers work

* A [global restriction theorem](gb2.md) passes a uniform likelihood gap
  to every coordinate slice through truth. Besides the fixed-minimum
  Feller–Pareto interiors, this gives Lean proofs for two three-coordinate
  GB2 rows previously supported by the written argument.

* The [Birnbaum–Saunders transfer](fatigue.md#lean-result-and-proof-route)
  is formalized for all six proper holds. The only remaining local
  label in this family is the unrestricted fit, whose likelihood
  diverges at every truth.
* The [Pareto proof](pareto.md) handles 24 moving-threshold laws.
  The [one-sided Hessian lemma](pareto.md#a-local-selection-lemma-allowing-infinite-curvature)
  gives strict local concavity even when endpoint information is infinite.
  The global fit then agrees with the constructed local maximum with
  probability tending to one.
* A [log-distance transformation](beta.md) covers 24 one-edge fits
  with any opposite shape and a held moving-edge exponent above one.
  Inverse affine coordinates give strict concavity for the two-endpoint fit.
  With fixed scale, [generalized beta](../evaluations/2026-12-13-genbeta-global.md#regular-interiors)
  admits a separate comparison even when competitors cross the unit shape.

In addition, the two endpoint proofs revisit cases with a deleted extreme
or a conditional likelihood. At a held unit edge, using the full sample
can change the numerator from $n-1$ to $n$. In Pareto IV and Feller–Pareto,
even fixing the edge exponent at one fails to prevent simultaneous
collapse of the scale and upper shape when both are free.

### Shape bounds within broad rows

* For GEV and GPD, use the earlier Poisson law only on $-1<\xi<-1/2$.
  The [jump theorem](jump.md) treats $\xi=-1$ and lists each mask,
  including the uniform plateau. When shape is a free regular coordinate
  at this edge, the endpoint follows the maximum at first order, but
  exact contact has limiting probability one half. The interior clearance
  is of order $n^{-3/2}$. See the [numerical check](jump.md#numerical-check-of-the-interior-comparison).
* At $\xi=1$ the [GEV proof](gev.md) gives Gaussian projection and
  exact upper-bound selection with limiting probability one half for
  free shape. [Fréchet](frechet.md) shares the proof, with the direction
  reversed and the lower bound active only when shape and threshold
  are both fitted. The [Lean comparison](pointwise-tools.md#one-bound-with-moving-support)
  proves both joint laws. The [fixed-shape proof](pointwise-tools.md#fixed-positive-shape)
  gives the ordinary Gaussian limit even for held $0<\lambda<1$ in
  Fréchet and held $\xi>1$ in GEV.
* The [active-bound restriction](gb2.md#a-single-active-bound-and-skew-student)
  covers finite skew-t truth at one degree of freedom, including zero
  slant. The [Lean proof](../../lean/Asymptotics/Families/SkewStudentBound.lean)
  gives joint convergence of the fit and the indicator of selecting
  $\nu=1$ exactly when $\nu$ is fitted. Selection probability tends to $1/2$.

The [probability-law audit](../law-closure/README.md) found further
compatible truths, including the [Lévy and Poisson–Lévy laws](../law-closure/levy.md).
It provides written weak and Hellinger closure rules for 496 mathematical
slices. The [22 estimator comparisons](../law-closure/README.md#the-22-estimator-comparisons)
flagged in the initial pass have written resolutions. The
[45 extra mathematical masks](../law-closure/README.md#the-45-extra-slices)
now have their own [index of 118 pointwise cases](../law-closure/extra.csv).
Exceptional values and aliases in the original masks still need review.
Formal verification and numerical transfer are separate tasks.

<details>
<summary>Historical inventory and priorities from the original survey</summary>

The lists below preserve the initial planning context. For current
evidence use the CSV and counts above.


## Cheapest uncovered interiors

The following are S-rated nominations, not already-proved instances. In
particular a theorem for joint estimation does not imply the corresponding
fixed-coordinate MLE theorem; restrict the natural family or prove a new
one-dimensional loss. For design families keep the design fixed.

- **beta**: shape1, shape2
- **cmb**: nu+size, prob+size
- **cmp**: lambda, nu
- **dgamma**: all free, rate, shape
- **dnorm**: all free, mean, sd
- **dweibull**: all free, shape1, shape2
- **gamma**: scale, shape
- **invgamma**: alpha, beta
- **invgauss**: mean, shape
- **lgamma**: ratelog, shapelog
- **lnorm**: meanlog, sdlog
- **logitnorm**: mu, sigma
- **naka**: scale, shape
- **nbinom**: all free, prob
- **norm**: mean, sd

## Families without an all-free interior Lean limit

- **discrete cell separation + uniform tail exclusion**: bbinom, binom, cmb, dunif, hyper, nhyper.
- **block Wald + local**: betapr, bhatt, bnbinom, burr, emg, expweibull, fatigue, foldnorm, frechet, gb2, gengamma, gev, gompertz, invburr, invtrgamma, kumar, lomax, pgw, pig, sgomp, skellam, sn, st, tlambda, trgamma, yulesimon.
- **nonsmooth convex**: dblpareto.
- **exp-family**: dgamma, dnorm, dweibull, nbinom.
- **lattice selection + local**: dlaplace.
- **log-concave loc-scale / log-loc-scale if shape held and loss convex; otherwise block Wald + local**: ged, huber, invparalogis, lst, paralogis, sged, slash, snorm, sstd, std.
- **threshold + restrict model**: gpd.
- **threshold**: hcauchy, hnorm, ht, pareto2, triang.
- **threshold transfer**: invpareto.
- **threshold + block Wald**: fpareto, genbeta, nsbeta, pareto3, pareto4.

For integer designs the first missing step is a uniform separation of the
true cell from unbounded design cells, not differentiating the size. For
ordinary smooth nonconcave families the bottleneck is global consistency
across the atlas closure, followed by local moment and Hessian bounds.
For unrestricted support models, a density-bearing truth does not ensure a
finite likelihood maximum: in particular free GPD thresholds and free beta
endpoints must distinguish the restricted fitter from the full model.
For generalized gamma, the existing conditional leaf is not a completed
consistency proof. BNB has an additional global label orbit even away from
the rank-loss diagonal. PGW has no fitting implementation to transfer to.

## Boundary priorities

1. **Negative binomial → Poisson:** already a Lean mathematical result,
   including exact escape probability 1/2. Extend held variants and contrast
   actual fit outcomes. This is the calibration case.
2. **Student t → normal:** conditional Lean and direct simulation; the
   ordinary-scale and SD limits differ. The [face study](../evaluations/2026-12-01-face-sim-report.md)
   identifies actual false escapes and numerical stops. Close TASK-634 before
   treating the escape flag as an asymptotic statistic.
3. **Lomax → exponential, Burr → Weibull, BB → binomial/NB/Poisson,
   binomial → Poisson:** written Gaussian seams; inverse-size integer meshes
   and the BB Poisson corner need their own transfer argument. Extend to
   reciprocal Burr carefully, including the Pareto edge with an n-rate PPP.
4. **NIG.** Formalize the global and local arguments above and compare
   the numerical escape flags with exact branch decisions. Mass-contact
   coefficients are sample-dependent likelihood traces outside the
   fixed-truth analysis.
5. **Skew-normal symmetry:** written centred root-n and direct fractional
   rates; held location/scale change rank. Distinguish two-piece skew normal,
   whose symmetric interior is regular. The all-free skew-normal
   half-normal faces now have a written support experiment and global limit.
6. **Generalized gamma → power/Pareto; GB2/Feller-Pareto → lognormal,
   transformed gamma, Weibull and double-Pareto:** numerous escape reports,
   multiple possible charts and fixed-hold compatibility issues.
7. **Folded normal and Bhattacharjee at symmetry/zero width:** vanished
   first derivative; scale nuisance can absorb second-order variation.
   With free scale the Bhattacharjee transverse coordinate is the fourth
   power of standardized width. The written transfer awaits formalization.
8. **Lattice atoms and saturated adjacent-cell laws:** exact constant-data
   law, rare-event alternatives, unidentified nuisance; not chi-bar-square.
9. **Finite thresholds and moving cusps:** use endpoint mass exponents and
   local experiments; a sample extreme limit does not suffice for a
   general argmax theorem. GEV/GPD and Tukey lambda require special care at
   critical exponents, aliases and imposed parameter restrictions.
10. **Remaining half, uniform, exponential and heavy-tail faces:** work
    from the actual limiting density and compatibility with holds; no generic
    cone claim until finite transverse information has been checked.

## Recommended next ten jobs

| Order | Job | Acceptance target | Effort |
|---:|---|---|---|
| 1 | Held exponential-family submodels | Restrict natural statistics/curved coordinates; verify minimality and reported coordinate derivatives | S |
| 2 | Discrete normal and discrete gamma | Two-statistic partition domain, covariance rank, and closure angle; no need for new generic CLT | S/M |
| 3 | Remaining convex fixed-shape location/scale cases | Separate location, scale and jointly convex inverse-scale loss, including held t only where valid | M |
| 4 | Student normal seam (TASK-634) | Discharge localization, gap, uniform and relative expansions; exact escape bridge | M/L |
| 5 | Lomax exponential and reciprocal transfers | Formalize efficient score, remainder, global localization and event bridge | M |
| 6 | Binomial/BB discrete-size seams | Integer mesh approximation, half-line and half-plane projected limits | L |
| 7 | Skew-normal singular transfer (TASK-636/637) | C1 equicontinuity, homeomorphism and centred likelihood consistency, then cube-root limit | L |
| 8 | Generalized gamma (TASK-624) | Close block Wald and Hessian/local conditions, measurable attainment | L |
| 9 | NIG boundaries | [All tracked estimator laws](written.md#nig-boundaries) have Lean evidence | L |
| 10 | Lattice support change and endpoint toolkit | Rare-count experiment, identifiable quotient, extreme-to-argmax conditions; apply to atoms and moving boundaries | L |

These jobs prioritize reuse and experimentally observed escape outcomes;
S/M/L means roughly a single leaf, a substantial family proof, or new
geometry/infrastructure respectively, not wall-clock estimates.

</details>

## Open obligations common to the inventory

- Existence-atlas proofs concern maximizing paths on fixed finite samples.
  The [closure index](../law-closure/slices.csv) also covers paths that
  never win a finite-sample comparison. For held variants the intersection
  with the held slice may be empty or have another rate. Check the
  evidence for each compatible law before transferring a theorem.
- Establish consistency and eventual attainment (or an exact closure
  maximizer) separately from DQM, finite information and local expansion.
- Continuous collapse, unboundedness, defective densities and critical
  atom-contact likelihood envelopes are not ordinary density-bearing
  truth points; excluded atlas traces are recorded in the notes where
  applicable. Discrete atoms stay dominated by counting measure.
- Exact finite-n optimizer decisions and uncertified numerical fallback
  need their own transfer theorem, particularly for near-face comparisons.

## TASK-639 update (2026-12-02)

The affine held-slice theorem is in `dev/lean/Asymptotics/ExpFamily/Held/Basic.lean`
and its reported-coordinate and observation-map instances are in
`dev/lean/Asymptotics/ExpFamily/Families/Held.lean`: 22 additional
interior held rows are now Lean results, with the same measurable-maximizing
sequence convention. The fixed-size negative-binomial result is unchanged.
Negative binomial with size free is not a fixed-statistic natural exponential
family; probability held admits a concave size route, and both free requires
a global/local route.

The discretized normal rows use the concave inverse-scale/scaled-location
chart. The discretized gamma held rows use concavity in log-rate for *all*
positive held shapes, or in shape when rate is fixed (both concavity results
were already proved in the existence library). The joint discretized gamma
row uses block Wald + local; separate concavity does not imply joint concavity.
The new conditional results for the grouped laws still require score moments,
information rank and the stochastic pointwise expansion; the map does not
credit them as completed instances. See the
[TASK-639 report](../evaluations/2026-12-02-asymp-held-report.md).
