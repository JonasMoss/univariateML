# Which global laws does the Lean evidence establish?

16 December 2026 · [Row audit](qualifications.csv) · [Global map](global.csv) · [Inventory](README.md)

At `4d03da71e`, 46 estimator-law rows had both a Lean label and a
separate written source for the global conclusion. We compared the actual
statements with the fitted domain, held coefficients, estimator and
reporting coordinates in each row. A single row can include several
truths. The counts describe the main gap in each row.

| Main finding | Rows | What to do |
|---|---:|---|
| `covered` | 40 | Six earlier results, five skew Student, four Fréchet, eight GEV, twelve inclusive contact fits and five GPD fits |
| `assembly` | 0 | The four GPD combinations are complete |
| `estimator` | 0 | All four full-sample laws are proved |
| `extension` | 6 | Extend a theorem to additional truths, a boundary or a wider fitting region |

Forty rows now point directly to Lean evidence in [coverage.csv](coverage.csv).
Across the 842 law rows, **744** point to Lean-labelled evidence, **6**
still use a separate global argument and **92** use written evidence.
The 744 count includes conditional theorems, identified quotients and
set-valued laws. We have not re-audited the original 704 direct references.

Each [audit record](qualifications.csv) gives the precise key, result,
qualification and theorem citations. A citation such as
`Families.FrechetLimit#held_mle_limit` names the module below
`dev/lean/Asymptotics` and a declaration in it. References starting with
`UnivariateML.` are relative to `dev/lean`. The cited theorem can be one
ingredient or the theorem whose limitations are being recorded.

## Correction to the GEV fit hypotheses

**The old all-free and held-shape statements had an impossible premise.**
They required almost sure exact maximization for every positive sample
size. At one observation $x$, take $\mu=x$ at any allowed fixed shape.
The density is $e^{-1}/\sigma$, unbounded as $\sigma$ decreases to zero.
This affects the two Poisson rows and the corresponding two critical
rows at $\xi=-1/2$ outside the 46. It also affects downstream inference
using that hypothesis. A conditional proof with such a premise provides
no estimator law.

[Endpoint.GEV.singleton_no_max](../../lean/Asymptotics/Endpoint/GEVSelection.lean)
formalizes the obstruction for any slice containing this path.
The [unshifted](../../lean/Asymptotics/Endpoint/GEVModel.lean),
[shifted](../../lean/Asymptotics/Endpoint/GEVGlobalLimit.lean),
[held-shape](../../lean/Asymptotics/Families/GEVHeldShapeOracle.lean)
and [held-location or scale](../../lean/Asymptotics/Families/GEVHeldChord.lean)
hypotheses now start at **two**. Holding location or scale prevents the specific
collapse path above. Those fits use the same starting size so the
consistency argument applies uniformly across the four slices. The starting size applies
to all eight critical and fractional rows. The regular theorems already allow exceptional samples
of probability tending to zero.

For each nonempty locally closed restriction in the fitted GEV domain,
`product_rule` selects a maximizer measurably whenever one exists.
The proof uses joint upper semicontinuity of the product, including
closed contact, and countably many compact parameter sets.
`fits_of_attainment` lifts this rule to a measurable sequence if an
optimizer exists almost surely **at each** $n\ge2$. The
[three equivalence theorems](../../lean/Asymptotics/Families/GEVFitAttainment.lean)
show exactly this condition is necessary and sufficient in all four
GEV endpoint problems, including both choices of held location or scale.
The [dossier](../../../univariateML-cpp/include/cppunivariate/distributions/gev/README.md#details)
treats scale collapse, including the exceptional attained two-point
case. For fixed $-1\le\xi<0$, [negative_fits_at](../../lean/Asymptotics/Families/GEVHeldAt.lean)
now supplies almost sure attainment and uniqueness. [Held scale](pointwise-tools.md#gev-with-scale-held)
gives attainment on every sample. [Held location](pointwise-tools.md#gev-with-location-held)
gives attainment whenever the sample avoids the held value, an event
of probability one. [All coefficients free](pointwise-tools.md#gev-with-all-coefficients-free)
gives attainment on all distinct samples of size at least two, including
the exceptional pair case. Thus all eight rows have measurable exact
selections at every required sample size.

## Forty direct results

* With generalized beta upper shape held at one, write $r=pa$ for lower
  shape times power and $b$ for the endpoint. If both factors are held,
  the inclusive [optimum](../../lean/UnivariateML/Family/Endpoint2GeneralizedBeta.lean)
  is the maximum $M$ and $n(b-M)$ has an [exponential limit](../../lean/Asymptotics/Threshold/ParetoPower.lean)
  of rate $r/b$. If both factors vary, the [whole maximizing fiber and joint law](../../lean/Asymptotics/Families/GenBetaSingularRidge.lean)
  describe the endpoint and fitted product. The independent Gaussian
  product error has variance $r^2$. The labels `shape2=1` and
  `edge exponent =1` describe the same quotient when only `shape2` is held.
  These are three rows for two problems.
* When exactly one of $p,a$ is held at $c>0$, the [new held-factor proof](../../lean/Asymptotics/Families/GenBetaUnitFactor.lean)
  gives the unique inclusive optimum almost surely for $n\ge2$. Each
  maximizing product has one representative on the slice. Divide the
  full-sample product estimate by $c$. The Gaussian variance becomes
  $(r/c)^2$ and the endpoint limit retains its independence. This proves
  both held-factor rows with one argument.
* For Tukey lambda with scale fixed at the compatible uniform radius,
  [the exact argmax and interval limit](../../lean/Asymptotics/Families/TukeyUniformSingular.lean)
  give shape one and both location interval endpoints. In the
  [shape-two representation](../../lean/Asymptotics/Families/TukeyPrincipalAlias.lean)
  the radius is half the generating scale. Holding that original
  scale would change the problem.
* For the five [skew Student fits](gb2.md#a-single-active-bound-and-skew-student)
  with free $\nu$, the [slice theorems](../../lean/Asymptotics/Families/SkewStudentBound.lean)
  give global attainment and uniqueness with probability tending to one.
  The efficient Gaussian limit holds for $\nu>1$. At $\nu=1$, the joint
  law includes the exact decision to fit $\nu=1$, with limiting probability
  one half. Zero slant is included at every finite $\nu\ge1$.
* The [Fréchet law](../../lean/Asymptotics/Families/FrechetBoundLaw.lean)
  covers the all-free and scale-held fits when shape and threshold are
  free. The [GEV law](../../lean/Asymptotics/Families/GEVBoundLaw.lean)
  covers all free, location held or scale held. In these five cases
  global fits exist with probability tending to one across the regular
  range. At shape one the joint law includes the exact bound decision,
  with limiting probability $1/2$. Uniqueness holds with probability
  tending to one for the two Fréchet fits and the three positive-shape
  GEV fits. The formal GEV limit uses the Jacobian image of the
  Fréchet projection in the relevant plane.
* The [fixed-shape proof](pointwise-tools.md#fixed-positive-shape)
  covers a free Fréchet threshold with either free or held scale for
  every $\lambda>0$. Its linear GEV image gives the two-coordinate fit
  for every held $\xi>0$, completing the regular held-shape row. These
  three laws give attainment and uniqueness with probability tending to
  one. Any measurable exact fit with vanishing failure probability is
  consistent and has the ordinary inverse-information Gaussian limit.
* [Inclusive contact](pointwise-tools.md#inclusive-contact) covers three
  Pareto threshold fits and both one-endpoint nonstandard beta fits
  with all other coordinates held. Three joint Pareto III and IV fits
  use the full sample at the minimum. The limiting Gaussian nuisance
  error is independent of the exponential threshold error.
* [Full-sample joint fitting](pointwise-tools.md#full-sample-at-contact)
  resolves two nonstandard beta and two Feller–Pareto rows. The first
  pair uses the exact numerator $n$ in the opposite-shape estimate.
  The second pair retains the zero excess in the nuisance likelihood.
  Both give joint convergence with independent components.
* [Four GPD fits](pointwise-tools.md#gpd-at-and-above-the-uniform-boundary)
  use the full maximizing sets at uniform truth. Above that boundary
  the proofs transport conditional Poisson laws to arbitrary widths.
  The measurable global fit hypotheses differ by row.
* [GEV with negative shape held](pointwise-tools.md#unit-negative-shape)
  has a unique fit for every nonconstant sample when $-1\le\xi<0$.
  The fractional law holds at any endpoint. At $-1$ the endpoint is
  the sample maximum and the independent scale limit is Gaussian.
* [Joint GPD with fixed threshold](pointwise-tools.md#joint-gpd-at-uniform-truth)
  has measurable exact selections at every positive sample size.
  The law at $-1$ includes both reported coefficients and exact
  selection at arbitrary width. The same selection result supplies
  fits for the fractional theorem above $-1$.
* [GEV with scale held](pointwise-tools.md#gev-with-scale-held)
  admits exact fits on every sample. At shape minus one the estimator
  law includes the two reported free coefficients, the finer endpoint
  clearance and exact contact. Both selection probabilities tend to
  one half.

* [GEV with location held](pointwise-tools.md#gev-with-location-held)
  has measurable exact fits from sample size two. At shape minus one
  the same projected Gaussian drives scale, shape and clearance.
  Exact contact and bound selection agree with high probability.

* [GEV with all coefficients free](pointwise-tools.md#gev-with-all-coefficients-free)
  has measurable exact fits from sample size two under any atomless
  IID law. At the lower bound the joint law includes the projected
  exponent, recovered scale, all reported errors and exact contact.

## How to tackle the remaining six

All six extension rows concern [Tukey lambda](../evaluations/2026-12-13-tukey-regular.md).
The [common Lean results](pointwise-tools.md#tukey-lambda-below-one-half)
give global attainment in probability and consistency for every compatible
truth below one. Below $1/2$ they give positive information and the score
CLT. For the three fixed-shape rows they also give the Gaussian law of the
exact fit at zero and uniqueness with high probability on $[0,1)$.

The estimator laws still require work beyond $-1<\lambda<0$ and those
three logistic cases. [Localization and support control](pointwise-tools.md#tukey-localization)
now hold on a common ball of radius $K\sqrt{\log n/n}$ for every
compatible truth below one half. The [uniform Hessian theorem](pointwise-tools.md#tukey-curvature)
gives convergence to negative information over this ball. With probability
tending to one the global fit exists and is unique. Its error is
$O_P(n^{-1/2})$. The next common step is a score expansion at the fit
followed by the limiting Gaussian comparison on the free coordinates.
When shape and location vary, the lower face at $-1$ also needs a
projection and a proof of the exact selection event. With location
held that same shape is interior.

## Verification

Run `python3 dev/research/asymptotics-coverage/global_map.py --check`.
It checks the audited keys against the live indirect references and
locates the cited declarations in source. This is a source audit of the
46 rows with 245 distinct citations. The [curvature build](pointwise-tools.md#tukey-curvature-build)
checks 30 targets including 26 changed modules. The [localization build](pointwise-tools.md#tukey-localization-build)
checks 22 targets including 18 changed modules. The earlier [Tukey build](pointwise-tools.md#tukey-lambda-below-one-half)
checks 30 targets including 26 changed proof modules. The [full GEV build](pointwise-tools.md#gev-with-all-coefficients-free)
checks 28 targets including the 17 changed proof modules. The [held-location GEV build](pointwise-tools.md#gev-with-location-held)
checks 24 targets including the 11 changed proof modules. The [held-scale GEV build](pointwise-tools.md#gev-with-scale-held)
checks 18 targets including the seven changed modules. The [joint GPD build](pointwise-tools.md#joint-gpd-at-uniform-truth)
checks the global fit and arbitrary-width joint law. The [unit negative shape build](pointwise-tools.md#unit-negative-shape)
checks the fixed-shape law and the conditional transfer. The [one-bound build](pointwise-tools.md#one-active-bound)
checks the five skew Student rows. The [moving-support build](pointwise-tools.md#one-bound-with-moving-support)
checks five Fréchet and GEV rows and the [fixed-shape build](pointwise-tools.md#fixed-positive-shape)
checks three more. The [contact build](pointwise-tools.md#inclusive-contact)
checks eight Pareto and beta rows. The [full-sample build](pointwise-tools.md#full-sample-at-contact)
checks the other four. The [GPD build](pointwise-tools.md#gpd-at-and-above-the-uniform-boundary)
checks the four GPD transfers and uniform fits. The earlier targeted build below
checks the edited proofs, the GEV limit and inference dependencies and the principal results cited for
the first six direct rows.
For those nine changed modules, the transitive axiom audit of all 233
theorem declarations, including private helpers, found only `propext`,
`Classical.choice` and `Quot.sound`. The secondary shape-two alias
identity was inspected in source. The compatible-radius argmax and
interval law were both compiled.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Endpoint.GEVModel Asymptotics.Endpoint.GEVSelection \
  Asymptotics.Endpoint.GEVConfine Asymptotics.Endpoint.GEVGlobalLimit \
  Asymptotics.Endpoint.GEVHeld Asymptotics.Endpoint.GEVReported \
  Asymptotics.Endpoint.GEVCriticalMixed Asymptotics.Families.GEVRegularConfine \
  Asymptotics.Families.GEVHeldShapeOracle Asymptotics.Families.GEVHeldChord \
  Asymptotics.Families.GEVHeldChordTransfer Asymptotics.Families.GEVFitAttainment \
  Asymptotics.Inference.MixedPivotRate Asymptotics.Families.GenBetaUnitFactor \
  Asymptotics.Inference.MixedPivotCoverage Asymptotics.Families.GenBetaUnitConditional \
  Asymptotics.Families.GenBetaSingularRidge Asymptotics.Families.TukeyUniformSingular \
  Asymptotics.Threshold.ParetoPower UnivariateML.Family.Endpoint2GeneralizedBeta
```
