# TASK-661 — Burr/Pareto regular asymptotics

## Outcome (continuation complete)

The continuation closes the Burr, inverse Burr, paralogistic and inverse
paralogistic all-free interior rows and all twenty proper nonempty held
regular rows of the six families, under exact maximization in probability.
The previous checkpoint narrative below is retained as historical evidence;
see the continuation section for the new proofs and validation.

### Checkpoint outcome

Completed the first two targets in the requested order: **Lomax and
inverse Pareto, all free, every regular interior truth**. The final limit
theorems have no unproved family-specific hypotheses. They use the
library's exact-maximization-in-probability convention; the Lomax
confinement and compact separation also give consistency for vanishing
mean-likelihood slack. The later Gaussian limit for general approximate
maximizers is not claimed (a vanishing *mean* likelihood slack alone
would be insufficient at the root-n scale).

At the checkpoint, the Burr target was not closed. The shared kernel estimates are proved;
the all-shapes confinement and local moment work required for Burr and
its linked/reciprocal relatives remain. In accordance with the requested
order, no partial standalone limit theorem is introduced for those
families.

An independent structural obstruction affects the last three targets:
unrestricted Pareto III, Pareto IV and Feller–Pareto likelihoods are
unbounded even at truths in their regular local strata. Consequently
there is no nonvacuous unrestricted global-MLE asymptotic theorem there.

## New Lean modules

* `Asymptotics/Families/BurrCommon.lean`: reusable positive-power kernel
  bounds.
* `Asymptotics/Families/Lomax.lean`: physical likelihood, normalized law,
  chart and exact moments, scalar derivatives, score independence.
* `Asymptotics/Families/LomaxConfine.lean`: full-domain positive-margin
  confinement, compact separation, consistency with vanishing slack.
* `Asymptotics/Families/LomaxRegular.lean`: reported Euclidean coordinates,
  score covariance and positive definiteness, operator Hessian and
  local envelope, information identity, exact-fit limit theorem.
* `Asymptotics/Families/InvPareto.lean`: reciprocal data transfer of
  the law, criterion, full-domain confinement and regular limit.

No existing family definitions or theorems were modified.

## Shared Burr kernel

The new shared module establishes the following inequalities:

```lean
theorem logKernel_le {k u : ℝ} (hk : 0 < k) (hu : 0 < u) :
    log k + log u - (k + 1) * log (1 + u) ≤ -1

theorem logKernel_le_large {k u : ℝ} (hk : 0 < k) (hu : 0 < u) :
    log k + log u - (k + 1) * log (1 + u) ≤
      -1 - log (log (1 + u))
```

The first follows from u/(1+u) ≤ log(1+u) and log z ≤ z−1 for
z=k log(1+u). The second uses log u ≤ log(1+u). For Burr XII with
power c and u=(x/s)^c, the physical log density is this kernel plus
log(c/x). These are common pointwise bounds; they do not by themselves
control the free power or prove all-shapes Burr confinement.

## Lomax

### Final statement

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ reportedDomain) (sample : IIDSample P (reportedLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample reportedLogDensity reportedDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

Namespace `Asymptotics.Lomax`, module `LomaxRegular.lean`.
`Parameter = EuclideanSpace ℝ (Fin 2)`; `reportedDomain` is the
positive quadrant, in the reported order (κ, λ). `Efficient` specifies
positive definite information and the centered root-n Gaussian law
with its inverse covariance. The exported theorem concludes both
consistency and that distributional limit.

The observation law is `volume.withDensity` of exp of the existing
`UnivariateML.Lomax.logDensity` on x>0, zero elsewhere. The chart
T=log(1+λX) has exactly `expMeasure κ` as its pushforward, proved
by the one-dimensional Jacobian formula. Probability normalization
and almost-sure positive support are proved, not assumed. The
reported likelihood extends the raw likelihood on the null
complement of the support by replacing a nonpositive observation
with 1, so the existing all-observations local route applies.

### Uniform confinement and compact Wald

The all-free confinement statement is:

```lean
theorem confines (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > 0, Excludes P (meanGap s logDensity p) (domain \ K) δ
```

Here `p` is a positive shape-rate pair. This is a positive per-observation
margin, uniform over the whole unrestricted complement of a compact
physical-parameter set. In particular it is suitable for later
held-slice restriction.

Write k=κ, r=λ and let a=kr. The four exclusion regions and envelopes
are:

1. **Small product** a→0: log density ≤ log a, uniformly over r.
   Choose a positive cutoff using the finite expectation of the
   true log density. Checked `excludes_small_product`.
2. **Large rate** r→∞: log density ≤ −1−log x for every parameter.
   The sharper common bound −1−log x−log log(1+rx) improves the
   envelope arbitrarily over the fixed observation interval (1,2).
   This window has strictly positive truth mass; its indicator and
   log x are integrable. Checked `excludes_large_rate`.
3. **Large product with bounded rate** a→∞, r≤R: log density ≤
   log a−a x/(1+Rx). Over (1,2), the latter factor has a fixed
   strictly positive lower bound. The same integrable window
   envelope, improved arbitrarily over (1,2), applies.
   Checked `excludes_large_product_bounded_rate`.
4. **Small rate** r→0: this includes the finite-product exponential
   face (existing `UnivariateML.Lomax.logDensity_tendsto_of_mul`).
   The uniform log-density inequality is
   log a−a x/(1+εx) for every r≤ε. Maximizing this upper bound
   after averaging gives −1−log of the empirical mean of
   x/(1+εx). A strictly positive separation is proved using a
   finite integrable proxy for the first moment:
   (exp(tT)−1)/r with 0<t≤1 and t<k. The choice of t makes
   its expectation greater than exp(−1−E ℓtruth); a dominated
   convergence argument on the minimum of the proxy and
   x/(1+εx) produces the required finite ε. Thus the exponential
   face is excluded also at *infinite-mean* Lomax truths, without
   imposing k>1. Checked `excludes_small_rate`.

The union of the four margins confines the remaining positive-rate
and positive-shape parameters to a closed bounded rectangle. Compact
Wald separation uses the global integrable envelope −1−log x,
pointwise continuous safe parameter sections, and a strict population
gap for every other finite pair. The latter follows from normalization
of the likelihood ratio, strictness of exp(t)>1+t off t=0, and
identifiability. Identifiability is proved by differentiating equal
log densities in x and evaluating the resulting affine identity
at 1 and 2.

`compact_separation` proves an `Excludes` result for every compact
set away from truth. `consistent_chart` invokes
`consistent_of_positive_excludes_chart` with any continuous report
map and vanishing mean slack. The reported-coordinate exact-fit
`consistent` specializes it with zero slack, using the ae support
event to compare likelihoods. No compact restriction is imposed on
the maximizing sequence's fit domain.

### Local proof and reported Fisher information

Writing q=x/(1+rx), the scores in order (k,r) are

* 1/k−log(1+rx);
* 1/r−(k+1)q.

The Hessian entries are −1/k², −q, −q, and −1/r²+(k+1)q².
The scalar derivatives and full Fréchet derivatives of the safe
log density and gradient are checked. On a strictly positive ball,
0≤q≤1/(minimum rate), so all Hessian entries and their operator
norm have a deterministic integrable envelope. Continuous
Hessian sections and observation measurability are proved. There
is no need for third derivatives or chaining.

The exact exponential tilt E exp(tT)=k/(k−t), t<k, proves
square-integrability of T and its mean 1/k and variance 1/k².
The derivative of the tilt gives E[T exp(tT)]=k/(k−t)².
Combining these with the bounded rate score gives centered scores,
their second moments and mixed moment, and the first two moments
of q. Hence the checked information in reported coordinates is

```text
I = [ 1/k²             1/(r(k+1))      ]
    [ 1/(r(k+1))       k/(r²(k+2))     ].
```

`score_variance` verifies directional covariance, and
`mean_hessian` verifies E Hessian = −I as a continuous linear
operator identity. Positive definite information is proved from
linear independence of the score coordinates modulo constants,
not from the determinant: differentiating a putative constant
score projection yields an affine identity in x, evaluated at 1
and 2. Almost-sure constancy extends to every positive observation
using continuity and positivity of the density. This yields
`directional_variance_pos` and `information_posDef`.

`scoreMoments` supplies the actual `ScoreMoments` structure.
The final theorem builds `WaldLocalLikelihood` using the consistency
theorem, `localLikelihood`, `mean_hessian`, and
`ScoreMoments.inverse_information_clt`. There are no residual
local or global hypotheses other than positive truth parameters,
IID sampling and the stated measurable-fit premise.

## Inverse Pareto

### Final statement

```lean
theorem mle_limit {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

Namespace `Asymptotics.InvPareto`, module `InvPareto.lean`.
The reported parameters are (shape α, scale θ), in the same
numerical order as the corresponding Lomax (shape k, rate r).
The inverse Pareto law is the reciprocal pushforward of the
normalized Lomax law. The reciprocal map is a measurable
involution on ℝ (its value at zero is immaterial). Reciprocating
the data back gives an IID sample with the original Lomax law.
The criterion subtracts 2 log x from the Lomax criterion at
1/x, and `logDensity_eq_at_positive` establishes equality to the
existing `UnivariateML.Transfer.InvPareto.logDensity`. No
Jacobian term depends on the coefficients.

`maximizes_transfer` uses the generic
`IIDSample.maximizesInProbability_mapObservations_iff` theorem.
The all-free exclusion statement also transfers:

```lean
theorem confines {p : Parameter} (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ Lomax.domain ∧
      ∃ δ > 0, Excludes P (meanGap s pairLogDensity (Lomax.toPair p))
        (Lomax.domain \ K) δ
```

The four Lomax escape envelopes carry to inverse observations
by the exact cancellation of the parameter-independent
Jacobian in the gap. The exponential face becomes inverse
exponential; all other combinations are the corresponding
shape/rate (now shape/scale) escapes. This uses the full
domain, not just a held slice.

Because parameter coordinates do not change, the information
matrix is exactly `Lomax.information` with (k,r)=(α,θ).
The score, Hessian, information identity and positive
definiteness transport under the parameter-independent data
map. The final limit uses the fully proved Lomax theorem;
nothing is assumed about the inverse fit except the same
maximization-in-probability condition.

## Other targets and remaining work

* **burr:** The shared kernel inequalities are checked but are
  not sufficient for the unrestricted three-parameter theorem.
  The existing `BurrFree.competitive_superlevel_compact` and
  `physical_criterion_and_escape` concern each fixed finite
  sample, with its own compact set and optimized Weibull/Pareto
  face values. They alone do not give a positive probabilistic
  margin on the complement of a deterministic compact set.
  The needed additions are uniform exclusion of both shape
  faces and the free power/scale escapes; population separation
  from finite parameters and from Weibull; C² and an
  integrable Hessian envelope; three-dimensional score
  covariance, information identity and independence; final
  local assembly. No new limit theorem or information claims
  are made for Burr.
* **invburr:** awaits Burr, then its reciprocal transfer, taking
  care of the reported shape-order convention. Weibull/Pareto
  faces become inverse Weibull/power. No completed theorem.
* **paralogis:** linked Burr shape restriction. The existence
  library's diagonal superlevel compactness is sample-specific;
  it would benefit from the all-free Burr confinement plus the
  appropriate coordinate restriction. Local two-dimensional
  information is still needed. No completed theorem.
* **invparalogis:** awaits paralogistic, then reciprocal data
  transfer. No completed theorem.

Two further shared bounds were checked in `BurrCommon.lean`:

```lean
theorem softplus_penalty {k z : ℝ} (hk : 0 < k) :
    min 1 k * |z| ≤ UnivariateML.BurrHeld.softplus (-z) +
      k * UnivariateML.BurrHeld.softplus z

theorem shifted_logKernel_le {k w : ℝ} (hk : 2 ≤ k) :
    w - (k+1)*log (1 + exp w/k) ≤ 2*log 2 - |w|
```

The latter also has a checked physical-density corollary
`burr_large_shape_envelope`, obtained from
`burr_shifted_logDensity`.

A useful route for the remaining Burr confinement work is to
work with Y=log X, z=c(Y−log s), a=kc, and log-data criterion

  log a − softplus(−z) − k softplus(z).

For bounded k, the penalty is at least
min(c,a)|Y−log s|; two separated positive-mass observation
windows should confine a from above, while log a bounds it
from below. The common kernel bound confines c from below.
After controlling a and log s, k→0 implies c→∞ and a
window strictly below all allowed log s makes the criterion
diverge down. For large k, use w=z+log k. Concavity of log
gives k log(1+exp(w)/k) ≥ 2 log(1+exp(w)/2) for k≥2, hence
a logistic-type penalty bound in w; this suggests controlling
c and the shifted intercept independent of k. On the
remaining compact c/intercept ranges the k→∞ limit is
Weibull. A truncation of the log-likelihood ratio at −2
retains a strict expected gap even if the Weibull log
likelihood has expectation −∞. The pointwise penalties above are now checked, but the
remaining population-window and truncated face arguments are
proof directions, not completed coverage.

### Structural obstruction: Pareto III, Pareto IV, Feller–Pareto

The requested full fit domain is essential. These targets are not
merely difficult compactification problems. For any nonempty sample,
subtract its minimum to obtain d_i≥0 with at least one d_i=0. Fix a
permissible lower-edge power strictly below one and let the threshold
approach the sample minimum from below. The log-density contribution
at the minimum tends to +∞, whereas contributions at positive
excesses remain finite. The likelihood is unbounded irrespective of
the lower-edge power of the *truth*. Restricting only the truth to
the regular local stratum (edge exponent >2) does not remove the
competing path.

Existing checked Lean evidence (not edited):

* `UnivariateML.Endpoint2ParetoIII.threshold_spike` and
  `free_threshold_unbounded`.
* `UnivariateML.Endpoint2ParetoIV.threshold_spike` (also
  `simultaneous_collapse`, even for fixed positive power).
* `UnivariateML.Endpoint2FellerPareto.structural_unbounded`, with all
  four hold options set to none, explicitly concludes an unbounded
  objective and an empty finite maximizing set.

All three dossiers state all-free unboundedness. Comparison by any
finite near-optimal slack is impossible, since the supremum is +∞.
No positive confinement margin can exclude those competitors.
An exact-fit implication alone would be vacuous, not evidence for a
regular all-free MLE. A meaningful local or constrained-fit theorem
needs a different fitting domain or estimator premise. No Gaussian
theorem is claimed for these rows.

## Coverage rows

| Family | Regime | Point | Status |
|---|---|---|---|
| lomax | all free | interior | closed, exact-fit regular limit |
| invpareto | all free | interior | closed, exact-fit regular limit |
| burr | all free | interior | closed, exact-fit regular limit |
| invburr | all free | interior | closed, exact-fit regular limit |
| paralogis | all free | interior | closed, exact-fit regular limit |
| invparalogis | all free | interior | closed, exact-fit regular limit |
| pareto3 | all free | edge exponent >2 | obstructed for unrestricted global fits |
| pareto4 | all free | edge exponent >2 | obstructed for unrestricted global fits |
| fpareto | all free | edge exponent >2 | obstructed for unrestricted global fits |

The coverage CSV is unchanged for coordinator review. No named
sorries, admitted declarations or conditional limit statements
standing in for unproved family facts.

## Validation and resources

All Lean checks ran from `dev/lean` with the specified CPU reservation,
`nice -n 10`, `LEAN_NUM_THREADS=1`, and a 1200-second timeout.
No Mathlib update, cache fetch, non-Lean build, board edit, git
write, or commit was performed.

Final successful direct checks after narrowing the Mathlib imports:

| Module/stage | Wall s | Maximum RSS KB |
|---|---:|---:|
| BurrCommon | 3.45 | 1,444,452 |
| Lomax | 30.26 | 1,897,288 |
| LomaxConfine | 3.27 | 1,754,592 |
| LomaxRegular | 6.78 | 1,812,544 |
| InvPareto | 4.62 | 1,683,380 |

The initial integrated build had to compile many previously uncached
Asymptotics modules in this worktree. It completed in 1168.87 s,
peak RSS 2,180,980 KB, 8800 jobs. Subsequent integrated builds
were incremental (27.94 s, 14.13 s, 22.27 s). None rebuilt
Mathlib. With all five new modules reachable via a temporary import of
`Asymptotics.Families.InvPareto` from the root, the final build
completed successfully:

```text
Build completed successfully (8810 jobs).
53.70 s 1715840 KB
```

The final build replayed existing warnings and emitted style warnings
(long lines, heartbeat-limit comments) in the new modules; there were
no proof errors. Peak observed RSS across the checks/builds was
2,180,980 KB. No declaration in the new modules took 60 seconds.
The root file was restored and the required git diff check passed.


## Continuation: Burr clan and held fits

### Burr (all positive shape1, shape2, scale)

Write $k,c,s$ for the reported coefficients, $y=\log x$,
$m=\log s$, $z=c(y-m)$. The normalized log-data criterion is
$\log k+\log c+z-(k+1)\log(1+e^z)$. The physical
criterion subtracts $\log x$, independent of the parameters, and
`Burr.physicalLogDensity_eq` identifies it with the existing
`UnivariateML.BurrHeld.logDensity`. In `BurrModel`, the map
$y\mapsto e^{c(y-m)}$ sends the law to the unit-rate Lomax law;
normalization and moments are proved, not assumed.

* **Small shape region** $(0<k\le2)$: the criterion is bounded by
  $\log(kc)-\min(c,kc)|y-m|$. Two disjoint fixed windows,
  each of positive true probability, give an empirical lower bound on
  the distance penalty simultaneously for every location. This bounds
  $kc$ away from zero and infinity, $c$ away from zero, and $m$
  in a compact interval, on a high-probability event. An additional
  window strictly below the allowed locations rules out
  $c\to\infty$, hence $k\to0$, including the Pareto escape.
  `Burr.confines_low_shape` supplies a positive uniform margin.
* **Large shape region** $(k\ge2)$: put $m'=m-\log k/c$.
  The shifted kernel is bounded by
  $\log c+2\log2-c|y-m'|$, so the same window argument confines
  $c,m'$. This includes joint scale/power/shape escapes, not only
  paths with nuisance parameters fixed.
* **Weibull face**: on the remaining compact $(c,m')$ set,
  use the continuous chart $1/k\to0$. The limit log density is
  $\log c+c(y-m')-e^{c(y-m')}$.
  The normalized Weibull law differs from the finite Burr truth
  (different criterion derivatives at the tails). Truncate candidate
  log likelihood below by the true criterion minus 2; strict expected
  gap follows from normalization and the strict exponential inequality.
  This avoids assuming a finite negative expectation for the
  untruncated Weibull criterion. A tube argument and finite compact
  neighborhoods give uniform exclusion of the face
  (`Burr.excludes_weibull_face`).
* `Burr.confines` combines the regions into one compact set strictly
  inside the positive domain and one positive mean-gap margin;
  `Burr.compact_separation` handles every compact subset excluding the
  truth by finite Wald neighborhoods and tail identifiability.
  `Burr.reported_confines` and `Burr.physical_confines` export the
  same Excludes conclusion in reported coordinates, respectively
  for log data and physical positive observations.

**Local route.** `BurrLocal` differentiates the criterion twice in
the physical coefficient vector. For a box $R^{-1}\le p_i\le R$,
$R\ge1$, the score norm is bounded by
$18R^3(1+|y|)$, the Hessian norm by
$18(3R(1+|y|))^5$, and the density by
$R^2e\exp(-R^{-2}|y|)$. These envelopes supply all required
integrability and continuity on a ball; no third derivative or chaining
is needed. In `BurrInformation`, differentiating normalization
twice under the integral gives centered score and the information
identity. Positive definiteness is established by linear independence
modulo constants: the left-tail linear growth identifies the power
coefficient, the right-tail growth identifies the shape coefficient,
and the scale score has distinct limits. No determinant calculation is
used for this step. `ScoreMoments.inverse_information_clt` and
`WaldLocalLikelihood` give the limit.

For the reported vector $(k,c,s)$, set $d=y-\log s$,
$F=(1+e^{-cd})^{-1}$, $D=1-(k+1)F$. The score is
$(1/k-\log(1+e^{cd}),1/c+dD,-cD/s)$.
`Burr.information` is the negative expected explicit Hessian matrix
in `BurrLocal`, proved equal to score covariance in
`BurrInformation`. This is the physical-scale information, not
the log-scale information.

### Inverse Burr

Reciprocal data and inverse scale: at inverse Burr coefficient
$(k,c,s)$ the source Burr coefficient is $(k,c,1/s)$.
`InvBurr.logDensity_eq` identifies the target criterion with the
existing `ShapeFacesInverseBurr.logDensity`. The inverse-Weibull,
power-endpoint and joint degeneracy escapes are the images of the
Burr exclusions. `InvBurr.confines` transfers the entire compact
margin by the involution. The local route is data transform plus
`Reparam.efficient_map`, not a second envelope calculation.
Writing $q=(k,c,1/s)$, and $D_g=\operatorname{diag}(1,1,-1/q_2^2)$,
the reported target information is
$D_g^{-T}I_B(q)D_g^{-1}$ (zero-based coordinate index 2).
The same diagonal transformation commutes with taking principal
submatrices, as proved in `BurrTransfer.targetInformation_submatrix`.

### Paralogistic

The linear map `Paralogis.tie` takes $(a,s)$ to $(a,a,s)$.
The criterion equals the existing Burr criterion at the tied shapes.
All escape competitors belong to the Burr domain. The compact image
under the continuous left inverse `untie` confines the entire tied
domain (`Paralogis.log_confines`, `Paralogis.confines`).
No separate face theorem is required. `BurrAffine` restricts
confinement, compact separation and the continuous Hessian envelope
to an injective affine chart with a continuous left inverse.
It handles non-isometric maps by reducing the ball radius, so the
shape is not rescaled by square root of two. The information is
$A^T I_B(Ap)A$, where
$A=\begin{pmatrix}1&0\\1&0\\0&1\end{pmatrix}$.
The held-coordinate map composes with (A), giving the principal
submatrix of this information.

### Inverse paralogistic

The reciprocal and inverse-scale transfer is applied to the
tied model, with $(a,s)\mapsto(a,1/s)$.
`InvParalogis.logDensity_eq` identifies the existing inverse Burr
criterion with tied shapes. `InvParalogis.confines` transfers the full
domain margin. The information is the inverse-Jacobian congruence of
paralogistic information at $(a,1/s)$, as above with
$D_g=\operatorname{diag}(1,-1/q_1^2)$.
No additional escape or local assumptions are introduced.

### Held Lomax and inverse Pareto

`LomaxHeld` applies `Held.mle_limit_confined` to either single
free coordinate, the other held at truth. It uses the checkpoint
whole-domain confinement and compact Wald margins. It reconstructs
the reported continuous Hessian and local witness and proves
equality of the Hessian to the checkpoint Hessian by derivative
uniqueness. The information is the corresponding one-entry principal
submatrix of the checkpoint information in reported rate/shape
coordinates. The inverse Pareto held limit uses the same score
information and the reciprocal data transform. Its explicit
`InvPareto.Held.inverseLaw` is the pushforward of
`Lomax.reportedLaw` by `MeasurableEquiv.inv ℝ`. The existing
checkpoint reciprocal equivalence is opaque across modules, so no
Lean equality to the checkpoint's opaque `InvPareto.law` is exported;
the held theorem uses the explicit reciprocal law and the existing
`InvPareto.logDensity`. The reciprocal involution and likelihood
Jacobian cancellation are proved.

### Checked limit statements

**`Asymptotics.Burr.mle_limit`**

```lean
theorem mle_limit (hp : p ∈ reportedDomain) (s : IIDSample P (physicalLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s physicalLogDensity reportedDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

**`Asymptotics.Burr.mle_limit_held`**

```lean
theorem mle_limit_held {k : ℕ} (e : Fin k ↪ Fin 3) (hp : p ∈ reportedDomain)
    (s : IIDSample P (physicalLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ physicalLogDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (reportedInterior p hp) (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

**`Asymptotics.InvBurr.mle_limit`**

```lean
theorem mle_limit (hp : p ∈ domain) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

**`Asymptotics.InvBurr.mle_limit_held`**

```lean
theorem mle_limit_held {k : ℕ} (e : Fin k ↪ Fin 3) (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (Burr.reportedInterior p hp) (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

**`Asymptotics.Paralogis.mle_limit`**

```lean
theorem mle_limit (hp : p ∈ domain) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

**`Asymptotics.Paralogis.mle_limit_held`**

```lean
theorem mle_limit_held {k : ℕ} (e : Fin k ↪ Fin 2) (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (interior p hp) (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

**`Asymptotics.InvParalogis.mle_limit`**

```lean
theorem mle_limit (hp : p ∈ domain) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

**`Asymptotics.InvParalogis.mle_limit_held`**

```lean
theorem mle_limit_held {k : ℕ} (e : Fin k ↪ Fin 2) (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (Paralogis.interior p hp) (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

**`Asymptotics.Lomax.Held.mle_limit`**

```lean
theorem mle_limit (i : Fin 2) {p : Parameter} (hp : p ∈ reportedDomain)
    (s : IIDSample P (reportedLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability s
      (fun x z ↦ reportedLogDensity x (Asymptotics.Held.chart (coordinate i) p (scalar (p i)) z))
      (point (coordinate i) (sliceInterior p hp) (scalar (p i))).domain m) :
    Consistent P m.estimate (scalar (p i)) ∧
      Efficient P m.estimate (scalar (p i))
        ((information p).submatrix (fun _ : Fin 1 ↦ i) (fun _ : Fin 1 ↦ i))
```

**`Asymptotics.InvPareto.Held.mle_limit`**

```lean
theorem mle_limit (i : Fin 2) {p : Parameter} (hp : p ∈ domain)
    (s : IIDSample P (inverseLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity x (chart (coordinate i) p (scalar (p i)) z))
      (point (coordinate i) (Lomax.Held.sliceInterior p hp) (scalar (p i))).domain m) :
    Consistent P m.estimate (scalar (p i)) ∧
      Efficient P m.estimate (scalar (p i))
        ((information p).submatrix (fun _ : Fin 1 ↦ i) (fun _ : Fin 1 ↦ i))
```


### Coverage rows closed in continuation

All entries below have point `interior` and local type `regular`;
the regime names are the held coefficients as in the coverage CSV.

| Family | Regimes closed | Count |
|---|---|---:|
| lomax | kappa; lambda | 2 |
| invpareto | scale; shape | 2 |
| burr | all free; scale; shape1; shape2; scale+shape1; scale+shape2; shape1+shape2 | 7 |
| invburr | all free; scale; shape1; shape2; scale+shape1; scale+shape2; shape1+shape2 | 7 |
| paralogis | all free; scale; shape | 3 |
| invparalogis | all free; scale; shape | 3 |

Total: **24 new regular rows, 26 including the two checkpoint all-free
rows**. No boundary-truth limit rows or all-fixed evaluation rows are
claimed. Pareto III, IV and Feller–Pareto remain structurally
obstructed as recorded above. Coverage CSV unchanged.

### Scope and remaining limitations

The statements quantify over every measurable estimator sequence
satisfying `MaximizesInProbability` on the full relevant domain.
They are not conditional on unproved family-specific regularity,
identifiability, moment, or confinement facts. As at the checkpoint,
the Gaussian theorem is for exact maximization with probability
tending to one; the stronger arbitrary near-MLE formulation is not
proved. In particular vanishing *mean* likelihood slack is inadequate
for efficiency: a deterministic parameter perturbation larger than
 $n^{-1/2}$ can have vanishing mean slack. A suitable root-n
approximate-optimization theorem would require a stronger error
premise and a separate local argmax argument. The Excludes margins
do apply to vanishing mean slack for consistency via the generic
confinement machinery. No admitted declaration or placeholder
hypothesis is retained.

### Continuation validation

Successful direct Lean checks (wall seconds and maximum RSS in KB):

| New module | Wall s | Maximum RSS KB |
|---|---:|---:|
| LomaxHeld | 7.92 | 1,766,396 |
| BurrModel | 2.63 | 1,700,124 |
| BurrConfine | 10.14 | 1,743,116 |
| BurrFace | 3.67 | 1,743,152 |
| BurrLocal | 11.23 | 1,970,012 |
| BurrInformation | 6.69 | 1,824,692 |
| BurrRegular | 2.91 | 1,690,760 |
| BurrAffine | 5.65 | 1,720,544 |
| BurrTransfer | 3.60 | 1,737,812 |
| Paralogis | 5.76 | 1,729,372 |
| BurrMargins | 3.94 | 1,699,580 |

All checks used the requested single-thread CPU wrapper, nice level,
and 1200-second timeout. The largest new file has 610 lines.

The final aggregate build temporarily imported `BurrMargins` (which
reaches all ten Burr-clan modules) and `LomaxHeld` in
`dev/lean/Asymptotics.lean` before its public section.

```text
Build completed successfully (8862 jobs).
8.20 s 1516060 KB
```

The root was restored; `git diff --exit-code dev/lean/Asymptotics.lean`
passed. A source scan of all eleven new modules found no forbidden
proof placeholders. No declaration took 60 seconds. The build
reported linter warnings but no proof errors; no Mathlib rebuild,
commit, git write, board edit or non-Lean build was performed.
