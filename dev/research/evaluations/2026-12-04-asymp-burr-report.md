# TASK-661 — Burr/Pareto regular asymptotics

## Outcome

Completed the first two targets in the requested order: **Lomax and
inverse Pareto, all free, every regular interior truth**. The final limit
theorems have no unproved family-specific hypotheses. They use the
library's exact-maximization-in-probability convention; the Lomax
confinement and compact separation also give consistency for vanishing
mean-likelihood slack. The later Gaussian limit for general approximate
maximizers is not claimed (a vanishing *mean* likelihood slack alone
would be insufficient at the root-n scale).

The Burr target is not closed. The shared kernel estimates are proved;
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
| burr | all free | interior | open |
| invburr | all free | interior | open; awaits Burr |
| paralogis | all free | interior | open |
| invparalogis | all free | interior | open; awaits paralogistic |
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

