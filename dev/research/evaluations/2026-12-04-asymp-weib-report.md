# TASK-663 — regular all-free Weibull-type asymptotics

2026-12-04 · `codex/asymp-weib` · uncommitted working copy

## Initial-pass status (superseded by the continuation below)

The first target, all-free Fréchet, has a moving support edge. Its prescribed
inverse-Weibull transfer works only after **holding** the threshold. The
observations `x - mu` are not a fixed measurable observation transformation
when `mu` is to be estimated. In addition, neither of the prescribed
real-valued fixed-neighborhood local theorems can be instantiated literally
for this family. A positive shape makes the log density tend to minus
infinity at the moving threshold, rather than merely making a Hessian
envelope nonintegrable. The new Lean module proves this obstruction, even
without asking for a derivative.

Three modules supply **full-domain Fréchet consistency**, including the
Gumbel seam, and the **centered, positive-definite, three-coordinate score
and its inverse-information CLT**. The remaining estimator-limit obligation
is the extended-log local expansion and expected Hessian identity. No
all-free coverage row is claimed closed. In accordance with the requested
sequential completion rule, later families are not started before the
Fréchet target closes. This is an incomplete sweep, not a proof of
nonregularity of the all-free Fréchet MLE.

## Fréchet

### Verified fixed-threshold transfer

`Asymptotics/Families/Frechet.lean` imports the existing inverse Weibull
asymptotics and the existence library's Fréchet location escape, without
modifying either. The shape and physical scale coordinates coincide exactly
on positive gaps:

```lean
theorem gap_logDensity_eq (y : LogLocScale.Positive) {r : V}
    (hr : r ∈ LogLocScale.shapeScaleDomain) :
    LogLocScale.InvWeibull.logDensity y r =
      UnivariateML.Frechet.logDensity (r 0) (r 1) (y : ℝ)
```

Here `V = EuclideanSpace ℝ (Fin 2)`. The proved limit is for the
held-threshold slice:

```lean
theorem held_threshold_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ LogLocScale.shapeScaleDomain)
    (sample : IIDSample P (LogLocScale.InvWeibull.law r))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample
      (fun y p ↦ UnivariateML.Frechet.logDensity (p 0) (p 1) (y : ℝ))
      LogLocScale.shapeScaleDomain m) :
    Consistent P m.estimate r ∧
      Efficient P m.estimate r (LogLocScale.InvWeibull.information r)
```

The observation law is on positive gaps and the information is the already
proved inverse Weibull Fisher information in `(lambda, sigma)`, transported
from Gumbel by the Jacobian in `LogLocScale.Model`. The local route is
the existing concave Gumbel route, with the measurable log observation
transform and smooth parameter reparametrization. This does not provide any
information involving the estimated threshold. The above exact-maximization
theorem does not assert root-n normality from mere mean-likelihood slack
tending to zero.

### Verified obstruction for the all-free local route

The existing theorem `UnivariateML.Shape3Frechet.held_shape_scale_location_ends`
gives a limit for the total log likelihood of a sample. Specializing to the
singleton zero-gap vector proves the one-observation endpoint limit:

```lean
theorem gap_logDensity_tendsto_bot {k s : ℝ} (hk : 0 < k) (hs : 0 < s) :
    Tendsto (UnivariateML.Frechet.logDensity k s) (𝓝[>] 0) atBot
```

```lean
theorem no_continuous_gap_extension {k s : ℝ} (hk : 0 < k) (hs : 0 < s)
    (f : ℝ → ℝ) (hf : ∀ d > 0, f d = UnivariateML.Frechet.logDensity k s d) :
    ¬ ContinuousAt f 0
```

```lean
theorem no_common_location_neighborhood {k s μ r : ℝ}
    (hk : 0 < k) (hs : 0 < s) (hr : 0 < r)
    (L : ℝ → ℝ → ℝ)
    (hL : ∀ x t, t < x → L x t = UnivariateML.Frechet.logDensity k s (x-t)) :
    ¬ (∀ x > μ, ContinuousOn (L x) (Metric.ball μ r))
```

For every fixed radius, the observation `x = mu + r/2` lies above the truth
threshold and has its moving support edge strictly inside that location
neighborhood. Every real extension agreeing with the true log density on
strict support is discontinuous there. This prevents supplying
`LocalLikelihood.deriv_log` on a fixed ball for every observation, even at
interior truths with `lambda > 1`. The fallback
`Chaining.C1LocalLikelihood.expansion` and
`continuous_remainder` would also imply continuity of the log density on
the ball, hence do not solve this problem directly.

The actual asymptotic limit is not contradicted. A local theorem that
permits shrinking neighborhoods and extended-real log densities is needed.
One must first obtain sufficient stochastic localization and then control
the event that observations approach the moving endpoint on the local
scale. The Fréchet lower-tail CDF on positive gaps is
`exp(-((x-mu)/sigma)^(-lambda))`, so the endpoint is exponentially unlikely
at root-n distances; this is a promising route, not a checked replacement
for the fixed-ball theorem.

### Full-domain confinement and consistency (proved)

`Asymptotics/Families/FrechetGeometry.lean` is the all-free model, with
`Param = ℝ × ℝ × ℝ` in the order (lambda, mu, sigma), and
`fitDomain = {p | 1 ≤ p.1 ∧ 0 < p.2.2}`. The shifted inverse-Weibull law
is proved to be a probability law and to have its actual GEV-form
Lebesgue density. The finite truth log has an integrable measurable
version `truthLog`; candidate log densities are extended real, including
minus infinity on support violations.

The chart is `toGEV (lambda, mu, sigma) = (mu+sigma, sigma/lambda, 1/lambda)`.
The inverse chart is proved on its positive-shape image. Both the finite
strict-support likelihood and the extended log density agree exactly with
the existing GEV definitions, not merely up to an additive term:

```lean
theorem extended_logDensity_eq_gev {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    logDensity x p = Endpoint.GEV.logDensity (-x) (toGEV p)

theorem law_eq_density {p : Param} (hp : p ∈ fitDomain) :
    law p = volume.withDensity (fun x ↦ ENNReal.ofReal
      (Endpoint.GEV.density (-x) (toGEV p)))
```

We reuse the uniform GEV bounds on density and squared-distance times
density (not the negative-shape truth-specific confinement theorem).
Writing `a = sigma/lambda` and `b = mu+sigma`, the resulting pointwise
extended-log envelopes are

```lean
theorem logDensity_scale_bound {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    logDensity x p ≤ (Real.log (2/(p.2.2/p.1)) : EReal)

theorem logDensity_location_tail_bound {p : Param} (hp : p ∈ fitDomain)
    {x : ℝ} (hx : x ≠ p.2.1+p.2.2) :
    logDensity x p ≤
      (Real.log (3*(p.2.2/p.1)/(x-(p.2.1+p.2.2))^2) : EReal)
```

The escapes and their verified exclusions are:

| Escape in the chart | Envelope / proof |
|---|---|
| Effective scale diverges | `large_scale_excludes`: constant observation envelope log(2/a), eventually below the true expected log by one. |
| Effective scale collapses | `small_scale_excludes_far`: log C + (2 1_A(x)-1) log a, with A separated from b and truth mass above one half. `small_scale_excludes`: choose three separated quantile regions, each of mass 0.3. For every b, two are separated from b; their union has mass 0.6. A finite union of three uniform exclusions covers every location. Nonatomicity, continuous CDF and existence of the quantiles are proved. |
| Effective location diverges, scale bounded and positive | `location_excludes`: use a bounded observation set A of positive truth mass, a constant bound log(2/L) outside it, and the squared-distance tail envelope on it. Choose the constant envelope on A sufficiently negative to obtain a strict expected gap. |
| Gumbel seam (lambda → infinity with a,b finite) | `effective_confinement` keeps the shape-zero face in a compact GEV chart. The existing normalized GEV density, upper semicontinuity, identifiability and compact density envelope are reused. `reflected_strict_affinity` proves strict Hellinger affinity below one at every distinct chart parameter, including shape zero. `compact_sqrt_envelope` uses the compact density supremum on shrinking chart balls, with integrable envelope proportional to 1/(1+d²) divided by the true density. Dominated convergence yields strict expected separation. `compact_separation` covers the compact subset away from the truth by finitely many such neighborhoods. |

All exclusions allow the full fitted shape range lambda ≥ 1; no held
parameter or a priori confining assumption is imposed. In the original
parameters, joint physical-scale, threshold and shape escapes are covered
by the chart decomposition, including physical scale and threshold
diverging simultaneously along the Gumbel path. The existing finite-data
collapse theorem `UnivariateML.AllFreeFrechet.unrestricted_unbounded`
explains the necessity of the restricted domain; the individual
`gumbel_path` convergence alone would not imply stochastic exclusion.

The chart contrast is pulled back on a common full-measure event for all
observations and all candidates. Continuity of the inverse chart at the
positive-shape truth produces the following full-domain theorem (section
variables `{Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
[IsProbabilityMeasure P]`):

```lean
theorem full_domain_excludes {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (truthLog p) logDensity)
      (fitDomain ∩ {q | ε ≤ dist q p}) δ
```

This excludes every competitive parameter at positive reported-coordinate
distance on the same good event, and can be restricted to held slices
using `Excludes.mono`. The intermediate chart confinement theorem is:

```lean
theorem effective_confinement {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ Endpoint.GEV.fitDomain ∧
      ∃ δ > 0, Excludes P (extendedMeanGap s (truthLog p) logDensity)
        {q | q ∈ fitDomain ∧ toGEV q ∉ K} δ
```

The actual near-maximizer consistency theorem uses only competitiveness
with the truth, hence is stronger than requiring global optimality:

```lean
theorem consistent_of_competitive {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fitDomain ∧
      0 ≤ slack n ω ∧
      ((∑ i ∈ Finset.range n, truthLog p (s.obs i ω)) : ℝ) ≤
        (∑ i ∈ Finset.range n, logDensity (s.obs i ω) (m.estimate n ω)) +
          (((n:ℝ)*slack n ω : ℝ):EReal))}) atTop (𝓝 0)) :
    Consistent P m.estimate p
```

This consistency result covers the regular interior and also the
restricted shape-one truth. It requires vanishing *mean* slack; a
root-n estimator limit would require a stronger approximation criterion.

### Three-coordinate score, information covariance and score CLT (proved)

`Asymptotics/Families/FrechetScore.lean` proves the actual scalar
derivatives of the existence library's log density in each of the three
reported coefficients. For y=x-mu>0, t=(y/sigma)^(-lambda), the vector is

* shape: 1/lambda + (t-1) log(y/sigma);
* threshold: (1+lambda-lambda t)/y;
* physical scale: lambda(1-t)/sigma.

The standardized observation z=lambda log(y/sigma) has the standard
maximum-Gumbel law, by a proved measure-map identity. This standardization
is fixed at the truth; there is no parameter-dependent observation
transfer in the maximization argument. The score in these standardized
observations still denotes **reported coefficient** derivatives:

```lean
noncomputable def standardScore (k s z : ℝ) : V3 :=
  !₂[(1-z+z*Real.exp (-z))/k,
    Real.exp (-(k⁻¹*z))*(1+k-k*Real.exp (-z))/s,
    k*(1-Real.exp (-z))/s]
```

Here `V3 = EuclideanSpace ℝ (Fin 3)`. All three scores are square
integrable by the existing Gumbel tilted polynomial moments. Means are
zero by integration by parts: the weighted scores are derivatives of
the base density times, respectively, z/k, -k exp(-z/k)/s and -k/s.
The antiderivatives and derivatives are integrable. All projections
have the required variance.

Rank is proved by linear independence modulo constants. In the positive
t variable the shape score grows logarithmically as t→0, whereas the
other two are bounded. This first isolates its coefficient. As t→∞ the
threshold score grows like a nonzero multiple of t^(1+1/k), whereas
the remaining scale score is affine. This isolates the threshold
coefficient, leaving the nonconstant scale score. This argument is
formalized by `score_shapes_independent`, transported to the actual
reported derivatives by `reported_score_projection_constant`, and
then extended from zero variance almost everywhere to the entire
standardized line by continuity and the positive observation density.
No determinant computation is used.

The information matrix is the covariance of the reported scores:

```lean
noncomputable def information (k s : ℝ) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ cov[fun z ↦ standardScore k s z i,fun z ↦ standardScore k s z j;standardLaw]
```

The shift does not appear in this matrix. We have proved its positive
definiteness, the score covariance identity, and the full
`ScoreMoments` structure in the physical observation law:

```lean
theorem reportedScoreMoments {k μ s : ℝ} (hk : 0 < k) (hs : 0 < s) :
    ScoreMoments (reportedLaw k μ s) (reportedScore k μ s) (information k s)
```

`reportedLaw k μ s` is exactly the shifted inverse-Weibull measure
used by `Asymptotics.Frechet.law (k,μ,s)` in the geometry module. With local notation
`op = Matrix.toEuclideanCLM (𝕜 := ℝ)`, the proved score limit is

```lean
theorem inverse_information_score_clt {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    {k μ s : ℝ} (hk : 0 < k) (hs : 0 < s)
    (sample : IIDSample P (reportedLaw k μ s)) :
    TendstoInDistribution
      (fun n ω ↦ op (information k s)⁻¹
        (normalizedScore sample (reportedScore k μ s) n ω))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (information k s)⁻¹)
```

This is a score CLT, **not** an estimator CLT.

### Remaining all-free local obligation

The two supplied ordinary local route structures are incompatible with
the genuine extended-real likelihood on a fixed ball, as proved above.
The Hessian expectation identity and an adapted local likelihood
transfer for the moving support remain open. A mathematically viable
direction is a smooth *upper* extension of the log likelihood near
the edge, with a bounded floor at a fixed fraction of each observation's
true gap. The extension would match the actual likelihood on root-n
neighborhoods with probability tending to one. Its derivative envelope,
mean curvature, root-n localization and comparison between the true
maximizer and the auxiliary smooth maximizer would all need proofs.
A simpler arbitrary real extension is ruled out by the endpoint limit;
mere consistency is not enough to guarantee no support crossing on its
random estimation neighborhood.

No replacement local theorem or expected-Hessian identity is asserted
as proved. There is no theorem with a placeholder or an implicit
unproved family hypothesis standing in for the estimator asymptotic
normality.

## Initial-pass coverage ledger

| Family | Regime | Point | Status |
|---|---|---|---|
| frechet | all free | interior | consistency and score CLT proved; estimator limit open (moving-support local route obstruction) |
| dweibull | all free | interior | not started (sequential order) |
| gompertz | all free | interior | not started (sequential order) |
| sgomp | all free | interior | not started (sequential order) |
| expweibull | all free | interior | not started (sequential order) |
| pgw | all free | interior | not started (sequential order) |
| bhatt | all free | interior | not started (sequential order) |
| dgamma | all free | interior | not started (sequential order) |
| gev | all free | interior (regular stratum) | not started (sequential order) |

The additional `frechet,mu,interior` held-threshold row has an exact
inverse-Weibull limit on positive gaps, as written above. This is not a
requested all-free row. The coverage CSV is unchanged.

## Initial-pass validation

All three new modules use the repository module convention and contain
no proof placeholders or new axioms. Each was directly checked with
the prescribed CPU wrapper, niceness, `LEAN_NUM_THREADS=1`, and a
single Lean invocation. The final successful direct checks were:

| Module | Wall time | Peak RSS |
|---|---:|---:|
| Frechet.lean | 3.49 s | 1,683,760 KiB |
| FrechetGeometry.lean | 7.55 s | 1,834,040 KiB |
| FrechetScore.lean | 10.42 s | 1,753,260 KiB |

An initial umbrella build, with only the first module temporarily
imported, ran to the 1200-second cap (exit 124) while processing the
existing dependency graph. It had no reported Lean errors before the
timeout; its root import was restored. The final umbrella build temporarily imported all three modules
and **completed successfully (8804 jobs)**, exit status 0, in 61.29 s
with peak RSS 1,823,820 KiB. No Mathlib rebuild or update was requested.
After the build the temporary root imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` passed. The working
copy contains only the three new Lean files and this report; no git
write or board edit was performed.

## Initial-pass unresolved steps

* The expected negative Hessian equals the score covariance at the
  all-free Fréchet truth; this remains to be proved for the actual
  Hessian.
* An extended-log local route (or a proved equivalent real smooth
  majorant and comparison argument), including the stochastic
  localization and estimator-level root-n expansion.
* The eight subsequent families, in their requested order, are not
  started. Their all-free coverage rows remain unchanged.

No `sorry`, `admit`, `axiom` or `native_decide` was used in any
final new Lean module.

## Continuation — 2026-12-04

The ordering constraint was relaxed and the branch fast-forwarded to master
(39477aae → 8a3a85ba) to use the held-slice infrastructure. The result
is **one completed all-free family (Gompertz), its two held slices, and
the two remaining fixed-threshold Fréchet slices**, in addition to the
earlier fixed-threshold Fréchet theorem. Other all-free rows are open.
A pointwise smoothness theorem is not a local likelihood theorem.

### Moving-support comparison and Fréchet

Asymptotics/Local/MovingSupport.lean supplies:

- clearance_failure_le and clearance_failure_tendsto: the union bound
  and convergence for observation exclusion sets of mass o(1/n).
- bounded_of_curvature: if on events of vanishing failure measure the
  feasible-competitor upper bound gives k‖aₙ‖² ≤ ⟨uₙ,aₙ⟩+C, with
  positive k, nonnegative C and tight uₙ, then aₙ is tight.
- tight_shrinking_window: tight coordinates lie in a deterministic
  window with √n rₙ → ∞ with probability tending to one.
- scalar_segment_remainder: Taylor bound along a single feasible segment
  from a bound on the difference of its second derivative from the
  quadratic approximant.
- limit_of_shrinking_window: combines the curvature bound, shrinking
  window and local comparison. This is a generic comparison theorem,
  not a family-independent proof of curvature.

```lean
theorem limit_of_shrinking_window [IsProbabilityMeasure P]
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → E}
    {a b u : ℕ → Ω → E} (ha : ∀ n, AEMeasurable (a n) P)
    (hb : TendstoInDistribution b atTop Z (fun _ ↦ P) Q)
    {k C : ℝ} (hk : 0 < k) (hC : 0 ≤ C) (hu : BoundedInProbability P u)
    {H : ℕ → Set Ω} (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0))
    (hcurv : ∀ n w, w ∈ H n → k*‖a n w‖^2 ≤ ⟪u n w,a n w⟫+C)
    {r : ℕ → ℝ}
    (hr : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*r n) atTop atTop)
    {qa qb Aa Ab : ℕ → Ω → ℝ}
    (hlocal : ∀ ε > 0, ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n →
        ‖a n w‖ < Real.sqrt (n:ℝ)*r n →
        ‖b n w‖ < Real.sqrt (n:ℝ)*r n →
        (k/2)*‖a n w-b n w‖^2 ≤ qa n w-qb n w ∧
        |Aa n w-qa n w| ≤ ε*(‖a n w‖+‖a n w‖^2) ∧
        |Ab n w-qb n w| ≤ ε*(‖b n w‖+‖b n w‖^2) ∧ Aa n w ≤ Ab n w) :
    BoundedInProbability P a ∧
      TendstoInMeasure P (fun n w ↦ a n w-b n w) atTop (fun _ ↦ 0) ∧
      TendstoInDistribution a atTop Z (fun _ ↦ P) Q
```

Here a is the root-n estimation error, b the quadratic oracle, u the
normalized score, H the localization-good event, and G the support-safe
local-expansion good event. Comparison is for negative log likelihood.
The quadratic gap controls squared distance by positive curvature. Exact
optimization is used in comparison; fixed slack in localization alone
does not give efficiency for merely bounded optimization error.

Families/FrechetClearance.lean verifies the actual edge CDF and exact
logarithmic-cutoff probabilities:

```lean
theorem lower_edge_probability {p : Param} (hp : p ∈ fitDomain)
    {t : ℝ} (ht : 0 < t) :
    (law p).real (Iio (p.2.1+t)) = Real.exp (-((t/p.2.2)^(-p.1)))
theorem clearance_probability {p : Param} (hp : p ∈ fitDomain)
    {n : ℕ} (hn : 0 < n) :
    (law p).real (Iio (p.2.1+clearance p n)) = ((n:ℝ)+1)⁻¹ ^ 2
theorem clearance_failure_tendsto {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ i : Fin n, s.obs i w < p.2.1+clearance p n}) atTop (𝓝 0)
theorem clearance_tendsto_zero {p : Param} (hp : p ∈ fitDomain) :
    Tendsto (clearance p) atTop (𝓝 0)
```

The cutoff is σ[2 log(n+1)]^(-1/λ); failure is bounded by n/(n+1)².
The explicit window rₙ=(n+1)^(-1/4) also satisfies rₙ→0,
rₙ/clearanceₙ→0 and √n rₙ→∞ (window_tendsto_zero,
window_div_clearance and rootN_window_tendsto).
The previous Fréchet confinement and score information proof remain intact.
The all-free fit is restricted to λ≥1 in this library.

**Unresolved:** on the clearance event at truth, feasible competitors
can still be arbitrarily close to a sample endpoint. A uniform absolute
Hessian bound on a fixed parameter ball does not follow from this event.
To instantiate the generic theorem requires a one-sided quadratic bound
across those feasible competitors (or a dominating smooth criterion),
the expected actual Hessian identity, and the shrinking-ball remainder
estimate. The good event alone does not justify applying a fixed-ball
LocalLikelihood theorem.

For the threshold-held regime the transformation is fixed.
Families/FrechetHeld.lean uses InvWeibullHeld to prove the two
additional scalar limits:

```lean
theorem held_threshold_single_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ LogLocScale.shapeScaleDomain)
    (sample : IIDSample P (LogLocScale.InvWeibull.law r))
    (b : Bool) (m : EstimatorSequence Ω U)
    (hmax : MaximizesInProbability sample
      (fun y z ↦ UnivariateML.Frechet.logDensity
        ((shapeScaleFreeChart b r z) 0) ((shapeScaleFreeChart b r z) 1) (y:ℝ))
      shapeScaleFreeDomain m) :
    Consistent P m.estimate (shapeScaleFreeTruth b r) ∧
      Efficient P m.estimate (shapeScaleFreeTruth b r)
        ((LogLocScale.InvWeibull.information r).submatrix
          (fun _ : Fin 1 ↦ if b then 0 else 1) (fun _ : Fin 1 ↦ if b then 0 else 1))
```

True selects free shape; false selects free scale. Information is the
appropriate principal submatrix, not a submatrix of the inverse.
Threshold-free held slices still need moving-support localization.

### Gompertz — closed (exact maximizers)

Modules: Gompertz.lean, ConcaveConfine.lean, GompertzConfine.lean,
GompertzMoments.lean, GompertzLimit.lean, GompertzHeld.lean.

The exact chart (u,b)=(log a,b), b>0, has log density
L(x;u,b)=u+bx−∫₀ˣ exp(u+bt) dt for x≥0.
It is jointly concave, and the verified equality to the existing
likelihood uses the explicit exposure integral. At any truth a compact
sphere of radius less than b/2 admits a common integrable envelope and
strict expected-log gap (identifiability and normalization proved).
Concavity transfers uniform Wald exclusion on that sphere to *every*
competitor outside it. This one concavity envelope covers all escapes
together: a→0,∞; b→0,∞; and joint paths, including the exponential
face b→0. No path-by-path limits are required. The reusable separation:

```lean
theorem full_domain_excludes {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap s clippedLog p)
      (domain ∩ {q | ε ≤ dist q p}) δ
```

consistent_of_gap also permits a vanishing mean-log slack. Locally let
M_j(x)=∫₀ˣ tʲ exp(u+bt) dt. The chart score is (1−M₀,x−M₁), and
Hessian entries are −M_(i+j) (indexed 0 and 1).
Integration by parts with the survival proves centering and the
identity J_ij=Cov(S_i,S_j)=E M_(i+j). Positive definiteness is proved
by linear independence of the scores modulo constants. All exponential
tilts in x are integrable under truth; a fixed ball of radius b/2
admits the envelope C exp((1+b+b/2) max(x,0)), where the constants
C_j=(j+1)! exp(u+b/2) multiply the coordinate operator norms.
This verifies LocalLikelihood; no third derivative is needed.
The score CLT and local likelihood give efficiency in the chart.
The reported information is D^(-T) J D^(-1), D=diag(a,1).
The verified delta theorem also handles invalid fit values by
a failure-event extension of the estimator map.

```lean
theorem mle_limit {r : V} (hr : r ∈ reportedDomain)
    (s : IIDSample P (reportedLaw r)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s reportedLog reportedDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (reportedInformation r)
```

The theorem is for measurable exact maximizers with probability tending
to one (MaximizesInProbability). Consistency additionally holds for
vanishing mean slack in the chart. An efficient limit for nonzero
optimization slack is not asserted.

Both held slices use Held.mle_limit_confined, full-domain Excludes,
and the same local moments. The free hazard uses the scalar delta
transformation, with information J₀₀/a²; the free growth uses J₁₁.

```lean
theorem held_hazard_limit {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (fun x z ↦ clippedLog x !₂[p 0,z 0])
      {z | 0 < z 0} m) :
    Consistent P m.estimate (Held.scalar (p 1)) ∧
    Efficient P m.estimate (Held.scalar (p 1))
      ((information p).submatrix (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1))

theorem held_growth_limit {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x z ↦ clippedLog x !₂[Real.log (z 0),p 1]) {z | 0 < z 0} m) :
    Consistent P m.estimate (Held.scalar (Real.exp (p 0))) ∧
    Efficient P m.estimate (Held.scalar (Real.exp (p 0)))
      (Reparam.targetInformation (scalarJacobian (Held.scalar (p 0)))
        ((information p).submatrix (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0)))
```

### Other families — verified foundations, no new closed all-free rows

The table separates proved pieces from substantive remaining obligations.
These are incomplete proofs, not claims that regular limits are false.

| Family / new module | Verified | Escapes and remaining proof |
|---|---|---|
| sgomp / ShiftedGompertz.lean | Exact log likelihood, pointwise C² at b,η>0, CDF derivative and normalized density. | Shape η→∞, rate b→0,∞, joint translation/concentration paths and exponential face η=0 need joint stochastic exclusion. Conditional concavity in η is insufficient to extend the Gompertz sphere argument to both coordinates. Hessian envelope, scores, information identity and rank needed. |
| expweibull / ExpWeibull.lean | Exact positive-support log density and pointwise C². | Shape/scale/exponent extremes include inverse-Weibull and power limit paths; finite-sample escape limits alone do not imply uniform iid exclusion. Need simultaneous escape envelopes and compact identification, then integrable derivatives, covariance and rank. |
| pgw / PGW.lean | Exact positive-support log density and pointwise C². | Joint scale/exponent/shape escapes include power-transformed Gompertz and threshold-conditional Weibull. Existence compactness bounds need iid versions; derivative envelopes and information moments open. |
| bhatt / Bhatt.lean | Positive density at every real observation, pointwise C² for a,σ>0, upper bound 1/(2a), exact likelihood. | Need Gaussian scale and location bounds, joint collapse bounds, uniform Wald separation at normal (a=0) and uniform (σ=0) faces, Hessian envelope and score rank. Width bound alone does not complete exclusion. |
| dweibull / DiscreteWeibull.lean | Count mass positive and C² at every interior parameter, first two survival probabilities/first two cells identify parameters. | This is the discrete Weibull, not a double-Weibull location cusp. Degenerate and adjacent two-point limits need uniform exclusion, as well as count-tail Hessian envelope and score sums/information. Existence-library concavity does not itself give these moments. |
| dgamma / existing DiscreteGammaRegular.lean | No new all-free file. Existing heldRate_shape_limit and heldShape_rate_limit cover positive scalar shapes/rates (latter via log-rate delta). | Also a count law, not continuous location cusp. Joint control of small shape, scale/shape extremes, adjacent two-point/point-mass limits plus mixed Hessian and joint score rank remain; not a cheap extension of held proof. |
| gev / GEVRegular.lean | Finite strict-support log agrees with extended endpoint likelihood off seam, pointwise C² there, log-power expression has continuous limit at ξ=0. | Full-domain stochastic separation and moving-support upper curvature needed. Exact positive-shape light lower edge and negative-shape polynomial upper edge probabilities proved in reflected coordinates; for regular negative shape polynomial_clearance_failure gives a cutoff with vanishing sample failure. These do not prove joint GEV localization. Joint differentiability and score/Hessian moments at Gumbel seam open. |

No verified chart information or estimator CLT for these other all-free
families is claimed from pointwise smoothness; their held rows are not
claimed newly completed either.

### Additional GEV edge estimates

Write d for the reflected observation and e=−μ+σ/ξ. The new module
proves the exact edge formulas with the normalized exponential latent law.
For negative ξ the mass of d≤e+t is 1−exp(−(t/a)^α) ≤ (t/a)^α,
where a=−σ/ξ and α=−1/ξ. For positive ξ the mass of d>e−t
is exp(−(tξ/σ)^(−1/ξ)). For negative ξ, choosing β>−ξ
makes the clearance a(n+1)^(-β) yield sample failure tending to zero.
When −1/2<ξ<0 one may pick β strictly between −ξ and 1/2,
leaving room for a root-n-safe smaller window. No localization of the
actual GEV estimator has been proved by this argument.

### Updated coverage ledger

CSV unchanged. Exact regular interior rows closed by the branch, including
the initial fixed-threshold theorem:

| Family | Regime (held mask) | Point | Evidence |
|---|---|---|---|
| gompertz | all free | interior | Gompertz.mle_limit |
| gompertz | a | interior | Gompertz.held_hazard_limit |
| gompertz | b | interior | Gompertz.held_growth_limit |
| frechet | mu | interior | Frechet.held_threshold_mle_limit |
| frechet | lambda+mu | interior | Frechet.held_threshold_single_mle_limit false |
| frechet | mu+sigma | interior | Frechet.held_threshold_single_mle_limit true |

Discrete-gamma held results were already on master, not new coverage here.
No new face/nonregular row. Other requested all-free rows remain open,
as do held masks not listed.

### Continuation validation

New modules only; no existence-library source edits. Iteration used
the specified wrapper, timeout, niceness and LEAN_NUM_THREADS=1.
Direct Lean checks passed for all new modules.
The first continuation umbrella build completed 8870 jobs (91.40 s,
1,649,916 KiB peak RSS); the build after moment/confinement modules
completed 8876 jobs (15.85 s, 1,848,504 KiB peak RSS).
The final umbrella build temporarily imported all new modules and
passed (8880 jobs, 15.28 s, 1,529,932 KiB peak RSS). Following the
additional Fréchet window and GEV edge estimates, the final rerun
**passed (8880 jobs, 11.86 s wall time, 1,538,440 KiB peak RSS, exit 0)**.
The trap restored the umbrella source; git diff --exit-code on it passed.
No Mathlib rebuild, cache update, C++/R/JS build, commit, or board edit;
the one authorized master fast-forward was performed.

### Continuation appendix: outstanding proof obligations

- Moving support: one-sided feasible competitor curvature (not absolute
  Hessian bound on fixed ball), actual expected Hessian identity,
  empirical Hessian remainder. Rate-compatible Fréchet clearance/window
  estimates and GEV edge probabilities are verified. Fréchet and GEV estimator CLTs are not proved.
- Smooth-family and discrete joint obligations are enumerated above.
  Pointwise C² does not justify replacing these with local assumptions.
- Gompertz near-maximizer efficiency for optimization error o_P(1) on
  the total log-likelihood scale is not yet stated; exact-maximizer
  theorem plus mean-slack consistency established.

No proof placeholders in the new modules.

## Post-checkpoint continuation (TASK-663)

This continuation adds 19 sorry-free modules. Three families now have
all-free and every regular interior held-mask limit: shifted Gompertz,
Bhattacharjee, and discrete Weibull. All efficiency statements quantify
over measurable sequences maximizing with probability tending to one;
vanishing mean optimization slack is covered for consistency.
The distinction from an o_P(1) **total** optimization gap is retained:
no near-maximizer efficiency claim is made.

### Shifted Gompertz (sgomp): complete

Reported coefficients (b, eta), with b>0 and eta>0 at the truth.
The fit domain includes eta=0, the exponential face.


```lean
theorem mle_limit {p : V} (hp : p ∈ interior)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L fitDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem held_mle_limit {p : V} (hp : p ∈ interior)
    (s : IIDSample P (law (physical p))) (i : Fin 2) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x z ↦ L x (Held.chart (Held.coordinate i) p (Held.scalar (p i)) z))
      (Held.chart (Held.coordinate i) p (Held.scalar (p i)) ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.scalar (p i)) ∧
      Efficient P m.estimate (Held.scalar (p i))
        ((information p).submatrix (fun _ : Fin 1 ↦ i) (fun _ : Fin 1 ↦ i))
```

* `ShiftedGompertzConfine`: normalized density, population likelihood
  integrability, identifiability by tail slope and intercept including the
  exponential face, and strict KL separation. The uniform bound
  ℓ(x) ≤ log b + 1 − |log(1+eta) − bx| gives a rate bound via empirical
  absolute deviation about the population mean. It controls b→0 and
  b→∞, even with jointly varying eta. Once b is bounded, the further
  bound ℓbar ≤ log b + 1 − log(1+eta) + b Xbar excludes eta→∞.
  The remaining compact includes eta=0 and is separated by compact
  Wald. Thus `full_domain_excludes` is uniform over the full fit domain;
  the exponential face is not removed by assuming the estimator interior.
* `ShiftedGompertzLocal`: physical-coordinate score and Hessian with
  t=exp(−bx), A=1+eta(1−t); fixed-ball C² and polynomial Hessian envelope.
* `ShiftedGompertzMoments`: normalized differentiation against a
  heavier exponential reference law (rate b/2), centered score and mean
  negative Hessian identity. Score independence: score_b/x tends to −1;
  score_eta varies between −1 at the left edge and 1/(1+eta) at infinity.
  Information is the second moment matrix of the physical score;
  inverse-information CLT used by LocalLikelihood.efficient.
* `ShiftedGompertzLimit`: full-domain consistency followed by interior
  localization and Held for either free coordinate. The restricted
  information is the corresponding principal submatrix.

### Bhattacharjee (bhatt): complete

Physical coefficients (a, mu, sigma), a>0, sigma>0 at truth. Fit law
includes the a=0 normal member.

```lean
theorem mle_limit {p : V} (hp : p ∈ interior)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L vectorDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem held_mle_limit {k : ℕ} {p : V} (hp : p ∈ interior)
    (s : IIDSample P (law (physical p))) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ L x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' vectorDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

* `BhattEnvelopes`: Gaussian convolution average, equality with
  existence-library likelihood, normalization, polynomial moments and
  log-integrability. Density bounds by reciprocal width and inverse
  Gaussian scale; upper tail bound via (|x−mu|−a)_+/sigma.
* `BhattConfine`: deterministic empirical spread and absolute-mean
  inequalities bound width and scale above, prevent joint collapse,
  bound location, and then exclude sigma→0 by a fixed positive-mass tail
  bin outside every candidate interval. The uniform limit and joint
  scale/width escape are thus excluded; the a=0 normal face is retained.
* `BhattSeparation`: continuity at a=0 via convolution integral,
  identifiability via quadratic log-density rate (sigma) and the two
  linear tail rates (mu±a); strict KL and compact Wald.
  `full_domain_excludes` and `consistent_of_gap` cover the whole domain.
* `BhattLocal`, `BhattGrowth`: endpoint Gaussian-density/interval-mass
  ratio bounded by e²(1/d+1+|endpoint|) when standardized interval width
  ≥d>0. Differentiate endpoint mass and normalize; the local score and
  Hessian have polynomial envelope of order (1+|x|)^4 on a compact ball.
* `BhattMoments`: heavier Gaussian convolution reference (scale 4M)
  gives bounded density ratios and dominated first and second
  derivatives, information identity and score moments.
  `BhattRank`: Mills tail ratios and reflection yield rank without
  determinants: the quadratic term kills the scale coefficient, opposite
  tails kill the width/location combinations. Information is the
  second moment of the score in (a,mu,sigma); all free-coordinate
  restrictions are principal submatrices.
* `BhattLimit`: exact MLE efficiency and arbitrary coordinate-injection
  held slice, including one or two fixed coefficients. The singular
  normal seam truth is not covered.

### Expweibull and PGW: normalization closed, global theorem open

New `WeibullClanLaw` proves the CDF derivative equals the exponentiated
existing log density on positive support, boundary CDF limits, density
integral one, and probability laws for both families. No hypotheses
standing for unproved normalization remain.

Expweibull's existing finite-sample optimized profile estimates
(`EVExpWeibull.large_shape_upper`, `small_shape_upper`,
`profile_face_limits`) cover inverse-Weibull and power faces, but their
thresholds depend on sample extrema and n. They do not imply a
high-probability positive `Excludes` gap on the full-domain iid
likelihood: one must control joint scale and exponent optimization
uniformly as the shape escapes. A fixed-block expected optimized
face gap with an integrable upper envelope (and a block size at which
it is strictly below the truth) would bridge this. No such gap has
been proved here. The local Hessian identity, envelope, score rank and
held rows therefore also remain open.

PGW has the corresponding joint escapes to power-transformed
Gompertz and lower-threshold conditional Weibull. The existing
finite-data compact escape classification and the new probability
law are not a uniform block-Wald bound on joint rate, shape and
exponent sequences. No proof of that bound, expected Hessian
identity, score rank or MLE limit is claimed. In particular a Weibull
data transform with a fitted exponent is not a fixed data-transform
transfer. Both families are still open on the all-free and held rows.

### Discrete Weibull (dweibull): complete

Count mass q^(k^beta)−q^((k+1)^beta), with q in (0,1), beta>0;
chart alpha=log(−log q), beta. No location cusp. No finite-prefix
confinement dependency: use strict population separation and
concavity in the joint chart instead.

```lean
theorem mle_limit {r : V} (hr : r ∈ reportedDomain)
    (s : IIDSample P (reportedLaw r)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s reportedLog reportedDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (reportedInformation r)
```

```lean
theorem held_probability_limit {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (fun x z ↦ L x !₂[p 0,z 0])
      {z | 0 < z 0} m) :
    Consistent P m.estimate (Held.scalar (p 1)) ∧
    Efficient P m.estimate (Held.scalar (p 1))
      ((information p).submatrix (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1))
```

```lean
theorem held_shape_limit {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x z ↦ L x !₂[Real.log (-Real.log (z 0)),p 1]) {z | 0 < z 0 ∧ z 0 < 1} m) :
    Consistent P m.estimate (Held.scalar (Real.exp (-Real.exp (p 0)))) ∧
    Efficient P m.estimate (Held.scalar (Real.exp (-Real.exp (p 0))))
      (Reparam.targetInformation (scalarJacobian (Held.scalar (p 0)))
        ((information p).submatrix (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0)))
```

* `DiscreteWeibullConfine`: survival telescoping normalizes the count law,
  summable polynomial moments via exponential series bounds, and
  integrable log mass envelope
  |log p_k| ≤ exp(alpha) k^beta + (k+1)/(exp(alpha) beta) for k≥1.
  Two initial cells identify alpha and beta. Strict KL plus the compact
  sphere upper envelope (log mass ≤0) and joint concavity give
  `full_domain_excludes` and `consistent_of_gap`. This single global
  argument excludes all escaping paths, including q→0 or 1,
  beta→0 or infinity, collapse and adjacent-two-point limits; no
  ad hoc restriction to finite support is used.
* `DiscreteWeibullLocal`: write a_k=exp(alpha+beta log k) for k>0
  and a_0=0, d=a_(k+1)−a_k, r=exp(−d), Q=1−r. Score
  −da_k + (r/Q) dd and Hessian
  −ha_k + (r/Q) hd − (r/Q²) dd⊗dd. On a compact chart box d has a
  lower bound proportional to 1/(k+1), yielding a polynomial
  Hessian envelope and fixed-ball C².
* `DiscreteWeibullMoments`: a slower count-law reference bounds
  density ratios, with all polynomial moments for dominated normalized
  differentiation, yielding the information identity and score CLT.
  Rank follows from the score at count zero (nonzero first
  coordinate, second zero) and count one (nonzero second coordinate);
  centeredness removes constants.
* `DiscreteWeibullLimit`: chart theorem and reported-coordinate
  map (alpha,beta)↦(exp(−exp alpha),beta), with invertible Jacobian
  diag(−exp(alpha)exp(−exp alpha),1). `reportedLog_eq` identifies
  the reported criterion with the existence mass.
  Reported information is J^{-T} I J^{-1}.
  `DiscreteWeibullHeld` applies Held in chart coordinates and the
  same scalar delta transfer when q is free; if q is held, beta
  already is in reported units.

### Fréchet moving support: smooth majorant closed; all-free limit open

New `FrechetMajorant` constructs a C² upper extension using an
observation-dependent cutoff h=min((x−mu0)/2,sigma0/4). Define
g_h(y)=y+h(1−y/h)^(5/2), interpreting the latter as Lean's real
power (zero for a negative base at exponent 5/2). The general
real-power C² theorem applies. We prove g_h≥y, g_h≥h/8 for every
real y, g_h=y for y≥h, and g_h≤h for 0≤y≤h. In the library fit
domain lambda≥1 the density increases for gaps in (0,sigma/2].
Consequently the extension dominates the actual log density for
every feasible competitor with sigma≥sigma0/2, and is identical
to the true criterion on an observation-wise neighborhood of truth.
This eliminates the need to bound the absolute Hessian of the
unmodified log density up to an arbitrary feasible moving endpoint.


```lean
theorem upperLog_contDiffAt {truth : Param} (ht : truth ∈ fitDomain) {x : ℝ}
    (hx : truth.2.1 < x) {p : Param} (hk : 0 < p.1) (hs : 0 < p.2.2) :
    ContDiffAt ℝ 2 (upperLog truth x) p
```

```lean
theorem feasible_log_le_upperLog {truth p : Param} (ht : truth ∈ fitDomain)
    (hp : p ∈ fitDomain) {x : ℝ} (hx : truth.2.1 < x)
    (hfeas : p.2.1 < x) (hs : truth.2.2/2 ≤ p.2.2) :
    UnivariateML.Frechet.logDensity p.1 p.2.2 (x-p.2.1) ≤ upperLog truth x p
```

The smooth extension handles the deterministic one-sided comparison,
but the uniform integrable envelope for its second derivatives on
a common parameter ball and the expected Hessian identity have not
been established. Pointwise C² alone cannot supply the high-probability
negative curvature needed by `MovingSupport.bounded_of_curvature`.
The existing consistency, score CLT, clearance probability and
shrinking-window comparison remain available. The next proof must
bound the derivatives of g_h by powers of the inverse true gap,
combine the left-edge exponential moments and right-tail log moments,
prove the expected Hessian identity (e.g. by normalized differentiation
with the original density smoothly zero-extended), and use the
uniform curvature LLN and window comparison. No all-free or
free-threshold held row is closed in this continuation.

### New coverage rows

All points are `interior` and local type `regular`. Regimes are the
CSV held mask (not free mask); the CSV itself was not edited.

| Family | Regime | Point | Evidence |
|---|---|---|---|
| sgomp | all free | interior | ShiftedGompertz.mle_limit |
| sgomp | b | interior | ShiftedGompertz.held_mle_limit (i=1) |
| sgomp | eta | interior | ShiftedGompertz.held_mle_limit (i=0) |
| bhatt | all free | interior | Bhatt.mle_limit |
| bhatt | a | interior | Bhatt.held_mle_limit |
| bhatt | mu | interior | Bhatt.held_mle_limit |
| bhatt | sigma | interior | Bhatt.held_mle_limit |
| bhatt | a+mu | interior | Bhatt.held_mle_limit |
| bhatt | a+sigma | interior | Bhatt.held_mle_limit |
| bhatt | mu+sigma | interior | Bhatt.held_mle_limit |
| dweibull | all free | interior | DiscreteWeibull.mle_limit |
| dweibull | shape1 | interior | DiscreteWeibull.held_probability_limit |
| dweibull | shape2 | interior | DiscreteWeibull.held_shape_limit |

Thirteen new regular rows; the six checkpoint rows listed earlier
remain closed. No new nonregular or boundary-truth rows.
Discrete gamma and GEV were not reopened in this continuation order.

### Validation and outstanding obligations

All new modules directly checked or built successfully using the
specified Lean wrapper, LEAN_NUM_THREADS=1, nice -n 10 and 1200-second
timeout; no concurrent Lean sessions were used. Intermediate umbrella
builds passed throughout (sgomp, bhatt and discrete Weibull dependency
chains). Individual iterative timing/peak RSS was not recorded for
every invocation. The final umbrella check imported every new module
temporarily: **8944 jobs, exit 0, 12.71 seconds wall time,
1,563,148 KiB peak RSS** (GNU time). Its trap restored
`Asymptotics.lean` byte-for-byte and git diff --exit-code passed.
No commits, board edits, existing family-source edits or non-Lean builds.

Outstanding: expweibull and PGW uniform joint-escape exclusion and
local likelihood obligations; Fréchet smooth-majorant Hessian envelope,
mean Hessian identity and estimator rate/window transfer; near-maximizer
efficiency for total log-likelihood slack o_P(1) rather than exact
maximization; previously listed nonregular and GEV gaps. These are not
encoded as assumptions in claimed family limit theorems. No proof
placeholders in the new modules.

## Third continuation (post 13-row checkpoint)

Twenty new modules. The discrete gamma all-free regular row is now
closed in the physical reported shape/rate coordinates. The four
remaining continuous families have verified new moving-support and
escape-envelope results, but their all-free estimator CLTs remain
open. No existing Lean source was changed.

### Fréchet: actual smooth-majorant Hessian and integrable envelope

The previous checkpoint's upper extension uses
\(h=\min((x-\mu_0)/2,\sigma_0/4)\) and
\(g_h(y)=y+h(1-y/h)^{5/2}\), with the Lean real-power continuation
on negative bases. It dominates the feasible log likelihood and
agrees observation-wise around truth. This continuation closes the
previously missing **uniform integrable directional Hessian envelope**.

* `FrechetMajorantDerivatives`: the actual first and second scalar
  gap derivatives are
  \(g'_h(y)=1-(5/2)(1-y/h)^{3/2}\) and
  \(g''_h(y)=(15/4)h^{-1}(1-y/h)^{1/2}\).
  At \(y\ge -R\) their absolute values are bounded by
  \(1+(5/2)(1+R/h)^2\) and \((15/4)h^{-1}(1+R/h)\).
  The smooth gap itself is bounded above by
  \(y+h(1+R/h)^3\).
* `FrechetMajorantMoments`: all mixed powers of the standardized
  log gap and inverse cutoff are integrable under the truth law;
  this follows from Gumbel weighted moments. The first and second
  gap derivatives have uniform integrable envelopes on a fixed
  threshold neighborhood.
* `FrechetMajorantHessian`: verified first and second directional
  derivatives of the actual upper log criterion for arbitrary
  shape, threshold, and scale directions. With \(L=\log(g/\sigma)\),
  \(W=-\lambda L\), and a direction \(v\), the directional second
  derivative is
  \[
  - (v_\lambda/\lambda)^2+(v_\sigma/\sigma)^2
  -2v_\lambda L'-(1+\lambda)L''
  - e^W(W''+(W')^2).
  \]
  Here \(L'=g'/g-v_\sigma/\sigma\),
  \(L''=g''/g-(g'/g)^2+(v_\sigma/\sigma)^2\), with primes denoting
  the directional line derivatives, and
  \(W''=-2v_\lambda L'-\lambda L''\).
* `FrechetMajorantBounds`: the common weight
  \(T(x)=1+|\lambda_0\log((x-\mu_0)/\sigma_0)|+h^{-1}\)
  has every nonnegative integer power integrable. The gap and
  reciprocal gap ratios to truth are explicitly bounded, giving
  \(|L|,|L'|\le C T^3\), \(|L''|\le C T^6\), and
  \(e^W\le C T^N\) for a natural N exceeding the shape upper bound.
  Thus the **actual** directional Hessian is bounded by
  \(C T^{N+6}\) on a fixed shape/scale box and bounded threshold
  neighborhood, uniformly over directions with all three
  coordinates at most one in absolute value.


```lean
theorem majorantHessian_envelope {truth : Param} (ht : truth∈fitDomain)
    {m M R : ℝ} (hm : 0<m) (hM : m≤M) (hR : 0≤R) :
    ∃ E : ℝ→ℝ, Integrable E (law truth) ∧
      ∀ᵐ x ∂law truth, ∀ p v : Param, |p.2.1-truth.2.1|≤R →
        m≤p.1 → p.1≤M → m≤p.2.2 → p.2.2≤M →
        |v.1|≤1 → |v.2.1|≤1 → |v.2.2|≤1 →
        |majorantHessianD truth x p v|≤E x
```

The remaining obstruction to the all-free estimator CLT is the
expected Hessian identity, plus its use in the fixed-ball curvature
LLN and shrinking-window comparison. It is no longer an obstruction
to obtaining a fixed-ball integrable majorant Hessian.

A concrete route to the identity is integration by parts in the
truth-standardized Gumbel variable z. For direction (a,b,c) in
(lambda,mu,sigma), let
v(z)=a z/lambda − b lambda exp(−z/lambda)/sigma − c lambda/sigma.
The score projection is v'(z)+(exp(−z)−1)v(z). With W the
parameter-direction derivative of v at fixed z, the desired
integrand H+score² times the Gumbel density is the z derivative of
density·(W+v·score). This follows from the chain rule, but that
identity and its integrable primitive have **not** been formally
verified in this turn. They need to be linked to
`majorantHessianD` at truth. Neither the positive definite score
covariance nor the proved envelope alone asserts equality with
the mean negative Hessian. Consequently no free-threshold held
or all-free row is counted.

### Exponentiated Weibull and PGW: endpoint face exclusions

`WeibullClanFaces` proves exact deterministic mean-distance
envelopes on the log-observation scale. PGW's lower-threshold
face at s with free positive shape product k has
thresholdProduct ≤ −n log(mean(y−s)), uniformly in k and in every
s below the minimum observation; this also bounds the nonpositive
contact correction. ExpWeibull's upper-endpoint optimized power
face equals −n(log(mean(m−y))+1).

`WeibullClanFaceExclusion` proves that for any interior PGW or
ExpWeibull truth respectively, the optimized lower-threshold or
upper-power **limit trace** is below every fixed per-observation
log-likelihood level with probability tending to one. The argument
needs only two indicator LLNs: a fixed central bin has a positive
empirical fraction and the appropriate extreme tail bin is occupied.
The log-data map has positive mass on every nonempty real interval,
proved from the new probability densities. The upper trace uses
a fixed reflection of the log data.


```lean
theorem pgw_truth_threshold_exclusion {p : PGW.Param} (hp : p ∈ PGW.domain)
    (s : IIDSample P (PGW.law p)) (L : ℝ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
    ∀ n w, w ∈ G n → ∀ m k : ℝ, 0<k →
      (∀ i : Fin n, m ≤ Real.log (s.obs i w)) →
      UnivariateML.PGWEnvelope.thresholdProduct (fun i : Fin n ↦ Real.log (s.obs i w)) m k < n*L
```

```lean
theorem expweibull_truth_power_exclusion {p : ExpWeibull.Param} (hp : p ∈ ExpWeibull.domain)
    (s : IIDSample P (ExpWeibull.law p)) (L : ℝ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
    ∀ n w, w ∈ G n → ∀ m : ℝ, (∀ i : Fin n, Real.log (s.obs i w) ≤ m) →
      UnivariateML.EVExpWeibull.powerValue (fun i : Fin n ↦ Real.log (s.obs i w)) m < n*L
```

Still missing: transferring these exact-face trace inequalities to a
uniform finite-parameter escape-neighborhood exclusion. In particular,
`EVExpWeibull.large_shape_upper` and
`PGWEnvelope.competitive_subsequence` give finite-block limit
control, but need a measurable integrable upper envelope for
optimized block likelihoods and an expected positive block gap.
The bounded-shape inverse-Weibull (ExpWeibull) and
power-transformed Gompertz (PGW) faces also need their expected
optimized block gap under the interior truth. No uniform
full-domain `Excludes` gap yet follows. The local score rank,
Hessian identity and local MLE limits are still open.

### GEV: regular negative-shape majorant

`GEVNegativeMajorant` proves the exact reflected-data Weibull chart
for negative shape: exponent alpha=−1/xi, scale −sigma/xi, endpoint
−mu+sigma/xi. On the regular negative-shape stratum alpha>2 the
Weibull log density is increasing for gaps in (0,scale/2], and the
same smooth-gap construction gives a deterministic upper extension
for feasible competitors. The positive-shape stratum is the
Fréchet chart already covered by the previous checkpoint's
transformation and clearance calculations.

The bounded-left extension used for the Fréchet proof cannot simply
reuse the inverse-cutoff-power integrability result in the negative
GEV stratum: a polynomial edge of index alpha has only inverse
moments of order strictly below alpha, so the crude high powers of
the inverse cutoff in the Fréchet bound do not suffice. A saturating
smooth gap extension below zero or a shrinking-window/tail-truncated
curvature argument is required for all alpha>2. Positive-shape
localization inherits the open expected Hessian identity from
Fréchet; crossing the Gumbel seam and full-domain GEV compact
separation must also be handled. No GEV coverage row is closed.

### Discrete gamma (dgamma): all-free regular theorem complete

Parameters are physical (shape, rate) in the dossier order. Count
cells are the normalized latent gamma masses of (k,k+1]; endpoints
have probability zero. No joint concavity hypothesis or finite
support restriction is imposed.


```lean
theorem mle_limit {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (p 0) (p 1))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s VLog vectorDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information (p 0) (p 1))
```

* `DiscreteGammaCompact`: reuse the existence library's small-shape
  bound, separated-cell variance bound and CDF box envelopes
  (including private proved lemmas via import all, as in the
  existing held modules). Any common positive lower probability
  bound on cells 0 and 2 forces a compact positive shape/rate box.
  It excludes small shape, large shape (collapse to one or two
  adjacent cells), then rate zero or infinity. The bound is uniform
  over all joint competitors and independent of sample size.
* `DiscreteGammaConfinement`: finite entropy follows from finite
  first count moment, using exp(−k) reference weights. For W small
  enough, the log likelihood of any candidate with mass below W at
  cell 0 or 2 is bounded by log W times its cell indicator, zero
  elsewhere. The corresponding expectation is strictly below the
  truth. The two uniform `Excludes` envelopes give compact
  confinement, not just finite-sample attainment.
* `DiscreteGammaIdentification`: equality of probabilities in cells
  1,3,5 forces three separate positive density intersections.
  Their log ratio is constant + B log x + C x. Twice using Rolle's
  theorem gives B=C=0. This identifies both coefficients.
* `DiscreteGammaSeparation`: cross-log-mass integrability via a
  linear count lower bound, normalized likelihood ratio,
  strict KL separation and compact Wald. The full-domain
  `joint_full_domain_excludes` and vanishing mean-gap consistency
  have no unproved family hypotheses.
* `DiscreteGammaScore`: physical shape/rate score (rate is
  log-rate derivative divided by rate). Existing scalar held
  score formulas identify the conditional means of the two latent
  sufficient statistics. A zero projection would make the
  weighted integral of a log-linear latent function zero in every
  cell. Three separated cells force both coefficients zero by
  the same Rolle argument. Centeredness, square integrability,
  covariance and positive definiteness give `jointScoreMoments`.
* `DiscreteGammaDirectional` and `DiscreteGammaDirectionScore`:
  restrict the gamma exponential tilt to a fixed physical cell.
  Its log cumulant generating function gives both the directional
  derivative and the second derivative along any joint parameter
  direction, including mixed shape/rate terms. The second derivative
  is conditional variance minus full latent gamma variance.
  Conditional variance decomposition proves the integrated identity
  exactly in every direction, and the direction-wise first
  derivative is the projection of the physical score.
* `DiscreteGammaMomentContinuity`:
  locally dominate the varying latent gamma density on a positive
  parameter box by two endpoint-shape reference laws at the smaller
  rate. Dominated convergence gives joint continuity of the raw
  conditional first and second moments, via polarization in three
  fixed directions.
* `DiscreteGammaCurvatureBound`, `DiscreteGammaLocalDirectional`,
  `DiscreteGammaVector`: on any positive unit count cell the
  sufficient statistic oscillates by at most |h_shape|+|h_rate|.
  Its conditional variance is bounded by four times that squared,
  uniformly in the count and fitted law. At count zero use compact
  continuity of the second moment. Thus the actual directional
  Hessian has a count-independent integrable envelope on a compact
  parameter ball and unit-direction ball. Compact uniform LLN
  gives the uniform relative curvature estimate.
* `DiscreteGammaExpansion` and `DiscreteGammaLimit`: second-order
  Taylor along parameter segments (the analytic cell cgf gives
  line differentiability at every interior point). Relative
  quadratic error bounded by epsilon·||rootN error||² uniformly
  on smaller fixed balls, and comparison with the inverse-information
  score oracle establishes the Gaussian limit using
  `MovingSupport.limit_of_local_comparison`. This is a directional
  second-order route, rather than packaging the same derivatives
  in the `LocalLikelihood` matrix interface. It uses no third
  derivatives or joint concavity.

The information is the covariance matrix of the actual count score
in (shape,rate), not the latent continuous gamma information.
The two held regular rows were already proved in
`DiscreteGammaRegular` and were not counted again.

### Coverage and validation

Newly closed CSV row (CSV not edited):

| Family | Regime | Point | Evidence |
|---|---|---|---|
| dgamma | all free | interior | DiscreteGamma.mle_limit |

All previously closed rows remain closed. No nonregular or
boundary-truth rows claimed. The efficiency statement is for
maximizers with probability tending to one; vanishing mean gap
consistency is also proved. General near-maximizer efficiency with
o_P(1) total likelihood slack remains open.

All new files checked using the specified Lean invocation (1200-second
timeout, nice -n 10, LEAN_NUM_THREADS=1). The final umbrella build
temporarily imported every new module and passed: **9118 jobs,
19.64 seconds wall time, 1,644,404 KiB peak RSS, exit 0**.
Temporary imports were removed by the trap; git diff --exit-code
on the umbrella file passed. Individual iterative timing/peak RSS
was not recorded for every command. The longest difficult
declarations were refactored rather than increasing their
heartbeat limit without bound. No proof placeholders, commits,
board edits, existence-library edits, cache updates, or
non-Lean builds.

Outstanding: Fréchet directional mean Hessian identity and ensuing
local comparison (including free-threshold slices); finite-shape
block-neighborhood exclusion plus the other limit faces for ExpWeibull
and PGW and their local proofs; GEV polynomial/light-edge and seam
localization/information identities and full-domain compact separation.
These are open proof obligations, not axioms or assumptions in the
claimed all-free discrete gamma theorem.

After a comment-only cleanup, the final rerun again passed (**9118
jobs, 17.27 seconds, 1,651,596 KiB peak RSS, exit 0**). Umbrella
source restoration and the placeholder scan both passed.

## Continuation — full Fréchet theorem and positive-shape GEV transfer (2026-12-04)

This continuation starts after the coordinator's discrete-gamma checkpoint.
Only new Lean modules were added. **Four additional regular coverage rows
are closed**, and the Fréchet result includes the near-maximizer version.
The positive-shape portion of the GEV regular row is also proved, against
the full GEV fit domain; the entire GEV row remains open.

### Fréchet: all free and every held-coordinate slice

The physical vector order is (lambda, mu, sigma), the fit domain is
lambda ≥ 1, sigma > 0, and the interior truth has lambda > 1,
sigma > 0. The estimator need not stay within the true support or within
a prescribed neighborhood. Its fit criterion is the extended-real
log density, with minus infinity outside the fitted support.

The following statements are proved in `Asymptotics.Families.FrechetLimit`
(namespace `Asymptotics.Frechet`; V = EuclideanSpace ℝ (Fin 3),
F = EuclideanSpace ℝ (Fin d)):

```lean
theorem mle_limit_near {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s VLogE vectorDomain m slack) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information (p 0) (p 2))

theorem held_mle_limit_near {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (e : Fin d ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s
      (fun x z ↦ VLogE x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' vectorDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth e p) ∧ Efficient P m.estimate
      (Held.freeTruth e p) ((information (p 0) (p 2)).submatrix e e)

theorem mle_limit {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (hm : ExtendedMaximizes s VLogE vectorDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information (p 0) (p 2))
```

The exact held theorem is `held_mle_limit`. The stronger
`slice_mle_limit_near` allows every affine isometric slice through the
truth, with information given by `Held.information A I`.
The vanishing slack in these statements is **total**, not mean,
log-likelihood slack. The event defining `ExtendedNearMaximizes`
requires membership in the entire fit domain and comparison against
every parameter in that domain with this additive real slack.
`Efficient` includes positive-definiteness and convergence to the
centered multivariate Gaussian with inverse information covariance.

**Global route.** Reuse the earlier effective GEV chart confinement:
small effective scale (two separated observation regions and the
tail density bound), large effective scale (constant density envelope),
large effective location (bounded observation region of positive mass),
and the compact extended chart including shape-zero Gumbel. Compact
Wald separation uses a square-root likelihood-ratio envelope, the
strict affinity gap and an integrable density envelope. In
`FrechetMajorantComparison`, `vector_full_domain_excludes` transports
the earlier complete exclusion to Euclidean physical coordinates.
`slice_consistent_near` restricts this same exclusion to a held
chart, not to an artificial compact domain. It first converts
extended total-likelihood comparison with the true parameter to
a mean-gap bound and then applies `consistent_of_positive_excludes`.

**Local route and information.** The gap majorant from the previous
checkpoint clips the fitted gap below an observation-dependent cutoff
using a twice differentiable quadratic extension. It agrees with the
log density at the truth and at every competitor whose threshold
displacement is at most half the true observation gap. It upper bounds
the actual extended log density at every point of a small fixed ball,
including infeasible competitors. This direction of inequality is
essential.

* `FrechetInformationAlgebra` computes directional derivatives of
  the actual majorant at the truth. In standardized Gumbel coordinate
  z, for direction h=(a,b,c), shape k and scale s, the velocity is
  v=a z/k - b k exp(-z/k)/s - c k/s. Put
  S=v' + (exp(-z)-1)v, and let W be the parameter directional
  derivative of v at fixed z. The actual second directional derivative
  at the truth is H=W' + (exp(-z)-1)W + S'v.
* `FrechetInformationIdentity` proves the needed weighted
  integrability of all these terms, using the algebra of continuous
  functions with all integer absolute moments under the standard
  Gumbel law. Writing d for its density, the derivative of
  d(W+vS) is exactly d(H+S²). Both primitive and derivative are
  integrable, so integration by parts gives zero integral of this
  derivative. The actual mean majorant Hessian is therefore the
  negative score variance, not an assumed information identity.
* `FrechetMajorantVector` transports the majorant and its
  continuous directional Hessian to the physical Euclidean ball,
  supplies the a.e. integrable envelope uniformly over the unit
  direction ball and the parameter ball, and proves the uniform
  empirical curvature law `vector_curvature_lln`. This uses
  compact uniform LLN and the preceding mean identity.
* `FrechetMajorantExpansion` proves the second-order
  relative Taylor bound along every segment in that ball, with
  error at most epsilon times the squared root-n displacement.
  No third derivatives are used.
* `FrechetLimit` uses the score CLT and the positive-definite
  information, already proved by linear independence of the score
  coordinates in `FrechetScore`. Let the oracle be the
  inverse-information normalized score at the truth. It is root-n
  tight by its CLT. At the light edge, the clearance
  delta_n = sigma (2 log(n+1))^(-1/lambda) has failure probability
  at most n/(n+1)^2. The deterministic window (n+1)^(-1/4)
  is o(delta_n) and grows on the root-n scale. Thus the oracle
  agrees with the actual likelihood on a high-probability event.
  Consistency puts the fitted competitor inside the fixed majorant
  ball, but does **not** presume it is root-n tight.
  The majorant total likelihood at the fitted competitor is no
  smaller than its actual likelihood, which is no smaller than the
  oracle's actual likelihood minus the total slack. The latter equals
  the oracle's majorant likelihood. Consequently the fixed-ball
  relative expansions suffice for the moving-support quadratic
  comparison, obtaining root-n localization and Gaussian convergence
  in one step. No circular shrinking-window premise.
* `MovingSupportSlack` proves the generic vanishing additive-slack
  version of relative quadratic comparison. It adds one constant to
  the deterministic quadratic error bound; the probability proof
  controls the slack by epsilon on a high-probability event.

The reported information is the covariance of the three actual
physical scores, with standardized components
$$
((1-z+z e^{-z})/k,\quad
 e^{-z/k}(1+k-k e^{-z})/s,\quad k(1-e^{-z})/s).
$$
There is no determinant-based information argument. For held
coordinates the information is the indicated principal submatrix.
All interior Fréchet held masks are covered, including the three
previously unproved masks with threshold free. No result at the
lambda=1 boundary or at the Gumbel limit is claimed by this theorem.

### ExpWeibull and PGW: finite escape neighborhoods, remaining obstruction

`WeibullClanFiniteEscape` closes the deterministic lift from the
previous exact trace bounds to finite parameters, uniformly over
nuisance coordinates for the following regions.

* ExpWeibull: `expweibull_shape_neighborhoods` takes a nonconstant
  positive block with both optimized inverse-Weibull and power
  trace values strictly below M. It proves eventual strict upper
  bound M on the finite log likelihood as shape tends to zero
  from above or to infinity, **for every** positive scale and
  exponent. This uses the actual optimized profile limit and
  the attained fixed-shape nuisance supremum in `EVExpWeibull`.
* PGW: `pgw_large_shape_neighborhood` takes a nonconstant block
  of log observations, with extrema y_i<y_j. If
  -n log(mean(y-y_i))<M, it constructs B>0 so that every
  finite parameter with shape b>B, arbitrary positive c and
  arbitrary log scale mu, has log-product <M. This uses the
  existence-library strict threshold tail, not merely convergence
  along one boundary path. The small-shape region already has the
  exact log-product upper bound n log b in `PGWEnvelope`.
  The remaining finite chart has possible inverse-exponent-zero
  (power-transformed Gompertz) face.

**Open proof obligation, not a theorem hypothesis:** the block
thresholds in these statements are functions of the block. The
prior probability bounds for exact power/threshold traces do not
give an integrable upper envelope for the optimized finite-parameter
block likelihood or a strict *expected* block gap. In particular the
inverse-Weibull face for ExpWeibull and the compact
(b,r,h=0) Gompertz face for PGW need population separation from their
respective interior truths; it is not enough to prove their densities
are normalized or to classify finite-sample escaping subsequences.
One must control optimization over the face nuisance parameters
and the positive part of the supremum on exceptional blocks, or
replace the block argument by a deterministic compactification with
an integrable population envelope. Passing from pointwise eventual
bounds to a deterministic nuisance-uniform neighborhood with the
required expected gap is the remaining obstacle. The compact
separation, actual score/Hessian identity, envelope and CLT for the
finite interior models also have not been completed.
No all-free or held regular row is claimed for either family.
The above finite-neighborhood lemmas have explicit block hypotheses,
not disguised assumptions of a full-family asymptotic theorem.

### GEV: full-domain confinement and positive-shape Gaussian limit

The existing endpoint fit domain is sigma>0, -1≤xi≤1.
`GEVUniversalConfine` generalizes the scale/location arguments
to any atomless truth with quantiles attaining all interior
probabilities and an integrable truth log likelihood:

* large scale: density ≤ 2/sigma;
* small scale: on a region of mass >1/2 separated from the
  candidate location by epsilon, density ≤ 3 sigma/epsilon²,
  and elsewhere density ≤ 2/sigma. Three disjoint quantile bands
  of mass 0.3 each guarantee at least two bands separated from
  any candidate location;
* large absolute location with bounded scale: choose a central
  quantile interval of mass 1/2, on which the uniform tail
  envelope is ≤ 3 sigma/(-d-mu)², and use the constant density
  bound elsewhere.

These produce the full compact chart
[-B,B] × [L,U] × [-1,1]. Unlike the earlier Fréchet-only
confinement, no sign restriction is imposed on fitted xi.

For positive-shape truth, `reflected_quantile_exists` and
`reflected_full_gev_excludes` establish all premises with the
reflected Fréchet law and the existing strict compact affinity
separation over the entire GEV domain. The vector transfer,
the explicit differentiable report map and the actual estimator
comparison are in `GEVPositiveLimit` (namespace
`Asymptotics.Frechet`):

```lean
theorem gev_positive_mle_limit {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (hm : ExtendedMaximizes s gevVectorLog gevVectorDomain m) :
    Consistent P m.estimate (gevReport p) ∧ Efficient P m.estimate (gevReport p)
      (Reparam.targetInformation (gevJacobian p) (information (p 0) (p 2)))
```

Here the sample is on the original (unreflected) observation scale;
`gevVectorLog x q` is the existing GEV log density evaluated at -x
because the endpoint module uses reflected data. The truth is any
GEV with 0<xi<1, via (mu_G,sigma_G,xi)=(mu+sigma,sigma/lambda,1/lambda).
The fitted domain is the entire GEV domain; consistency first
proves the fitted shape positive with probability tending to one.
Then the inverse report map sends the fit to a Fréchet maximizer
with probability tending to one, and the proved moving-support
limit applies. The verified Jacobian in reported coordinates is
$$
A=\begin{pmatrix}0&1&1\\-s/k^2&0&1/k\\-1/k^2&0&0\end{pmatrix}.
$$
`Reparam.efficient_map` gives the information
(A^{-1})^T I_F A^{-1}, in (mu_G,sigma_G,xi), and inverse-information
Gaussian covariance. The estimator equality on the high-probability
positive-shape event transfers the limit without a global inverse
chart assumption. This positive-subrange theorem currently uses
exact maximization in probability.

For negative-shape truths, `GEVRegularConfine` uses the existing
`confinement_above_one` and `compact_separation_above_one` to
give `negative_full_domain_excludes` and
`negative_consistent_of_competitive` for all alpha>1, including
the regular alpha>2 range. In particular `negative_consistency`
proves global-fit consistency for alpha>2. This closes the global
step on that subrange.

**Remaining GEV obstruction:** for -1/2<xi<0 the earlier polynomial
clearance and one-sided Weibull log-majorant are available. Unlike
Fréchet, inverse gap powers of order ≥alpha are not integrable;
the Hessian envelope must be controlled at the precise inverse-square
order (with allowable logarithms), not by using all absolute moments
as in the Fréchet information proof. The actual negative-shape
three-coordinate score identity, uniform curvature and information
identity for the majorant are not yet proved. The xi=0 seam needs
a joint smooth extension of the parameter-dependent log power,
including both signs, and a support-safe empirical approximation;
the existing pointwise seam limit does not give this second-order
estimate. The full regular-stratum row and the held regular
GEV rows therefore remain open. No claim is made about
nonregular or boundary truths from these new modules.

### Continuation coverage ledger

| Family | Regime (held coefficients) | Point | Status / evidence |
|---|---|---|---|
| frechet | all free | interior | **closed**, `Frechet.mle_limit_near` |
| frechet | lambda | interior | **closed**, `Frechet.held_mle_limit_near`, free (mu,sigma) |
| frechet | lambda+sigma | interior | **closed**, same theorem, free mu |
| frechet | sigma | interior | **closed**, same theorem, free (lambda,mu) |
| frechet | lambda+mu; mu; mu+sigma | interior | already closed at earlier checkpoint; now also covered by general slice theorem |
| expweibull | all free and six nonempty held regimes | interior | open |
| pgw | all free and six nonempty held regimes | interior | open |
| gev | all free | interior (regular stratum) | partial: 0<xi<1 proved; negative regular and seam open |
| gev | mu; sigma; xi | interior (regular stratum) | open |

CSV not edited (coordinator owns the coverage update).
Prior closed Gompertz, sgomp, bhatt, dweibull and dgamma rows
are unchanged. Exactly four **new** CSV rows are claimed; the
positive GEV subrange is not counted as a complete coverage row.

### Validation

Eleven new modules were individually checked with the requested
Lean invocation; intermediate dependency and umbrella builds
also passed. The final `lake build Asymptotics`, with only
the eleven new modules temporarily imported, succeeded:
**9384 jobs, 12.99 s wall time, 1,577,028 KiB peak RSS, exit 0**.
These are incremental build measurements, not a clean rebuild.
Individual iterative peak RSS was not collected on every check.
All commands used the CPU wrapper, nice -n 10, LEAN_NUM_THREADS=1,
and 1200-second timeout; one Lean command at a time.
The final umbrella imports were restored byte-for-byte and
`git diff --exit-code -- dev/lean/Asymptotics.lean` passed.
There are no proof placeholders in the eleven new modules.
No commit, board edit, existence-library edit, cache update,
or non-Lean build was performed.


## Continuation after interrupted run (2026-12-05)

Recovered the uncommitted modules after the workstation shutdown. The
negative regular GEV and the Gumbel seam are now proved, and the
positive-shape theorem has been upgraded to vanishing total likelihood
slack. All three pieces cover the full fit domain, not merely competitors
having the same sign of shape as the truth.

### GEV: negative regular shape

```lean
theorem gev_negative_mle_limit_near_at {p : V} (hp : p∈vectorInterior) (hzero : p 1=0)
    (e : ℝ) (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun d q ↦ gevVectorLog (d-e) q)
      gevVectorDomain m slack) :
    Consistent P m.estimate (gevReport p+locationShift e) ∧ Efficient P m.estimate
      (gevReport p+locationShift e)
      (Reparam.targetInformation (gevJacobian p) (Frechet.information (p 0) (p 2)))
```

Here k = 1/xi < -2 and a > 0, with observations e-d where d has
the Weibull distance law of shape -k and scale a. The full-domain
exclusion is obtained from the existing GEV confinement and compact
separation (including competing signs and the seam). Consistency in the
reported coordinates first localizes the sign and regular shape range.
A measurable inverse chart then transfers the near-fit comparison to
the signed coordinates.

The local upper extension uses a bounded-gap C² polynomial floor,
constant 1/2 below zero, 1/2+t³-t⁴/2 on [0,1], and identity above
one (with rescaling). This avoids unbounded inverse-gap powers.
The directional Hessian has uniform envelope
K(1+x)^N(1+x+c⁻¹)^2; the inverse-square term is integrable exactly
in the regular range. Clearance a(n+1)^(-beta), with
1/(-k)<beta<1/2, follows from the Weibull edge probability and a
union bound. Root-n curvature localization and the oracle comparison
then take place in the support-safe window. The expected Hessian
identity is proved by transport to the standard Gumbel law; the
tilted moments require 2/k > -1. Score centering and information
positivity follow from the actual score, separating its inverse-gap,
log-gap and scale terms by growth, not determinants. The information
in reported coordinates is the congruence of the signed information
by the inverse Jacobian of (-tau-a,-a/k,1/k), namely

[
J=egin{pmatrix}0&-1&-1\\a/k^2&0&-1/k\\-1/k^2&0&0end{pmatrix},
qquad I_{report}=J^{-T}I_{signed}J^{-1}.
]

Endpoint translation changes neither this Jacobian nor the covariance.
The exact-maximizer corollary is gev_negative_mle_limit_at.

### GEV: Gumbel seam

```lean
theorem reported_mle_limit_near (μ : ℝ) {σ : ℝ} (hsσ : 0<σ)
    (s : IIDSample P Frechet.standardLaw) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (reportedLog μ σ) seamFitDomain m slack) :
    Consistent P m.estimate (report μ σ p₀) ∧
      Efficient P m.estimate (report μ σ p₀)
        (Reparam.targetInformation (reportMatrix (Function.Embedding.refl (Fin 3)) σ) seamInformation)
```

The normalized Gumbel observations are transformed to mu+sigma*x.
The analytic divided difference of log(1+w) through w=0 gives the
finite support log density. A bounded-gap extension of the logarithm,
combined with its divided difference, is a smooth upper majorant
on both sides of xi=0; it agrees on |xi*z|<=1/2. The directional
Hessian envelope is K(1+|x|)^4(1+exp(-2Cx)), integrable under the
unit Gumbel law. The 16th absolute moment controls the sample window
(n+1)^(1/8); the shrinking oracle radius (n+1)^(-1/4) ensures
agreement there. Full-domain exclusion follows from compact
sqrt-likelihood-ratio envelopes and strict affinity, using the
universal GEV confinement. This uses no assumption that fitted xi
has a particular sign. The expected Hessian identity is obtained
by integrating a derivative against the Gumbel density. At
(0,1,0) the actual reported scores are
1-exp(-x), x(1-exp(-x))-1, x²(1-exp(-x))/2-x.
Their independence follows from polynomial growth at +infinity.
The information at general truth is the inverse-Jacobian congruence
with diagonal Jacobian (sigma,sigma,1). Exact-maximizer corollary:
reported_mle_limit.

The seam also has a proved arbitrary coordinate-slice theorem:

```lean
theorem reported_held_mle_limit_near (μ : ℝ) {σ : ℝ} (hsσ : 0<σ)
    (s : IIDSample P Frechet.standardLaw) (e : Fin d ↪ Fin 3)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s
      (fun x z ↦ reportedLog μ σ x (Held.chart (Held.includeCoordinates e) (report μ σ p₀)
        (Held.freeTruth e (report μ σ p₀)) z))
      (Held.chart (Held.includeCoordinates e) (report μ σ p₀)
        (Held.freeTruth e (report μ σ p₀)) ⁻¹' seamFitDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth e (report μ σ p₀)) ∧
      Efficient P m.estimate (Held.freeTruth e (report μ σ p₀))
        (Reparam.targetInformation (reportMatrix e σ) (seamInformation.submatrix e e))
```

The restricted information is the principal submatrix in normalized
coordinates followed by the corresponding diagonal scaling congruence.
All three single-coordinate held regimes are covered at xi=0, but
not yet at all nonzero regular shapes.

### GEV: positive shape near fits

```lean
theorem gev_positive_mle_limit_near {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s gevVectorLog gevVectorDomain m slack) :
    Consistent P m.estimate (gevReport p) ∧ Efficient P m.estimate (gevReport p)
      (Reparam.targetInformation (gevJacobian p) (information (p 0) (p 2)))
```

This is the existing positive GEV full-domain Fréchet transfer with
near-maximality rather than exact maximality; it carries nonnegative
total slack tending to zero in probability through the inverse chart
and uses the Fréchet moving-support near-max theorem. Information,
escapes and envelopes are as at the previous checkpoint. Together
the three sign cases close the all-free regular interior (-1/2,1).

### Remaining held GEV and Weibull-clan targets

The nonzero shape GEV held rows are still incomplete. The signed-chart
local affine slice theorem exists, but reported holds are not
coordinate holds in that chart: holding mu imposes tau+a=constant,
holding sigma imposes a=constant*k, and holding xi fixes k. A
separate proof transporting the full-domain exclusions and near-fit
comparison to these affine slices and then mapping their free
coordinates into reported information is needed. The seam result
does not prove the nonzero-shape held rows.

For expweibull and pgw the finite block envelopes at the preceding
checkpoint were inspected again. The deterministic strict trace
bounds (pgw_large_shape_neighborhood and expweibull_shape_neighborhoods)
provide block-dependent cutoffs; they are not by themselves an
expected block envelope with a **deterministic** cutoff. In particular
the random block supremum needs an integrable upper bound (including
nearly coincident observations), and the inverse-Weibull optimized
trace needs strict expected separation; one cannot replace these
by pointwise limits or interchange a supremum with expectation.
This is the outstanding uniform escape step for Confine/Blocks,
before compact Wald. The local Hessian, score information and
held-limit theorems are also not completed for these two families.
No claim that the block-envelope separation fails mathematically;
it remains an unproved step. No new Weibull-clan module is claimed.

### Continuation coverage ledger

| Family | Regime | Point | Status |
|---|---|---|---|
| gev | all free | interior (regular stratum) | **closed**, the three sign theorems above |
| gev | mu | interior (regular stratum) | partial, seam only |
| gev | sigma | interior (regular stratum) | partial, seam only |
| gev | xi | interior (regular stratum) | partial, seam only |
| expweibull | all free and held | interior | open |
| pgw | all free and held | interior | open |

Exactly one additional complete coverage row is claimed. Earlier
checkpoint rows unchanged. CSV left to coordinator.

### Validation

28 new modules, all individually checked using lake env lean with the
requested CPU wrapper, timeout, nice and LEAN_NUM_THREADS=1, with
sequential Lean commands. Final incremental umbrella build with only
these modules temporarily imported succeeded: **9524 jobs, 12.90 s
wall, 1,552,136 KiB peak RSS, exit 0**. Individual and interrupted-run
peak RSS not consistently recorded. Temporary imports restored and
git diff --exit-code -- dev/lean/Asymptotics.lean passed. No occurrences
of proof placeholders in new modules. No commits, board edits,
existence-library edits, cache updates or non-Lean builds.


## Continuation: GEV held rows and the Weibull-clan expected envelopes (2026-12-05)

This continuation adds 23 modules. Three complete coverage rows are closed
(GEV with mu, sigma or xi held, regular interior). PGW now has all-free
full-domain consistency in the physical coordinates, including exclusion
of its Gompertz face. ExpWeibull has deterministic expected block envelopes
for its large-shape escape, compact nuisance confinement on every positive
bounded shape strip, and compact Wald separation there. The small-shape
inverse-Weibull escape and the two families' local Gaussian theorems are
not yet closed. No full Gaussian coverage row is claimed for either clan
member.

### GEV held rows

The formerly missing step is solved by an exact affine-plane identity,
not by conditioning an all-free Gaussian distribution on a held estimate.
For either signed chart, with signed shape k, threshold tau, scale a,
the reported map is

[
  R(k,	au,a)=(pm(	au+a), pm a/k, 1/k),
]

using the plus sign for positive shape and minus for negative shape.
For each reported coordinate i and interior signed truth p, the new
'gevReport_level_iff' states that the equality
R(q)_i=R(p)_i is exactly the linear equation
(J(p)(q-p))_i=0, where J is the full report Jacobian. This holds throughout
the sign component, not merely infinitesimally. For a two-free-coordinate
embedding e, the affine plane is thus the inverse Jacobian applied to
the zero-filling inclusion of the free coordinates.

'GEVSliceGeometry' chooses an orthonormal basis A of that two-dimensional
plane using finite-dimensional inner-product-space machinery. Its
'sliceJacobian' B is the projected report derivative. The factorization
J A = includeCoordinates(e) B proves B invertible and proves exactly

[
  B^{-T}(A^T I A)B^{-1}
    = (J^{-T} I J^{-1})_{e,e}.
]

No additional determinant-based information positivity argument is used.
The local limit is the earlier signed affine moving-support comparison
with compressed score information, then the delta transfer into the
reported free coordinates. The restriction of the full-domain
'Excludes' events first proves consistency against the truth on any
restricted domain containing the truth ('GEVPositiveSliceConsistency',
'GEVNegativeSliceConsistency'). Thus held fits may initially cross the
Gumbel seam or leave the regular negative range; the probability of
doing so tends to zero. The signed competitors and the actual reported
slice coincide on the regular sign component, so the near-max comparison
transfers. The integrable Hessian majorants and support-clearance events
are exactly those from the all-free proofs at the preceding checkpoint.

Positive-shape theorem (namespace Asymptotics.Frechet):

```lean
theorem gev_held_mle_limit_near {p : V} (hp : p∈vectorInterior) 
    (s : IIDSample P (law (physicalV p))) (e : Fin 2 ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s
      (fun x z ↦ gevVectorLog x (Held.chart (Held.includeCoordinates e)
        (gevReport p) (Held.freeTruth e (gevReport p)) z))
      (Held.chart (Held.includeCoordinates e) (gevReport p)
        (Held.freeTruth e (gevReport p)) ⁻¹' gevVectorDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth e (gevReport p)) ∧
    Efficient P m.estimate (Held.freeTruth e (gevReport p))
      ((Reparam.targetInformation (gevJacobian p) (information (p 0) (p 2))).submatrix e e)
```

Negative-shape theorem at any true upper endpoint (namespace
Asymptotics.GEVRegular.Negative):

```lean
theorem gev_held_mle_limit_near_at {p : V} (hp : p∈vectorInterior) (hzero : p 1=0)
    (a : ℝ) (s : IIDSample P (law (physicalV p))) (e : Fin 2 ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s
      (fun x z ↦ gevVectorLog (x-a) (Held.chart (Held.includeCoordinates e)
        (gevReport p+locationShift a) (Held.freeTruth e (gevReport p+locationShift a)) z))
      (Held.chart (Held.includeCoordinates e) (gevReport p+locationShift a)
        (Held.freeTruth e (gevReport p+locationShift a)) ⁻¹' gevVectorDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth e (gevReport p+locationShift a)) ∧
    Efficient P m.estimate (Held.freeTruth e (gevReport p+locationShift a))
      ((Reparam.targetInformation (gevJacobian p) (Frechet.information (p 0) (p 2))).submatrix e e)
```

The translation adds only the free part of the endpoint shift and
preserves both the likelihood comparison and root-n error. The existing
'GEVRegular.Seam.reported_held_mle_limit_near' covers every Gumbel truth
with arbitrary mu and positive sigma and the same free-coordinate
embeddings. For each omitted coordinate (mu, sigma, xi) the three sign
theorems give consistency and inverse principal-information Gaussian
covariance. The all-free row was already closed at the preceding
checkpoint. No claims about nonregular endpoint strata or xi=1.

### Shared Weibull-clan log-data law and expected block envelope

Both families have a normalized density for Y=log X in
(shape b, log-scale mu, exponent c) coordinates. The new modules
'ExpWeibullLogConcave', 'PGWLogConcave' prove log concavity on the whole
real data line, continuity in data and an upper bound bc on the
density. The exponential substitution proves normalization, and
'WeibullClanLogTransfer' proves the actual pushforward measure identity
'(law p).map Real.log = logChartLaw (p.1, Real.log p.2.1, p.2.2)' for
both families. The log Jacobian is a data-only additive term.

For EW let z=b(y-mu), t=exp z. The log-density core can be split into
residue(z)=z-t-log(1-exp(-t)) and c log(1-exp(-t)). The derivatives
of these two concave functions are respectively
1-t/(1-exp(-t)) and t/(exp(t)-1); their monotonicity follows from
the exponential tangent inequality. For PGW, write S=log(1+exp z),
P=exp z/(1+exp z), and loss(u)=u+1-exp u. The core is
z-S+loss(c S); its derivative 1-P+c P(1-exp(c S)) is decreasing.

'WeibullClanConcaveBlock' establishes a universal pair bound for
a continuous concave normalized log density L:

[
 L(x)+L(y)le -2log |y-x| quad(x
e y).
]

The proof integrates two reflected chords of the log density on
[x,y], using the exponential tangent inequality. Summing all ordered
distinct pairs gives the uniform block envelope

[
 sum_{i=1}^n L(y_i) le
 rac{1}{n-1}sum_{i
e j}max(0,-log|y_j-y_i|).
]

The log-observation densities are bounded, hence the log-spacing
singularity is integrable by the existing pair-spike lemma. The
normalized envelope has an expectation independent of block size.
'WeibullClanBlockExpectation.pairAverage_small_event' proves uniform
integrability across **all** block lengths by truncating the pair
kernel at a deterministic height and integrating the residual.
'expected_trace_floor' then converts a trace that is inferior with
high probability into a strictly inferior expected, integrable clipped
floor. 'WeibullClanExpectedTail.expected_large_shape_envelope' uses
the neighborhood-supremum dominated-convergence theorem
('Wald/BlocksEnvelope') to obtain a **deterministic** finite-parameter
cutoff, rather than the sample-dependent cutoffs at the previous
checkpoint. Distinctness of a finite iid block holds almost surely.

'WeibullClanThresholdExpectation' proves high probability divergence
of the negative normalized upper/lower threshold traces using the
two-indicator LLN and min/max of the block. The pointwise limit
theorems are the pre-existing PGW threshold estimate and the EW
optimized shape-profile limit. Neither step requires a uniform
sample-dependent cutoff. Explicit expected block witnesses:

```lean
theorem expweibull_large_shape_expected {p : ExpWeibull.Param} (hp : p∈chartDomain)
    (s : IIDSample P (ExpWeibull.logChartLaw p)) (T : ℝ) :
    ∃ n≥2, ∃ B>0, ∃ g : (Fin n → ℝ) → ℝ, Measurable g ∧
      Integrable g (Measure.pi fun _ : Fin n ↦ ExpWeibull.logChartLaw p) ∧
      (∀ᵐ y ∂(Measure.pi fun _ : Fin n ↦ ExpWeibull.logChartLaw p),
        ∀ q∈chartDomain, B<q.1 → (∑ i,ExpWeibull.logChartDensity (y i) q)/n≤g y) ∧
      (∫ y,g y ∂(Measure.pi fun _ : Fin n ↦ ExpWeibull.logChartLaw p))<T
```
```lean
theorem pgw_large_shape_expected {p : PGW.Param} (hp : p∈chartDomain)
    (s : IIDSample P (PGW.logChartLaw p)) (T : ℝ) :
    ∃ n≥2, ∃ B>0, ∃ g : (Fin n → ℝ) → ℝ, Measurable g ∧
      Integrable g (Measure.pi fun _ : Fin n ↦ PGW.logChartLaw p) ∧
      (∀ᵐ y ∂(Measure.pi fun _ : Fin n ↦ PGW.logChartLaw p),
        ∀ q∈chartDomain, B<q.1 → (∑ i,PGW.logChartDensity (y i) q)/n≤g y) ∧
      (∫ y,g y ∂(Measure.pi fun _ : Fin n ↦ PGW.logChartLaw p))<T
```

For both families, 'concave_log_entropy_integrable' proves entropy
integrability without a separate parametric tail estimate:
exp(L(x)/2) is integrably bounded by a constant times exp(L(x/2))
by concavity at the midpoint, and boundedness above of L controls
|L|exp(L). Thus the expected block envelopes yield the actual
positive-margin 'expweibull_large_shape_excludes' and
'pgw_large_shape_excludes' via Plain Confine/Blocks.

### PGW: full-domain consistency achieved

The small-shape and small shape-exponent product bounds are direct:
per-observation log likelihood <= log b and <= log(bc), as in the
existence-library block envelope. For bounded shape, the
'PGWClosedChartConfine.point_chart_bound' controls the chart
(b,r,h)=(b,c exp(-b mu),1/c) from a single competitive log-density
value. It yields a deterministic compact nuisance box allowing h=0,
using the neighborhood envelope and excluding small b separately.
Combining with large shape yields:

```lean
theorem closed_chart_confines
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Param} (hp : p∈WeibullClan.chartDomain) (s : IIDSample P (logChartLaw p)) :
    ∃ K : Set Param, IsCompact K ∧ K⊆UnivariateML.PGWEnvelope.chartDomain ∧
      ∃ δ>0, Excludes P (meanGap s logChartDensity p)
        (WeibullClan.chartDomain \ closedChart ⁻¹' K) δ
```

'PGWClosedChartLaw' proves normalization even at the Gompertz face h=0,
continuous log-density sections and identifiability on the closed
chart. Write t=r exp(b y), L=log(br)+b y+F_h(t) with
F_h(t)=-log(1+h t)+loss(t logSlope(h t)).
The left tail identifies b by its slope and r by its intercept;
F_h(0)=0 and F'_h(0)=-h determine h, including h=0. Hence the
Gompertz face differs strictly from every interior truth.

'WeibullClanCompactKL.strict_kl_floor' supplies a real integrable
upper function for any normalized continuous competing density
with a different log density. It uses
r(y)=exp(L_q-L_truth) and subtracts min(1,r-1-log r) from the
integrable upper function L_truth+r-1. This avoids an invalid
cross-log integrability assumption (some heavier tail truths give
nonintegrable negative cross-log parts). A positive open interval
where the densities differ has strictly positive truth mass.
The compact finite-subcover proof applies this at every competing
closed-chart point with common log b upper bound. 'PGWConsistency'
transfers compact Wald and confinement back to log-scale parameters;
'PGWReportedConsistency' transfers the likelihood and measure back
to the original positive-support data and physical scale. The
resulting full-domain exclusion and consistency statements are:

```lean
theorem physical_full_domain_excludes {p : Param} (hp : p∈domain)
    (s : IIDSample P (law p)) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s logDensity p) (domain∩{q | ε≤dist q p}) δ
```
```lean
theorem physical_consistent_near {p : Param} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (slack : ℕ → Ω → ℝ)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Tendsto (fun n ↦ P {w | ¬(m.estimate n w∈domain ∧
      meanGap s logDensity p n w (m.estimate n w)≤slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p
```

The near-competitive mean-gap theorem applies also to held slices:
the fit need only be competitive against the truth, not globally
maximal on the all-free domain. Hence consistency is no longer an
open PGW issue. The remaining issue is **local**: establish a
uniform integrable directional Hessian on an interior parameter
ball, the expected Hessian/information identity and square-integrable
centered actual score, and its rank. In closed coordinates the left
tail separates the b-score (linear in y), r-score (constant limit),
and h-score (vanishing at rate t); a proof of score rank must also
show the latter is not identically zero. For the Hessian/identity
the right tail requires controlling derivatives of
exp(c log(1+exp z)) uniformly over the ball, and the left tail requires
the correct truth-exponential weight. These local moment and
differentiation obligations have not been discharged. No Gaussian
theorem or information matrix in physical coordinates is claimed.

### Exponentiated Weibull: only small shape remains in global step

The large-shape block exclusion is as above. In addition,
'ExpWeibullStripConfine.strip_superlevel_bounded' reuses the
existence-library compact exponent-profile strip (b bounded away
from zero and infinity, u=transformed sample minimum); the
unprofiled exponent c is bounded above and away from zero by the
exact conditional exponent profile and the log tangent inequality.
An expected two-observation block envelope then excludes nuisance
escapes uniformly outside a deterministic compact subset of that
strip:

```lean
theorem bounded_shape_confines {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Param} (hp : p∈WeibullClan.chartDomain)
    (s : IIDSample P (logChartLaw p)) {a B : ℝ} (ha : 0<a) :
    ∃ K : Set Param, IsCompact K ∧ K⊆WeibullClan.chartDomain ∧
      ∃ δ>0, Excludes P (meanGap s logChartDensity p)
        ({q∈WeibullClan.chartDomain | a≤q.1 ∧ q.1≤B} \ K) δ
```

'ExpWeibullCompact.chart_identifiable' proves actual identifiability
from the right tail: L(y)/exp(b y) -> -exp(-b mu) identifies b
and mu; the vanishing logcdf term then isolates log c.
'compact_separation' establishes strict compact Wald exclusion in
the full interior chart by the shared integrable KL floor and
the compact upper bound on bc. Thus the remaining all-free
confinement obligation is specifically b -> 0 with **optimized
inverse-Weibull** limiting likelihood. Unlike the two threshold
traces, this limit is a normalized law with a nontrivial optimal
expected log likelihood; the divergence-to-minus-infinity
argument does not apply. Need a uniform positive gap between the
true EW entropy and the wrong-family optimized inverse-Weibull
likelihood (e.g. in log data, concave reflected Gumbel
location-scale). Compact KL is available but not the necessary
wrong-family full-domain confinement plus passage from probability
separation of its optimized block likelihood to expected block
separation at a fixed positive margin. Pointwise strict KL for
each finite inverse-Weibull parameter alone cannot justify this.
This is an unproved step, not a claim of mathematical impossibility.
The local Hessian, information identity, score moments/rank and
free-coordinate Gaussian limits for EW are also still open.

### Continuation coverage ledger

| Family | Regime | Point | Status |
|---|---|---|---|
| gev | mu | interior (regular stratum) | **closed**, positive, negative and seam held theorems |
| gev | sigma | interior (regular stratum) | **closed**, same |
| gev | xi | interior (regular stratum) | **closed**, same |
| gev | all free | interior (regular stratum) | previously closed |
| pgw | all free | interior | consistency closed; local Gaussian open |
| pgw | exponent; exponent+scale; exponent+shape; scale; scale+shape; shape | interior | consistency via full-domain exclusion; local Gaussian open |
| expweibull | all free | interior | large-shape and strip escapes, compact separation proved; small-shape and local open |
| expweibull | exponent; exponent+scale; exponent+shape; scale; scale+shape; shape | interior | open |

Exactly three additional complete coverage rows are claimed.
The coverage CSV is left to the coordinator. Earlier closed rows
are unchanged.

### Validation

All 23 new modules (3,444 total source lines before the report)
individually checked with the requested Lean invocation; intermediate
dependency builds succeeded. Final incremental 'lake build
Asymptotics' with only the new modules temporarily imported:
**9684 jobs, 14.98 s wall, 1,545,608 KiB peak RSS, exit 0**.
Warnings were style/linter diagnostics. Individual iterative peak RSS
and timings were not consistently recorded. No proof placeholders
remain in the new files. The temporary umbrella imports were restored
and 'git diff --exit-code -- dev/lean/Asymptotics.lean' passed.
No commits, board edits, existing existence-library edits, cache
updates, or non-Lean builds were performed.

## Continuation: PGW and exponentiated Weibull — full regular theorems

### PGW — complete

The full-domain consistency exclusion proved in the previous checkpoint is
now combined with a verified local density argument, directly in physical
reported coordinates (shape b, scale a, exponent c). The log-data
transformation cancels the data-only Jacobian exactly in total likelihood
comparisons. The new theorem statements are:

```lean
theorem mle_limit_near {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (hm : NearLocal.NearMaximizes s physicalLog vectorDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem held_mle_limit_near {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (physicalV p))) (e : Fin d ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (hm : NearLocal.NearMaximizes s
      (fun x q ↦ physicalLog x (chart (includeCoordinates e) p (freeTruth e p) q))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' vectorDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧ Efficient P m.estimate (freeTruth e p)
      ((information p).submatrix e e)
```

Both are in PGWGaussian.lean. Near-maximization uses vanishing total
log-likelihood loss, so exact measurable maximizers are included.
The held theorem uses full slice domains, not just compact or local subsets.

The escapes are those handled in the prior PGW confinement checkpoint:
large shape lower-threshold trace, joint small exponent/large scale
power-transformed Gompertz face, degenerating scale/location and
concentration, and compact interior separation. No new assumptions are
imposed on that global result.

For log data y, put z=b(y-log a), S=log(1+exp z), l=exp z/(1+exp z),
E=exp(c S). The score in reported coordinates is

  e_b/b + e_c/c + A grad z + B e_c,

where A=1-l+c*l*(1-E), B=S*(1-E). The Hessian uses
AA=-l*(1-l)+c*l*(1-l)*(1-E)-c^2*l^2*E,
AB=l*(1-E)-c*l*S*E, BB=-S^2*E and the Hessian of z.
Information is the expected score outer product under the true law
(equivalently negative expected Hessian); held information is its selected
principal submatrix. PGWScoreRank proves score independence modulo constants
by different left and right growth, not determinants.

PGWLocalTail proves uniform left exponential and right
super-exponential bounds on positive parameter boxes, hence arbitrary
polynomial moments times exp(C max(y,0)). PGWLocalEnvelope bounds both score
and Hessian by a constant times the seventh power of a common tail weight.
PGWReference supplies a heavier-tailed normalized PGW reference and uniform
density ratio. PGWRegularDensity discharges the actual LocalDensity
regularity, derivative, integrability, normalization and information
obligations. The generic WeibullClanHeldNear module combines full-domain
Excludes with Held.local_restrict and NearLocal.efficient_near, using the
inverse-information score CLT. All of these are verified, not conditional
family regularity hypotheses.

### Exponentiated Weibull — complete

ExpWeibullInverseLaw proves the reflected Gumbel (inverse-Weibull log-data)
law is normalized, concave in the data, continuous, and distinct from every
interior EW truth. ExpWeibullInverseGap proves the following uniform
wrong-family gap over the full, noncompact inverse family:

```lean
theorem inverse_full_excludes {p : Param} (hp : p∈chartDomain)
    (s : IIDSample P (logChartLaw p)) :
    ∃ δ>0, Excludes P (inverseGap s) inverseDomain δ
```

Here inverseGap is the EW true empirical mean log density minus the
inverse-family empirical mean log density. Positive empirical frequencies
in both fixed tails give a common lower bound c(1+|mu|) for mean absolute
distance. The inverse log density is bounded above by
log k - k |y-mu|/2. Consequently every competitor at or above a fixed
entropy level lies in one deterministic compact positive-rate rectangle
with probability tending to one. Compact strict KL separation then
excludes that rectangle as well. Thus the optimization over both inverse
parameters, rather than just pointwise KL, is genuinely controlled.

WeibullClanTraceMargin generalizes the pair-envelope expectation lemma
to arbitrary positive separation margins (rather than the prior fixed
margin 2). ExpWeibullInverseTrace proves measurability of the optimized
log-data inverse trace, its tail probability at the separated true entropy
level tending to zero, and its exact agreement with the optimized physical
inverse profile after the log-data Jacobian. The existence library's
profile_face_limits supplies small-shape convergence on each distinct
finite block. ExpWeibullSmallShape converts these block-dependent cutoffs
to a deterministic positive cutoff by a strict expected block envelope:
the universal concave log-density pair bound dominates the clipped
optimized trace, whose strict expected gap is obtained using the new
arbitrary margin lemma.

```lean
theorem expweibull_small_shape_excludes {p : ExpWeibull.Param} (hp : p∈chartDomain)
    (s : IIDSample P (ExpWeibull.logChartLaw p)) :
    ∃ B>0, ∃ δ>0, Excludes P (meanGap s ExpWeibull.logChartDensity p)
      (chartDomain ∩ {q | q.1<B}) δ
```

ExpWeibullConsistency combines this with the previous large-shape
power endpoint trace exclusion, bounded-shape nuisance strip confinement,
and compact Wald separation. All finite competitors and all joint escapes
are covered by the resulting full-domain theorem:

```lean
theorem full_domain_excludes {p : Param} (hp : p∈chartDomain)
    (s : IIDSample P (logChartLaw p)) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s logChartDensity p)
      (chartDomain∩{q | ε≤dist q p}) δ
```

The local argument uses actual physical coordinates (b,a,c), with
z=b(y-log a), F(z)=log(1-exp(-exp z)), R(z)=exp z/(exp(exp z)-1).
The log density is log b+log c+z-exp z+(c-1)F(z).
ExpWeibullLocalDerivatives verifies the Frechet derivatives of the
log density and score. The score is

  e_b/b + e_c/c + A grad z + B e_c,

with A=1-exp z+(c-1)R(z), B=F(z). The Hessian uses
AA=-exp z+(c-1)R(z)(1-exp z-R(z)), AB=R(z), BB=0,
plus the gradient and Hessian of z and the two log-coordinate
diagonal terms. ExpWeibullScoreRank divides an asserted constant
linear combination by z exp z and then exp z at the right tail,
using A/exp z -> -1 and B -> 0; the remaining coefficient is
excluded since F is nonconstant. Thus information is positive
definite by score independence, without a determinant.

ExpWeibullLocalTail proves a left exponential upper density bound
with rate a_box^2 and right super-exponential upper bound with rate
a_box on positive physical-coordinate boxes. It uses the inequalities
z-exp z <= F(z) <= min(z,0) and -exp z <= residueZ(z) <= 0.
The same polynomial-exponential envelope form as for PGW is integrable
to every needed power. ExpWeibullLocalEnvelope proves 0<=R<=1 and the
score/Hessian norm bound 40 W^7, with W=C(1+|y|)exp(C max(y,0)).
ExpWeibullReference supplies a normalized heavier-tailed EW reference
(k,1,k), k=a_box/2, with a uniform density ratio. ExpWeibullRegularDensity
establishes the full LocalDensity.RegularDensity hypotheses, including
the information identity and score moments. The generic held near-maximizer
theorem and score CLT then apply, with the log-data likelihood comparison
transferred to the original positive observations.

The following are proved in ExpWeibullGaussian.lean (the names are in
namespace Asymptotics.ExpWeibull):

```lean
theorem mle_limit_near {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (hm : NearLocal.NearMaximizes s physicalLog vectorDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem held_mle_limit_near {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (physicalV p))) (e : Fin d ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (hm : NearLocal.NearMaximizes s
      (fun x q ↦ physicalLog x (chart (includeCoordinates e) p (freeTruth e p) q))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' vectorDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧ Efficient P m.estimate (freeTruth e p)
      ((information p).submatrix e e)
```

The information is the expected outer product of the physical-coordinate
score, also equal to the negative expected Hessian as proved. The
free-coordinate information is its principal submatrix; Efficient uses
the inverse of the supplied information in the limiting Gaussian.
No regular-row obligations remain open for either family.

### Continuation coverage ledger

| Family | Regime | Point | Status |
|---|---|---|---|
| pgw | all free | interior | **closed** |
| pgw | exponent | interior | **closed** |
| pgw | exponent+scale | interior | **closed** |
| pgw | exponent+shape | interior | **closed** |
| pgw | scale | interior | **closed** |
| pgw | scale+shape | interior | **closed** |
| pgw | shape | interior | **closed** |
| expweibull | all free | interior | **closed** |
| expweibull | exponent | interior | **closed** |
| expweibull | exponent+scale | interior | **closed** |
| expweibull | exponent+shape | interior | **closed** |
| expweibull | scale | interior | **closed** |
| expweibull | scale+shape | interior | **closed** |
| expweibull | shape | interior | **closed** |

Fourteen additional complete regular coverage rows. No change to the coverage
CSV or to previously closed rows.

### Validation

All 21 new modules (2,960 source lines) individually checked with the
required Lean invocation. Final incremental aggregate build,
with only the new modules temporarily imported into Asymptotics.lean:
**9768 jobs, exit 0, 15.74 s wall, 1,568,284 KiB peak RSS**.
Intermediate dependency builds also succeeded. The iterative per-module
peak RSS and timings were not consistently recorded; some wall time
was spent waiting for the shared CPU slot. Final diagnostics were
linter/style warnings. The placeholder scan of all 21 new modules
found no sorry, admit, axiom or native_decide. Temporary imports restored;
git diff --exit-code -- dev/lean/Asymptotics.lean passed.
No commits, board edits, existence-library edits, cache updates,
or non-Lean builds were performed.
