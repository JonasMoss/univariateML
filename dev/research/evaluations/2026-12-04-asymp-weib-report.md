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
