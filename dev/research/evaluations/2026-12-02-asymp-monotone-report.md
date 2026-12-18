# TASK-648 — monotone estimating equations and location-scale equivariance

2026-12-02 · branch `codex/asymp-monotone`

## Result

Six new Lean modules, all checked and included in a successful temporary
`lake build Asymptotics`. There are **no unfinished proof steps** in these
modules and no added moment or remainder assumptions in the validation
corollaries. Existing source modules are unchanged; the aggregator imports
were temporary and have been removed.

| New module (under `dev/lean/Asymptotics/`) | Content |
|---|---|
| `Monotone/Crossings.lean` | Deterministic root tails, sign consistency, scalar and joint dense-threshold weak convergence, vanishing-error event transfer, direct root-limit theorem, Gaussian expansion and crossing transfer |
| `Monotone/PowerBeta.lean` | Regular power-beta MLE limit, re-derived from the generic root-tail and weak-convergence lemmas |
| `Monotone/JumpScale.lean` | Exact JumpScale sign-consistency statement re-derived from the generic bracket theorem; known-endpoint half-Cauchy scale limit via the generic Gaussian transfer. Deleted on 2026-12-18 as a duplicate of the `Threshold` originals |
| `Equivariance/Affine.lean` | Affine laws, IID sample and estimator normalization, generic global argmax equivalence, likelihood shifts, endpoint consistency and scalar/mixed-rate limit transport |
| `Equivariance/LocationScale.lean` | Location-scale density and product likelihood, arbitrary invariant shape, argmax equivalence and affine consistency/limit transfer |
| `Equivariance/PowerBeta.lean` | Power-beta likelihood rescaling and fractional limit at true endpoint b₀ > 0 |

## Mathematics and interface choices

- The feasible set F is an upper set **relative to the test domain T**.
  For a strictly decreasing score with a feasible zero at b, the event
  “infeasible, or positive score” at a test point a in T is exactly a < b.
  This handles contact without using a totalized log at an infeasible point.
  Consistency needs only nonincreasing scores and strict sign brackets.
- The probability transfer is on strict upper tails. Convergence at any dense
  set of thresholds suffices, even when the limit has atoms. The proof builds
  a generating π-system of half-open intervals with endpoints in that dense
  set, and uses differences of upper-tail probabilities. The joint theorem
  uses rectangles and inclusion–exclusion on two independently chosen dense
  sets of thresholds; no independence between the coordinates is assumed.
  A countable omitted set has dense complement. The direct root theorem
  accepts a vanishing-probability bad event (not just an a.s. root), takes
  T to be a neighborhood of t, and uses r → ∞ to ensure fixed local test
  points eventually belong to T. The lower-level crossing lemmas need only
  eventual positivity of r and the stated event equivalence.
- Gaussian transfer uses Slutsky and Portmanteau at the shifted threshold.
  Lean's `τ : ℝ≥0` is a **variance**, not a standard deviation, so the
  conclusion is `gaussianReal 0 (τ / ⟨κ^2, sq_nonneg κ⟩)`.
  The generic theorem allows τ = 0: the single threshold v = 0 is
  discarded via the dense-set theorem. When a finite real normalized score
  and a separate infeasibility event encode the extended score, the
  infeasibility probability must tend to zero at the tested shifts for
  this Gaussian specialization. This is an explicit probabilistic condition,
  not a claim about a specific family. The general crossing theorem does not
  require it.
- For the affine route the law at the nonstandard truth is defined as
  the pushforward of the reference law; normalizing observations recovers
  the reference law and preserves independence. The finite-data argmax
  result applies to any parameter equivalence that preserves the domain
  and changes the criterion by a strictly increasing function. For a
  density of location-scale form, the actual product likelihood is
  divided by σⁿ (including its zeros), so it works outside support too.
  An arbitrary extra shape parameter is unchanged. No uniqueness is
  required: the whole maximizing set is transported, and an arbitrary
  measurable maximizer is pulled back along the inverse map.
- Consistency transports by the continuous linear part plus translation;
  centered limit errors transport by the linear part alone. The generic
  normed-space affine theorem supports arbitrary common rates; the
  endpoint joint theorem allows a separately normalized nuisance
  coordinate (such as the GPD mixed-rate shape coordinate).

## Validation corollaries

### Regular power-beta

`Asymptotics.Monotone.powerBeta_regular_mle_limit` has exactly the public
statement of `Asymptotics.Endpoint.powerBeta_regular_mle_limit`:
the same shape restriction α > 2, standardized sample, and a.s. global
maximization for n > 0; the same √n error and variance (α−2)/α.

The proof obtains positive observations from `powerBetaLaw_support`,
turns a global maximum into the feasible zero using
`likelihood_max_iff`, applies generic `root_tail` using
`endpointScore_strictAnti`, and passes the existing
`regular_crossing_limit` to `limit_of_crossings`. It does not invoke the
original terminal MLE theorem or `gaussian_limit_of_crossings`.

### JumpScale

This module was deleted on 2026-12-18. `Threshold/JumpScale` and
`Threshold/JumpScaleLimits` keep the same statements.

`Asymptotics.Monotone.scale_root_consistency_of_signs` has the same
statement as the original in `Threshold/JumpScale.lean`, including
arbitrary sample-dependent residual arrays, no probability-measure
typeclass requirement, sign convergence in measure, and a vanishing
root-failure event. Its score is the sum of `scaleFraction` minus nc;
the feasible domain is (0,∞). The proof checks the two sign conditions
using the assumed mean limits and `scaleFraction_antitone`, then
applies the generic `consistent_of_signs`. The bracket-to-consistency
argument is no longer model-specific.

`Asymptotics.Monotone.hcauchy_known_scale_limit` has the same statement
as `Asymptotics.Threshold.hcauchy_known_scale_limit`:
for σ > 0 and a measurable scale maximizing the known-endpoint
likelihood in probability, consistency and a centered √n Gaussian
limit with variance 2σ².

This validation consumes the already proved
`hcauchy_known_scale_expansion` (the model-specific random secant
linearization) and the existing fraction moments and score CLT.
The local affine equation with the same root is
Wₙ − v, where Wₙ = √n(σ̂ₙ − σ); its score expansion is
Zₙ − v + (Wₙ − Zₙ), with the last term oₚ(1) by the proved
linearization. Generic `gaussian_limit` with κ = 1 and empty
infeasibility event gives the asserted limit. The proof is not a fresh
derivation of the raw rational score expansion; it reuses the exact
secant-based expansion. It does not invoke the original terminal
half-Cauchy limit or `jump_scale_influence_marginal`. The private
`fraction_Lp` and `scale_score_clt` are accessed through `import all`,
as used elsewhere in the existing module convention.

### Fractional power-beta at general b₀

`Asymptotics.Equivariance.powerBeta_mle_limit_scaled` assumes
1 < α < 2, b₀ > 0 and a sample from the pushforward
`affineLaw (powerBetaLaw α) 0 b₀` (the law of b₀X when X has the
standardized power-beta law). It allows any measurable a.s. global
maximizer for n > 0. The error `endpointScale α n * (B.estimate n w - b₀)`
has limit b₀ times the existing `poissonRoot α` on `poissonLaw α`.

The new family-specific identity proves that the actual likelihood at
scaled data and endpoint is the old likelihood divided by b₀ⁿ, both
on and off support. Generic `maxOn_equiv` transports global
maximization to normalized data and parameter B/b₀;
`normalizeSample` gives the standardized IID sample.
Then the existing standardized `powerBeta_mle_limit` and generic
`endpoint_limit` give the general-b₀ result. At b₀=1 the law and
limit reduce to the original. No new model-specific moment or
remainder estimate is needed.

## Checks

Each module was checked with one Lean process, via the prescribed
CPU reservation, niceness and thread count, from `dev/lean/`:

```sh
/usr/bin/time -f '%e s %M KB' /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <file>
```

The latest successful direct checks (elapsed wall time, maximum RSS in KB):

| Module | Seconds | Peak RSS (KB) |
|---|---:|---:|
| Monotone/Crossings | 2.85 | 1,720,712 |
| Monotone/PowerBeta | 1.54 | 1,681,632 |
| Monotone/JumpScale | 1.93 | 1,950,288 |
| Equivariance/Affine | 2.97 | 1,677,328 |
| Equivariance/LocationScale | 2.06 | 1,691,180 |
| Equivariance/PowerBeta | 1.60 | 1,689,444 |

Slowest last direct checks: Affine (2.97 s) and Crossings (2.85 s).
Highest successful direct-check peak RSS: JumpScale (1,950,288 KB,
about 1.86 GiB). During iteration, the largest observed single-module
check was 1,960,140 KB (JumpScale, a failed intermediate check).

Final integrated build (after all additions), with temporary imports
into the header of `Asymptotics.lean`:

```text
✔ [8638/8640] Built Asymptotics (1.5s)
Build completed successfully (8640 jobs).
10.40 s 1519288 KB
```

The initial integration run rebuilt missing local Asymptotics artifacts;
no Mathlib rebuild/update/cache commands were used. Subsequent build
iterations corrected elaboration issues in the new modules. Final build
exit status 0. The final build reports style warnings, not proof errors.
The aggregator was restored, and
`git diff --exit-code dev/lean/Asymptotics.lean` returned 0.

## Open items / deviations

- No named sorry lemmas, admissions, axioms, native decisions, or
  unfinished assumptions in the new modules.
- Existing family modules were intentionally not migrated (new-files-only
  job). In the JumpScale validation the original proved secant expansion
  is reused instead of reconstructing its model-specific estimates; the
  generic bracket theorem is independently validated with the exact
  existing sign-consistency statement. The family proofs can be shortened
  further by replacing their duplicate transfer arguments in a later
  integration task.
- At present the joint crossing interface accepts a.e. crossing equality
  eventually; for a vanishing bad event the provided
  `event_limit_of_agree_off` also transfers the quadrant probabilities.
  The direct scalar root entry point already incorporates such failures.

## Copied generic theorem statements

The following signatures are copied from the new modules. Definitions,
helper proofs and notation imports are in the indicated source files.

### `Monotone/Crossings.lean`

Namespace `Asymptotics.Monotone`; ambient variables `{Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]` (the consistency theorem omits the last instance).

```lean
theorem root_tail {T F : Set ℝ} {score : ℝ → ℝ} {b a : ℝ}
    (hupper : ∀ x ∈ F, ∀ y ∈ T, x ≤ y → y ∈ F)
    (hanti : StrictAntiOn score F) (hb : b ∈ F) (hz : score b = 0)
    (ha : a ∈ T) :
    a < b ↔ a ∉ F ∨ 0 < score a
```

```lean
theorem distribution_of_dense_tails {Q : Measure ℝ} [IsProbabilityMeasure Q]
    {Y : ℕ → Ω → ℝ} (hY : ∀ n, AEMeasurable (Y n) P)
    (D : Set ℝ) (hD : Dense D)
    (h : ∀ t ∈ D, Tendsto (fun n ↦ P.real (Y n ⁻¹' Ioi t)) atTop (𝓝 (Q.real (Ioi t)))) :
    TendstoInDistribution Y atTop id (fun _ ↦ P) Q
```

```lean
theorem limit_of_crossings {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (u : ℕ → Ω → ℝ) (t : ℝ) (r : ℕ → ℝ)
    (hu : ∀ n, AEMeasurable (u n) P)
    (hr : ∀ᶠ n in atTop, 0 < r n)
    (E : ℕ → ℝ → Set Ω) (D : Set ℝ) (hD : Dense D)
    (he : ∀ v ∈ D, ∀ᶠ n in atTop, ∀ᵐ w ∂P,
      (w ∈ E n v ↔ t + v / r n < u n w))
    (hc : ∀ v ∈ D, Tendsto (fun n ↦ P.real (E n v)) atTop (𝓝 (Q.real (Ioi v)))) :
    TendstoInDistribution (fun n w ↦ r n * (u n w - t))
      atTop id (fun _ ↦ P) Q
```

```lean
theorem event_limit_of_agree_off (A B bad : ℕ → Set Ω) (q : ℝ)
    (hA : Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 q))
    (hbad : Tendsto (fun n ↦ P.real (bad n)) atTop (𝓝 0))
    (he : ∀ᶠ n in atTop, ∀ w ∉ bad n, w ∈ A n ↔ w ∈ B n) :
    Tendsto (fun n ↦ P.real (B n)) atTop (𝓝 q)
```

```lean
theorem limit_of_roots {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (u : ℕ → Ω → ℝ) (t : ℝ) (T : Set ℝ) (ht : T ∈ 𝓝 t)
    (r : ℕ → ℝ) (hr : Tendsto r atTop atTop)
    (hu : ∀ n, AEMeasurable (u n) P)
    (score : ℕ → Ω → ℝ → ℝ) (F : ℕ → Ω → Set ℝ)
    (bad : ℕ → Set Ω)
    (hbad : Tendsto (fun n ↦ P.real (bad n)) atTop (𝓝 0))
    (hroot : ∀ᶠ n in atTop, ∀ w ∉ bad n, u n w ∈ F n w ∧
      score n w (u n w) = 0 ∧ StrictAntiOn (score n w) (F n w) ∧
      (∀ x ∈ F n w, ∀ y ∈ T, x ≤ y → y ∈ F n w))
    (D : Set ℝ) (hD : Dense D)
    (hc : ∀ v ∈ D, Tendsto (fun n ↦ P.real {w |
      t+v/r n ∉ F n w ∨ 0 < score n w (t+v/r n)}) atTop (𝓝 (Q.real (Ioi v)))) :
    TendstoInDistribution (fun n w ↦ r n * (u n w-t))
      atTop id (fun _ ↦ P) Q
```

```lean
theorem distribution_of_dense_joint_tails {Q : Measure (ℝ × ℝ)} [IsProbabilityMeasure Q]
    {Y : ℕ → Ω → ℝ × ℝ} (hY : ∀ n, AEMeasurable (Y n) P)
    (D C : Set ℝ) (hD : Dense D) (hC : Dense C)
    (h : ∀ s ∈ D, ∀ t ∈ C, Tendsto (fun n ↦ P.real (Y n ⁻¹' (Ioi s ×ˢ Ioi t))) atTop
      (𝓝 (Q.real (Ioi s ×ˢ Ioi t)))) :
    TendstoInDistribution Y atTop id (fun _ ↦ P) Q
```

```lean
theorem joint_limit_of_crossings {Q : Measure (ℝ × ℝ)} [IsProbabilityMeasure Q]
    (u z : ℕ → Ω → ℝ) (t : ℝ) (r : ℕ → ℝ)
    (hu : ∀ n, AEMeasurable (u n) P) (hz : ∀ n, AEMeasurable (z n) P)
    (hr : ∀ᶠ n in atTop, 0 < r n)
    (E : ℕ → ℝ → Set Ω) (D C : Set ℝ) (hD : Dense D) (hC : Dense C)
    (he : ∀ v ∈ D, ∀ᶠ n in atTop, ∀ᵐ w ∂P,
      (w ∈ E n v ↔ t + v / r n < u n w))
    (hc : ∀ v ∈ D, ∀ a ∈ C, Tendsto (fun n ↦ P.real (E n v ∩ {w | a < z n w}))
      atTop (𝓝 (Q.real (Ioi v ×ˢ Ioi a)))) :
    TendstoInDistribution (fun n w ↦ (r n * (u n w - t), z n w))
      atTop id (fun _ ↦ P) Q
```

```lean
theorem consistent_of_signs (u : ℕ → Ω → ℝ) (t : ℝ) (T : Set ℝ)
    (score : ℕ → Ω → ℝ → ℝ) (F : ℕ → Ω → Set ℝ)
    (h : ∀ ε > 0, ∃ l r : ℝ, l ∈ T ∧ r ∈ T ∧ t-ε < l ∧ l < t ∧ t < r ∧ r < t+ε ∧
      Tendsto (fun n ↦ P {w | ¬ (l ∉ F n w ∨ 0 < score n w l) ∨
        ¬ (r ∈ F n w ∧ score n w r < 0)}) atTop (𝓝 0))
    (hroot : Tendsto (fun n ↦ P {w | ¬ (u n w ∈ F n w ∧
      score n w (u n w) = 0 ∧ AntitoneOn (score n w) (F n w) ∧
      (∀ x ∈ F n w, ∀ y ∈ T, x ≤ y → y ∈ F n w))}) atTop (𝓝 0)) :
    Consistent P u t
```

```lean
theorem limit_of_crossings_countable {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (u : ℕ → Ω → ℝ) (t : ℝ) (r : ℕ → ℝ)
    (hu : ∀ n, AEMeasurable (u n) P)
    (hr : ∀ᶠ n in atTop, 0 < r n)
    (E : ℕ → ℝ → Set Ω) (N : Set ℝ) (hN : N.Countable)
    (he : ∀ v ∉ N, ∀ᶠ n in atTop, ∀ᵐ w ∂P,
      (w ∈ E n v ↔ t + v / r n < u n w))
    (hc : ∀ v ∉ N, Tendsto (fun n ↦ P.real (E n v)) atTop (𝓝 (Q.real (Ioi v)))) :
    TendstoInDistribution (fun n w ↦ r n * (u n w - t))
      atTop id (fun _ ↦ P) Q
```

```lean
theorem gaussian_crossing (score Z R : ℕ → Ω → ℝ) (v κ : ℝ) (_hκ : 0 < κ)
    (τ : ℝ≥0) (hnull : (gaussianReal 0 τ) {κ*v} = 0) (F : ℕ → Set Ω)
    (hZ : TendstoInDistribution Z atTop id (fun _ ↦ P) (gaussianReal 0 τ))
    (hR : TendstoInMeasure P R atTop (fun _ ↦ 0))
    (hm : ∀ n, AEMeasurable (R n) P)
    (hexp : ∀ n w, score n w = Z n w - κ*v + R n w)
    (hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P.real (F n ∪ {w | 0 < score n w})) atTop
      (𝓝 ((gaussianReal 0 τ).real (Ioi (κ*v))))
```

```lean
theorem gaussian_limit (u Z : ℕ → Ω → ℝ) (t κ : ℝ) (hκ : 0 < κ)
    (r : ℕ → ℝ) (hu : ∀ n, AEMeasurable (u n) P)
    (hr : ∀ᶠ n in atTop, 0 < r n)
    (τ : ℝ≥0)
    (score R : ℝ → ℕ → Ω → ℝ) (F : ℝ → ℕ → Set Ω)
    (hZ : TendstoInDistribution Z atTop id (fun _ ↦ P) (gaussianReal 0 τ))
    (hR : ∀ v, TendstoInMeasure P (R v) atTop (fun _ ↦ 0))
    (hm : ∀ v n, AEMeasurable (R v n) P)
    (hexp : ∀ v n w, score v n w = Z n w - κ*v + R v n w)
    (hF : ∀ v, Tendsto (fun n ↦ P.real (F v n)) atTop (𝓝 0))
    (he : ∀ v, ∀ᶠ n in atTop, ∀ᵐ w ∂P,
      (w ∈ F v n ∪ {w | 0 < score v n w} ↔ t + v/r n < u n w)) :
    TendstoInDistribution (fun n w ↦ r n * (u n w - t)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (τ / ⟨κ^2, sq_nonneg κ⟩))
```

### `Equivariance/Affine.lean`

Namespace `Asymptotics.Equivariance`.

```lean
theorem normalize_affine (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) (x : ℝ) :
    normalize μ σ (affine μ σ x) = x
```

```lean
theorem affine_normalize (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) (x : ℝ) :
    affine μ σ (normalize μ σ x) = x
```

```lean
theorem maxOn_equiv {Θ : Type*} (e : Θ ≃ Θ) {D : Set Θ}
    (hD : ∀ p, e p ∈ D ↔ p ∈ D)
    (f g : Θ → ℝ) (H : ℝ → ℝ) (hH : StrictMono H)
    (he : ∀ p ∈ D, g (e p) = H (f p)) {p : Θ} (hp : p ∈ D) :
    IsMaxOn g D (e p) ↔ IsMaxOn f D p
```

```lean
theorem normalize_maximizes {Ω Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace Θ]
    {P : Measure Ω} (e : Θ ≃ Θ) (he : Measurable e.symm) (D : Set Θ)
    (hD : ∀ p, e p ∈ D ↔ p ∈ D)
    (m : EstimatorSequence Ω Θ) (f g : ℕ → Ω → Θ → ℝ)
    (H : ℕ → Ω → ℝ → ℝ) (hH : ∀ n w, StrictMono (H n w))
    (h : ∀ n w p, p ∈ D → g n w (e p) = H n w (f n w p))
    (hmax : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ D ∧
      IsMaxOn (g n w) D (m.estimate n w))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ¬ ((normalizeEstimator e he m).estimate n w ∈ D ∧
      IsMaxOn (f n w) D ((normalizeEstimator e he m).estimate n w))}) atTop (𝓝 0)
```

```lean
theorem finLogLikelihood_affine {Θ : Type*} {n : ℕ} (e : Θ → Θ)
    (logDensity : ℝ → Θ → ℝ) (x : Fin n → ℝ) (μ σ : ℝ)
    (h : ∀ y p, logDensity (affine μ σ y) (e p) = logDensity y p - Real.log σ)
    (p : Θ) :
    finLogLikelihood logDensity (fun i ↦ affine μ σ (x i)) (e p) =
      finLogLikelihood logDensity x p - (n : ℝ)*Real.log σ
```

```lean
theorem endpoint_consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (b : ℕ → Ω → ℝ) {σ : ℝ} (hσ : 0 < σ)
    (h : Consistent P (fun n w ↦ b n w/σ) 1) :
    Consistent P b σ
```

```lean
theorem endpoint_limit {Ω Λ : Type*} [MeasurableSpace Ω] [MeasurableSpace Λ]
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Λ} [IsProbabilityMeasure Q]
    (b : ℕ → Ω → ℝ) (r : ℕ → ℝ) {σ : ℝ} (hσ : 0 < σ) (U : Λ → ℝ)
    (h : TendstoInDistribution (fun n w ↦ r n * (b n w / σ - 1))
      atTop U (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ r n * (b n w - σ))
      atTop (fun w ↦ σ*U w) (fun _ ↦ P) Q
```

```lean
theorem endpoint_joint_limit {Ω Λ E : Type*} [MeasurableSpace Ω] [MeasurableSpace Λ]
    [TopologicalSpace E] [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Λ} [IsProbabilityMeasure Q]
    (b : ℕ → Ω → ℝ) (z : ℕ → Ω → E) (r : ℕ → ℝ) {σ : ℝ} (hσ : 0 < σ)
    (U : Λ → ℝ × E)
    (h : TendstoInDistribution (fun n w ↦ (r n * (b n w / σ - 1), z n w))
      atTop U (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ (r n * (b n w - σ), z n w))
      atTop (fun w ↦ (σ*(U w).1, (U w).2)) (fun _ ↦ P) Q
```

### `Equivariance/LocationScale.lean`

Namespace `Asymptotics.Equivariance`.

```lean
theorem locationScaleDensity_affine {K : Type*} (g : K → ℝ → ℝ)
    (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) (x : ℝ) (p : ℝ × ℝ × K)
    (hp : 0 < p.2.1) :
    locationScaleDensity g (affine μ σ x) (locationScaleEquiv K μ hσ p) =
      locationScaleDensity g x p / σ
```

```lean
theorem locationScaleLikelihood_affine {K : Type*} {n : ℕ} (g : K → ℝ → ℝ)
    (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) (x : Fin n → ℝ) (p : ℝ × ℝ × K)
    (hp : 0 < p.2.1) :
    locationScaleLikelihood g (fun i ↦ affine μ σ (x i)) (locationScaleEquiv K μ hσ p) =
      locationScaleLikelihood g x p / σ^n
```

```lean
theorem locationScale_maxOn {K : Type*} {n : ℕ} (g : K → ℝ → ℝ)
    (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) (x : Fin n → ℝ) (D : Set (ℝ × ℝ × K))
    (hD : ∀ p, locationScaleEquiv K μ hσ p ∈ D ↔ p ∈ D)
    (hpos : ∀ p ∈ D, 0 < p.2.1) {p : ℝ × ℝ × K} (hp : p ∈ D) :
    IsMaxOn (locationScaleLikelihood g (fun i ↦ affine μ σ (x i))) D
      (locationScaleEquiv K μ hσ p) ↔ IsMaxOn (locationScaleLikelihood g x) D p
```

```lean
theorem consistent_affine {Ω E F : Type*} [MeasurableSpace Ω]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E]
    [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F]
    {P : Measure Ω} {u : ℕ → Ω → E} {p : E}
    (A : E →L[ℝ] F) (b : F) (h : Consistent P u p) :
    Consistent P (fun n w ↦ b+A (u n w)) (b+A p)
```

```lean
theorem affine_limit {Ω Λ E F : Type*} [MeasurableSpace Ω] [MeasurableSpace Λ]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
    [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F] [BorelSpace F]
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Λ} [IsProbabilityMeasure Q]
    (u : ℕ → Ω → E) (p : E) (r : ℕ → ℝ) (A : E →L[ℝ] F) (b : F) (U : Λ → E)
    (h : TendstoInDistribution (fun n w ↦ r n • (u n w-p)) atTop U (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ r n • ((b+A (u n w))-(b+A p)))
      atTop (fun w ↦ A (U w)) (fun _ ↦ P) Q
```

```lean
theorem locationScaleEquiv_eq_affine {E : Type*} [NormedAddCommGroup E]
    [NormedSpace ℝ E] (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) (p : ℝ × ℝ × E) :
    locationScaleEquiv E μ hσ p = (μ,0,0) + locationScaleDelta E σ p
```

```lean
theorem locationScale_consistent {Ω E : Type*} [MeasurableSpace Ω]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E]
    {P : Measure Ω} (u : ℕ → Ω → ℝ × ℝ × E) (k : E)
    (μ : ℝ) {σ : ℝ} (hσ : 0 < σ)
    (h : Consistent P u (0,1,k)) :
    Consistent P (fun n w ↦ locationScaleEquiv E μ hσ (u n w)) (μ,σ,k)
```

```lean
theorem locationScale_limit {Ω Λ E : Type*} [MeasurableSpace Ω] [MeasurableSpace Λ]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Λ} [IsProbabilityMeasure Q]
    (u : ℕ → Ω → ℝ × ℝ × E) (k : E) (μ : ℝ) {σ : ℝ} (hσ : 0 < σ)
    (r : ℕ → ℝ) (U : Λ → ℝ × ℝ × E)
    (h : TendstoInDistribution (fun n w ↦ r n • (u n w-(0,1,k)))
      atTop U (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ r n • (locationScaleEquiv E μ hσ (u n w)-(μ,σ,k)))
      atTop (fun w ↦ (σ*(U w).1, σ*(U w).2.1, (U w).2.2)) (fun _ ↦ P) Q
```

## Copied validation statements

### `Monotone/PowerBeta.lean`

```lean
theorem powerBeta_regular_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω)) :
    TendstoInDistribution (fun n ω ↦ regularRate n * (B.estimate n ω - 1))
      atTop id (fun _ ↦ P) (gaussianReal 0 (Real.toNNReal ((α-2)/α)))
```

### `Monotone/JumpScale.lean`

Ambient variables `{Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}`; the half-Cauchy theorem additionally uses `[IsProbabilityMeasure P]`.

```lean
theorem scale_root_consistency_of_signs
    (z : (n : ℕ) → Ω → Fin n → ℝ) (u : ℕ → Ω → ℝ)
    {a t c : ℝ} (ha : 0 < a) (ht : 0 < t)
    (hroot : Tendsto (fun n ↦ P {ω | ¬ (0 < u n ω ∧
      (∀ i, 0 ≤ z n ω i) ∧
      (∑ i, scaleFraction a (z n ω i) (u n ω)) = (n:ℝ)*c)}) atTop (𝓝 0))
    (hleft : ∀ l, 0 < l → l < t → ∃ L > c,
      TendstoInMeasure P (fun n ω ↦ (∑ i, scaleFraction a (z n ω i) l)/(n:ℝ))
        atTop (fun _ ↦ L))
    (hright : ∀ r, t < r → ∃ R < c,
      TendstoInMeasure P (fun n ω ↦ (∑ i, scaleFraction a (z n ω i) r)/(n:ℝ))
        atTop (fun _ ↦ R)) :
    Consistent P u t
```

```lean
theorem hcauchy_known_scale_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-Real.log (1+(x-μ)^2/s^2)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2*σ^2).toNNReal)
```

### `Equivariance/PowerBeta.lean`

```lean
theorem powerBeta_likelihood_scale {n : ℕ} (hn : 0 < n) {α c : ℝ}
    (hc : 0 < c) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) (b : ℝ) :
    likelihood α (fun i ↦ c*x i) (c*b) = likelihood α x b / c^n
```

```lean
theorem powerBeta_mle_limit_scaled {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α b₀ : ℝ}
    (hα : 1 < α) (hα2 : α < 2) (hb₀ : 0 < b₀)
    (s : IIDSample P (affineLaw (powerBetaLaw α) 0 b₀)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ w ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i w)) univ (B.estimate n w)) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n w ↦ endpointScale α n * (B.estimate n w - b₀))
      atTop (fun w ↦ b₀ * poissonRoot α w) (fun _ ↦ P) (poissonLaw α)
```

