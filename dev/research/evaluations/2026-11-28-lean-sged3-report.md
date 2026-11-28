# SGED criterion, failure and uniqueness in Lean

## TASK-510 results

The pass gives joined Lean statements for 13 of the 24 atlas targets. The general fixed-moment skew uniqueness target has a checked exact two-maximizer example and an open general score-root classification. The other ten targets have open entries below. The atlas fragment records 38 public family theorems with coverage fields left empty for review. [Atlas fragment](../existence-atlas/lean-map.d/lean-sged3.csv)

Likelihoods use product units. The chart uses inverse total kernel width (u=1/S), signed skew (z=(b-a)/S), left weight (w=(1-z)/2), and reciprocal shape (t=1/ν) where shape is free. The public skew is ξ = √((1+z)/(1−z)), so opposite signed skews give reciprocal public skews. A zero likelihood factor represents impossible half or uniform support. Order and equality of positive likelihoods agree with log-likelihood order and equality. The half and uniform trace products count every observation, including ties.

The fixed-shape free-join mask obtains compact positive superlevels by bounding the width with the peak and a separated residual. With mean held, the proof uses separation from the mean and approaches supported half contacts while keeping the join fixed. Fixing both moments and shape makes the half-contact penalty positive. Clipping the side widths gives an upper semicontinuous extension for the free-join half faces. With both moments and skew held, strict uniform containment gives a quadratic peak gain that dominates the exponentially small power penalties. [Common written proof](2026-11-27-sged-atlas-math-report.md) · [Held-width comparison](2026-11-25-sstdsged-math-report.md#2-sged-held-width-and-a-free-mean)

## Ledger of the 24 targets

Effort is an estimate of focused proof and checking time in minutes. Paired targets share bounds and proof work, so these are allocations rather than independent timings.

| Held | Target | Result and outstanding proof | Effort |
|---|---|---|---:|
| all free | criterion | **Open.** Used the fixed-shape compact box and variable-shape separation inequality as the start of a joint cover. A single cover comparing the uniform and optimized half values over all four coordinates is still needed. The finite witness screen and exact six-observation equality deformation also remain open in Lean. | 2 |
| all free | failure | **Open.** The strict endpoint-only loss inequality checks, including a join at either extreme. The two-level threshold still needs the convex shape-profile comparison. The simultaneous shape and skew limits are left to the joint cover. | 2 |
| mean | criterion | **Open.** The fixed-shape held-mean half witnesses and the fixed-skew centered uniform comparison check separately. The proof still needs one compact superlevel and envelope argument when shape and skew move together. | 2 |
| mean | failure | **Open.** The rescaled inverse-width path gives zero contact loss at fixed finite shape. Exhaustion of joint sequences, including the uniform corner with a vanishing side weight, remains open. | 2 |
| mean+nu | criterion | **Checked.** The criterion is an iff over all positive widths of both half orientations. Reaching every half width is the comparison against the optimized heights. | 3 |
| mean+nu | failure | **Checked.** The failure theorem joins zero-residual collapse and winning constrained half escapes. The half path and positive-superlevel box give the contact and exhaustion bounds. | 4 |
| mean+nu+sd | criterion | **Checked.** An interior skew attains if a finite witness reaches both penalized half heights, including finite equality. | 2 |
| mean+nu+sd | failure | **Checked.** The traces cover both half orientations, impossible support and the positive contact penalty per endpoint occurrence. The larger trace is the unattained supremum. | 5 |
| mean+nu+sd | uniqueness | **Exact example checked, general claim open.** Under the change of variable r = √((1+z²)/2), the derivative has numerator 10r⁴−11r³−11r+10, strictly decreasing on [0,1]. This gives exactly two maximizing skews for the stated sample. The general proof needs nonconstant score cells and an expansion excluding root accumulation at every join and skew endpoint. | 7 |
| mean+nu+xi | uniqueness | **Checked.** The joined theorem uses the earlier strict concavity result and proves the explicit skew formula using the attained maximum of the log ratio. | 3 |
| mean+sd | criterion | **Open.** The fixed-skew uniform proof and monotone half endpoint calculation check. The missing step is the joint compact envelope comparing the maximized finite-shape half values with the uniform trace. | 2 |
| mean+sd | failure | **Open.** The skew-uniform contact-ratio bound and strict motion of the supported right half endpoint check. The shape-varying zero-contact recovery path and the joint uniform trace at both skew endpoints still need proofs in the same chart. | 3 |
| mean+sd+xi | criterion | **Checked.** The theorem joins strict containment, infeasible uniform support and contact with a finite witness. | 4 |
| mean+sd+xi | failure | **Checked.** The theorem gives the exact contact condition, the uniform supremum and the uniform limit of every convergent maximizing sequence. The trace proves the per-occurrence log-likelihood penalty of exp(−γ). | 4 |
| mean+xi | criterion | **Checked.** The joined theorem gives zero-residual collapse or the finite-witness equivalence against the unpenalized centered uniform. | 4 |
| mean+xi | failure | **Checked.** The same theorem gives the collapse path or the unpenalized uniform supremum. At a positive limiting likelihood, zero inverse width and strict exterior support are excluded by separate bounds. | 4 |
| nu | criterion | **Checked.** Collapse on constants and comparison at both optimized sample extremes over all positive half widths are joined. | 3 |
| nu | failure | **Checked.** The failure theorem and compact positive-superlevel bound give collapse or the optimized half orientations. The supported half paths have zero contact loss. | 3 |
| nu+sd | criterion | **Checked.** The witness reaches both optimized half endpoints. The proof includes coincident sample extremes. | 3 |
| nu+sd | failure | **Checked.** The escape, constant-sample and join localization theorems give the two half orientations. Both win on constants, and supported contacts have zero loss in the half envelope. | 3 |
| sd | criterion | **Open.** The fixed-shape held-sd half comparison checks and the limiting weighted uniform expression has a proved infimum. The free-shape comparison still needs joint closure over shape and skew with the held sd equation preserved. | 1 |
| sd | failure | **Open.** The smaller extreme count is proved for the limiting weighted contact expression. Passing through the finite-shape loss bound uniformly in skew and finishing exhaustion, including the shape-one half peaks on constants, remain open. | 2 |
| sd+xi | criterion | **Open.** The optimized two-extreme expression has a checked large-shape limit. The bound for all moving joins, feasible contact recovery, and strict off-contact comparisons with free mean still need to be assembled. | 2 |
| sd+xi | failure | **Open.** The scalar weighted contact penalty checks for both positive extreme counts. Its identification with the whole-sample joint trace and exclusion of other maximizing limits are open. | 2 |

The all-free ledger includes the screens and equality example in the full atlas claim. The written two-level threshold uses strict convexity of the shape profile and describes a formal equality of the boundary values. For exact sample proportions, equality at 1/e is impossible. [All-free screens, threshold and deformation](2026-11-27-checkable-math-report.md#sged-held-all-free)

## Scope of the source claims

The general fixed-moment uniqueness entry says the maximizing set is computable with exact height comparisons. The cited argument describes a mathematical candidate set using all score roots and join knots. An exact procedure additionally needs effective root isolation and an exact comparison mechanism for unrelated candidate heights. The checked example uses a single monotone polynomial score. [Scalar candidate classification](2026-11-27-uniq-skew2-math-report.md#sged-held-meannusd) · [Exact two-point example](2026-11-08-sged-held-report.md#finite-uniqueness-fails)

The failure theorems classify nonattainment and the limits of convergent maximizing subsequences. The compact superlevel results supply precompactness for the fixed-shape masks. A sequence alternating between tied winning faces can have multiple subsequential limits. The held-mean, held-skew proof uses a compact subsequence of inverse width and reciprocal shape, and recovers the unpenalized uniform by a widening limit.

## Verification

The workstation baseline `lake build` finished successfully with **8,664 jobs**. The final build with temporary imports for all eight SG3 modules finished successfully with **8,680 jobs**. New and existing declarations emitted style warnings. The builds used the shared one-slot wrapper, one pinned CPU and nice priority 10.

The atlas consistency check passed after the final map update. The temporary root imports were removed and `git diff --exit-code -- dev/lean/UnivariateML.lean` passed. All eight SG3 sources passed the proof-placeholder check. No commits, board edits, package installs, or changes to the checked-in atlas claims were made.

## Public family theorems

### `UnivariateML.SG3FixedMoments.right_contact_penalty`

A supported thin-side contact contributes the stated positive power penalty. Targets **mean+nu+sd**, failure. The oriented one-observation limit appears in the full sample traces.

```lean
theorem right_contact_penalty {k v D p : ℝ}
    (hk : 0 < k) (hv : 0 < v) (hE : 0 < v + D) (hp : 0 < p) :
    Tendsto (fun z : ℝ ↦
      TwoPieceSGED.powerPenalty p ((1 - z) / 2)
        (k * (z - sqrt (v + D * z ^ 2) / sqrt (v + D))))
      (𝓝[<] (1 : ℝ)) (𝓝 ((2 * k * v / (v + D)) ^ p))
```

### `UnivariateML.SG3FixedMoments.boundary_traces`

Both endpoint traces include unsupported observations and all contact multiplicities. Targets **mean+nu+sd**, failure. Likelihood units use zero for impossible support.

```lean
theorem boundary_traces {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ} (hp : 0 < p) :
    Tendsto (height x μ p σ) (𝓝[<] 1) (𝓝 (rightHalfHeight x μ p σ)) ∧
    Tendsto (height x μ p σ) (𝓝[>] (-1)) (𝓝 (rightHalfHeight (fun i ↦ -x i) (-μ) p σ))
```

### `UnivariateML.SG3FixedMoments.attained_iff`

An interior skew attains precisely when some interior height reaches both half traces. Targets **mean+nu+sd**, criterion. Equality against either or both traces is included.

```lean
theorem attained_iff {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ}
    (hp : 0 < p) (_hσ : 0 < σ) :
    (∃ z ∈ Ioo (-1 : ℝ) 1, IsMaxOn (height x μ p σ) (Ioo (-1) 1) z) ↔
    ∃ z ∈ Ioo (-1 : ℝ) 1, rightHalfHeight x μ p σ ≤ height x μ p σ z ∧
      rightHalfHeight (fun i ↦ -x i) (-μ) p σ ≤ height x μ p σ z
```

### `UnivariateML.SG3FixedMoments.unattained_escape`

Without an attained maximum the larger half trace is the supremum, and every limiting maximizing subsequence ends at a winning trace. Targets **mean+nu+sd**, failure. The skew chart lies in a compact interval with shape and moments fixed.

```lean
theorem unattained_escape {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ}
    (hp : 0 < p) (_hσ : 0 < σ)
    (hno : ¬ ∃ z ∈ Ioo (-1 : ℝ) 1, IsMaxOn (height x μ p σ) (Ioo (-1) 1) z) :
    let L := rightHalfHeight (fun i ↦ -x i) (-μ) p σ
    let R := rightHalfHeight x μ p σ
    sSup (height x μ p σ '' Ioo (-1 : ℝ) 1) = max L R ∧
      ∀ (z : ℕ → ℝ) (z₀ : ℝ),
        (∀ᶠ i in atTop, z i ∈ Ioo (-1 : ℝ) 1) → Tendsto z atTop (𝓝 z₀) →
        Tendsto (height x μ p σ ∘ z) atTop (𝓝 (max L R)) →
        (z₀ = -1 ∧ L = max L R) ∨ (z₀ = 1 ∧ R = max L R)
```

### `UnivariateML.SG3FixedMoments.freeMean_attained_iff`

With free join, attainment is equivalent to a finite value reaching the half benchmarks at the sample extremes. Targets **nu+sd**, criterion. The closure domain includes repeated and coincident extremes.

```lean
theorem freeMean_attained_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let D : Set (ℝ × ℝ) := univ ×ˢ Ioo (-1 : ℝ) 1
      let F := freeMeanHeight x p σ
      (∃ y ∈ D, IsMaxOn F D y) ↔
        ∃ y ∈ D, F (x l, 1) ≤ F y ∧ F (x h, -1) ≤ F y
```

### `UnivariateML.SG3FixedMoments.freeMean_constants`

Both half orientations tie on constants and strictly beat every interior value. Targets **nu+sd**, failure. The two equal heights are approached at the common observation.

```lean
theorem freeMean_constants {n : ℕ} (hn : 0 < n) (a : ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) :
    let F := freeMeanHeight (fun _ : Fin n ↦ a) p σ
    F (a, -1) = F (a, 1) ∧ ∀ c z : ℝ, z ∈ Ioo (-1 : ℝ) 1 → F (c, z) < F (a, 1)
```

### `UnivariateML.SG3FixedMoments.freeMean_unattained_escape`

With free join, nonattainment selects the larger optimized half height, and every limiting maximizing subsequence ends at a winning half orientation. Targets **nu+sd**, failure. The join bound and localization rule out infinite join on a positive superlevel.

```lean
theorem freeMean_unattained_escape {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let D : Set (ℝ × ℝ) := univ ×ˢ Ioo (-1 : ℝ) 1
      let F := freeMeanHeight x p σ
      let L := F (x h, -1)
      let R := F (x l, 1)
      (¬ ∃ y ∈ D, IsMaxOn F D y) →
      sSup (F '' D) = max L R ∧
        ∀ (y : ℕ → ℝ × ℝ) (b : ℝ × ℝ),
          (∀ᶠ i in atTop, y i ∈ D) → Tendsto y atTop (𝓝 b) →
          Tendsto (F ∘ y) atTop (𝓝 (max L R)) →
          (b.2 = -1 ∧ F b = max L R ∧ L = max L R) ∨
          (b.2 = 1 ∧ F b = max L R ∧ R = max L R)
```

### `UnivariateML.SG3FixedMoments.freeMean_join_bound`

One residual bounds the joint height uniformly over skew, including the closed endpoints. Targets **nu+sd**, criterion and failure. This estimates the full product by its half-peak cap times a one-point loss factor.

```lean
theorem freeMean_join_bound {n : ℕ} (x : Fin n → ℝ) (i : Fin n) {p σ c z : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) (hz : z ∈ Icc (-1 : ℝ) 1) :
    freeMeanHeight x p σ (c, z) ≤ freeMeanHeight (fun _ : Fin n ↦ c) p σ (c, 1) *
      exp (-((|x i - c| * sqrt (Gamma (3/p) / Gamma (1/p)) / (2 * σ)) ^ p))
```

### `UnivariateML.SG3FixedMoments.freeMean_join_localized`

Every positive superlevel bounds the join uniformly over skew. Targets **nu+sd**, criterion and failure. This includes paths with extreme skew and allows arbitrary sample multiplicities.

```lean
theorem freeMean_join_localized {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p σ ε : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) (hε : 0 < ε) :
    ∃ C > 0, ∀ c z : ℝ, z ∈ Icc (-1 : ℝ) 1 →
      ε ≤ freeMeanHeight x p σ (c,z) → |c| ≤ C
```

### `UnivariateML.SG3FixedMoments.exact_reciprocal_pair`

The exact two-observation example has exactly two opposite nonzero maximizing signed skews. Targets **mean+nu+sd**, uniqueness. This proves the counterexample. Finiteness of all score roots and exact comparison for general data remain open.

```lean
theorem exact_reciprocal_pair :
    let x : Fin 2 → ℝ := fun i ↦ if i = 0 then -11/10 else 11/10
    let I := Ioo (-1 : ℝ) 1
    ∃ a ∈ Ioo (0 : ℝ) 1, ∀ z ∈ I,
      IsMaxOn (height x 0 1 1) I z ↔ z = a ∨ z = -a
```

### `UnivariateML.SG3FixedShape.separated_height_bound`

One residual gives a skew-uniform bound on the likelihood. Targets **nu**, criterion and failure. It also holds at the half boundaries for every positive inverse width.

```lean
theorem separated_height_bound {n : ℕ} (x : Fin n → ℝ) (i : Fin n) {p c u z : ℝ}
    (hp : 0 < p) (hu : 0 < u) (hz : z ∈ Icc (-1 : ℝ) 1) :
    height x p (c,u,z) ≤ (u / Gamma (1+1/p)) ^ n * exp (-((|x i-c| * u)^p))
```

### `UnivariateML.SG3FixedShape.collapse`

Constant data have an unbounded collapse path at the sample atom. Targets **nu**, criterion and failure. The exhibited path uses symmetric skew.

```lean
theorem collapse {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {p c : ℝ}
    (hp : 0 < p) (hx : ∀ i, x i = c) :
    Tendsto (fun u ↦ height x p (c,u,0)) atTop atTop
```

### `UnivariateML.SG3FixedShape.criterion`

All constant samples collapse, and otherwise a finite witness must reach every half width at both optimized sample endpoints. Targets **nu**, criterion. Reaching every width is equivalent to reaching the optimized half heights.

```lean
theorem criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p : ℝ} (hp : 0 < p) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let F := height x p
      let E := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
      ((∃ y ∈ E, IsMaxOn F E y) ↔
        (∃ i j, x i ≠ x j) ∧ ∃ y ∈ E,
          ∀ u > 0, F (x l,u,1) ≤ F y ∧ F (x h,u,-1) ≤ F y) ∧
      ((∀ i, x i = x l) → Tendsto (fun u ↦ F (x l,u,0)) atTop atTop)
```

### `UnivariateML.SG3FixedShape.failure`

Collapse on constants and optimized half winners on nonconstants are the two nonattainment branches. Targets **nu**, failure. The sequence clause identifies convergent maximizing subsequences. The scalar residual bound and the compact maximization proof provide the localization ingredients.

```lean
theorem failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p : ℝ} (hp : 0 < p) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let F := height x p
      let E := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
      (¬ ∃ y ∈ E, IsMaxOn F E y) →
      ((∀ i, x i = x l) ∧ Tendsto (fun u ↦ F (x l,u,0)) atTop atTop) ∨
      ((∃ i j, x i ≠ x j) ∧
        let M := sSup (F '' E)
        (0 < M ∧ (∃ u > 0, F (x h,u,-1) = M ∨ F (x l,u,1) = M)) ∧
        ∀ (y : ℕ → ℝ × ℝ × ℝ) (b : ℝ × ℝ × ℝ),
          (∀ᶠ j in atTop, y j ∈ E) → Tendsto y atTop (𝓝 b) →
          Tendsto (F ∘ y) atTop (𝓝 M) →
          0 < b.2.1 ∧ (b.2.2 = -1 ∨ b.2.2 = 1) ∧ F b = M)
```

### `UnivariateML.SG3FixedShape.superlevel_compact`

Every positive superlevel on a nonconstant sample lies in a compact joint box. Targets **nu**, criterion and failure. Both width degenerations and unbounded join are excluded uniformly over closed skew.

```lean
theorem superlevel_compact {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p ε : ℝ}
    (hp : 0 < p) (hx : ∃ i j, x i ≠ x j) (hε : 0 < ε) :
    ∃ C δ B : ℝ, 0 < δ ∧ ∀ c u z : ℝ, 0 < u → z ∈ Icc (-1 : ℝ) 1 →
      ε ≤ height x p (c,u,z) → (c,u,z) ∈ Icc (-C) C ×ˢ Icc δ B ×ˢ Icc (-1) 1
```

### `UnivariateML.SG3MeanShape.height_usc`

A zero-contact half envelope extends upper semicontinuously in inverse width and skew. Targets **mean+nu**, criterion and failure. No positivity of off-join observation counts is required.

```lean
theorem height_usc {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p : ℝ} (hp : 0 < p) :
    UpperSemicontinuousOn (height x μ p) (Ici 0 ×ˢ (univ : Set ℝ))
```

### `UnivariateML.SG3MeanShape.collapse`

Zero residuals at the held mean give an unbounded positive-width collapse path. Targets **mean+nu**, criterion and failure. All positive held shapes are included.

```lean
theorem collapse {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {μ p : ℝ}
    (hp : 0 < p) (hx : ∀ i, x i = μ) :
    Tendsto (fun u ↦ height x μ p (u,0)) atTop atTop
```

### `UnivariateML.SG3MeanShape.right_half_path`

Scaling inverse width with skew fixes the join on the way to the supported right half face. Targets **mean+nu**, failure. The half contacts have zero loss. The left path follows by reflection in the criterion proof.

```lean
theorem right_half_path {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p u₀ : ℝ}
    (hp : 0 < p) (hs : ∀ i, 0 ≤ (x i-μ)*u₀ + TwoPieceSGED.halfMoment p) :
    Tendsto (fun z ↦ height x μ p (z*u₀,z)) (𝓝[<] 1) (𝓝 (height x μ p (u₀,1)))
```

### `UnivariateML.SG3MeanShape.collapse_excluded`

A nonzero residual makes the likelihood tend to zero as total width collapses, uniformly over skew. Targets **mean+nu**, failure. The separated residual dominates the log peak.

```lean
theorem collapse_excluded {n : ℕ} {x : Fin n → ℝ} {μ p : ℝ}
    (hp : 0 < p) (hx : ∃ i, x i ≠ μ) {u z : ℕ → ℝ}
    (hu : Tendsto u atTop atTop) (hz : ∀ᶠ j in atTop, z j ∈ Icc (-1 : ℝ) 1) :
    Tendsto (fun j ↦ height x μ p (u j, z j)) atTop (𝓝 0)
```

### `UnivariateML.SG3MeanShape.attained_iff`

A nonzero residual and a finite witness bounding every feasible half width are necessary and sufficient. Targets **mean+nu**, criterion. Impossible support has likelihood zero and therefore imposes no positive benchmark.

```lean
theorem attained_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {p : ℝ} (hp : 0 < p) :
    let F := height x μ p
    let E := Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
    (∃ y ∈ E, IsMaxOn F E y) ↔
      (∃ i, x i ≠ μ) ∧ ∃ y ∈ E, ∀ u > 0, F (u,1) ≤ F y ∧ F (u,-1) ≤ F y
```

### `UnivariateML.SG3MeanShape.failure`

Nonattainment is zero-residual collapse or a winning half orientation at a positive width. Targets **mean+nu**, failure. Every convergent maximizing sequence in the nonconstant branch is classified.

```lean
theorem failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {p : ℝ} (hp : 0 < p) :
    let F := height x μ p
    let E := Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
    (¬ ∃ y ∈ E, IsMaxOn F E y) →
      ((∀ i, x i = μ) ∧ Tendsto (fun u ↦ F (u,0)) atTop atTop) ∨
      ((∃ i, x i ≠ μ) ∧
        let M := sSup (F '' E)
        (0 < M ∧ (∃ u > 0, F (u,-1) = M ∨ F (u,1) = M)) ∧
        ∀ (y : ℕ → ℝ × ℝ) (b : ℝ × ℝ),
          (∀ᶠ j in atTop, y j ∈ E) → Tendsto y atTop (𝓝 b) →
          Tendsto (F ∘ y) atTop (𝓝 M) →
          0 < b.1 ∧ (b.2 = -1 ∨ b.2 = 1) ∧ F b = M)
```

### `UnivariateML.SG3MeanShape.superlevel_compact`

Every positive superlevel for nonzero residual data lies in a compact inverse-width and skew box. Targets **mean+nu**, criterion and failure. Both width degenerations are excluded uniformly over closed skew.

```lean
theorem superlevel_compact {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {p ε : ℝ}
    (hp : 0 < p) (hx : ∃ i, x i ≠ μ) (hε : 0 < ε) :
    ∃ δ B : ℝ, 0 < δ ∧ ∀ u z : ℝ, 0 < u → z ∈ Icc (-1 : ℝ) 1 →
      ε ≤ height x μ p (u,z) → (u,z) ∈ Icc δ B ×ˢ Icc (-1) 1
```

### `UnivariateML.SG3MeanShapeSkew.unique_when_attained_and_subunit_tie`

At shape at least one a finite maximizer is unique. The stated exact skew at shape one half has two positive inverse-width maximizers. Targets **mean+nu+xi**, uniqueness. The left weight is written as one divided by one plus squared skew.

```lean
theorem unique_when_attained_and_subunit_tie :
    (∀ {n : ℕ} (_hn : 0 < n) (x : Fin n → ℝ) {μ p w : ℝ},
      1 ≤ p → w ∈ Ioo (0 : ℝ) 1 →
      (∃ u ∈ Ioi (0 : ℝ), IsMaxOn (TwoPieceSGED.heldMeanSkew x μ p w) (Ioi 0) u) →
      ∃! u, u ∈ Ioi (0 : ℝ) ∧ IsMaxOn (TwoPieceSGED.heldMeanSkew x μ p w) (Ioi 0) u) ∧
    (∃ t > 0, (∀ v > 0, log (1 + v ^ 2) / v ≤ log (1 + t ^ 2) / t) ∧
      let A := log (1 + t ^ 2) / t
      let w := 1 / (1 + sqrt (1 + A ^ 2 / 6) ^ 2)
      w ∈ Ioo (0 : ℝ) 1 ∧ ∃ u₁ u₂ : ℝ, 0 < u₁ ∧ u₁ < u₂ ∧
        IsMaxOn (TwoPieceSGED.heldMeanSkew (fun _ : Fin 1 ↦ -1) 0 (1/2) w) (Ioi 0) u₁ ∧
        IsMaxOn (TwoPieceSGED.heldMeanSkew (fun _ : Fin 1 ↦ -1) 0 (1/2) w) (Ioi 0) u₂)
```

### `UnivariateML.SG3Uniform.fixed_skew_contact`

A centered uniform edge contact at fixed skew costs the exponential of minus Euler's constant in log likelihood. Targets **mean+sd+xi**, failure. The signed weight is oriented towards the contact.

```lean
theorem fixed_skew_contact {z : ℝ} (hz : z ∈ Ioo (-1 : ℝ) 1) :
    Tendsto (fun t : ℝ ↦
      ((sqrt 3 * sqrt (Gamma (1+3*t) / (3*Gamma (1+t)) +
          (3*(Gamma (1+3*t) / (3*Gamma (1+t))) -
            4*(Gamma (1+2*t) / (2*Gamma (1+t)))^2)*z^2) +
        2*(Gamma (1+2*t) / (2*Gamma (1+t)))*z) / (1+z))^(1/t))
      (𝓝[>] 0) (𝓝 (exp (-eulerMascheroniConstant)))
```

### `UnivariateML.SG3Uniform.heldMoments_uniform_trace`

The full likelihood converges to the centered uniform trace, with the product counting every edge contact. Targets **mean+sd+xi**, failure. An outside observation contributes zero likelihood.

```lean
theorem heldMoments_uniform_trace {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    Tendsto (heldMomentsHeight x μ σ z) (𝓝[>] 0) (𝓝 (uniformHeight x μ σ))
```

### `UnivariateML.SG3Uniform.heldMoments_compare`

Attainment is equivalent to a finite shape reaching the uniform trace. In its absence the trace is the supremum. Targets **mean+sd+xi**, criterion and failure. The fitted shape-one endpoint is feasible.

```lean
theorem heldMoments_compare {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    let F := heldMomentsHeight x μ σ z
    let E := Ioc (0 : ℝ) 1
    ((∃ t ∈ E, IsMaxOn F E t) ↔ ∃ t ∈ E, uniformHeight x μ σ ≤ F t) ∧
    ((¬ ∃ t ∈ E, IsMaxOn F E t) → sSup (F '' E) = uniformHeight x μ σ)
```

### `UnivariateML.SG3Uniform.heldMoments_attains_outside`

An observation strictly outside the uniform support forces finite attainment. Targets **mean+sd+xi**, criterion. A positive finite witness exceeds the zero trace.

```lean
theorem heldMoments_attains_outside {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) (hx : ∃ i, sqrt 3 * σ < |x i-μ|) :
    ∃ t ∈ Ioc (0 : ℝ) 1, IsMaxOn (heldMomentsHeight x μ σ z) (Ioc 0 1) t
```

### `UnivariateML.SG3Uniform.heldMoments_attains_inside`

Strict uniform containment forces finite attainment. Targets **mean+sd+xi**, criterion. A quadratic peak gain dominates the exponentially small penalties.

```lean
theorem heldMoments_attains_inside {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1)
    (hx : ∀ i, |x i-μ| < sqrt 3 * σ) :
    ∃ t ∈ Ioc (0 : ℝ) 1, IsMaxOn (heldMomentsHeight x μ σ z) (Ioc 0 1) t
```

### `UnivariateML.SG3Uniform.heldMoments_criterion`

Both off-contact cases attain, and exact width contact uses the finite-witness comparison. Targets **mean+sd+xi**, criterion. All constant and repeated observations are included.

```lean
theorem heldMoments_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    let F := heldMomentsHeight x μ σ z
    let E := Ioc (0 : ℝ) 1
    let r := sqrt 3 * σ
    (∃ t ∈ E, IsMaxOn F E t) ↔
      (∀ i, |x i-μ| < r) ∨ (∃ i, r < |x i-μ|) ∨
        ((∀ i, |x i-μ| ≤ r) ∧ (∃ i, |x i-μ| = r) ∧
          ∃ t ∈ E, uniformHeight x μ σ ≤ F t)
```

### `UnivariateML.SG3Uniform.heldMoments_failure`

Only exact held-width contact can escape, with the contact-penalized trace as supremum. Targets **mean+sd+xi**, failure. Every convergent maximizing reciprocal-shape sequence ends at zero.

```lean
theorem heldMoments_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    let F := heldMomentsHeight x μ σ z
    let E := Ioc (0 : ℝ) 1
    let r := sqrt 3 * σ
    let H := uniformHeight x μ σ
    (¬ ∃ t ∈ E, IsMaxOn F E t) →
      (∀ i, |x i-μ| ≤ r) ∧ (∃ i, |x i-μ| = r) ∧ sSup (F '' E) = H ∧
        ∀ (t : ℕ → ℝ) (b : ℝ), (∀ᶠ i in atTop, t i ∈ E) →
          Tendsto t atTop (𝓝 b) → Tendsto (F ∘ t) atTop (𝓝 H) → b = 0
```

### `UnivariateML.SG3Uniform.heldMean_scale_localization`

On nonzero residual data, positive superlevels stay away from width collapse uniformly in shape. Targets **mean+xi**, criterion and failure. The proof uses the Gamma bounds on the reciprocal shape interval.

```lean
theorem heldMean_scale_localization {n : ℕ} {x : Fin n → ℝ} {μ z ε : ℝ}
    (hz : z ∈ Ioo (-1 : ℝ) 1) (hx : ∃ i, x i ≠ μ) (hε : 0 < ε) :
    ∃ B > 0, ∀ u ≥ B, ∀ t ∈ Ioc (0 : ℝ) 1, heldMeanHeight x μ z (u,t) < ε
```

### `UnivariateML.SG3Uniform.heldMean_collapse`

Zero residuals at the held mean permit unbounded likelihood at shape one. Targets **mean+xi**, criterion and failure. The specified skew stays fixed along the path.

```lean
theorem heldMean_collapse {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {μ z : ℝ}
    (hx : ∀ i, x i = μ) :
    Tendsto (fun u ↦ heldMeanHeight x μ z (u,1)) atTop atTop
```

### `UnivariateML.SG3Uniform.heldMean_criterion_failure`

Zero residuals collapse. Otherwise attainment is equivalent to a finite witness at least as high as the unpenalized centered uniform. Targets **mean+xi**, criterion and failure. If unattained that height is the supremum and the only limiting shape is infinite.

```lean
theorem heldMean_criterion_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ)
    {z : ℝ} (hz : z ∈ Ioo (-1 : ℝ) 1) :
    let F := heldMeanHeight x μ z
    let E := Ioi (0 : ℝ) ×ˢ Ioc (0 : ℝ) 1
    ((∀ i, x i = μ) ∧ Tendsto (fun u ↦ F (u,1)) atTop atTop ∧
      ¬ ∃ y ∈ E, IsMaxOn F E y) ∨
    (∃ i : Fin n, 0 < |x i-μ| ∧ (∀ j, |x j-μ| ≤ |x i-μ|) ∧
      let H := (1/(2*|x i-μ|))^n
      ((∃ y ∈ E, IsMaxOn F E y) ↔ ∃ y ∈ E, H ≤ F y) ∧
      ((¬ ∃ y ∈ E, IsMaxOn F E y) →
        sSup (F '' E) = H ∧ ∀ (y : ℕ → ℝ × ℝ) (b : ℝ × ℝ),
          (∀ᶠ j in atTop, y j ∈ E) → Tendsto y atTop (𝓝 b) →
          Tendsto (F ∘ y) atTop (𝓝 H) → b.2 = 0))
```

### `UnivariateML.SG3Uniform.weighted_extreme_penalty_limit`

The written optimized two-extreme expression converges to the weighted contact penalty at fixed skew. Targets **sd+xi**, failure. This compares the scalar formula. Its identification as the whole-sample joint trace remains open.

```lean
theorem weighted_extreme_penalty_limit {w A B : ℝ}
    (hw : w ∈ Ioo (0 : ℝ) 1) (hA : 0 < A) (hB : 0 < B) :
    Tendsto (fun t : ℝ ↦
      (sqrt 3 * sqrt (Gamma (1+3*t) / (3*Gamma (1+t)) +
        (3*(Gamma (1+3*t) / (3*Gamma (1+t))) -
          4*(Gamma (1+2*t) / (2*Gamma (1+t)))^2)*(1-2*w)^2))^(1/t) /
      (w * (w/A)^(t/(1-t)) + (1-w) * ((1-w)/B)^(t/(1-t)))^((1-t)/t))
      (𝓝[>] 0) (𝓝 (exp (-eulerMascheroniConstant) * (A/w)^w * (B/(1-w))^(1-w)))
```

### `UnivariateML.SG3Uniform.centered_contact_ratio_lower`

At centered contact the ratio is bounded below by twice the half moment, uniformly over the thin-side weight. Targets **mean+sd**, failure. This is a bound on the uniform contact term before the power and limit.

```lean
theorem centered_contact_ratio_lower {t z : ℝ} (ht : 0 ≤ t) (hz : -1 < z) :
    2 * (Gamma (1+2*t) / (2*Gamma (1+t))) ≤
      (sqrt 3 * sqrt (Gamma (1+3*t) / (3*Gamma (1+t)) +
          (3*(Gamma (1+3*t) / (3*Gamma (1+t))) -
            4*(Gamma (1+2*t) / (2*Gamma (1+t)))^2)*z^2) +
        2*(Gamma (1+2*t) / (2*Gamma (1+t)))*z)/(1+z)
```

### `UnivariateML.SG3Uniform.gamma_spread_strict`

The normalized Gamma spread is strictly increasing in reciprocal shape. Targets **mean+sd**, failure. This supplies the finite-shape half endpoint movement proof.

```lean
theorem gamma_spread_strict :
    StrictMonoOn (fun t : ℝ ↦
      log (Gamma (1+t)) + log (Gamma (1+3*t)) - 2*log (Gamma (1+2*t))) (Ioi 0)
```

### `UnivariateML.SG3Uniform.centered_right_endpoint_strict`

The right half endpoint at held moments moves strictly left as shape increases. Targets **mean+sd**, failure. A zero-contact joint recovery path still has to be assembled.

```lean
theorem centered_right_endpoint_strict {μ σ : ℝ} (hσ : 0 < σ) :
    StrictMonoOn (fun t : ℝ ↦ μ - σ /
      sqrt ((4/3)*exp (log (Gamma (1+t)) + log (Gamma (1+3*t)) -
        2*log (Gamma (1+2*t))) - 1)) (Ioi 0)
```

### `UnivariateML.SG3Uniform.optimized_uniform_count`

The infimum of the limiting weighted contact count factor is the smaller extreme count. Targets **sd**, failure. This concerns the limiting expression. The uniform joint envelope for moving skew remains open.

```lean
theorem optimized_uniform_count {A B : ℝ} (hA : 0 < A) (hB : 0 < B) :
    IsGLB ((fun w : ℝ ↦ (A/w)^w*(B/(1-w))^(1-w)) '' Ioo 0 1) (min A B)
```
