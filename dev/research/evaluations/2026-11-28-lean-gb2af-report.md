# TASK-559 — All-free GB2 and held-threshold Feller–Pareto

| Atlas target | Result | Approximate elapsed effort |
|---|---|---|
| GB2 all free, failure | Proved by `GB4Failure.all_free_failure`. The positive superlevel exhaustion includes the finite parameter branch, the Gaussian and both log transformed-gamma limits, and the two-sided and one-sided exponential limits. Constants diverge and concentrate. | About 65 minutes, including the initial project build. |
| GB2 all free, criterion | Proved by `GB4Criterion.all_free_criterion`. The joint face height is a maximum. A finite stationary witness may equal it. The Gaussian and exponential optimizers and the joint height formula are checked separately. | About 20 minutes, including a workstation slot wait. |
| Feller–Pareto `min`, failure | Proved by `GB4FellerPareto.min_failure`. Subtracting the threshold and taking logs transports the exhaustion, tied-contact paths, and constant branch. The physical likelihood uses the fixed Jacobian. | About 10 minutes, overlapping the GB2 height checks. |
| Feller–Pareto `min`, criterion | The attainment iff with a finite stationary witness is proved by `GB4FellerPareto.min_criterion`. **Open in Lean** is the finiteness of the stationary-component list. | About 5 minutes for the transfer, plus investigation of the finiteness argument. |

[GB2 written proof](2026-11-27-crit-open-math-report.md#gb2-held-all-free) · [Feller–Pareto written proof](2026-11-27-lsheld-atlas-math-report.md#fpareto-held-min) · [Atlas theorem rows](../existence-atlas/lean-map.d/lean-gb2af.csv)

## Scope and remaining work

At bounded power the quadratic comparison is uniform in the beta-shape ratio. A separated observation bounds the curvature from above. A lower bound comes from the mass on a fixed centered interval and the lower peak bound. The Gaussian and gamma proofs use the same dominated-convergence argument for the reciprocal peak. Gamma uses the explicit Euler integral and reflection for the opposite orientation.

At large power the normalizing integral tends to the sum of the reciprocal rates. Two infinite rates would make this sum zero in contradiction with the peak bound. The density converges at moving noncontact offsets. At a one-sided cutoff the common factor is applied once per observation, so it retains the full multiplicity of every tie. For two finite rates the contact factor is one. The held-shape paths realize every one-sided contact factor in the unit interval. A mode fixed at the cutoff realizes the full supported endpoint in the joined theorem.

The greatest height follows by taking a diagonal sequence of escaping realizations. A strict improvement over any witness at the greatest face height belongs to a compact superlevel. This gives the attainment iff even at exact equality. The normal optimum uses the sample mean and reciprocal variance. The exponential optimum uses a sample knot and includes either zero mean deviation. Each oriented gamma optimum is expressed as a real supremum over its parameters, and the joint maximum is attained by a supported face. The gamma formula gives the log transformed-gamma height in either orientation.

The unrestricted GB2 statements use the log observation coordinate. Every real log sample represents positive observations by exponentiation, and the existing GB2 chart supplies the fixed Jacobian on the observation scale. For Feller–Pareto the hypotheses require each excess to be strictly positive, as in the atlas proof. Samples use the nonempty `Fin n` representation. Positive counts are repeated indices, and zero counts contribute no indices or likelihood terms. [GB2 coordinate identity](../../lean/UnivariateML/Family/GBTGB2.lean#L209)

For the held-threshold stationary-component count, the written argument uses o-minimality for the real exponential field expanded by the positive Gamma function. The required Lean steps are definability of the stationary set in that structure, finiteness of definably connected components, and constancy of the stationary likelihood along definable piecewise differentiable paths. The project and Mathlib sources available here lack the Gamma definability and o-minimality results. Compactness of superlevels strictly above the face height suffices for attainment, while a global component count also has to cover stationary points at and below that height. The publisher’s theorem confirms the positive-Gamma definability used by the written proof. [Van den Dries and Speissegger](https://doi.org/10.1112/S0024611500012648)

## Verification

The workstation Lean build passed with **9,060 jobs** and temporary imports of `GB4Optimized` and `GB4FellerPareto`. The umbrella file passed `git diff --exit-code dev/lean/UnivariateML.lean` after those imports were removed. The atlas check passed. The four joined theorem statements were checked with `#print axioms` and depend on `propext`, `Classical.choice`, and `Quot.sound`.

## Family theorem statements

### `GB4Failure.superlevel_exhaustion`

Nonconstant superlevel sequences have a finite parameter subsequence or a positive supported face trace. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Failure.lean#L119)

```lean
theorem superlevel_exhaustion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (c : ℝ) (z : ℕ → Param)
    (hz : ∀ j, z j ∈ Domain) (hh : ∀ j, c ≤ objective y (z j)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ b ∈ Domain, Tendsto (z ∘ φ) atTop (𝓝 b)) ∨
       (∃ f : Face, f.supported y ∧ ∃ θ, f.contactFactor θ ∧
          ∀ i, 0 < f.trace θ (y i) ∧
            Tendsto (fun j ↦ exp (logDensity (z (φ j)) (y i))) atTop
              (𝓝 (f.trace θ (y i)))))
```

### `GB4Failure.sample_trace_height`

Each positive trace has a finite log height bounded by its full face height. gb2 `all free`, failure and criterion. [Lean source](../../lean/UnivariateML/Family/GB4Failure.lean#L284)

```lean
theorem sample_trace_height {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {z : ℕ → Param} {f : Face} (hf : f.supported y) {θ : ℝ}
    (hθ : f.contactFactor θ)
    (ht : ∀ i, 0 < f.trace θ (y i) ∧
      Tendsto (fun j ↦ exp (logDensity (z j) (y i))) atTop (𝓝 (f.trace θ (y i)))) :
    ∃ c ≤ f.height y, Tendsto (fun j ↦ objective y (z j)) atTop (𝓝 c)
```

### `GB4Failure.full_face_reachable`

Every supported full face height and its observationwise trace have an escaping realizing sequence. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Failure.lean#L329)

```lean
theorem full_face_reachable {n : ℕ} (y : Fin n → ℝ) (f : Face)
    (hf : f.supported y) :
    ∃ z : ℕ → Param, (∀ j, z j ∈ Domain) ∧ Tendsto (escapeSize ∘ z) atTop atTop ∧
      (∀ i, Tendsto (fun j ↦ exp (logDensity (z j) (y i))) atTop
        (𝓝 (f.trace 1 (y i)))) ∧
      Tendsto (fun j ↦ objective y (z j)) atTop (𝓝 (f.height y))
```

### `GB4Failure.constant_unbounded`

A nonempty constant sample has unbounded likelihood. gb2 `all free`, failure and criterion. [Lean source](../../lean/UnivariateML/Family/GB4Failure.lean#L364)

```lean
theorem constant_unbounded {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (t : ℝ)
    (hy : ∀ i, y i = t) :
    ∀ c, ∃ z ∈ Domain, c < objective y z
```

### `GB4Failure.constant_concentration`

Every diverging likelihood sequence for a constant sample concentrates at the common log observation. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Failure.lean#L384)

```lean
theorem constant_concentration {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (t : ℝ)
    (hy : ∀ i, y i = t) (z : ℕ → Param) (hz : ∀ j, z j ∈ Domain)
    (ht : Tendsto (fun j ↦ objective y (z j)) atTop atTop) :
    Concentrates z t
```

### `GB4Failure.all_free_failure`

The joined all-free GB2 theorem covers constant concentration, exhaustion, and reachability at full tied contacts. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Failure.lean#L402)

```lean
theorem all_free_failure {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) :
    ((∀ i, y i = y ⟨0, hn⟩) →
      (∀ c, ∃ z ∈ Domain, c < objective y z) ∧
      ∀ z : ℕ → Param, (∀ j, z j ∈ Domain) →
        Tendsto (fun j ↦ objective y (z j)) atTop atTop → Concentrates z (y ⟨0, hn⟩)) ∧
    ((∃ i j, y i ≠ y j) → ∀ c (z : ℕ → Param), (∀ j, z j ∈ Domain) →
      (∀ j, c ≤ objective y (z j)) →
      ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ((∃ b ∈ Domain, Tendsto (z ∘ φ) atTop (𝓝 b)) ∨
         ∃ f : Face, f.supported y ∧ ∃ θ, f.contactFactor θ ∧
            ∀ i, 0 < f.trace θ (y i) ∧
              Tendsto (fun j ↦ exp (logDensity (z (φ j)) (y i))) atTop
                (𝓝 (f.trace θ (y i))))) ∧
    ∀ f : Face, f.supported y →
      ∃ z : ℕ → Param, (∀ j, z j ∈ Domain) ∧ Tendsto (escapeSize ∘ z) atTop atTop ∧
        (∀ i, Tendsto (fun j ↦ exp (logDensity (z j) (y i))) atTop
          (𝓝 (f.trace 1 (y i)))) ∧
        Tendsto (fun j ↦ objective y (z j)) atTop (𝓝 (f.height y))
```

### `GB4Criterion.greatest_face_height`

The greatest joint face height is finite and realized by a supported face. gb2 `all free`, criterion. [Lean source](../../lean/UnivariateML/Family/GB4Criterion.lean#L111)

```lean
theorem greatest_face_height {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) :
    ∃ B : ℝ, GreatestFaceHeight y B
```

### `GB4Criterion.superlevel_compact`

Every finite-parameter superlevel strictly above all face heights is compact. gb2 `all free`, criterion. [Lean source](../../lean/UnivariateML/Family/GB4Criterion.lean#L174)

```lean
theorem superlevel_compact {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {c : ℝ}
    (hc : ∀ f : Face, f.supported y → f.height y < c) :
    IsCompact {z ∈ Domain | c ≤ objective y z}
```

### `GB4Criterion.stationary_criterion`

Attainment is equivalent to a finite stationary witness reaching the greatest face height, including equality. gb2 `all free`, criterion. [Lean source](../../lean/UnivariateML/Family/GB4Criterion.lean#L191)

```lean
theorem stationary_criterion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {B : ℝ} (hB : GreatestFaceHeight y B) :
    (∃ z ∈ Domain, IsMaxOn (objective y) Domain z) ↔
      ∃ z ∈ Domain, fderiv ℝ (objective y) z = 0 ∧ B ≤ objective y z
```

### `GB4Criterion.all_free_criterion`

The joined GB2 criterion gives constant divergence and the stationary-witness equivalence for all nonconstant samples. gb2 `all free`, criterion. [Lean source](../../lean/UnivariateML/Family/GB4Criterion.lean#L221)

```lean
theorem all_free_criterion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) :
    ((∀ i, y i = y ⟨0, hn⟩) → ∀ c, ∃ z ∈ Domain, c < objective y z) ∧
    ((∃ i j, y i ≠ y j) → ∃ B, GreatestFaceHeight y B ∧
      ((∃ z ∈ Domain, IsMaxOn (objective y) Domain z) ↔
        ∃ z ∈ Domain, fderiv ℝ (objective y) z = 0 ∧ B ≤ objective y z))
```

### `GB4FellerPareto.physical_chart`

The mean physical objective differs from the GB2 log-excess objective by a fixed sample Jacobian. fpareto `min`, coordinate chart. [Lean source](../../lean/UnivariateML/Family/GB4FellerPareto.lean#L31)

```lean
theorem physical_chart {n : ℕ} {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) (z : Param) :
    physicalObjective x threshold z = objective (logExcess x threshold) z - jacobian x threshold
```

### `GB4FellerPareto.min_failure`

The joined held-threshold Feller–Pareto classification transfers constant concentration, all face traces, and full contact reachability to the physical likelihood. fpareto `min`, failure. [Lean source](../../lean/UnivariateML/Family/GB4FellerPareto.lean#L51)

```lean
theorem min_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (hx : ∀ i, threshold < x i) :
    let y := logExcess x threshold
    let F := physicalObjective x threshold
    let J := jacobian x threshold
    ((∀ i, x i = x ⟨0, hn⟩) →
      (∀ c, ∃ z ∈ Domain, c < F z) ∧
      ∀ z : ℕ → Param, (∀ j, z j ∈ Domain) →
        Tendsto (fun j ↦ F (z j)) atTop atTop → Concentrates z (y ⟨0, hn⟩)) ∧
    ((∃ i j, x i ≠ x j) → ∀ c (z : ℕ → Param), (∀ j, z j ∈ Domain) →
      (∀ j, c ≤ F (z j)) →
      ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ((∃ b ∈ Domain, Tendsto (z ∘ φ) atTop (𝓝 b)) ∨
         ∃ f : Face, f.supported y ∧ ∃ θ, f.contactFactor θ ∧
            (∀ i, 0 < f.trace θ (y i) ∧
              Tendsto (fun j ↦ exp (logDensity (z (φ j)) (y i))) atTop
                (𝓝 (f.trace θ (y i)))) ∧
            ∃ h ≤ f.height y - J, Tendsto (fun j ↦ F (z (φ j))) atTop (𝓝 h))) ∧
    ∀ f : Face, f.supported y →
      ∃ z : ℕ → Param, (∀ j, z j ∈ Domain) ∧ Tendsto (escapeSize ∘ z) atTop atTop ∧
        (∀ i, Tendsto (fun j ↦ exp (logDensity (z j) (y i))) atTop
          (𝓝 (f.trace 1 (y i)))) ∧
        Tendsto (fun j ↦ F (z j)) atTop (𝓝 (f.height y - J))
```

### `GB4FellerPareto.min_criterion`

A finite stationary physical likelihood reaching the greatest shifted face height is equivalent to attainment, with unboundedness on constants. fpareto `min`, criterion without a stationary-component count. [Lean source](../../lean/UnivariateML/Family/GB4FellerPareto.lean#L111)

```lean
theorem min_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (hx : ∀ i, threshold < x i) :
    let y := logExcess x threshold
    let F := physicalObjective x threshold
    let J := jacobian x threshold
    ((∀ i, x i = x ⟨0, hn⟩) → ∀ c, ∃ z ∈ Domain, c < F z) ∧
    ((∃ i j, x i ≠ x j) → ∃ B, GB4Criterion.GreatestFaceHeight y (B + J) ∧
      ((∃ z ∈ Domain, IsMaxOn F Domain z) ↔
        ∃ z ∈ Domain, fderiv ℝ F z = 0 ∧ B ≤ F z))
```

### `GB4Optimized.gamma_height_formula`

Both gamma orientations have the normalized log transformed-gamma height in modal coordinates. gb2 `all free`, criterion. [Lean source](../../lean/UnivariateML/Family/GB4Optimized.lean#L35)

```lean
theorem gamma_height_formula {n : ℕ} (y : Fin n → ℝ) (reflected : Bool)
    (m : ℝ) {a p : ℝ} (ha : 0 < a) (hp : 0 < p) :
    (gammaFace reflected m a p).height y =
      (∑ i, let d := if reflected then m - y i else y i - m
            log a + p * log p - log (Real.Gamma p) + p * a * d - p * exp (a * d)) / n
```

### `GB4Optimized.greatest_height_formula`

The joint boundary maximum is the largest of the fitted normal and exponential heights and the two gamma suprema. gb2 `all free`, criterion. [Lean source](../../lean/UnivariateML/Family/GB4Optimized.lean#L66)

```lean
theorem greatest_height_formula {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {B : ℝ} (hB : GreatestFaceHeight y B) :
    let μ := Normal.mean y
    let N := (Face.normal μ (Normal.sd y μ ^ 2)⁻¹).height y
    ∃ i, B = max N (max (sSup (gammaHeights y false))
      (max (sSup (gammaHeights y true)) (-1 - 2 * log (exponentialCost y (y i)))))
```

### `GB4FaceHeights.normal_face_optimum`

The Gaussian face is fitted at the sample mean and reciprocal variance. gb2 `all free`, criterion. [Lean source](../../lean/UnivariateML/Family/GB4FaceHeights.lean#L46)

```lean
theorem normal_face_optimum {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) :
    let μ := Normal.mean y
    let C := (Normal.sd y μ ^ 2)⁻¹
    (Face.normal μ C).supported y ∧
      ∀ m C' : ℝ, 0 < C' → (Face.normal m C').height y ≤ (Face.normal μ C).height y
```

### `GB4FaceHeights.exponential_face_optimum`

A sample knot attains the best two-sided or one-sided exponential face height, including zero-deviation cases. gb2 `all free`, criterion. [Lean source](../../lean/UnivariateML/Family/GB4FaceHeights.lean#L241)

```lean
theorem exponential_face_optimum {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) :
    ∃ i u w, (Face.exponential (y i) u w).supported y ∧
      (Face.exponential (y i) u w).height y = -1 - 2 * log (exponentialCost y (y i)) ∧
      ∀ m u' w', (Face.exponential m u' w').supported y →
        (Face.exponential m u' w').height y ≤ -1 - 2 * log (exponentialCost y (y i))
```

### `GB4Modal.modal_loss_convex`

Modal loss is convex, vanishes at the mode, and is nonnegative. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Modal.lean#L26)

```lean
theorem modal_loss_convex (v : ℝ) {a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    ConvexOn ℝ univ (modalLoss v a p q) ∧ modalLoss v a p q 0 = 0 ∧
      ∀ d, 0 ≤ modalLoss v a p q d
```

### `GB4Modal.quadratic_comparison`

Quadratic bounds on modal loss hold uniformly in the beta-shape ratio. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Modal.lean#L200)

```lean
theorem quadratic_comparison (v : ℝ) {a p q R d : ℝ} (ha : 0 < a)
    (hp : 0 < p) (hq : 0 < q) (hd : |d| ≤ R) :
    curvature a p q * exp (-3 * (a * R)) * d ^ 2 / 2 ≤ modalLoss v a p q d ∧
      modalLoss v a p q d ≤ curvature a p q * exp (3 * (a * R)) * d ^ 2 / 2
```

### `GB4Modal.reciprocal_peak_limit`

Two positive unit-distance losses give a single integrable bound for the centered kernels and convergence of the reciprocal peak. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Modal.lean#L245)

```lean
theorem reciprocal_peak_limit {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {v a p q : ι → ℝ} {g : ℝ → ℝ} {δ : ℝ}
    (hδ : 0 < δ) (hpos : ∀ᶠ j in l, 0 < a j ∧ 0 < p j ∧ 0 < q j)
    (hl : ∀ᶠ j in l, δ ≤ modalLoss (v j) (a j) (p j) (q j) (-1))
    (hr : ∀ᶠ j in l, δ ≤ modalLoss (v j) (a j) (p j) (q j) 1)
    (ht : ∀ᵐ d ∂volume, Tendsto
      (fun j ↦ exp (-modalLoss (v j) (a j) (p j) (q j) d)) l (𝓝 (g d))) :
    Tendsto (fun j ↦ (exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
      (mode (v j) (a j) (p j) (q j))))⁻¹) l (𝓝 (∫ d, g d))
```

### `GB4Modal.density_eq_kernel`

Dividing a centered kernel by the reciprocal peak recovers the normalized density. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Modal.lean#L270)

```lean
theorem density_eq_kernel (v a p q d : ℝ) :
    exp (-modalLoss v a p q d) /
        (exp (GBTGB2.logDensity v a p q (mode v a p q)))⁻¹ =
      exp (GBTGB2.logDensity v a p q (mode v a p q + d))
```

### `GB4Modal.bounded_power_curvature`

Every nonconstant bounded-power superlevel confines modal curvature to a positive compact interval. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Modal.lean#L280)

```lean
theorem bounded_power_curvature {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (c P : ℝ) :
    ∃ L B : ℝ, 0 < L ∧ ∀ (v : ℝ) {a p q : ℝ}, 0 < a → 0 < p → 0 < q →
      a ≤ P → c ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n →
      L ≤ curvature a p q ∧ curvature a p q ≤ B
```

### `GB4Modal.density_reflect`

Reflection of the log observation and log scale swaps the beta shapes. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Modal.lean#L373)

```lean
theorem density_reflect (v a p q y : ℝ) :
    GBTGB2.logDensity (-v) a q p (-y) = GBTGB2.logDensity v a p q y
```

### `GB4Modal.mode_reflect`

The mode changes sign under reflection and exchange of the beta shapes. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Modal.lean#L381)

```lean
theorem mode_reflect (v a : ℝ) {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    mode (-v) a q p = -(mode v a p q)
```

### `GB4Modal.modal_loss_reflect`

Reflecting the chart reflects its centered loss. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Modal.lean#L387)

```lean
theorem modal_loss_reflect (v a d : ℝ) {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    modalLoss (-v) a q p d = modalLoss v a p q (-d)
```

### `GB4Modal.sample_density_lower_bound`

All observed densities are bounded away from zero uniformly on each nonconstant superlevel. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Modal.lean#L394)

```lean
theorem sample_density_lower_bound {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (c : ℝ) :
    ∃ l > 0, ∀ (v : ℝ) {a p q : ℝ}, 0 < a → 0 < p → 0 < q →
      c ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n →
      ∀ i, l ≤ exp (GBTGB2.logDensity v a p q (y i))
```

### `GB4Normal.normal_trace`

Vanishing power at positive limiting curvature yields the normalized Gaussian trace at moving offsets. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Normal.lean#L43)

```lean
theorem normal_trace {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {v a p q d : ι → ℝ} {C t : ℝ} (hC₀ : 0 < C)
    (ha : Tendsto a l (𝓝 0)) (hd : Tendsto d l (𝓝 t))
    (hpos : ∀ᶠ j in l, 0 < a j ∧ 0 < p j ∧ 0 < q j)
    (hC : Tendsto (fun j ↦ curvature (a j) (p j) (q j)) l (𝓝 C)) :
    Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
      (mode (v j) (a j) (p j) (q j) + d j))) l
      (𝓝 (exp (-(C / 2) * t ^ 2) / sqrt (π / (C / 2))))
```

### `GB4Normal.normal_path`

Equal beta shapes realize every Gaussian face at vanishing power. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Normal.lean#L79)

```lean
theorem normal_path {n : ℕ} (y : Fin n → ℝ) (m : ℝ) {C : ℝ} (hC : 0 < C) :
    ∃ a p q v : ℕ → ℝ, (∀ j, 0 < a j ∧ 0 < p j ∧ 0 < q j) ∧
      Tendsto a atTop (𝓝 0) ∧ ∀ i,
      Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) (q j) (y i)))
        atTop (𝓝 (exp (-(C / 2) * (y i - m) ^ 2) / sqrt (π / (C / 2))))
```

### `GB4Gamma.gamma_trace`

One diverging beta shape at positive limiting power gives a normalized transformed-gamma trace at moving offsets. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Gamma.lean#L127)

```lean
theorem gamma_trace {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {v a p q d : ι → ℝ} {a₀ p₀ t : ℝ} (ha₀ : 0 < a₀) (hp₀ : 0 < p₀)
    (ha : Tendsto a l (𝓝 a₀)) (hp : Tendsto p l (𝓝 p₀)) (hq : Tendsto q l atTop)
    (hd : Tendsto d l (𝓝 t)) :
    Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
      (mode (v j) (a j) (p j) (q j) + d j))) l
      (𝓝 (exp (-gammaLoss a₀ p₀ t) / gammaIntegral a₀ p₀))
```

### `GB4Gamma.inverse_gamma_trace`

Divergence of the other beta shape yields the normalized reflected transformed-gamma trace. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4Gamma.lean#L162)

```lean
theorem inverse_gamma_trace {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {v a p q d : ι → ℝ} {a₀ q₀ t : ℝ} (ha₀ : 0 < a₀) (hq₀ : 0 < q₀)
    (ha : Tendsto a l (𝓝 a₀)) (hp : Tendsto p l atTop) (hq : Tendsto q l (𝓝 q₀))
    (hd : Tendsto d l (𝓝 t)) :
    Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
      (mode (v j) (a j) (p j) (q j) + d j))) l
      (𝓝 (exp (-gammaLoss a₀ q₀ (-t)) / gammaIntegral a₀ q₀))
```

### `GB4LargePower.large_power_reciprocal_peak`

The limiting reciprocal peak is the sum of the two limiting reciprocal rates. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4LargePower.lean#L140)

```lean
theorem large_power_reciprocal_peak {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {a p q v : ι → ℝ} {u w : ℝ} (hu : 0 ≤ u) (hw : 0 ≤ w)
    (ha : Tendsto a l atTop) (hp : ∀ᶠ j in l, 0 < p j) (hq : ∀ᶠ j in l, 0 < q j)
    (hA : Tendsto (fun j ↦ (a j * p j)⁻¹) l (𝓝 u))
    (hD : Tendsto (fun j ↦ (a j * q j)⁻¹) l (𝓝 w)) :
    Tendsto (fun j ↦ (exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
      (mode (v j) (a j) (p j) (q j))))⁻¹) l (𝓝 (u + w))
```

### `GB4LargePower.no_two_infinite_rates`

The normalizing integral excludes two infinite rates on any nonconstant positive superlevel. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4LargePower.lean#L171)

```lean
theorem no_two_infinite_rates {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (c : ℝ) {a p q v : ℕ → ℝ}
    (ha : Tendsto a atTop atTop) (hp : ∀ᶠ j in atTop, 0 < p j)
    (hq : ∀ᶠ j in atTop, 0 < q j)
    (hA : Tendsto (fun j ↦ a j * p j) atTop atTop)
    (hD : Tendsto (fun j ↦ a j * q j) atTop atTop) :
    ¬ (∀ᶠ j in atTop, c ≤
      (∑ i, GBTGB2.logDensity (v j) (a j) (p j) (q j) (y i)) / n)
```

### `GB4LargePower.large_power_off_contact`

At moving noncontact offsets the limiting density is the normalized exponential kernel, with zero on an excluded half-line. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4LargePower.lean#L258)

```lean
theorem large_power_off_contact {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {a p q v d : ι → ℝ} {u w t : ℝ} (hu : 0 ≤ u) (hw : 0 ≤ w) (hsum : 0 < u + w)
    (ht : t ≠ 0) (hd : Tendsto d l (𝓝 t))
    (ha : Tendsto a l atTop) (hp : ∀ᶠ j in l, 0 < p j) (hq : ∀ᶠ j in l, 0 < q j)
    (hA : Tendsto (fun j ↦ (a j * p j)⁻¹) l (𝓝 u))
    (hD : Tendsto (fun j ↦ (a j * q j)⁻¹) l (𝓝 w)) :
    Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
      (mode (v j) (a j) (p j) (q j) + d j))) l (𝓝 (kernel u w t / (u + w)))
```

### `GB4LargePower.large_power_sample_trace`

A sample subsequence has a common contact factor for all ties, equal to one when both rates are finite. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4LargePower.lean#L332)

```lean
theorem large_power_sample_trace {n : ℕ} (y : Fin n → ℝ)
    {a p q v : ℕ → ℝ} {u w m : ℝ} (hu : 0 ≤ u) (hw : 0 ≤ w) (hsum : 0 < u + w)
    (ha : Tendsto a atTop atTop) (hp : ∀ᶠ j in atTop, 0 < p j)
    (hq : ∀ᶠ j in atTop, 0 < q j)
    (hA : Tendsto (fun j ↦ (a j * p j)⁻¹) atTop (𝓝 u))
    (hD : Tendsto (fun j ↦ (a j * q j)⁻¹) atTop (𝓝 w))
    (hm : Tendsto (fun j ↦ mode (v j) (a j) (p j) (q j)) atTop (𝓝 m)) :
    ∃ θ ∈ Icc (0 : ℝ) 1, (0 < u → 0 < w → θ = 1) ∧
      ∃ ψ : ℕ → ℕ, StrictMono ψ ∧ ∀ i,
      Tendsto (fun j ↦ exp (GBTGB2.logDensity (v (ψ j)) (a (ψ j))
        (p (ψ j)) (q (ψ j)) (y i))) atTop
        (𝓝 ((if y i = m then θ else kernel u w (y i - m)) / (u + w)))
```

### `GB4LargePower.large_power_full_contact`

A fixed mode realizes the full exponential trace at every sample observation simultaneously. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4LargePower.lean#L374)

```lean
theorem large_power_full_contact {n : ℕ} (y : Fin n → ℝ) (m : ℝ)
    {u w : ℝ} (hu : 0 ≤ u) (hw : 0 ≤ w) (hsum : 0 < u + w) :
    ∃ a p q v : ℕ → ℝ, (∀ j, 0 < a j ∧ 0 < p j ∧ 0 < q j) ∧
      Tendsto a atTop atTop ∧ ∀ i,
      Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) (q j) (y i))) atTop
        (𝓝 (kernel u w (y i - m) / (u + w)))
```

### `GB4LargePower.right_exponential_contact_path`

Every common contact factor from zero to one is realizable at a right-exponential cutoff. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4LargePower.lean#L429)

```lean
theorem right_exponential_contact_path {n : ℕ} (y : Fin n → ℝ) (m : ℝ)
    {w θ : ℝ} (hw : 0 < w) (hθ : θ ∈ Icc (0 : ℝ) 1) :
    ∃ v : ℝ → ℝ, ∀ i,
      Tendsto (fun a ↦ exp (GBTGB2.logDensity (v a) a 1 (w⁻¹ / a) (y i))) atTop
        (𝓝 ((if y i = m then θ else kernel 0 w (y i - m)) / w))
```

### `GB4LargePower.left_exponential_contact_path`

Every common contact factor from zero to one is realizable at a left-exponential cutoff. gb2 `all free`, failure. [Lean source](../../lean/UnivariateML/Family/GB4LargePower.lean#L472)

```lean
theorem left_exponential_contact_path {n : ℕ} (y : Fin n → ℝ) (m : ℝ)
    {u θ : ℝ} (hu : 0 < u) (hθ : θ ∈ Icc (0 : ℝ) 1) :
    ∃ v : ℝ → ℝ, ∀ i,
      Tendsto (fun a ↦ exp (GBTGB2.logDensity (v a) a (u⁻¹ / a) 1 (y i))) atTop
        (𝓝 ((if y i = m then θ else kernel u 0 (y i - m)) / u))
```

## Generic theorem statements

### `GB4Curvature.quadratic_bounds`

Two-sided second-derivative bounds yield quadratic bounds after centering the value and slope at zero. This supports the bounded-power failure branch. [Lean source](../../lean/UnivariateML/Generic/GB4Curvature.lean#L51)

```lean
theorem quadratic_bounds {f g h : ℝ → ℝ} {R L U d : ℝ}
    (hf : ∀ x, HasDerivAt f (g x) x) (hg : ∀ x, HasDerivAt g (h x) x)
    (hf₀ : f 0 = 0) (hg₀ : g 0 = 0) (hd : |d| ≤ R)
    (hh : ∀ x, |x| ≤ R → L ≤ h x ∧ h x ≤ U) :
    L * d ^ 2 / 2 ≤ f d ∧ f d ≤ U * d ^ 2 / 2
```

### `GB4PotentialLimit.tendsto_of_slope`

Pointwise convergence of the continuous slopes of centered convex potentials implies convergence of the potentials at moving offsets. This supports the gamma failure branches. [Lean source](../../lean/UnivariateML/Generic/GB4PotentialLimit.lean#L20)

```lean
theorem tendsto_of_slope {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {U S : ι → ℝ → ℝ} {V T : ℝ → ℝ} {d : ι → ℝ} {t : ℝ}
    (hd : Tendsto d l (𝓝 t))
    (hU : ∀ᶠ j in l, ConvexOn ℝ univ (U j) ∧ U j 0 = 0 ∧ Continuous (S j) ∧
      ∀ x, HasDerivAt (U j) (S j x) x)
    (hV : V 0 = 0) (hT : Continuous T) (hder : ∀ x, HasDerivAt V (T x) x)
    (hs : ∀ x, Tendsto (fun j ↦ S j x) l (𝓝 (T x))) :
    Tendsto (fun j ↦ U j (d j)) l (𝓝 (V t))
```
