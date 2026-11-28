# TASK-525 · Two-piece normal and GED in Lean

The third pass adds eleven public family theorems across five modules and
maps checked statements to the eleven requested atlas rows. The normal uniqueness results give
the entire maximizing set, including all finite ties. The free-location
GED result proves the sharp contact penalty with arbitrary positive extreme
multiplicities. Coverage cells are blank for independent review.
[Atlas fragment](../existence-atlas/lean-map.d/lean-tp3.csv)

## Target ledger and effort

Effort is a relative rating for the proof and checking work. A rating
of 1 means a direct specialization, 2 means a short new argument or
transport, 3 means several new lemmas, and 4 means a new compactification
and limit proof. Joined statements share work across rows.

| Family | Held | Target | Theorem | Effort | Work |
|---|---|---|---|---|---|
| snorm | mean | Criterion | `TP3NormalMean.criterion_maximizers` | 2 | Specialize the positive-width compactification and pass from finite face comparisons to stationary witnesses. |
| snorm | mean | Failure | `TP3NormalMean.failure` | 3 | Join symmetric collapse, strict comparison with a terminating half on constant-away data, and exhaustive face failure on nonzero residuals. |
| snorm | mean | Uniqueness | `TP3NormalMean.criterion_maximizers` | 3 | Prove differentiability through observation joins and show both inclusions in the maximizing set. |
| snorm | mean+sd | Uniqueness | `TP3NormalMoments.maximizers` | 2 | Upgrade the existing attainment criterion to a set equality using its supported and contact-penalized face values. |
| snorm | sd | Criterion | `TP3NormalSd.criterion_maximizers` | 2 | Transfer the compact sample-range solve at power two, then check the constant branch and stationary comparison. |
| snorm | sd | Failure | `TP3NormalSd.failure` | 1 | Transfer the joined fixed-shape failure, including both attaining limit paths and their equal heights on constants. |
| snorm | sd | Uniqueness | `TP3NormalSd.criterion_maximizers` | 3 | Check the variance factor and differentiate the joint likelihood through joins, then retain every winning stationary point. |
| ged | mean+sd | Criterion | `TP3GEDMoments.criterion` | 1 | Specialize the fixed-skew reciprocal-shape criterion at zero signed skew. |
| ged | mean+sd | Failure | `TP3GEDMoments.failure` | 1 | Specialize the same chart's sharp uniform trace and finite-limit localization of maximizing sequences. |
| ged | sd | Criterion | `TP3GEDSd.criterion` | 4 | Build the joint reciprocal-shape and location argument. Prove range clamping, a strict interior-support witness, a uniform exterior bound, and a sharp optimized contact trace. |
| ged | sd | Failure | `TP3GEDSd.failure`, `rational_halfRange_noContact` | 2 | Prove the contact height is the least upper bound on failure. Transfer the irrationality proof to exact half-ranges of rational extrema. |

## Proof details and scope

For the normal transfers, setting the GED power to two changes each GED
side width into a Gaussian side scale by division by `sqrt 2`. The
normalizer uses `Gamma (1/2) = sqrt π`. Signed skew is the right-minus-left
width divided by total width. The held-mean chart uses inverse total GED
width and signed skew, and the held-sd chart uses mode and signed skew.
Both are joint charts. The zero of the Fréchet derivative imposes the
nuisance-coordinate and skew scores simultaneously. In held mean plus sd
there is only the original skew derivative. The two joint charts are
differentiable even when an observation meets the mode because the square
of the one-sided positive part has derivative zero at zero.
[Normal source proof](2026-11-25-sn-math-report.md#fernándezsteel-two-piece-normal) · [Previous pass](2026-11-27-lean-twopiece2-report.md)

In the mean-only comparison, the universal inequality over positive half
widths expresses the comparison with the supremum of the two feasible
faces. Incompatible half orientations contribute zero likelihood in the
product chart. Constants away from the hold identify the terminating
orientation explicitly. The inequality is strict at every finite point,
including points on the matching observation join. In the sd-only
comparison, both faces can place their mode at a sample extreme, and
their paths keep sd fixed. The all-constant case includes one observation.
The held-moment comparison uses the previous log-likelihood trace, with a
penalty per exact contact and no competing value for incompatible support.
[Fixed-shape SGED results](2026-11-28-lean-sged3-report.md) · [Student transfer and review](2026-11-28-atlas-coverage15-report.md)

For GED, the domain is the fitted shape restriction in reciprocal form,
`0 < t ≤ 1`. With mean held, the neutral-skew SGED chart uses the exact
contact factor for every observation on either edge. With mean free,
location can be clamped to the sample range at every finite shape.
Strictly inside the limiting width, the quadratic log-peak surplus beats
the exponentially small loss at the midrange. Strictly outside, one of
the observed extremes forces a loss that diverges uniformly in the
clamped location. A finite witness and compact maximization settle both
branches. This also covers constants, for which the half-range is zero.

At contact, write `k` and `l` for the counts at the lower and upper extreme.
The two normalized distances sum to two in the clamped interval. A
weighted convexity inequality proves their minimum power loss has
distances `u(t)`, `v(t)` with ratio determined by
`exp ((log k - log l) * t / (1 - t))`. Their large-shape powers tend to
`sqrt (l/k)` and `sqrt (k/l)` respectively. The interior observations
have strictly subunit limiting radii on the optimizing path, so their
powers vanish. Thus the exact log approach height is
`-n log (2r) - 2 exp(-γ) sqrt(k*l)`, where `r = sqrt 3 * σ`.
The proof supplies both a uniform upper envelope at small reciprocal
shape and a path reaching the same height. A finite witness strictly
above the trace gives a compact maximum. A finite witness at equality
already attains if there is no higher finite point.
[GED source proof](2026-11-25-ged-math-report.md#held-standard-deviation) · [Previous GED pass](2026-11-26-lean-ged-report.md)

**Exact data and the word “uniform.”** The sharp uniform approach
height at contact includes a positive endpoint penalty. The written GED
proof distinguishes this approach height from evaluating the closed
uniform density at the observed endpoints. The floating-point clause
excludes exact contact for finite binary64 data and a positive finite
binary64 hold, because the exact half-range and held sd are rational.
The sign of the comparison concerns the exact real widths. The
real-number criterion and failure theorem apply to all real inputs.

**Algebraic decomposition remains open.** The normal maximizing-set
equalities keep every point in a winning stationary interval and include
observation joins by differentiability. A certified enumeration of the
cells and their components remains open. In the
joint charts, formalizing that further result would require eliminating
inverse width or mode using its conditional score, then transferring the
resulting polynomial or algebraic constraints to the rational skew
coordinate. For both moments held, the missing step is to split by the
algebraic join conditions and show that on each cell the derivative is
either identically zero or has finitely many zeros. No semialgebraic
decomposition theorem was available in the checked Mathlib tree. The
theorems compare exact heights without a root-count hypothesis.

The GED results establish the exact comparison against all finite
candidates at contact. The source's stronger count-imbalance asymptotic
classification and the explicit finite cutoff for its strict losing
tail are outside these comparison statements. A strict witness above the
sharp approach value provides the cutoff used here.

## Verification

All seven TP3 modules passed direct Lean checks on the workstation with
the prescribed one-slot command. The workstation `lake build` passed
with **8,822 jobs**, with the temporary root imports in place. The imports
were removed and `git diff --exit-code -- dev/lean/UnivariateML.lean`
passed. The existence-atlas check passed. No commits or board changes
were made. The integrated build reported Lean style-linter warnings.


## Public theorem statements

### `TP3NormalMean.criterion_maximizers`

**snorm · mean · criterion and uniqueness.** A nonzero residual is required. A stationary finite point must reach both half envelopes. The second clause checks smoothness, and the equality of sets keeps every stationary point tying for the highest eligible height. [Lean source](../../lean/UnivariateML/Family/TP3NormalMean.lean#L44)

```lean
theorem criterion_maximizers {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    let F := SG3MeanShape.height x μ 2
    let D := Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
    let face := fun v ↦ ∀ u > 0, F (u, 1) ≤ v ∧ F (u, -1) ≤ v
    ((∃ y ∈ D, IsMaxOn F D y) ↔
      (∃ i, x i ≠ μ) ∧ ∃ y ∈ D, fderiv ℝ F y = 0 ∧ face (F y)) ∧
    (∀ y ∈ D, DifferentiableAt ℝ F y) ∧
    {y | y ∈ D ∧ IsMaxOn F D y} =
      {y | y ∈ D ∧ (∃ i, x i ≠ μ) ∧ fderiv ℝ F y = 0 ∧ face (F y) ∧
        ∀ a ∈ D, fderiv ℝ F a = 0 → F a ≤ F y}
```

### `TP3NormalMean.failure`

**snorm · mean · failure.** At a constant distinct from the hold, the half face with mode at the datum beats every finite fit. Zero residuals diverge. Otherwise nonattainment is equivalent to strict face dominance over each finite fit, with an actual winning width on failure. [Lean source](../../lean/UnivariateML/Family/TP3NormalMean.lean#L213)

```lean
theorem failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    let F := SG3MeanShape.height x μ 2
    let D := Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
    (∀ c : ℝ, c ≠ μ → (∀ i, x i = c) →
      let u₀ := TwoPieceSGED.halfMoment 2 / |c - μ|
      let z₀ : ℝ := if μ < c then -1 else 1
      ∀ y ∈ D, F y < F (u₀, z₀)) ∧
    ((∀ i, x i = μ) → Tendsto (fun u ↦ F (u, 0)) atTop atTop) ∧
    ((∃ i, x i ≠ μ) →
      ((¬ ∃ y ∈ D, IsMaxOn F D y) ↔
        ∀ y ∈ D, ∃ u > 0, F y < F (u, 1) ∨ F y < F (u, -1)) ∧
      ((¬ ∃ y ∈ D, IsMaxOn F D y) →
        ∃ u > 0, F (u, 1) = sSup (F '' D) ∨ F (u, -1) = sSup (F '' D)))
```

### `TP3NormalSd.criterion_maximizers`

**snorm · sd · criterion and uniqueness.** At the fixed sd, compare with the two optimized half heights. The statement handles constants explicitly and characterizes every maximizing stationary point, including joins. [Lean source](../../lean/UnivariateML/Family/TP3NormalSd.lean#L66)

```lean
theorem criterion_maximizers {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ}
    (hσ : 0 < σ) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let D : Set (ℝ × ℝ) := univ ×ˢ Ioo (-1 : ℝ) 1
      let F := SG3FixedMoments.freeMeanHeight x 2 σ
      let B := max (F (x l, 1)) (F (x h, -1))
      ((∃ y ∈ D, IsMaxOn F D y) ↔
        ∃ y ∈ D, fderiv ℝ F y = 0 ∧ B ≤ F y) ∧
      ((∀ i, x i = x l) → ¬ ∃ y ∈ D, IsMaxOn F D y) ∧
      (∀ y ∈ D, DifferentiableAt ℝ F y) ∧
      {y | y ∈ D ∧ IsMaxOn F D y} =
        {y | y ∈ D ∧ fderiv ℝ F y = 0 ∧ B ≤ F y ∧
          ∀ a ∈ D, fderiv ℝ F a = 0 → F a ≤ F y}
```

### `TP3NormalSd.failure`

**snorm · sd · failure.** The two optimized faces are reached as limits. They tie strictly above finite fits for constants. Whenever no finite estimate exists, their larger height is the supremum. [Lean source](../../lean/UnivariateML/Family/TP3NormalSd.lean#L110)

```lean
theorem failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let D : Set (ℝ × ℝ) := univ ×ˢ Ioo (-1 : ℝ) 1
      let F := SG3FixedMoments.freeMeanHeight x 2 σ
      let L := F (x h, -1)
      let R := F (x l, 1)
      (Tendsto (fun z ↦ F (x h, z)) (𝓝[>] (-1 : ℝ)) (𝓝 L) ∧
        Tendsto (fun z ↦ F (x l, z)) (𝓝[<] (1 : ℝ)) (𝓝 R)) ∧
      ((∀ i, x i = x l) → L = R ∧ ¬ ∃ y ∈ D, IsMaxOn F D y) ∧
      ((¬ ∃ y ∈ D, IsMaxOn F D y) → sSup (F '' D) = max L R)
```

### `TP3NormalMoments.maximizers`

**snorm · mean+sd · uniqueness.** The full finite maximizing set comprises the stationary points that reach each compatible half-normal trace and every finite stationary height. [Lean source](../../lean/UnivariateML/Family/TP3NormalMoments.lean#L15)

```lean
theorem maximizers (x : Fin n → ℝ) (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) :
    let f := heldMeanSd x μ σ
    let y := fun (left : Bool) ↦ if left then fun i ↦ -x i else x
    let H := 1 - halfMean^2
    let b := σ / sqrt H
    let z := fun (left : Bool) ↦ (if left then -μ else μ) - halfMean*b
    let C := fun (left : Bool) ↦ halfLogLik (y left) (z left) b -
      ((Finset.univ.filter fun i ↦ y left i = z left).card : ℝ) * (halfMean^2/(8*H^2))
    {w | w ∈ Ioo (0 : ℝ) 1 ∧ IsMaxOn f (Ioo 0 1) w} =
      {w | w ∈ Ioo (0 : ℝ) 1 ∧ deriv f w = 0 ∧
        (∀ left : Bool, (∀ i, z left ≤ y left i) → C left ≤ f w) ∧
        ∀ v ∈ Ioo (0 : ℝ) 1, deriv f v = 0 → f v ≤ f w}
```

### `TP3GEDMoments.criterion`

**ged · mean+sd · criterion.** Strict containment and strict exterior cases both attain. At exact contact, the finite shape must reach the trace penalized for all observations at either endpoint. [Lean source](../../lean/UnivariateML/Family/TP3GEDMoments.lean#L16)

```lean
theorem criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ)
    {σ : ℝ} (hσ : 0 < σ) :
    let F := SG3Uniform.heldMomentsHeight x μ σ 0
    let E := Ioc (0 : ℝ) 1
    let r := sqrt 3 * σ
    (∃ t ∈ E, IsMaxOn F E t) ↔
      (∀ i, |x i-μ| < r) ∨ (∃ i, r < |x i-μ|) ∨
        ((∀ i, |x i-μ| ≤ r) ∧ (∃ i, |x i-μ| = r) ∧
          ∃ t ∈ E, SG3Uniform.uniformHeight x μ σ ≤ F t)
```

### `TP3GEDMoments.failure`

**ged · mean+sd · failure.** Nonattainment forces exact contact with the held mean's interval. The trace is the supremum, and a convergent maximizing reciprocal-shape sequence must tend to zero. [Lean source](../../lean/UnivariateML/Family/TP3GEDMoments.lean#L29)

```lean
theorem failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ)
    {σ : ℝ} (hσ : 0 < σ) :
    let F := SG3Uniform.heldMomentsHeight x μ σ 0
    let E := Ioc (0 : ℝ) 1
    let r := sqrt 3 * σ
    let H := SG3Uniform.uniformHeight x μ σ
    (¬ ∃ t ∈ E, IsMaxOn F E t) →
      (∀ i, |x i-μ| ≤ r) ∧ (∃ i, |x i-μ| = r) ∧ sSup (F '' E) = H ∧
        ∀ (t : ℕ → ℝ) (b : ℝ), (∀ᶠ i in atTop, t i ∈ E) →
          Tendsto t atTop (𝓝 b) → Tendsto (F ∘ t) atTop (𝓝 H) → b = 0
```

### `TP3GEDSd.rational_halfRange_noContact`

**ged · sd · failure, arithmetic clause.** A half-range formed from rational extrema is rational, so it cannot equal a nonzero rational sd times the irrational factor `sqrt 3`. [Lean source](../../lean/UnivariateML/Family/TP3GEDSd.lean#L20)

```lean
theorem rational_halfRange_noContact (lo hi σ : ℚ) (hσ : σ ≠ 0) :
    ((hi : ℝ) - (lo : ℝ)) / 2 ≠ sqrt 3 * (σ : ℝ)
```

### `TP3GEDSd.height_eq_exp_logLik`

**ged · sd · supporting chart identity.** The explicit likelihood used by the two comparison theorems is the exponential of the standard GED log likelihood at positive reciprocal shape. [Lean source](../../lean/UnivariateML/Family/TP3GEDSd.lean#L58)

```lean
theorem height_eq_exp_logLik {n : ℕ} (x : Fin n → ℝ) {σ t : ℝ} (c : ℝ)
    (hσ : 0 < σ) (ht : 0 < t) :
    height x σ (t,c) = exp (Ged.logLik (1 / t) x (c,σ))
```

### `TP3GEDSd.criterion`

**ged · sd · criterion.** Choose actual sample extrema. There is a finite fit off exact contact, or at contact if a finite candidate matches or beats the optimized endpoint trace. [Lean source](../../lean/UnivariateML/Family/TP3GEDSd.lean#L615)

```lean
theorem criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ) :
    ∃ a b : ℝ, (∀ i, x i ∈ Icc a b) ∧ (∃ i, x i = a) ∧ (∃ i, x i = b) ∧
      let D : Set (ℝ × ℝ) := Ioc (0 : ℝ) 1 ×ˢ univ
      let F := height x σ
      let d := (b - a) / 2
      let r := sqrt 3 * σ
      (∃ y ∈ D, IsMaxOn F D y) ↔
        d ≠ r ∨ (d = r ∧ ∃ y ∈ D, contactHeight x σ a b ≤ F y)
```

### `TP3GEDSd.failure`

**ged · sd · failure.** If no finite fit attains, exact real half-range contact holds and the optimized trace is the least upper bound. [Lean source](../../lean/UnivariateML/Family/TP3GEDSd.lean#L628)

```lean
theorem failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ) :
    let D : Set (ℝ × ℝ) := Ioc (0 : ℝ) 1 ×ˢ univ
    let F := height x σ
    (¬ ∃ y ∈ D, IsMaxOn F D y) →
      ∃ a b : ℝ, (∀ i, x i ∈ Icc a b) ∧ (∃ i, x i = a) ∧ (∃ i, x i = b) ∧
        (b - a) / 2 = sqrt 3 * σ ∧ IsLUB (F '' D) (contactHeight x σ a b)
```
