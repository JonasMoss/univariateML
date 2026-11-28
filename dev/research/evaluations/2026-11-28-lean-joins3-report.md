# Joined Lean statements for atlas audits 1 and 3

TASK-533 covers 37 claim keys from 55 audit regrades with 31 public theorems in
seven modules. All nine keys that had reverted to `unproved` have a checked
joined statement. The [atlas map](../existence-atlas/lean-map.d/lean-joins3.csv)
has one row per public theorem, with coverage left blank for independent grading.

## Scope and source wording

- The hypergeometric written proof calls the positive-held-count, all-zero
  case an “unbounded supremum.” The population is unbounded and the likelihood
  has finite supremum one. The theorem gives the empty uncapped winner set and
  the singleton at any feasible cap. The same ratio test treats the cap as a
  domain endpoint on positive-count data. The held-population result slices by
  draw count, which is equivalent to slicing by marked count under design
  symmetry, and preserves the labels in both exact examples.
- For Huber, an eroded gap of exactly zero width is a one-point interval. The
  singleton test uses a weak inequality, includes equality, and also covers
  the unique clipped-score root when the eroded interval is empty. The
  likelihood omits the additive fixed-tuning normalizer, as in the source Lean
  model.
- The GPD held-shape claims use the fitted domain `ξ ≥ -1`. The exponent
  is the sum of one contribution `-1` per zero and `1/ξ` per positive
  excess, so its positive-shape sign is the count inequality in the atlas.
  The half-Cauchy, Cauchy, and GPD collapse limits are
  stated in log likelihood. Double Pareto uses the normalized log likelihood
  in the source declaration.
- The almost-everywhere claims use Lebesgue measure on occupied-level
  coordinates with positive integer counts fixed. GPD uses the excess
  coordinates at the held threshold. The inverse paralogistic kernel writes
  the log ratio as `log (s / x)` with the same original-scale log Jacobian.

## Verification

All seven standalone checks passed on the workstation with
`/tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <file>`
from `dev/lean/`. The cold project build passed with 8,834 jobs. The final
`lake build`, using the same slot and thread settings with all seven imports
temporarily enabled, passed with **8,848 jobs**. Lake emitted nonfatal style
warnings. The temporary imports were removed and
`git diff --exit-code dev/lean/UnivariateML.lean` returned zero.
`python3 dev/tools/existence_atlas.py --check` returned zero.

Every target has a checked theorem. Independent coverage grading is the
remaining review step.

## Statements and effort

The effort for each target is described below. The Lean blocks copy the
public declaration headers and propositions.

### `J3Huber.joint_criterion`

Atlas claim keys for `huber` with `epsilon` held are criterion.
[J3Huber.lean, line 21](../../lean/UnivariateML/Family/J3Huber.lean#L21)

Positive tuning admits a joint MLE exactly for nonconstant data.

Joined the attainment and constant-sample results by deriving an upper bound from any alleged maximizer.

```lean
theorem joint_criterion (hn : 0 < n) {ε : ℝ} (hε : 0 < ε) (x : Fin n → ℝ) :
    (jointMaximizers ε x).Nonempty ↔ LocationScale.Nonconstant x
```

### `J3Huber.joint_geometry`

Atlas claim keys for `huber` with `epsilon` held are uniqueness.
[J3Huber.lean, line 99](../../lean/UnivariateML/Family/J3Huber.lean#L99)

All winners share a scale, with locations in the eroded median interval when nonempty and a singleton for a narrow gap.

Used fixed-scale interval geometry at the scale shared by all joint winners. Added an explicit empty set for constant data.

```lean
theorem joint_geometry (hn : 0 < n) {ε : ℝ} (hε : 0 < ε) (x : Fin n → ℝ) :
    ((¬ LocationScale.Nonconstant x) → jointMaximizers ε x = ∅) ∧
    (∀ p ∈ jointMaximizers ε x,
      jointMaximizers ε x = locationMaximizers ε x p.2 ×ˢ {p.2} ∧
      ((erodedMedian ε x hn p.2).Nonempty →
        jointMaximizers ε x = erodedMedian ε x hn p.2 ×ˢ {p.2}) ∧
      ((∃! q, q ∈ jointMaximizers ε x) ↔
        Laplace.upperMedian x hn - Laplace.lowerMedian x hn ≤ 2 * (ε * p.2)) ∧
      (∃ a b, a ≤ b ∧ jointMaximizers ε x = Icc a b ×ˢ {p.2} ∧
        (a = b ↔ Laplace.upperMedian x hn - Laplace.lowerMedian x hn ≤ 2 * (ε * p.2))))
```

### `J3Huber.held_location`

Atlas claim keys for `huber` with `epsilon+mu` held are criterion, failure, uniqueness.
[J3Huber.lean, line 38](../../lean/UnivariateML/Family/J3Huber.lean#L38)

The scale winner is unique for a nonzero residual and the objective is unbounded for all-zero residuals.

Joined existence, uniqueness and unboundedness. Derived the scale-zero limit directly from the constant-residual log likelihood.

```lean
theorem held_location (hn : 0 < n) {ε : ℝ} (hε : 0 < ε)
    (x : Fin n → ℝ) (μ : ℝ) :
    ((∃ σ, 0 < σ ∧ IsMaxOn (fun s ↦ logLik ε x (μ, s)) (Ioi 0) σ) ↔
      ∃ i, x i ≠ μ) ∧
    ((∃ i, x i ≠ μ) → ∃! σ, 0 < σ ∧
      IsMaxOn (fun s ↦ logLik ε x (μ, s)) (Ioi 0) σ) ∧
    ((∀ i, x i = μ) → (∀ M : ℝ, ∃ σ > 0, M < logLik ε x (μ, σ)) ∧
      Tendsto (fun σ ↦ logLik ε x (μ, σ)) (𝓝[>] 0) atTop)
```

### `J3Huber.held_scale`

Atlas claim keys for `huber` with `epsilon+sigma` held are uniqueness.
[J3Huber.lean, line 85](../../lean/UnivariateML/Family/J3Huber.lean#L85)

The maximizing locations are the clipped-score roots, with the eroded interval and the singleton test.

Joined the clipped-score roots and eroded-interval results. Constructed a closed interval even when the answer is a singleton.

```lean
theorem held_scale (hn : 0 < n) {ε σ : ℝ} (hε : 0 < ε) (hσ : 0 < σ)
    (x : Fin n → ℝ) :
    locationMaximizers ε x σ = {μ | locationScore ε x σ μ = 0} ∧
    ((erodedMedian ε x hn σ).Nonempty →
      locationMaximizers ε x σ = erodedMedian ε x hn σ) ∧
    ((∃! μ, μ ∈ locationMaximizers ε x σ) ↔
      Laplace.upperMedian x hn - Laplace.lowerMedian x hn ≤ 2 * (ε * σ)) ∧
    (∃ a b, a ≤ b ∧ locationMaximizers ε x σ = Icc a b ∧
      (a = b ↔ Laplace.upperMedian x hn - Laplace.lowerMedian x hn ≤ 2 * (ε * σ)))
```

### `J3Hypergeometric.held_draws`

Atlas claim keys for `hyper` with `N+k` held are criterion, uniqueness.
[J3Hypergeometric.lean, line 108](../../lean/UnivariateML/Family/J3Hypergeometric.lean#L108)

Feasibility is exactly attainment; compatible zero draws give the entire composition interval, and positive draws give the bottom winner and its adjacent ratio-one tie.

Proved the zero-draw slice directly from its support and constant mass. Proved that the adjacent-ratio test is sufficient by chaining adjacent comparisons.

```lean
theorem held_draws {N n : ℕ} (x : Fin h → ℕ) (hh : 0 < h) :
    let D := compositionDomain N n x
    let W := {j ∈ D | IsMaxOn (fun K ↦ likelihood K N n x) D j}
    (W.Nonempty ↔ D.Nonempty) ∧
    (n = 0 → W = if (∀ i, x i = 0) then Iic N else ∅) ∧
    (0 < n → D.Nonempty →
      ∃ k ∈ D, W = {j | j = k ∨
        (j = k + 1 ∧ k + 1 ∈ D ∧ compositionRatio k N n x = 1)}) ∧
    (0 < n → ∀ j ∈ D, j ∈ W ↔
      (j + 1 ∈ D → compositionRatio j N n x ≤ 1) ∧
      (∀ i ∈ D, i + 1 = j → 1 ≤ compositionRatio i N n x))
```

### `J3Hypergeometric.held_marked`

Atlas claim keys for `hyper` with `N+m` held are criterion, uniqueness.
[J3Hypergeometric.lean, line 165](../../lean/UnivariateML/Family/J3Hypergeometric.lean#L165)

The draw-count slice attains exactly when feasible, including the full interval when the marked count is zero.

Transported the whole composition classification, including the zero-count and local-ratio tests, through design symmetry.

```lean
theorem held_marked {N K : ℕ} (x : Fin h → ℕ) (hh : 0 < h) :
    let D := compositionDomain N K x
    let W := {j ∈ D | IsMaxOn (fun n ↦ likelihood K N n x) D j}
    (W.Nonempty ↔ D.Nonempty) ∧
    (K = 0 → W = if (∀ i, x i = 0) then Iic N else ∅) ∧
    (0 < K → D.Nonempty →
      ∃ k ∈ D, W = {j | j = k ∨
        (j = k + 1 ∧ k + 1 ∈ D ∧ compositionRatio k N K x = 1)}) ∧
    (0 < K → ∀ j ∈ D, j ∈ W ↔
      (j + 1 ∈ D → compositionRatio j N K x ≤ 1) ∧
      (∀ i ∈ D, i + 1 = j → 1 ≤ compositionRatio i N K x))
```

### `J3HalfCauchy.joint_failure`

Atlas claim keys for `hcauchy` with all parameters free are failure.
[J3HalfCauchy.lean, line 20](../../lean/UnivariateML/Family/J3HalfCauchy.lean#L20)

Half multiplicity at the minimum gives a strictly unattained finite supremum, and majority multiplicity gives divergence.

Combined the half-mass supremum with majority divergence along the minimum-endpoint path.

```lean
theorem joint_failure (hn : 0 < n) (x : Fin n → ℝ) {m : ℝ}
    (hmin : ∀ i, m ≤ x i) (hm : ∃ j, x j = m) :
    let L := fun p : ℝ × ℝ ↦ logLik x p.1 p.2
    let c := Cauchy.collapseValue x m + (n : ℝ) * log 2
    (2 * Cauchy.multiplicity x m = n →
      Tendsto (logLik x m) (𝓝[>] 0) (𝓝 c) ∧
        (∀ p ∈ domain x, L p < c) ∧ sSup (L '' domain x) = c) ∧
    (n < 2 * Cauchy.multiplicity x m →
      Tendsto (logLik x m) (𝓝[>] 0) atTop ∧ ¬ BddAbove (L '' domain x))
```

### `J3HalfCauchy.joint_unique`

Atlas claim keys for `hcauchy` with all parameters free are uniqueness.
[J3HalfCauchy.lean, line 45](../../lean/UnivariateML/Family/J3HalfCauchy.lean#L45)

On the attained regime the unique pair uses the sample minimum and the held-endpoint scale winner.

Combined the joint uniqueness threshold and the reduction of every winner to the minimum and its scale fit.

```lean
theorem joint_unique (hn : 0 < n) (x : Fin n → ℝ) {m : ℝ}
    (hmin : ∀ i, m ≤ x i) (hm : ∃ j, x j = m) :
    ((∃! p, p ∈ domain x ∧ IsMaxOn (fun q ↦ logLik x q.1 q.2) (domain x) p) ↔
      2 * Cauchy.multiplicity x m < n) ∧
    (∀ p ∈ domain x, IsMaxOn (fun q ↦ logLik x q.1 q.2) (domain x) p ↔
      p.1 = m ∧ IsMaxOn (logLik x m) (Ioi 0) p.2)
```

### `J3HalfCauchy.held_endpoint_failure`

Atlas claim keys for `hcauchy` with `mu` held are failure.
[J3HalfCauchy.lean, line 34](../../lean/UnivariateML/Family/J3HalfCauchy.lean#L34)

The held endpoint has a finite, strictly unattained supremum at half multiplicity and divergence at majority multiplicity.

Joined the two held-endpoint scale-zero results.

```lean
theorem held_endpoint_failure (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ)
    (_hx : ∀ i, μ ≤ x i) :
    let c := Cauchy.collapseValue x μ + (n : ℝ) * log 2
    (2 * Cauchy.multiplicity x μ = n →
      Tendsto (logLik x μ) (𝓝[>] 0) (𝓝 c) ∧
        (∀ σ > 0, logLik x μ σ < c) ∧ sSup (logLik x μ '' Ioi 0) = c) ∧
    (n < 2 * Cauchy.multiplicity x μ → Tendsto (logLik x μ) (𝓝[>] 0) atTop)
```

### `J3Hypergeometric.held_population`

Atlas claim keys for `hyper` with `N` held are uniqueness.
[J3Hypergeometric.lean, line 393](../../lean/UnivariateML/Family/J3Hypergeometric.lean#L393)

Compare the highest slice values after the composition crossing, and retain every tied maximizer, including the two named grids.

Proved that taking winners within each slice preserves all global winners. Checked the two named finite grids by exact rational comparison.

```lean
theorem held_population (N : ℕ) (x : Fin h → ℕ) (hh : 0 < h) :
    let D := {q : ℕ × ℕ | q.2 ≤ N ∧ q.1 ∈ compositionDomain N q.2 x}
    let L := fun q : ℕ × ℕ ↦ likelihood q.1 N q.2 x
    let S := {q ∈ D | IsMaxOn (fun k ↦ likelihood k N q.2 x)
      (compositionDomain N q.2 x) q.1}
    let W := fun (B : ℕ) {m : ℕ} (y : Fin m → ℕ) ↦
      let E := {q : ℕ × ℕ | q.2 ≤ B ∧ q.1 ∈ compositionDomain B q.2 y}
      {p ∈ E | IsMaxOn (fun q : ℕ × ℕ ↦ likelihood q.1 B q.2 y) E p}
    {p ∈ D | IsMaxOn L D p} = {p ∈ S | IsMaxOn L S p} ∧
    (∀ p ∈ D, p ∈ S ↔ p.2 = 0 ∨
      ((p.1 + 1 ∈ compositionDomain N p.2 x → compositionRatio p.1 N p.2 x ≤ 1) ∧
        (∀ i ∈ compositionDomain N p.2 x, i + 1 = p.1 →
          1 ≤ compositionRatio i N p.2 x))) ∧
    W 3 (![0, 1] : Fin 2 → ℕ) = {(1, 1), (1, 2), (2, 1)} ∧
    W 5 (![0, 1, 1, 1, 1] : Fin 5 → ℕ) = {(1, 4), (4, 1)}
```

### `J3Hypergeometric.held_counts`

Atlas claim keys for `hyper` with `k+m` held are criterion, uniqueness.
[J3Hypergeometric.lean, line 237](../../lean/UnivariateML/Family/J3Hypergeometric.lean#L237)

The complete unrestricted population classification, with the cap singleton on the positive-count zero-data branch.

Joined flat, infeasible, positive-count and escape branches. Used single crossing for the capped and uncapped ratio tests and evaluated the named adjacent tie.

```lean
theorem held_counts {K n : ℕ} (x : Fin h → ℕ) (hh : 0 < h) :
    let D := populationDomain K n x
    let L := fun N ↦ likelihood K N n x
    let W := {j ∈ D | IsMaxOn L D j}
    (W.Nonempty ↔ (∀ i, x i ≤ K ∧ x i ≤ n) ∧
      (K = 0 ∨ n = 0 ∨ ∃ i, 0 < x i)) ∧
    ((K = 0 ∨ n = 0) → W = D ∧
      ∀ B, {j ∈ D ∩ Iic B | IsMaxOn L (D ∩ Iic B) j} = D ∩ Iic B) ∧
    (0 < K → 0 < n → (∀ i, x i = 0) →
      W = ∅ ∧ ∀ B ∈ D, {j ∈ D ∩ Iic B | IsMaxOn L (D ∩ Iic B) j} = {B}) ∧
    (0 < K → 0 < n → (∀ i, x i ≤ K ∧ x i ≤ n) → (∃ i, 0 < x i) →
      (∃ k ∈ D, W = {j | j = k ∨ j = k + 1 ∧ populationRatio K k n x = 1}) ∧
      ∀ j, j ∈ W ↔ j ∈ D ∧ populationRatio K j n x ≤ 1 ∧
        (∀ i ∈ D, i + 1 = j → 1 ≤ populationRatio K i n x)) ∧
    (0 < K → 0 < n → ∀ B j, j ∈ D ∩ Iic B →
      (IsMaxOn L (D ∩ Iic B) j ↔
        (j < B → populationRatio K j n x ≤ 1) ∧
        (∀ i ∈ D, i + 1 = j → 1 ≤ populationRatio K i n x))) ∧
    (let y : Fin 1 → ℕ := ![1]
     let E := populationDomain 2 2 y
     {j ∈ E | IsMaxOn (fun N ↦ likelihood 2 N 2 y) E j} = {3, 4})
```

### `J3GPD.held_shape`

Atlas claim keys for `gpd` with `mu+xi` held are criterion, uniqueness.
[J3GPD.lean, line 158](../../lean/UnivariateML/Family/J3GPD.lean#L158)

Compatibility, positive maximum and the exponent test give the exact finite attainment criterion. Whenever attained the winner is unique, with the tight scale at the uniform.

Proved the tight uniform with zero excesses allowed. Combined the nonuniform sibling with the failure limits and verified the strictly decreasing scaled score.

```lean
theorem held_shape (hn : 0 < n) (y : Fin n → ℝ) {ξ : ℝ} (hξ : -1 ≤ ξ) :
    let D := scaleDomain y ξ
    let W := {s ∈ D | IsMaxOn (fun t ↦ logLik y t ξ) D s}
    (W.Nonempty ↔ (∀ i, 0 ≤ y i) ∧ (∃ i, 0 < y i) ∧
      (ξ ≤ 0 ∨ 0 < collapseExponent y ξ)) ∧
    (∀ s t, s ∈ W → t ∈ W → s = t) ∧
    (ξ = -1 → (∀ i, 0 ≤ y i) → ∀ j, (∀ i, y i ≤ y j) → 0 < y j → W = {y j}) ∧
    (-1 < ξ → W.Nonempty → ∀ s ∈ D,
      s ∈ W ↔ (∑ i, (1 + ξ) * y i / (s + ξ * y i)) = n)
```

### `J3GPD.held_shape_failure`

Atlas claim keys for `gpd` with `mu+xi` held are failure.
[J3GPD.lean, line 30](../../lean/UnivariateML/Family/J3GPD.lean#L30)

All-zero excesses and negative exponents diverge at zero scale, while the zero exponent has a finite strictly unattained limit.

Joined all-zero, critical-exponent and negative-exponent collapse. Recovered the critical limit by setting the exponent to zero in the collapse trace.

```lean
theorem held_shape_failure (hn : 0 < n) (y : Fin n → ℝ) (hy : ∀ i, 0 ≤ y i)
    (ξ : ℝ) :
    let f := fun s ↦ logLik y s ξ
    let A := collapseExponent y ξ
    let H := ∑ i, if y i = 0 then (0 : ℝ) else -(1 + 1 / ξ) * log (ξ * y i)
    ((∀ i, y i = 0) → (∀ s > 0, s ∈ scaleDomain y ξ) ∧ Tendsto f (𝓝[>] 0) atTop) ∧
    ((∃ i, 0 < y i) → 0 < ξ → A = 0 →
      Tendsto f (𝓝[>] 0) (𝓝 H) ∧ IsLUB (f '' scaleDomain y ξ) H ∧
        ∀ s ∈ scaleDomain y ξ, f s < H) ∧
    (0 < ξ → A < 0 → Tendsto f (𝓝[>] 0) atTop)
```

### `J3GPD.held_threshold`

Atlas claim keys for `gpd` with `mu` held are uniqueness.
[J3GPD.lean, line 416](../../lean/UnivariateML/Family/J3GPD.lean#L416)

Almost-everywhere uniqueness in the positive fixed-count chart on at least two levels, together with the exact uniform/interior tie.

Proved two-level identification by rational score equality. Applied the weighted envelope to the interior and compared its derivatives to the moving tight-uniform height; added the exact tie.

```lean
theorem held_threshold (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
      let D := {p : ℝ × ℝ | -1 ≤ p.2 ∧ p.1 ∈ scaleDomain x p.2}
      let L := fun p : ℝ × ℝ ↦ ∑ i, (w i : ℝ) * logDensity p.1 p.2 (x i)
      ∀ p q, p ∈ D → q ∈ D → IsMaxOn L D p → IsMaxOn L D q → p = q) ∧
    (∃ k ∈ Ioi (-1 : ℝ), k ≠ 0 ∧ a k ∈ Ioo (0 : ℝ) 1 ∧
      IsMaxOn a (Ioi (-1)) k ∧
      exp (-1 - k) ∈ scaleDomain (tieSample (a k)) k ∧
      (1 : ℝ) ∈ scaleDomain (tieSample (a k)) (-1) ∧
      logLik (tieSample (a k)) (exp (-1 - k)) k = 0 ∧
      logLik (tieSample (a k)) 1 (-1) = 0 ∧
      ∀ ξ ≥ -1, ∀ s ∈ scaleDomain (tieSample (a k)) ξ,
        logLik (tieSample (a k)) s ξ ≤ 0)
```

### `J3Paralogistic.held_scale`

Atlas claim keys for `paralogis` with `scale` held are uniqueness.
[J3Paralogistic.lean, line 155](../../lean/UnivariateML/Family/J3Paralogistic.lean#L155)

Fixed-count almost-everywhere uniqueness on four or more levels, and the named exact two-winner crossing.

Established analytic score incidence in the scalar shape chart. Rescaled the score in the negative log-ratio tail to identify the shape and joined the exact crossing.

```lean
theorem held_scale {s : ℝ} (hs : 0 < s) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → 4 ≤ (Finset.univ.image x).card →
      ∀ a b : ℝ, a ∈ Ioi (0 : ℝ) → b ∈ Ioi (0 : ℝ) →
        IsMaxOn (fun c ↦ ∑ i, (w i : ℝ) * BurrHeld.logDensity c c s (x i)) (Ioi 0) a →
        IsMaxOn (fun c ↦ ∑ i, (w i : ℝ) * BurrHeld.logDensity c c s (x i)) (Ioi 0) b →
        a = b) ∧
    (∃! r, r ∈ Ioo (3 / 1000 : ℝ) (5 / 1000) ∧
      ∃ a ∈ Icc (2 : ℝ) 4, ∃ b ∈ Icc (6500 : ℝ) 10000,
        {k ∈ Ioi 0 | IsMaxOn (fun t ↦ Paralogistic.logLik
          (fun i ↦ exp (Paralogistic.tieLogs r i)) t 1) (Ioi 0) k} = {a, b})
```

### `J3Paralogistic.inverse_held_scale`

Atlas claim keys for `invparalogis` with `scale` held are uniqueness.
[J3Paralogistic.lean, line 175](../../lean/UnivariateML/Family/J3Paralogistic.lean#L175)

Fixed-count almost-everywhere uniqueness on four or more levels, and the reciprocal exact crossing.

Reused the scalar incidence argument with the reversed log ratio and joined the exact reciprocal crossing.

```lean
theorem inverse_held_scale {s : ℝ} (hs : 0 < s) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → 4 ≤ (Finset.univ.image x).card →
      ∀ a b : ℝ, a ∈ Ioi (0 : ℝ) → b ∈ Ioi (0 : ℝ) →
        IsMaxOn (fun c ↦ ∑ i, (w i : ℝ) *
          (log c + log c - log (x i) + c * log (s / x i) -
            (c + 1) * BurrHeld.softplus (c * log (s / x i)))) (Ioi 0) a →
        IsMaxOn (fun c ↦ ∑ i, (w i : ℝ) *
          (log c + log c - log (x i) + c * log (s / x i) -
            (c + 1) * BurrHeld.softplus (c * log (s / x i)))) (Ioi 0) b → a = b) ∧
    (∃! r, r ∈ Ioo (3 / 1000 : ℝ) (5 / 1000) ∧
      ∃ a ∈ Icc (2 : ℝ) 4, ∃ b ∈ Icc (6500 : ℝ) 10000,
        {k ∈ Ioi 0 | IsMaxOn (fun t ↦ InvParalogistic.logLik
          (fun i ↦ exp (-(Paralogistic.tieLogs r i))) t 1) (Ioi 0) k} = {a, b})
```

### `J3Criteria.gumbel`

Atlas claim keys for `gumbel` with all parameters free are criterion.
[J3Criteria.lean, line 45](../../lean/UnivariateML/Family/J3Criteria.lean#L45)

The joint fit attains exactly off constant data.

Converted a sample without a distinct pair to a constant sample and applied the location-scale unboundedness theorem.

```lean
theorem gumbel (hn : 0 < n) (x : Fin n → ℝ) :
    (∃ p ∈ LocationScale.domain, IsMaxOn (LocationScale.logLik LocScaleInstances.gumbelLoss x) LocationScale.domain p) ↔
      ∃ i j, x i ≠ x j
```

### `J3Criteria.inverse_gamma`

Atlas claim keys for `invgamma` with all parameters free are criterion.
[J3Criteria.lean, line 76](../../lean/UnivariateML/Family/J3Criteria.lean#L76)

The joint fit attains exactly off constant data.

Used the positive inverse-gamma rate path at a constant observation to contradict any finite upper bound.

```lean
theorem inverse_gamma (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) :
    (∃ p ∈ Gamma.domain, IsMaxOn (fun q ↦ Transfer.InvGamma.logLik x q.1 q.2) Gamma.domain p) ↔
      ∃ i j, x i ≠ x j
```

### `J3Criteria.inverse_transformed_gamma_shape`

Atlas claim keys for `invtrgamma` with `shape1` held are criterion.
[J3Criteria.lean, line 129](../../lean/UnivariateML/Family/J3Criteria.lean#L129)

With positive shape held, only constants fail.

Verified feasibility of the power path with the scale at the common observation.

```lean
theorem inverse_transformed_gamma_shape (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) {k : ℝ} (hk : 0 < k) :
    (∃ p ∈ Gamma.domain,
      IsMaxOn (fun q ↦ InverseTransformedGamma.logLik x k q.1 q.2) Gamma.domain p) ↔
      ∃ i j, x i ≠ x j
```

### `J3Criteria.inverse_transformed_gamma_power`

Atlas claim keys for `invtrgamma` with `shape2` held are criterion.
[J3Criteria.lean, line 145](../../lean/UnivariateML/Family/J3Criteria.lean#L145)

With positive power held, only constants fail.

Verified feasibility of the diverging shape path with the reciprocal profiled scale.

```lean
theorem inverse_transformed_gamma_power (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) {p : ℝ} (hp : 0 < p) :
    (∃ a ∈ Gamma.domain,
      IsMaxOn (fun q ↦ InverseTransformedGamma.logLik x q.1 p q.2) Gamma.domain a) ↔
      ∃ i j, x i ≠ x j
```

### `J3Criteria.inverse_weibull`

Atlas claim keys for `invweibull` with all parameters free are criterion.
[J3Criteria.lean, line 89](../../lean/UnivariateML/Family/J3Criteria.lean#L89)

The joint fit attains exactly off constant data.

Used the positive shape path at the common scale to rule out any joint maximum on constants.

```lean
theorem inverse_weibull (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) :
    (∃ p ∈ Weibull.domain, IsMaxOn (fun q ↦ Weibull.Inverse.logLik x q.1 q.2) Weibull.domain p) ↔
      ∃ i j, x i ≠ x j
```

### `J3Criteria.inverse_weibull_held_scale`

Atlas claim keys for `invweibull` with `scale` held are criterion.
[J3Criteria.lean, line 119](../../lean/UnivariateML/Family/J3Criteria.lean#L119)

A shape fit attains exactly off data equal to held scale.

Combined the held-scale fit with the diverging shape path at exact equality of all observations and the held scale.

```lean
theorem inverse_weibull_held_scale (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) {α : ℝ} (ha : 0 < α) :
    (∃ β ∈ Ioi (0 : ℝ), IsMaxOn (fun b ↦ Weibull.Inverse.logLik x b α) (Ioi 0) β) ↔
      ∃ i, x i ≠ α
```

### `J3Criteria.kumaraswamy`

Atlas claim keys for `kumar` with all parameters free are criterion.
[J3Criteria.lean, line 65](../../lean/UnivariateML/Family/J3Criteria.lean#L65)

The joint fit attains exactly off constant data.

Joined the unique joint fit on distinct data to the unbounded constant profile on the open unit interval.

```lean
theorem kumaraswamy (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, x i ∈ Ioo 0 1) :
    (∃ p ∈ Kumaraswamy.domain, IsMaxOn (fun q ↦ Kumaraswamy.logLik x q.1 q.2) Kumaraswamy.domain p) ↔
      ∃ i j, x i ≠ x j
```

### `J3Criteria.loglogistic`

Atlas claim keys for `llogis` with all parameters free are criterion.
[J3Criteria.lean, line 54](../../lean/UnivariateML/Family/J3Criteria.lean#L54)

The joint fit attains exactly off constant data.

Joined the distinct-data fit to the unbounded constant profile.

```lean
theorem loglogistic (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) :
    (∃ p ∈ LogLogistic.domain, IsMaxOn (LogLogistic.logLik x) LogLogistic.domain p) ↔
      ∃ i j, x i ≠ x j
```

### `J3Criteria.loglogistic_held_scale`

Atlas claim keys for `llogis` with `scale` held are criterion.
[J3Criteria.lean, line 108](../../lean/UnivariateML/Family/J3Criteria.lean#L108)

A shape fit attains exactly off data equal to held scale.

Combined the held-scale fit and the unbounded objective when all observations equal the held scale.

```lean
theorem loglogistic_held_scale (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) {α : ℝ} (ha : 0 < α) :
    (∃ β ∈ Ioi (0 : ℝ), IsMaxOn (fun b ↦ LogLogistic.logLik x (b, α)) (Ioi 0) β) ↔
      ∃ i, x i ≠ α
```

### `J3Criteria.pareto_iii`

Atlas claim keys for `pareto3` with `min` held are criterion.
[J3Criteria.lean, line 102](../../lean/UnivariateML/Family/J3Criteria.lean#L102)

The joint fit attains exactly off constant positive excesses.

Combined unique positive-excess attainment with the unbounded constant-excess branch.

```lean
theorem pareto_iii (hn : 0 < n) (x : Fin n → ℝ) {μ : ℝ} (hx : ∀ i, μ < x i) :
    (∃ p ∈ LogLogistic.domain,
      IsMaxOn (ParetoIII.logLik x μ) LogLogistic.domain p) ↔ ∃ i j, x i ≠ x j
```

### `J3Endpoints.cauchy_failure`

Atlas claim keys for `cauchy` with `location` held are failure.
[J3Endpoints.lean, line 22](../../lean/UnivariateML/Family/J3Endpoints.lean#L22)

Half mass has a finite, strictly unattained scale-zero supremum, and majority mass diverges at scale zero.

Used strict antitonicity and the half-mass limit to establish the finite least upper bound and its strict gap at every scale. Joined majority divergence.

```lean
theorem cauchy_failure (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    let L := Cauchy.logLik x μ
    let k := Cauchy.multiplicity x μ
    let c := Cauchy.collapseValue x μ
    (2 * k = n → Tendsto L (𝓝[>] 0) (𝓝 c) ∧
      IsLUB (L '' Ioi 0) c ∧ (∀ s > 0, L s < c)) ∧
    (n < 2 * k → Tendsto L (𝓝[>] 0) atTop)
```

### `J3Endpoints.double_pareto_failure`

Atlas claim keys for `dblpareto` with `right_rate+scale` held are failure.
[J3Endpoints.lean, line 49](../../lean/UnivariateML/Family/J3Endpoints.lean#L49)

A zero left deviation gives the finite, strictly unattained Pareto height as the left rate diverges.

Exposed the existing zero-deviation limit, least upper bound and strict gap in the audited regime.

```lean
theorem double_pareto_failure {R b : ℝ} (hb : 0 < b) :
    let f := fun a ↦ DoublePareto.objective 0 R a b
    Tendsto f atTop (𝓝 (log b - b * R)) ∧
      IsLUB (f '' Ioi 0) (log b - b * R) ∧ ∀ a > 0, f a < log b - b * R
```

### `J3Endpoints.power_held_shape`

Atlas claim keys for `power` with `beta` held are uniqueness.
[J3Endpoints.lean, line 58](../../lean/UnivariateML/Family/J3Endpoints.lean#L58)

The exact maximizing set is the singleton given by the sample maximum and the held positive shape.

Applied the explicit endpoint fit and discharged its support and positivity conditions at the sample maximum.

```lean
theorem power_held_shape (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i)
    {β : ℝ} (hβ : 0 < β) :
    {p ∈ Endpoint.ParetoPower.domain none (some β) |
      IsMaxOn (Endpoint.ParetoPower.likelihood .power x)
        (Endpoint.ParetoPower.domain none (some β)) p} = {(Endpoint.sampleMax hn x, β)}
```

### `J3Endpoints.laplace_joint`

Atlas claim keys for `laplace` with all parameters free are uniqueness.
[J3Endpoints.lean, line 106](../../lean/UnivariateML/Family/J3Endpoints.lean#L106)

All medians pair with one positive scale, and the maximizing set is a singleton precisely for a degenerate median interval.

Joined the median product, common positive scale and singleton equivalence, and ruled out every winner on constants.

```lean
theorem laplace_joint (hn : 0 < n) (x : Fin n → ℝ) :
    let d := Laplace.meanAbsDev x (Laplace.lowerMedian x hn)
    ((∃ i j, x i ≠ x j) →
      0 < d ∧ Laplace.jointMaximizers x = Laplace.medianSet x hn ×ˢ {d} ∧
      ((∃! p, p ∈ Laplace.jointMaximizers x) ↔
        Laplace.lowerMedian x hn = Laplace.upperMedian x hn)) ∧
    ((¬ ∃ i j, x i ≠ x j) → Laplace.jointMaximizers x = ∅)
```

### `J3Endpoints.laplace_held_location`

Atlas claim keys for `laplace` with `mu` held are criterion.
[J3Endpoints.lean, line 81](../../lean/UnivariateML/Family/J3Endpoints.lean#L81)

A held location admits a scale winner exactly when at least one residual is nonzero.

Converted the zero mean absolute deviation to the all-zero residual condition and used the two scale branches.

```lean
theorem laplace_held_location (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    (∃ b ∈ Ioi (0 : ℝ), IsMaxOn (Laplace.logLik x μ) (Ioi 0) b) ↔
      ∃ i, x i ≠ μ
```
