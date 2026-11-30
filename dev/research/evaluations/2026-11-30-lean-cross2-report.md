# TASK-603. Exact crossings and stationary-height comparisons

All seven atlas uniqueness targets have unconditional joined Lean theorems. The two Bhattacharjee samples and the joint Student sample are specified by exact real crossings. The half-Student result includes a finite stationary-shape set and an exact comparison of stationary heights. [Atlas claim statements](2026-11-27-uniq-locscale-math-report.md)

## Scope and effort

The elapsed ranges below record checking and repair on the workstation after the shared baseline. Rows with the same range share their constructions. Drafting also proceeded during the baseline build.

| Family | Held | Joined theorem | Scope | Local checking and repair |
|---|---|---|---|---|
| Bhattacharjee | All free | `CX2BhattThreshold.all_free` | Almost-everywhere uniqueness among attaining samples from seven occupied levels. The exact normal-width sample has a finite normal fit and a positive-width co-winner. | 13:50–13:58, shared |
| Bhattacharjee | Center | `CX2BhattThreshold.held_mu` | The five-level result and the same exact tie with center held at zero. | 13:50–13:58, shared |
| Bhattacharjee | Center and scale | `CX2BhattThreshold.held_mu_sigma` | Arbitrary pinned observations and counts, positive free counts, the all-center branch, the normal threshold, and exactly two positive winners at the exact outlier crossing. | 13:36–13:50, shared |
| Bhattacharjee | Scale | `CX2BhattThreshold.held_sigma` | The five-level result, the centered normal threshold, and exactly two winners at the outlier crossing, each centered at zero. | 13:36–13:50, shared |
| Ordinary Student | All free | `CX2StudentPath.lst_all_free` | Almost-everywhere uniqueness among attaining samples from four occupied levels, nonattainment on at most two levels, and the exact tie at two distinct df above one. | 15:34–16:32, shared |
| Ordinary Student | Center | `CX2StudentPath.lst_mu` | Almost-everywhere uniqueness on heterogeneous nonzero magnitudes, exact escape on the other strata, and the exact finite-df tie with center held at zero. | 15:34–16:32, shared |
| Half-Student | Endpoint | `CX2HalfT.held_mu` | Almost-everywhere uniqueness from two positive levels, exact escape on contact and one-magnitude samples, unique conditional scale, finite stationary shapes, and comparison of stationary heights. | 15:15–15:33 |

## Exact comparison arguments

**Bhattacharjee at fixed scale.** A bound on the log moment-generating function of the symmetric truncated Gaussian follows from a decreasing Stein kernel and integration by parts. It bounds the gain of every positive width, strictly even when the empirical second moment equals the held variance. A second-order calculation supplies an improving positive width above the threshold. Completing the sum of squares gives the free-location version with the sample mean. Both comparisons use the exact likelihood at width zero. [Fixed-scale source](2026-11-25-bhatt-math-report.md)

For the sample with 19,998 zeros and two signed outliers, the small and large competitors are profiled on `[0,1]` and `[150,333]`. Curvature, a Mills-ratio bound, and a tail slope inequality give unique winners in the two competitive regions and exclude widths between them and beyond the large region. The endpoint comparisons at radii 332 and 333 have opposite strict signs. The outlier spatial score makes the difference of the two profiled heights strictly increasing. Thus `dStar` is the unique equality in the source bracket and the maximizing set at that radius contains exactly the two positive widths. Reflection and uniqueness of conditional location give the same two widths at free location. [Two-width source](2026-11-25-bhatt-math-report.md#held-sigma-with-exactly-two-widths-proved)

**Bhattacharjee with scale free.** Lean uses an explicit common collar of dimensionless width `1/(400*1024)`. A fourth-power bound on the log moment-generating function gives strict normal dominance in this collar. The source establishes a common collar through the local normal expansion. The Lean proof also bounds every positive-width competitor at or above the normal height in a fixed compact box of dimensionless widths and standardized precisions. The gain is strictly negative at the sparse anchor and strictly positive for the explicit challenger at the other anchor. The least zero of the compact maximum therefore gives the exact normal tie at `tN`. The compact box keeps every candidate that can participate in an equality with the normal. The sample has one observation at each of −1024 and 1024 and 1,048,575 observations at each of the two signed inner levels. The normal scale is the square root of the exact variance `1 + (1 − 2⁻²⁰) tN²`. [Normal-width source](2026-11-25-bhatt-math-report.md#all-free-normal-and-positive-width-global-maxima-proved)

**Student crossing.** The Lean sample uses the six affine radii and the source counts at both signs. The positive scale-score root is unique and continuous. For each admissible all-free df, reflection and uniqueness of the nuisance fit place it at zero location. The Cauchy endpoint is covered by the strict half-mass inequalities. [Exact path and fitted domains](2026-11-27-tfree-atlas-math-report.md#joint-real-crossing)

The strict comparison at df 30 holds along the path. The two endpoint proofs check 323 and 164 adjacent rational shape cells, respectively. The low-shape proof checks 512 shape cells across the 32 path cells. It proves monotonicity up to df 2, which the df 5.5 witness strictly exceeds. The small-shape upper bound applies up to df 0.05. The large-shape comparison uses the uniform upper bound of the matched normal height plus 0.007. A 32-cell witness check puts df 5.5 above both of these tail bounds. These comparisons reduce the global problem to the two source profile intervals. Their first equality gives a global winner in each region, separated by the strict loss at df 30. [Source interval comparisons](2026-11-27-tfree-atlas-math-report.md#how-the-crossing-comparisons-are-certified)

The endpoint and low-shape partitions use the source's dyadic subdivision endpoints as proposals. Fixed-point bisection proposes the squared-width ranges. Lean checks both endpoint score signs over rationals, uses verified range reduction for logarithms and recurrence bounds for the normalizer, and bounds each cell by its midpoint value and a derivative enclosure. The endpoint and low-shape cells are checked independently with `decide +kernel` and joined over adjacent closed intervals. The individual replays resolved the memory failure of a combined adaptive replay. The crossing conclusions depend on those kernel-checked inequalities.

**Stationary heights and the half-Student normal end.** For positive shape `v` and squared kernel width `u`, the stationary comparison cancels the data log sum by the shape equation. The scalar height is

$$
H(v,u)
= \log\Gamma((v+1)/2)-\log\Gamma(v/2)
-(v+1)\int_0^\infty\frac{e^{-vt}}{1+e^{-t}}\,dt
-\tfrac12\log u.
$$

Its ordering gives the exact likelihood ordering, and the two directions give equality. The ordinary Student comparison applies to shape-stationary points in the fixed squared-width chart and allows different centers.

At small positive widths the gamma-score lower bound dominates the data log sum. At the normal end, Lean extends the reciprocal-shape logistic Laplace score smoothly through zero and proves its exact reflection identity. The data term extends analytically in the reciprocal chart and diverges as the reciprocal coordinate approaches −1 from above. Its reflected difference cannot agree with that of the score on the normal collar. This excludes accumulating stationary points at the normal end, including cases with vanishing low-order coefficients. The remaining stationary set lies in a positive compact interval where the profile is analytic. [Half-Student source](2026-11-25-halft-math-report.md)

The joined a.e. branches reuse the prior weighted results. The new comparisons close the exact crossing and stationary-shape gaps identified in those reviews. [Bhattacharjee a.e. review](2026-11-28-lean-ae9-report.md) · [Student a.e. review](2026-11-28-lean-ae7-report.md) · [Bhattacharjee coverage review](2026-11-28-atlas-coverage17-report.md) · [Student coverage review](2026-11-28-atlas-coverage13-report.md)

## Validation

The workstation baseline built 9,298 jobs. A preliminary import build completed 9,304 jobs and took 4,992 seconds for the root during shared memory pressure. The final runs were sequential and used `run4`. Lean ran with `LEAN_NUM_THREADS=1`.

```sh
# From dev/lean, with the five CX2 modules temporarily imported
/tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build

# From the worktree root
git diff --exit-code dev/lean/UnivariateML.lean
/tmp/umvl-cpu/run4 nice -n 10 python3 dev/tools/existence_atlas.py --check
```

The final Lake build exited zero with **9,308 jobs**. The Student path module built in 500 seconds. Lake emitted style and deprecation warnings. The temporary imports were removed and the root-file diff check exited zero. The atlas check exited zero. The map contains 21 entries and leaves coverage blank for independent review. [Atlas map](../existence-atlas/lean-map.d/lean-cross2.csv)

## Public Lean statements

### `CX2BhattThreshold`

#### `UnivariateML.CX2BhattThreshold.held_mu_sigma_normal_iff`

At fixed center and positive Gaussian scale, width zero maximizes the likelihood exactly at or below the second-moment threshold. It is then the sole maximizing width. Atlas row for `bhatt` with held label `mu+sigma`. [Lean source](../../lean/UnivariateML/Family/CX2BhattThreshold.lean#L523)

```lean
theorem held_mu_sigma_normal_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ)
    {s : ℝ} (hs : 0 < s) :
    (IsMaxOn (fun a ↦ SkewLSBhatt.likelihood x a m s) (Ici 0) 0 ↔
      (∑ i, (x i-m)^2) ≤ n*s^2) ∧
    ((∑ i, (x i-m)^2) ≤ n*s^2 →
      {a ∈ Ici 0 | IsMaxOn (fun a ↦ SkewLSBhatt.likelihood x a m s) (Ici 0) a} = {0})
```

#### `UnivariateML.CX2BhattThreshold.held_sigma_normal_iff`

With location free and Gaussian scale fixed, the normal at the sample mean is the sole global fit exactly at or below the centered threshold. Above it no zero-width fit can maximize. Atlas row for `bhatt` with held label `sigma`. [Lean source](../../lean/UnivariateML/Family/CX2BhattThreshold.lean#L588)

```lean
theorem held_sigma_normal_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {s : ℝ} (hs : 0 < s) :
    let b := (∑ i, x i) / n
    let S := Ici (0 : ℝ) ×ˢ (univ : Set ℝ)
    let L := fun p : ℝ × ℝ ↦ SkewLSBhatt.likelihood x p.1 p.2 s
    ((∃ m, IsMaxOn L S (0,m)) ↔ (∑ i, (x i-b)^2) ≤ n*s^2) ∧
    ((∑ i, (x i-b)^2) ≤ n*s^2 → {p ∈ S | IsMaxOn L S p} = {(0,b)})
```

#### `UnivariateML.CX2BhattThreshold.held_mu_sigma`

The held-center, held-scale atlas row joins the pinned a.e. result, the pointwise normal test, and the exact two-width example. Atlas row for `bhatt` with held label `mu+sigma`. [Lean source](../../lean/UnivariateML/Family/CX2BhattThreshold.lean#L1931)

```lean
theorem held_mu_sigma {n k : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (v : Fin k → ℕ) (y : Fin k → ℝ) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    let W := Fin.append v w
    let z := fun x ↦ AE5Lomax.expanded W (Fin.append y x)
    let N := Fintype.card (Σ i, Fin (W i))
    let S := Ici (0:ℝ)
    let L := fun x a ↦ SkewLSBhatt.likelihood (z x) a m s
    (∀ x, ∃ a ∈ S, IsMaxOn (L x) S a) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∃ i, x i ≠ m) → ∃! a, a ∈ S ∧ IsMaxOn (L x) S a) ∧
    (∀ x, (∀ j, z x j = m) → {a ∈ S | IsMaxOn (L x) S a} = {0}) ∧
    (∀ x, (IsMaxOn (L x) S 0 ↔ (∑ i, (z x i-m)^2) ≤ N*s^2) ∧
      ((∑ i, (z x i-m)^2) ≤ N*s^2 → {a ∈ S | IsMaxOn (L x) S a} = {0})) ∧
    (dStar ∈ Ioo 332 333 ∧
    ∃ a ∈ Ioo (0:ℝ) 1, ∃ b ∈ Ioc (150:ℝ) 333,
      {t ∈ Ici (0:ℝ) | IsMaxOn (fun r ↦ SkewLSBhatt.likelihood
        (twoWidthSample dStar) r 0 1) (Ici 0) t} = {a,b})
```

#### `UnivariateML.CX2BhattThreshold.held_sigma`

The held-scale atlas row joins a.e. uniqueness, the exact centered normal test, and the two positive-width co-winners at the source sample. Atlas row for `bhatt` with held label `sigma`. [Lean source](../../lean/UnivariateML/Family/CX2BhattThreshold.lean#L1956)

```lean
theorem held_sigma {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {s : ℝ} (hs : 0 < s) :
    let S := Ici (0:ℝ) ×ˢ (univ ×ˢ ({s} : Set ℝ))
    let L := fun (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) ↦
      SkewLSBhatt.likelihood (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
    (∀ x, ∃ p ∈ S, IsMaxOn (L x) S p) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, ∃! p, p ∈ S ∧ IsMaxOn (L x) S p) ∧
    (∀ {N : ℕ} (hN : 0 < N) (x : Fin N → ℝ),
      let b := (∑ i, x i)/N
      let T := Ici (0:ℝ) ×ˢ (univ : Set ℝ)
      let J := fun p : ℝ × ℝ ↦ SkewLSBhatt.likelihood x p.1 p.2 s
      ((∃ m, IsMaxOn J T (0,m)) ↔ (∑ i, (x i-b)^2) ≤ N*s^2) ∧
      ((∑ i, (x i-b)^2) ≤ N*s^2 → {p ∈ T | IsMaxOn J T p} = {(0,b)})) ∧
    (dStar ∈ Ioo 332 333 ∧
      ∃ a ∈ Ioo (0:ℝ) 1, ∃ b ∈ Ioc (150:ℝ) 333,
        let T := Ici (0:ℝ) ×ˢ (univ : Set ℝ)
        let J := fun p : ℝ × ℝ ↦ SkewLSBhatt.likelihood (twoWidthSample dStar) p.1 p.2 1
        {p ∈ T | IsMaxOn J T p} = {(a,0),(b,0)})
```

#### `UnivariateML.CX2BhattThreshold.all_free`

Generic uniqueness for seven occupied levels and the exact all-free normal and positive-width co-winners. Atlas row for `bhatt` with held label `all free`. [Lean source](../../lean/UnivariateML/Family/CX2BhattThreshold.lean#L2946)

```lean
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let D := Ici (0:ℝ) ×ˢ ((univ : Set ℝ) ×ˢ Ioi 0)
      let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSBhatt.likelihood
        (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (tN ∈ Ioo (0:ℝ) 10 ∧
      ∃ a > 0, ∃ s > 0,
        let D := Ici (0:ℝ) ×ˢ ((univ : Set ℝ) ×ˢ Ioi 0)
        let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSBhatt.likelihood (seamSample tN) p.1 p.2.1 p.2.2
        IsMaxOn L D (0,0,sqrt (seamVariance tN)) ∧ IsMaxOn L D (a,0,s))
```

#### `UnivariateML.CX2BhattThreshold.held_mu`

Generic uniqueness for five occupied levels at held center and the same exact normal and positive-width co-winners at zero center. Atlas row for `bhatt` with held label `mu`. [Lean source](../../lean/UnivariateML/Family/CX2BhattThreshold.lean#L2964)

```lean
theorem held_mu {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) (m : ℝ) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let D := Ici (0:ℝ) ×ˢ (({m} : Set ℝ) ×ˢ Ioi 0)
      let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSBhatt.likelihood
        (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (tN ∈ Ioo (0:ℝ) 10 ∧
      ∃ a > 0, ∃ s > 0,
        let D := Ici (0:ℝ) ×ˢ (({0} : Set ℝ) ×ˢ Ioi 0)
        let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSBhatt.likelihood (seamSample tN) p.1 p.2.1 p.2.2
        IsMaxOn L D (0,0,sqrt (seamVariance tN)) ∧ IsMaxOn L D (a,0,s))
```

### `CX2HalfT`

#### `UnivariateML.CX2HalfT.stationary_height_le_iff`

At two stationary profiled widths, the exact likelihood ordering is the ordering of the scalar gamma-score height after the log-width correction. Applying the test in both directions detects equality. Atlas row for `ht` with held label `mu`. [Lean source](../../lean/UnivariateML/Family/CX2HalfT.lean#L200)

```lean
theorem stationary_height_le_iff {n : ℕ} (x : Fin n → ℝ) (b : ℝ) (hx : ∃ i, x i ≠ b)
    {u w : ℝ} (hu : 0 < u) (hw : 0 < w)
    (hsu : deriv (Student2Half.kernelProfile x b) u = 0)
    (hsw : deriv (Student2Half.kernelProfile x b) w = 0) :
    Student2Half.kernelProfile x b u ≤ Student2Half.kernelProfile x b w ↔
      shapeHeight (Student2Half.kernelShape x b u) u ≤
        shapeHeight (Student2Half.kernelShape x b w) w
```

#### `UnivariateML.CX2HalfT.stationary_widths_finite`

The positive squared-width stationary set of the held-endpoint profile is finite. Both escape ends are excluded, including arbitrary moment cancellations at the normal end. Atlas row for `ht` with held label `mu`. [Lean source](../../lean/UnivariateML/Family/CX2HalfT.lean#L597)

```lean
theorem stationary_widths_finite {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (b : ℝ)
    (hx : ∀ i, x i ≠ b) :
    Set.Finite {u ∈ Ioi (0:ℝ) | deriv (Student2Half.kernelProfile x b) u = 0}
```

#### `UnivariateML.CX2HalfT.held_mu`

The ordered stationary comparison and global finiteness hold together with the weighted a.e. uniqueness and exact escape branches of the held-endpoint half-Student likelihood. Atlas row for `ht` with held label `mu`. [Lean source](../../lean/UnivariateML/Family/CX2HalfT.lean#L702)

```lean
theorem held_mu {n : ℕ} (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, b ≤ x i) →
      (∃ i j, b < x i ∧ b < x j ∧ x i ≠ x j) →
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood (AE7Student.withCenter w x b k) b p.1 p.2
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → ∀ a > 0,
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity b a (AE7Student.withCenter w x b k i)) < L p) ∧
    (∀ x : Fin n → ℝ, (∀ i, b ≤ x i) →
      let y := AE7Student.withCenter w x b k
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y b p.1 p.2
      ((¬ BddAbove (L '' D)) ↔ ∃ i, y i = b) ∧
      ((∀ i, y i ≠ b) → (¬ ∃ p ∈ D, IsMaxOn L D p) →
        IsLUB (L '' D) (SkewLSHalfT.normalFace y b)) ∧
      ((¬ ∃ i j, y i ≠ b ∧ y j ≠ b ∧ (y i-b)^2 ≠ (y j-b)^2) →
        ¬ ∃ p ∈ D, IsMaxOn L D p) ∧
      ((∀ i, y i ≠ b) → ∀ v > 0,
        ∃! s, s ∈ Ioi 0 ∧ IsMaxOn (SkewLSHalfT.logLik y b v) (Ioi 0) s) ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ i, y i ≠ b) ∧ ∃ v > 0, ∃ a > 0,
        TDist.scaleScore y b v a = 0 ∧
        HasDerivAt (fun u ↦ SkewLSHalfT.likelihood y b u a) 0 v ∧
        SkewLSHalfT.normalFace y b ≤ L (v,a)) ∧
      ((∀ i, y i ≠ b) →
        let P := Student2Half.kernelProfile y b
        let V := Student2Half.kernelShape y b
        let R := {u ∈ Ioi (0:ℝ) | deriv P u = 0}
        Set.Finite R ∧
        {v ∈ Ioi (0:ℝ) | ∃ s > 0, TDist.scaleScore y b v s = 0 ∧
          HasDerivAt (fun t ↦ SkewLSHalfT.likelihood y b t s) 0 v} = V '' R ∧
        Set.Finite (V '' R) ∧
        ∀ u ∈ R, ∀ v ∈ R, P u ≤ P v ↔ shapeHeight (V u) u ≤ shapeHeight (V v) v))
```

#### `UnivariateML.CX2HalfT.lst_stationary_height_le_iff`

For two ordinary Student stationary candidates the exact height comparison depends on the df and squared kernel widths. The candidates can have different locations. Atlas row for `lst` with held label `all free`, `mu`. [Lean source](../../lean/UnivariateML/Family/CX2HalfT.lean#L781)

```lean
theorem lst_stationary_height_le_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (m₁ m₂ : ℝ) {v₁ v₂ u₁ u₂ : ℝ}
    (hv₁ : 0 < v₁) (hv₂ : 0 < v₂) (hu₁ : 0 < u₁) (hu₂ : 0 < u₂)
    (hs₁ : HasDerivAt (fun z ↦ TDist.logLik x m₁ z (sqrt (u₁/z))) 0 v₁)
    (hs₂ : HasDerivAt (fun z ↦ TDist.logLik x m₂ z (sqrt (u₂/z))) 0 v₂) :
    TDist.likelihood x m₁ v₁ (sqrt (u₁/v₁)) ≤ TDist.likelihood x m₂ v₂ (sqrt (u₂/v₂)) ↔
      shapeHeight v₁ u₁ ≤ shapeHeight v₂ u₂
```

### `CX2StudentPath`

#### `UnivariateML.CX2StudentPath.large_shape_upper`

Above the large-df cutoff, the centered profile exceeds its Gaussian face by at most seven thousandths per observation. Atlas row for `lst` with held label `all free`, `mu`. [Lean source](../../lean/UnivariateML/Family/CX2StudentPath.lean#L597)

```lean
theorem large_shape_upper (t : ℝ) {v : ℝ} (hv : 4000000 ≤ v) :
    profile t v ≤ normalHeight t + 7/1000
```

#### `UnivariateML.CX2StudentPath.small_shape_upper`

The exact replicated profile is below zero at every shape up to one twentieth. This gives the small-shape side of the joint cover. Atlas row for `lst` with held label `all free`, `mu`. [Lean source](../../lean/UnivariateML/Family/CX2StudentPath.lean#L776)

```lean
theorem small_shape_upper (t : ℝ) {v : ℝ} (hv : 0 < v) (hv' : v ≤ 1/20) : profile t v < 0
```

#### `UnivariateML.CX2StudentPath.early_shape_witness`

The early finite shape strictly exceeds the uniform large-df upper bound, and also exceeds zero, along the entire replicated path. Atlas row for `lst` with held label `all free`, `mu`. [Lean source](../../lean/UnivariateML/Family/CX2StudentPath.lean#L1022)

```lean
theorem early_shape_witness {t : ℝ} (ht : t ∈ Icc (0:ℝ) 1) :
    0 < profile t (11/2) ∧ normalHeight t+7/1000 < profile t (11/2)
```

#### `UnivariateML.CX2StudentPath.joint_winners`

The specified real crossing has two different df co-winners in both the fitted all-free model and the unrestricted zero-center model. Atlas row for `lst` with held label `all free`, `mu`. [Lean source](../../lean/UnivariateML/Family/CX2StudentPath.lean#L7685)

```lean
theorem joint_winners :
    tStar ∈ Ioo (0:ℝ) 1 ∧
    ∃ u ∈ Ico (2:ℝ) 30, ∃ v ∈ Ioc (30:ℝ) 4000000, ∃ a > 0, ∃ b > 0,
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood (sample tStar) p.1 p.2.2 p.2.1
      let S := Ioi (0:ℝ) ×ˢ Ioi 0
      let K := fun p : ℝ × ℝ ↦ TDist.likelihood (sample tStar) 0 p.1 p.2
      IsMaxOn L D (0,a,u) ∧ IsMaxOn L D (0,b,v) ∧
        IsMaxOn K S (u,a) ∧ IsMaxOn K S (v,b)
```

#### `UnivariateML.CX2StudentPath.lst_all_free`

Weighted a.e. uniqueness and the two-level nonattainment branch join the specified exact two-shape witness. Atlas row for `lst` with held label `all free`. [Lean source](../../lean/UnivariateML/Family/CX2StudentPath.lean#L7725)

```lean
theorem lst_all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood
        (AE5Lomax.expanded w x) p.1 p.2.2 p.2.1
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ x : Fin n → ℝ, ∀ a b : ℝ, (∀ i, x i = a ∨ x i = b) →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood
        (AE5Lomax.expanded w x) p.1 p.2.2 p.2.1
      ¬ ∃ p ∈ D, IsMaxOn L D p) ∧
    (tStar ∈ Ioo (0:ℝ) 1 ∧
      ∃ u ∈ Ico (2:ℝ) 30, ∃ v ∈ Ioc (30:ℝ) 4000000, ∃ a > 0, ∃ b > 0,
        let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
        let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood (sample tStar) p.1 p.2.2 p.2.1
        IsMaxOn L D (0,a,u) ∧ IsMaxOn L D (0,b,v))
```

#### `UnivariateML.CX2StudentPath.lst_mu`

Weighted a.e. uniqueness and the exact held-center escape branches join the same exact two-shape witness. Atlas row for `lst` with held label `mu`. [Lean source](../../lean/UnivariateML/Family/CX2StudentPath.lean#L7753)

```lean
theorem lst_mu {n : ℕ} (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) →
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood (AE7Student.withCenter w x b k) b p.1 p.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ x : Fin n → ℝ,
      let y := AE7Student.withCenter w x b k
      let N := Fintype.card (Σ i, Fin (w i)) + k
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood y b p.1 p.2
      ((¬ BddAbove (L '' D)) ↔ ∃ i, y i = b) ∧
      ((∀ i, y i ≠ b) → (¬ ∃ p ∈ D, IsMaxOn L D p) →
        IsLUB (L '' D) (SkewLSHalfT.normalFace y b / (2 : ℝ)^N)) ∧
      ((¬ ∃ i j, y i ≠ b ∧ y j ≠ b ∧ (y i-b)^2 ≠ (y j-b)^2) →
        ¬ ∃ p ∈ D, IsMaxOn L D p)) ∧
    (tStar ∈ Ioo (0:ℝ) 1 ∧
      ∃ u ∈ Ico (2:ℝ) 30, ∃ v ∈ Ioc (30:ℝ) 4000000, ∃ a > 0, ∃ c > 0,
        let D := Ioi (0:ℝ) ×ˢ Ioi 0
        let L := fun p : ℝ × ℝ ↦ TDist.likelihood (sample tStar) 0 p.1 p.2
        IsMaxOn L D (u,a) ∧ IsMaxOn L D (v,c))
```

### `CX2Crossing`

#### `UnivariateML.CX2Crossing.least_height_equality`

Opposite strict endpoint comparisons between continuous heights give an interior least equality. [Lean source](../../lean/UnivariateML/Generic/CX2Crossing.lean#L19)

```lean
theorem least_height_equality {f g : ℝ → ℝ} {a b : ℝ} (hab : a < b)
    (hf : Continuous f) (hg : Continuous g) (ha : g a < f a) (hb : f b < g b) :
    let E := {t ∈ Icc a b | f t = g t}
    IsLeast E (sInf E) ∧ sInf E ∈ Ioo a b
```

#### `UnivariateML.CX2Crossing.least_profile_crossing`

Two continuous compact profile branches with opposite endpoint orders have distinct global winners at the least equality when the overlap and exterior lose. [Lean source](../../lean/UnivariateML/Generic/CX2Crossing.lean#L44)

```lean
theorem least_profile_crossing {X : Type*} [TopologicalSpace X]
    (F : ℝ → X → ℝ) {a b : ℝ} (hab : a < b) {L R D : Set X}
    (hL : IsCompact L) (hR : IsCompact R) (nL : L.Nonempty) (nR : R.Nonempty)
    (hLD : L ⊆ D) (hRD : R ⊆ D)
    (hC : Continuous (fun p : ℝ × X ↦ F p.1 p.2))
    (hsep : ∀ t ∈ Icc a b, ∀ x ∈ L ∩ R,
      F t x < max (sSup (F t '' L)) (sSup (F t '' R)))
    (hout : ∀ t ∈ Icc a b, ∀ x ∈ D \ (L ∪ R),
      F t x ≤ max (sSup (F t '' L)) (sSup (F t '' R)))
    (ha : sSup (F a '' R) < sSup (F a '' L))
    (hb : sSup (F b '' L) < sSup (F b '' R)) :
    let E := {t ∈ Icc a b | sSup (F t '' L) = sSup (F t '' R)}
    let t := sInf E
    IsLeast E t ∧ t ∈ Ioo a b ∧
      ∃ u ∈ L \ R, ∃ v ∈ R \ L,
        u ∈ D ∧ v ∈ D ∧ IsMaxOn (F t) D u ∧ IsMaxOn (F t) D v
```

### `CX2SigmoidLaplace`

#### `UnivariateML.CX2SigmoidLaplace.score_smooth`

The reciprocal-shape extension of the logistic Laplace score is smooth on the whole real line. [Lean source](../../lean/UnivariateML/Generic/CX2SigmoidLaplace.lean#L115)

```lean
theorem score_smooth : ContDiff ℝ ∞ score
```

#### `UnivariateML.CX2SigmoidLaplace.score_positive_reciprocal`

At positive reciprocal shape the smooth extension equals twice the half-step gamma score. [Lean source](../../lean/UnivariateML/Generic/CX2SigmoidLaplace.lean#L122)

```lean
theorem score_positive_reciprocal {h : ℝ} (hh : 0 < h) :
    score h = 2 * (∫ t in Ioi (0:ℝ), exp (-(h⁻¹*t))/(1+exp (-t)))
```

#### `UnivariateML.CX2SigmoidLaplace.score_reflection`

The odd part of the smooth extension is exactly linear in reciprocal shape. [Lean source](../../lean/UnivariateML/Generic/CX2SigmoidLaplace.lean#L134)

```lean
theorem score_reflection (h : ℝ) : score h - score (-h) = 2*h
```

#### `UnivariateML.CX2SigmoidLaplace.score_eventually_ne`

An analytic data term with a different reflected difference cannot match the score arbitrarily close to reciprocal shape zero. [Lean source](../../lean/UnivariateML/Generic/CX2SigmoidLaplace.lean#L186)

```lean
theorem score_eventually_ne {L : ℝ → ℝ}
    (hL : AnalyticOnNhd ℝ L (Ioo (-1:ℝ) 1))
    (hne : ∃ h ∈ Ioo (-1:ℝ) 1, L h - L (-h) ≠ 2*h) :
    ∀ᶠ h in 𝓝[>] (0:ℝ), L h ≠ score h
```

