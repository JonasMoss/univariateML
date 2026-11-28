# GB2 escape exhaustion and stationary criteria

TASK-532 establishes the criterion and failure claims for held `shape1` and held `shape3`. With both beta shapes free, the checked results include constant collapse, uniform curvature comparison for the modal loss, the two-finite-rate asymmetric-Laplace seam, and fixed-cutoff rate optimization. The all-free criterion and the full all-free failure classification remain open.

## Six atlas targets

| Hold mask | Target | Result and proof effort |
| --- | --- | --- |
| `shape1` | Criterion | **Checked.** Reflected the three-coordinate objective and the extremal log observation. The theorem selects the fitted power height and an attained inverse transformed-gamma height, then compares both with a finite point having zero Fréchet derivative. It includes equality and unboundedness on constants. |
| `shape1` | Failure | **Checked.** Transported the rate bounds and the joint exhaustion through reflection. The stationary chart uses negative log scale. A positive escaping sample trace is inverse transformed gamma or power. Every upper-cutoff tie has the same contact factor and the full factor is reachable. Diverging constant-sample paths concentrate. |
| `shape3` | Criterion | **Checked.** Profiled the gamma location analytically and used an observed level above the mean to bound the power profile at both ends. Optimized the Pareto rate at the minimum. Joint exhaustion then gives compact superlevels strictly above both faces and an exact comparison that includes equality. The constant branch is unbounded. |
| `shape3` | Failure | **Checked.** Used the modal peak factor at zero and infinity to confine the free shape and its product rate at large power. Extracted the log cutoff and a common sigmoid limit at the contact. Positive sample superlevels exclude an unsupported observation and a zero contact factor. At finite power the unheld shape either stays positive and finite or gives the moving gamma trace. The joined theorem includes both realizing paths and concentration of every diverging constant-sample path. |
| `all free` | Criterion | **Open.** Optimized the exponential rates at a fixed log cutoff, including the upper bound when a mean deviation vanishes. The constant branch is checked. The finite sample-knot minimization and the optimized normal and both free-shape gamma comparisons still need to be assembled with a joint upper envelope for the escaping chart. Without that envelope the compact-superlevel proof of stationary sufficiency cannot be applied. |
| `all free` | Failure | **Open.** Derived the actual modal slope and proved curvature comparison uniform in the shape ratio, slope limits at the normal and gamma seams, large-power reciprocal-slope limits, and a dominated-normalization lemma. Proved the normalized two-finite-rate trace and its realizing path directly by Gamma recurrence. The remaining bounded-power step is to bound the modal curvature away from zero and infinity on every nonconstant positive superlevel, then identify the limiting kernels and normalizers along moving sample distances. At large power the remaining steps are to apply the integral limit to exclude two infinite rates and to classify and realize the all-free one-infinite-rate contact traces. |

The held lower shape is `shape3` and the held upper shape is `shape1`. All objectives use the log-observation chart from the existing GB2 transfer theorem. A finite-state comparison uses mean log likelihood, so the log Jacobian and division by the sample size preserve attainment. Ties are allowed throughout. A sample is a nonempty finite multiset represented by `Fin n → ℝ`. To read the statements on count strata, retain each observed level with its multiplicity and omit zero-count levels.

The checked held-shape criterion uses a genuine zero Fréchet derivative in the full feasible chart. The written proof states the test using the location-profiled objective. The finite stationary-value comparison and the optimized boundary heights have the same criterion scope. The failure statements identify joint sample likelihood traces. A separate total-variation formulation for nonconstant limiting laws is outside those statements. Constant concentration is expressed by vanishing integrated mass on both tails of every fixed neighborhood of the observed level. The curvature estimate uses the explicit comparison factors `exp (-3 * R)` and `exp (3 * R)` for scaled distances bounded by `R`.

No mathematical discrepancy was found in the cited GB2 claims. The checked proof uses the weaker peak and mode estimates from the preceding Lean pass, whose extra factor of `exp 1` still gives the required compactness input. [Held-shape written proof](2026-11-27-genbeta-atlas-math-report.md#gb2-held-shape1) · [All-free written proof](2026-11-27-crit-open-math-report.md#gb2-held-all-free) · [Prior GB2-tree report](2026-11-28-lean-gb2tree-report.md)

## Validation

The individual Lean checks passed for the six new modules on the workstation. The final aggregate `lake build` with temporary imports passed with **8,834 jobs**. The temporary imports were removed and `git diff --exit-code -- dev/lean/UnivariateML.lean` passed. The cold baseline build passed with 8,820 jobs. Lean ran through the one-slot wrapper with `nice -n 10` and `LEAN_NUM_THREADS=1`. The atlas checker passed. The atlas fragment contains 37 family theorem rows with blank coverage fields for independent review. The new proofs contain no admitted declarations. [Atlas fragment](../existence-atlas/lean-map.d/lean-gb2c.csv)

## Public Lean statements

The statements below are copied from the checked modules. For the joined failure statements, `HeldFailure` packages both sample branches. `HeldLimits` supplies the finite, gamma and cutoff alternatives within its nonconstant branch. In the reflected chart the observations and log scale are negated before applying the same predicates.

### `GB2CCurvatureChart`

#### `modal_curvature_bounds`

`all free`. Failure, escape or concentration estimate. The second derivative of the modal loss is comparable to its curvature at the mode, uniformly through both shape-ratio endpoints. [Lean source](../../lean/UnivariateML/Family/GB2CCurvatureChart.lean#L41)

```lean
theorem modal_curvature_bounds (v : ℝ) {a p q d R : ℝ} (ha : 0 < a) (hp : 0 < p)
    (hq : 0 < q) (hR : |a * d| ≤ R) :
    let m := v + log (p / q) / a
    let U := fun t ↦ GBTGB2.logDensity v a p q m - GBTGB2.logDensity v a p q (m + t)
    let C := a ^ 2 * p * q / (p + q)
    C * exp (-3 * R) ≤ deriv (deriv U) d ∧ deriv (deriv U) d ≤ C * exp (3 * R)
```

#### `asymmetric_laplace_height_bound`

`all free`. Criterion, face heights or superlevel compactness. With the log cutoff fixed, the nonnegative left and right mean deviations give the asymmetric-Laplace height bound. This includes cutoffs with a zero deviation, where the bound is the one-sided value. [Lean source](../../lean/UnivariateML/Family/GB2CCurvatureChart.lean#L64)

```lean
theorem asymmetric_laplace_height_bound {L R A D : ℝ} (hL : 0 ≤ L) (hR : 0 ≤ R)
    (hS : 0 < sqrt L + sqrt R) (hA : 0 < A) (hD : 0 < D) :
    log (A * D / (A + D)) - A * L - D * R ≤ -1 - 2 * log (sqrt L + sqrt R)
```

#### `asymmetric_laplace_height_attains`

`all free`. Criterion, face heights or superlevel compactness. When both deviations are positive, a finite pair of positive rates achieves the asymmetric-Laplace height bound at the fixed cutoff. [Lean source](../../lean/UnivariateML/Family/GB2CCurvatureChart.lean#L94)

```lean
theorem asymmetric_laplace_height_attains {L R : ℝ} (hL : 0 < L) (hR : 0 < R) :
    ∃ A > 0, ∃ D > 0,
      log (A * D / (A + D)) - A * L - D * R = -1 - 2 * log (sqrt L + sqrt R)
```

### `GB2CExponential`

#### `two_finite_rates`

`all free`. Failure, escape or concentration estimate. When both large-power tail rates have positive finite limits, the GB2 log density converges to asymmetric Laplace pointwise, including at every observation tied at the limiting cutoff. [Lean source](../../lean/UnivariateML/Family/GB2CExponential.lean#L87)

```lean
theorem two_finite_rates {ι : Type*} {l : Filter ι} {a p q v : ι → ℝ}
    {A D μ y : ℝ} (hA : 0 < A) (hD : 0 < D)
    (ha : Tendsto a l atTop)
    (hp : Tendsto (fun j ↦ a j * p j) l (𝓝 A))
    (hq : Tendsto (fun j ↦ a j * q j) l (𝓝 D))
    (hv : Tendsto v l (𝓝 μ)) :
    Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) (p j) (q j) y) l
      (𝓝 (log (A * D / (A + D)) - A * max (μ - y) 0 - D * max (y - μ) 0))
```

#### `two_finite_rates_path`

`all free`. Failure, escape or concentration estimate. Every positive pair of limiting rates is reachable by a GB2 path at the desired cutoff. The sample sum includes the unpenalized cusp. [Lean source](../../lean/UnivariateML/Family/GB2CExponential.lean#L139)

```lean
theorem two_finite_rates_path {n : ℕ} (y : Fin n → ℝ) {A D μ : ℝ}
    (hA : 0 < A) (hD : 0 < D) :
    Tendsto (fun a : ℝ ↦ ∑ i, GBTGB2.logDensity μ a (A / a) (D / a) (y i)) atTop
      (𝓝 (∑ i, (log (A * D / (A + D)) - A * max (μ - y i) 0 - D * max (y i - μ) 0)))
```

### `GB2CHeld`

#### `held_lower_large_power_shape`

`shape3`. Failure, escape or concentration estimate. On a fixed nonconstant log-sample superlevel, arbitrarily large power forces the unheld upper beta shape to zero when the lower shape is fixed. The bound is uniform over log scale. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L151)

```lean
theorem held_lower_large_power_shape {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) (c : ℝ) {δ : ℝ}
    (hδ : 0 < δ) :
    ∀ᶠ a : ℝ in atTop, ∀ (v : ℝ) (q : ℝ), 0 < q →
      c ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n → q < δ
```

#### `held_lower_large_power_rate`

`shape3`. Failure, escape or concentration estimate. The free upper tail rate is confined to a positive compact interval on large-power nonconstant superlevels, uniformly over log scale. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L168)

```lean
theorem held_lower_large_power_rate {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) (c : ℝ) :
    ∃ B : ℝ, ∀ᶠ a : ℝ in atTop, ∀ (v : ℝ) (q : ℝ), 0 < q →
      c ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n →
      exp c ≤ a * q ∧ a * q ≤ B
```

#### `held_lower_finite_contact`

`shape3`. Failure, escape or concentration estimate. Along a large-power sequence with positive finite upper rate and finite scaled distance from a contact, the contact log density has the softplus penalty. The same limit applies to every copy of that contact. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L211)

```lean
theorem held_lower_finite_contact {ι : Type*} {l : Filter ι} {p D t y : ℝ}
    (hp : 0 < p) (hD : 0 < D) {a q v : ι → ℝ}
    (ha : Tendsto a l atTop) (hq : Tendsto q l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * q j) l (𝓝 D))
    (hv : Tendsto v l (𝓝 y))
    (ht : Tendsto (fun j ↦ a j * (y - v j)) l (𝓝 t)) :
    Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) p (q j) y) l
      (𝓝 (log D - p * log (1 + exp (-t))))
```

#### `held_lower_cutoff_trace`

`shape3`. Failure, escape or concentration estimate. The large-power density trace takes the limiting sigmoid value at each observation. This includes zero, full and penalized contacts. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L227)

```lean
theorem held_lower_cutoff_trace {ι : Type*} {l : Filter ι} {p D μ y u : ℝ}
    (hp : 0 < p) (hD : 0 < D) {a q v : ι → ℝ}
    (ha : Tendsto a l atTop) (hq : Tendsto q l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * q j) l (𝓝 D))
    (hv : Tendsto v l (𝓝 μ))
    (hu : Tendsto (fun j ↦ sigmoid (a j * (y - v j))) l (𝓝 u)) :
    Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) p (q j) y)) l
      (𝓝 (exp (log D - D * (y - μ)) * u ^ p))
```

#### `held_lower_off_contact`

`shape3`. Failure, escape or concentration estimate. Away from the cutoff, the held-lower face trace is exponential on the supported side and vanishes on the unsupported side. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L261)

```lean
theorem held_lower_off_contact {ι : Type*} {l : Filter ι} {p D μ y : ℝ}
    (hp : 0 < p) (hD : 0 < D) {a q v : ι → ℝ}
    (ha : Tendsto a l atTop) (hq : Tendsto q l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * q j) l (𝓝 D))
    (hv : Tendsto v l (𝓝 μ)) :
    (μ < y → Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) p (q j) y)) l
      (𝓝 (exp (log D - D * (y - μ))))) ∧
    (y < μ → Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) p (q j) y)) l
      (𝓝 0))
```

#### `held_lower_large_power_subseq`

`shape3`. Failure, escape or concentration estimate. Large-power superlevels admit simultaneous limits of the unheld rate and the log scale, with strictly positive limiting rate. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L285)

```lean
theorem held_lower_large_power_subseq {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) (c : ℝ)
    {a q v : ℕ → ℝ} (ha : Tendsto a atTop atTop)
    (ha₀ : ∀ j, 0 < a j) (hq₀ : ∀ j, 0 < q j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) p (q j) (y i)) / n) :
    ∃ (φ : ℕ → ℕ) (D μ : ℝ), StrictMono φ ∧ 0 < D ∧
      Tendsto (q ∘ φ) atTop (𝓝[>] 0) ∧
      Tendsto (fun j ↦ a (φ j) * q (φ j)) atTop (𝓝 D) ∧
      Tendsto (v ∘ φ) atTop (𝓝 μ)
```

#### `held_lower_large_power_limit`

`shape3`. Failure, escape or concentration estimate. Every large-power sequence in a nonconstant held-lower superlevel has a Pareto subsequence. At a sampled cutoff the single factor (u^p) applies to all copies of the cutoff. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L343)

```lean
theorem held_lower_large_power_limit {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) (c : ℝ)
    {a q v : ℕ → ℝ} (ha : Tendsto a atTop atTop)
    (ha₀ : ∀ j, 0 < a j) (hq₀ : ∀ j, 0 < q j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) p (q j) (y i)) / n) :
    ∃ (φ : ℕ → ℕ) (D μ u : ℝ), StrictMono φ ∧ 0 < D ∧ u ∈ Icc 0 1 ∧
      (∀ i, μ ≤ y i) ∧ (∀ i, y i = μ → 0 < u) ∧
      ∀ i, Tendsto
        (fun j ↦ exp (GBTGB2.logDensity (v (φ j)) (a (φ j)) p (q (φ j)) (y i))) atTop
        (𝓝 (exp (log D - D * (y i - μ)) * (if y i = μ then u ^ p else 1)))
```

#### `held_lower_bounded_power_limit`

`shape3`. Failure, escape or concentration estimate. A nonconstant held-lower superlevel with bounded power has a subsequence converging at finite parameters or at the transformed-gamma face. Both limiting power and any finite limiting upper shape are positive. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L398)

```lean
theorem held_lower_bounded_power_limit {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) (c : ℝ)
    {a q v : ℕ → ℝ} {a₀ : ℝ} (ha : Tendsto a atTop (𝓝 a₀))
    (ha₀ : ∀ j, 0 < a j) (hq₀ : ∀ j, 0 < q j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) p (q j) (y i)) / n) :
    0 < a₀ ∧ ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ q₀ > 0, ∃ v₀ : ℝ, Tendsto (q ∘ φ) atTop (𝓝 q₀) ∧
        Tendsto (v ∘ φ) atTop (𝓝 v₀)) ∨
      ∃ m₀ : ℝ, Tendsto (q ∘ φ) atTop atTop ∧
        Tendsto (fun j ↦ ∑ i, GBTGB2.logDensity (v (φ j)) (a (φ j)) p (q (φ j)) (y i))
          atTop (𝓝 (∑ i, (log a₀ + p * log p - log (Real.Gamma p) +
            p * a₀ * (y i - m₀) - p * exp (a₀ * (y i - m₀))))))
```

#### `held_upper_large_power_shape`

`shape1`. Failure, escape or concentration estimate. With the upper beta shape fixed, large power on a nonconstant superlevel forces the lower shape to zero. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L456)

```lean
theorem held_upper_large_power_shape {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {q : ℝ} (hq : 0 < q) (c : ℝ) {δ : ℝ}
    (hδ : 0 < δ) :
    ∀ᶠ a : ℝ in atTop, ∀ (v : ℝ) (p : ℝ), 0 < p →
      c ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n → p < δ
```

#### `held_upper_large_power_rate`

`shape1`. Failure, escape or concentration estimate. With the upper beta shape fixed, the lower tail rate stays in a positive compact interval on large-power nonconstant superlevels. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L470)

```lean
theorem held_upper_large_power_rate {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {q : ℝ} (hq : 0 < q) (c : ℝ) :
    ∃ B : ℝ, ∀ᶠ a : ℝ in atTop, ∀ (v : ℝ) (p : ℝ), 0 < p →
      c ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n →
      exp c ≤ a * p ∧ a * p ≤ B
```

#### `held_upper_finite_contact`

`shape1`. Failure, escape or concentration estimate. The upper-cutoff contact has the reflected softplus penalty, with the same log-density limit at every tied copy of the cutoff. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L485)

```lean
theorem held_upper_finite_contact {ι : Type*} {l : Filter ι} {q A t y : ℝ}
    (hq : 0 < q) (hA : 0 < A) {a p v : ι → ℝ}
    (ha : Tendsto a l atTop) (hp : Tendsto p l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * p j) l (𝓝 A))
    (hv : Tendsto v l (𝓝 y))
    (ht : Tendsto (fun j ↦ a j * (v j - y)) l (𝓝 t)) :
    Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) (p j) q y) l
      (𝓝 (log A - q * log (1 + exp (-t))))
```

#### `held_upper_cutoff_trace`

`shape1`. Failure, escape or concentration estimate. Reflection transports the full large-power density trace to the power face when the upper beta shape is held. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L500)

```lean
theorem held_upper_cutoff_trace {ι : Type*} {l : Filter ι} {q A μ y u : ℝ}
    (hq : 0 < q) (hA : 0 < A) {a p v : ι → ℝ}
    (ha : Tendsto a l atTop) (hp : Tendsto p l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * p j) l (𝓝 A))
    (hv : Tendsto v l (𝓝 μ))
    (hu : Tendsto (fun j ↦ sigmoid (a j * (v j - y))) l (𝓝 u)) :
    Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) q y)) l
      (𝓝 (exp (log A - A * (μ - y)) * u ^ q))
```

#### `held_upper_off_contact`

`shape1`. Failure, escape or concentration estimate. Away from the upper cutoff, the reflected face has its left-side exponential density on support and zero density above it. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L515)

```lean
theorem held_upper_off_contact {ι : Type*} {l : Filter ι} {q A μ y : ℝ}
    (hq : 0 < q) (hA : 0 < A) {a p v : ι → ℝ}
    (ha : Tendsto a l atTop) (hp : Tendsto p l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * p j) l (𝓝 A))
    (hv : Tendsto v l (𝓝 μ)) :
    (y < μ → Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) q y)) l
      (𝓝 (exp (log A - A * (μ - y))))) ∧
    (μ < y → Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) q y)) l
      (𝓝 0))
```

#### `held_upper_large_power_limit`

`shape1`. Failure, escape or concentration estimate. Every large-power sequence in a nonconstant held-upper superlevel has a power-face subsequence, including a common factor at tied contacts. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L529)

```lean
theorem held_upper_large_power_limit {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {q : ℝ} (hq : 0 < q) (c : ℝ)
    {a p v : ℕ → ℝ} (ha : Tendsto a atTop atTop)
    (ha₀ : ∀ j, 0 < a j) (hp₀ : ∀ j, 0 < p j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) (p j) q (y i)) / n) :
    ∃ (φ : ℕ → ℕ) (A μ u : ℝ), StrictMono φ ∧ 0 < A ∧ u ∈ Icc 0 1 ∧
      (∀ i, y i ≤ μ) ∧ (∀ i, y i = μ → 0 < u) ∧
      ∀ i, Tendsto
        (fun j ↦ exp (GBTGB2.logDensity (v (φ j)) (a (φ j)) (p (φ j)) q (y i))) atTop
        (𝓝 (exp (log A - A * (μ - y i)) * (if y i = μ then u ^ q else 1)))
```

#### `held_upper_bounded_power_limit`

`shape1`. Failure, escape or concentration estimate. At finite limiting power, the held-upper superlevel has a finite subsequence or converges to the reflected transformed-gamma face. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L554)

```lean
theorem held_upper_bounded_power_limit {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {q : ℝ} (hq : 0 < q) (c : ℝ)
    {a p v : ℕ → ℝ} {a₀ : ℝ} (ha : Tendsto a atTop (𝓝 a₀))
    (ha₀ : ∀ j, 0 < a j) (hp₀ : ∀ j, 0 < p j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) (p j) q (y i)) / n) :
    0 < a₀ ∧ ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ p₀ > 0, ∃ v₀ : ℝ, Tendsto (p ∘ φ) atTop (𝓝 p₀) ∧
        Tendsto (v ∘ φ) atTop (𝓝 v₀)) ∨
      ∃ m₀ : ℝ, Tendsto (p ∘ φ) atTop atTop ∧
        Tendsto (fun j ↦ ∑ i, GBTGB2.logDensity (v (φ j)) (a (φ j)) (p (φ j)) q (y i))
          atTop (𝓝 (∑ i, (log a₀ + q * log q - log (Real.Gamma q) +
            q * a₀ * (m₀ - y i) - q * exp (a₀ * (m₀ - y i))))))
```

#### `held_lower_joint_exhaustion`

`shape3`. Failure, escape or concentration estimate. The joint held-lower chart has three positive subsequence limits: finite parameters, transformed gamma, and a Pareto trace. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L580)

```lean
theorem held_lower_joint_exhaustion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) (c : ℝ)
    {a q v : ℕ → ℝ} (ha₀ : ∀ j, 0 < a j) (hq₀ : ∀ j, 0 < q j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) p (q j) (y i)) / n) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ a₀ > 0, ∃ q₀ > 0, ∃ v₀ : ℝ, Tendsto (a ∘ φ) atTop (𝓝 a₀) ∧
        Tendsto (q ∘ φ) atTop (𝓝 q₀) ∧ Tendsto (v ∘ φ) atTop (𝓝 v₀)) ∨
      (∃ a₀ > 0, ∃ m₀ : ℝ, Tendsto (a ∘ φ) atTop (𝓝 a₀) ∧
        Tendsto (q ∘ φ) atTop atTop ∧
        Tendsto (fun j ↦ ∑ i, GBTGB2.logDensity (v (φ j)) (a (φ j)) p (q (φ j)) (y i))
          atTop (𝓝 (∑ i, (log a₀ + p * log p - log (Real.Gamma p) +
            p * a₀ * (y i - m₀) - p * exp (a₀ * (y i - m₀)))))) ∨
      (∃ D > 0, ∃ μ u : ℝ, Tendsto (a ∘ φ) atTop atTop ∧ u ∈ Icc 0 1 ∧
        (∀ i, μ ≤ y i) ∧ (∀ i, y i = μ → 0 < u) ∧
        ∀ i, Tendsto
          (fun j ↦ exp (GBTGB2.logDensity (v (φ j)) (a (φ j)) p (q (φ j)) (y i))) atTop
          (𝓝 (exp (log D - D * (y i - μ)) * (if y i = μ then u ^ p else 1)))))
```

#### `held_upper_joint_exhaustion`

`shape1`. Failure, escape or concentration estimate. The joint held-upper chart gives the finite, inverse transformed-gamma, and power alternatives on reflected log observations. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L625)

```lean
theorem held_upper_joint_exhaustion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {q : ℝ} (hq : 0 < q) (c : ℝ)
    {a p v : ℕ → ℝ} (ha₀ : ∀ j, 0 < a j) (hp₀ : ∀ j, 0 < p j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) (p j) q (y i)) / n) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ a₀ > 0, ∃ p₀ > 0, ∃ v₀ : ℝ, Tendsto (a ∘ φ) atTop (𝓝 a₀) ∧
        Tendsto (p ∘ φ) atTop (𝓝 p₀) ∧ Tendsto (v ∘ φ) atTop (𝓝 v₀)) ∨
      (∃ a₀ > 0, ∃ m₀ : ℝ, Tendsto (a ∘ φ) atTop (𝓝 a₀) ∧
        Tendsto (p ∘ φ) atTop atTop ∧
        Tendsto (fun j ↦ ∑ i, GBTGB2.logDensity (v (φ j)) (a (φ j)) (p (φ j)) q (y i))
          atTop (𝓝 (∑ i, (log a₀ + q * log q - log (Real.Gamma q) +
            q * a₀ * (m₀ - y i) - q * exp (a₀ * (m₀ - y i)))))) ∨
      (∃ A > 0, ∃ μ u : ℝ, Tendsto (a ∘ φ) atTop atTop ∧ u ∈ Icc 0 1 ∧
        (∀ i, y i ≤ μ) ∧ (∀ i, y i = μ → 0 < u) ∧
        ∀ i, Tendsto
          (fun j ↦ exp (GBTGB2.logDensity (v (φ j)) (a (φ j)) (p (φ j)) q (y i))) atTop
          (𝓝 (exp (log A - A * (μ - y i)) * (if y i = μ then u ^ q else 1)))))
```

#### `held_lower_cutoff_optimum`

`shape3`. Criterion, face heights or superlevel compactness. The supported lower cutoff has an optimal rate and cutoff. Its full contact value is the fitted Pareto height on log observations. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L679)

```lean
theorem held_lower_cutoff_optimum {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y j ≤ y i) :
    let Δ := Gamma.avg y - y j
    0 < Δ ∧
      (∀ D > 0, ∀ μ, (∀ i, μ ≤ y i) →
        log D - D * (Gamma.avg y - μ) ≤ -1 - log Δ) ∧
      log Δ⁻¹ - Δ⁻¹ * (Gamma.avg y - y j) = -1 - log Δ
```

#### `held_upper_cutoff_optimum`

`shape1`. Criterion, face heights or superlevel compactness. The supported upper cutoff attains the fitted power height at the maximum observation and the reciprocal mean gap. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L700)

```lean
theorem held_upper_cutoff_optimum {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y i ≤ y j) :
    let Δ := y j - Gamma.avg y
    0 < Δ ∧
      (∀ A > 0, ∀ μ, (∀ i, y i ≤ μ) →
        log A - A * (μ - Gamma.avg y) ≤ -1 - log Δ) ∧
      log Δ⁻¹ - Δ⁻¹ * (y j - Gamma.avg y) = -1 - log Δ
```

#### `held_lower_superlevel_compact`

`shape3`. Criterion, face heights or superlevel compactness. Above every transformed-gamma height and the fitted Pareto height, a closed nonconstant held-lower superlevel is compact in finite parameters. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L776)

```lean
theorem held_lower_superlevel_compact {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y j ≤ y i)
    {p : ℝ} (hp : 0 < p) {c : ℝ}
    (hG : ∀ a > 0, ∀ m, gammaFace y p a m < c)
    (hE : -1 - log (Gamma.avg y - y j) < c) :
    IsCompact {z ∈ heldDomain | c ≤ heldObjective y p z}
```

#### `held_lower_stationary_criterion`

`shape3`. Criterion, face heights or superlevel compactness. At a held lower shape, a finite global maximum exists exactly when some finite stationary likelihood reaches the fitted Pareto height and majorizes the entire transformed-gamma face. Equality is allowed. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L861)

```lean
theorem held_lower_stationary_criterion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y j ≤ y i)
    {p : ℝ} (hp : 0 < p) :
    let F := heldObjective y p
    let E := -1 - log (Gamma.avg y - y j)
    (∃ z ∈ heldDomain, IsMaxOn F heldDomain z) ↔
      ∃ z ∈ heldDomain, fderiv ℝ F z = 0 ∧ E ≤ F z ∧
        ∀ a > 0, ∀ m, gammaFace y p a m ≤ F z
```

#### `held_upper_stationary_criterion`

`shape1`. Criterion, face heights or superlevel compactness. At a held upper shape, the finite stationary comparison uses the fitted power height and every inverse transformed-gamma height. The free log-scale coordinate in this statement is the negative log scale. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L893)

```lean
theorem held_upper_stationary_criterion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y i ≤ y j)
    {q : ℝ} (hq : 0 < q) :
    let y' := fun i ↦ -y i
    let F := heldObjective y' q
    let E := -1 - log (y j - Gamma.avg y)
    (∃ z ∈ heldDomain, IsMaxOn F heldDomain z) ↔
      ∃ z ∈ heldDomain, fderiv ℝ F z = 0 ∧ E ≤ F z ∧
        ∀ a > 0, ∀ m, gammaFace y' q a m ≤ F z
```

#### `held_lower_gamma_optimum`

`shape3`. Criterion, face heights or superlevel compactness. The held-shape transformed-gamma face has a greatest finite height on every nonconstant log sample. Reflection gives the inverse face. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L1041)

```lean
theorem held_lower_gamma_optimum {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) :
    ∃ a > 0, ∃ m, ∀ b > 0, ∀ t, gammaFace y p b t ≤ gammaFace y p a m
```

#### `shape3_criterion`

`shape3`. Criterion and constant branch. At held shape3, constant samples have unbounded likelihood. On a nonconstant sample the finite stationary comparison is against the optimized gamma and full-contact Pareto heights, including equality. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L1068)

```lean
theorem shape3_criterion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {p : ℝ}
    (hp : 0 < p) :
    let F := heldObjective y p
    ((∀ i j, y i = y j) → ∀ M : ℝ, ∃ z ∈ heldDomain, M < F z) ∧
    ((∃ i j, y i ≠ y j) →
      ∃ j : Fin n, (∀ i, y j ≤ y i) ∧
        ∃ a > 0, ∃ m, (∀ b > 0, ∀ t, gammaFace y p b t ≤ gammaFace y p a m) ∧
          ((∃ z ∈ heldDomain, IsMaxOn F heldDomain z) ↔
            ∃ z ∈ heldDomain, HasFDerivAt (𝕜 := ℝ) F 0 z ∧
              -1 - log (Gamma.avg y - y j) ≤ F z ∧ gammaFace y p a m ≤ F z))
```

#### `shape1_criterion`

`shape1`. Criterion and constant branch. At held shape1, constants give unbounded likelihood and the two optimized values on nonconstant data are inverse transformed gamma and the full-contact power face. The finite chart uses negative log scale. [Lean source](../../lean/UnivariateML/Family/GB2CHeld.lean#L1096)

```lean
theorem shape1_criterion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {q : ℝ}
    (hq : 0 < q) :
    let y' := fun i ↦ -y i
    let F := heldObjective y' q
    ((∀ i j, y i = y j) → ∀ M : ℝ, ∃ z ∈ heldDomain, M < F z) ∧
    ((∃ i j, y i ≠ y j) →
      ∃ j : Fin n, (∀ i, y i ≤ y j) ∧
        ∃ a > 0, ∃ m, (∀ b > 0, ∀ t, gammaFace y' q b t ≤ gammaFace y' q a m) ∧
          ((∃ z ∈ heldDomain, IsMaxOn F heldDomain z) ↔
            ∃ z ∈ heldDomain, HasFDerivAt (𝕜 := ℝ) F 0 z ∧
              -1 - log (y j - Gamma.avg y) ≤ F z ∧ gammaFace y' q a m ≤ F z))
```

### `GB2CJoined`

```lean
def HeldLimits {n : ℕ} (y : Fin n → ℝ) (p : ℝ) (a q v : ℕ → ℝ) : Prop :=
  ∃ φ : ℕ → ℕ, StrictMono φ ∧
    ((∃ a₀ > 0, ∃ q₀ > 0, ∃ v₀ : ℝ, Tendsto (a ∘ φ) atTop (𝓝 a₀) ∧
      Tendsto (q ∘ φ) atTop (𝓝 q₀) ∧ Tendsto (v ∘ φ) atTop (𝓝 v₀)) ∨
    (∃ a₀ > 0, ∃ m₀ : ℝ, Tendsto (a ∘ φ) atTop (𝓝 a₀) ∧
      Tendsto (q ∘ φ) atTop atTop ∧
      Tendsto (fun j ↦ ∑ i, GBTGB2.logDensity (v (φ j)) (a (φ j)) p (q (φ j)) (y i))
        atTop (𝓝 (∑ i, (log a₀ + p * log p - log (Real.Gamma p) +
          p * a₀ * (y i - m₀) - p * exp (a₀ * (y i - m₀)))))) ∨
    (∃ D > 0, ∃ μ u : ℝ, Tendsto (a ∘ φ) atTop atTop ∧ u ∈ Icc 0 1 ∧
      (∀ i, μ ≤ y i) ∧ (∀ i, y i = μ → 0 < u) ∧
      ∀ i, Tendsto
        (fun j ↦ exp (GBTGB2.logDensity (v (φ j)) (a (φ j)) p (q (φ j)) (y i))) atTop
        (𝓝 (exp (log D - D * (y i - μ)) * (if y i = μ then u ^ p else 1)))))

/-- The constant branch gives divergence and necessary concentration.
The nonconstant branch classifies positive superlevels and realizes
both boundary families, including full contacts at a supported cutoff. -/
def HeldFailure {n : ℕ} (y : Fin n → ℝ) (p : ℝ) : Prop :=
  ((∀ i j, y i = y j) → ∀ t : Fin n,
    Tendsto (fun a : ℝ ↦ GB2CHeld.heldObjective y p (y t, a, p)) atTop atTop ∧
    ∀ (a q v : ℕ → ℝ), (∀ j, 0 < a j) → (∀ j, 0 < q j) →
      Tendsto (fun j ↦ GB2CHeld.heldObjective y p (v j, a j, q j)) atTop atTop →
      ∀ ε > 0,
        Tendsto (fun j ↦ ∫ x in Iic (y t - ε),
          exp (GBTGB2.logDensity (v j) (a j) p (q j) x)) atTop (𝓝 0) ∧
        Tendsto (fun j ↦ ∫ x in Ioi (y t + ε),
          exp (GBTGB2.logDensity (v j) (a j) p (q j) x)) atTop (𝓝 0)) ∧
  ((∃ i j, y i ≠ y j) →
    (∀ (c : ℝ) (a q v : ℕ → ℝ), (∀ j, 0 < a j) → (∀ j, 0 < q j) →
      (∀ j, c ≤ GB2CHeld.heldObjective y p (v j, a j, q j)) → HeldLimits y p a q v) ∧
    (∀ a > 0, ∀ m : ℝ,
      Tendsto (fun q : ℝ ↦ GB2CHeld.heldObjective y p (m - log (p / q) / a, a, q)) atTop
        (𝓝 (GB2CHeld.gammaFace y p a m))) ∧
    (∀ D > 0, ∀ μ : ℝ, (∀ i, μ ≤ y i) →
      Tendsto (fun a : ℝ ↦ ∑ i, GBTGB2.logDensity (μ - log a / a) a p (D / a) (y i))
        atTop (𝓝 (∑ i, (log D - D * (y i - μ))))))
```

#### `shape3_failure`

`shape3`. Failure and constant branch. For held shape3, the two positive escaping families are transformed gamma and Pareto. Constants can diverge and every diverging constant path concentrates at its common observation. [Lean source](../../lean/UnivariateML/Family/GB2CJoined.lean#L72)

```lean
theorem shape3_failure {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {p : ℝ} (hp : 0 < p) :
    HeldFailure y p
```

#### `shape1_failure`

`shape1`. Failure and constant branch. With shape1 held, reflection gives the inverse transformed-gamma and power faces with the full upper-cutoff trace, together with constant divergence and concentration. [Lean source](../../lean/UnivariateML/Family/GB2CJoined.lean#L106)

```lean
theorem shape1_failure {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {q : ℝ} (hq : 0 < q) :
    HeldFailure (fun i ↦ -y i) q
```

### `GB2CModal`

#### `modal_potential_deriv`

`all free`. Failure, escape or concentration estimate. The centered log-density loss has the outward slope in the all-free chart, with tail rates (A=ap) and (D=aq). [Lean source](../../lean/UnivariateML/Family/GB2CModal.lean#L64)

```lean
theorem modal_potential_deriv (v : ℝ) {a p q : ℝ} (ha : 0 < a) (hp : 0 < p)
    (hq : 0 < q) (d : ℝ) :
    let m := v + log (p / q) / a
    let A := a * p
    let D := a * q
    HasDerivAt (fun t ↦ GBTGB2.logDensity v a p q m - GBTGB2.logDensity v a p q (m + t))
      (A * D * (exp (a * d) - 1) / (D + A * exp (a * d))) d
```

#### `constant_path_off_point`

`all free`. Failure, escape or concentration estimate. Along any path whose density diverges at a constant log observation, the log density at every other fixed log point tends to minus infinity. The parameters may move jointly and either beta shape may be held. [Lean source](../../lean/UnivariateML/Family/GB2CModal.lean#L120)

```lean
theorem constant_path_off_point {ι : Type*} {l : Filter ι} {a p q v : ι → ℝ}
    {y x : ℝ} (hxy : x ≠ y)
    (ha : ∀ᶠ j in l, 0 < a j) (hp : ∀ᶠ j in l, 0 < p j) (hq : ∀ᶠ j in l, 0 < q j)
    (hy : Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) (p j) (q j) y) l atTop) :
    Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) (p j) (q j) x) l atBot
```

#### `constant_path_mode`

`all free`. Failure, escape or concentration estimate. Divergence of likelihood on a constant sample forces the log mode to converge to that observed level. [Lean source](../../lean/UnivariateML/Family/GB2CModal.lean#L143)

```lean
theorem constant_path_mode {ι : Type*} {l : Filter ι} {a p q v : ι → ℝ}
    {y : ℝ} (ha : ∀ᶠ j in l, 0 < a j) (hp : ∀ᶠ j in l, 0 < p j)
    (hq : ∀ᶠ j in l, 0 < q j)
    (hy : Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) (p j) (q j) y) l atTop) :
    Tendsto (fun j ↦ v j + log (p j / q j) / a j) l (𝓝 y)
```

#### `constant_path_concentration`

`all free`. Failure, escape or concentration estimate. Any GB2 sequence with diverging density at a common observation has vanishing integrated mass outside each neighborhood of that log observation. This applies with either shape fixed or with all shapes free. [Lean source](../../lean/UnivariateML/Family/GB2CModal.lean#L230)

```lean
theorem constant_path_concentration {ι : Type*} {l : Filter ι} {a p q v : ι → ℝ}
    {y ε : ℝ} (hε : 0 < ε)
    (ha : ∀ᶠ j in l, 0 < a j) (hp : ∀ᶠ j in l, 0 < p j) (hq : ∀ᶠ j in l, 0 < q j)
    (hy : Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) (p j) (q j) y) l atTop) :
    Tendsto (fun j ↦ ∫ x in Iic (y - ε),
      exp (GBTGB2.logDensity (v j) (a j) (p j) (q j) x)) l (𝓝 0) ∧
    Tendsto (fun j ↦ ∫ x in Ioi (y + ε),
      exp (GBTGB2.logDensity (v j) (a j) (p j) (q j) x)) l (𝓝 0)
```

#### `constant_sample_unbounded`

`all free`. Failure, escape or concentration estimate. With any positive beta shapes fixed, holding log scale at the common observed level and increasing power makes the total log likelihood diverge. This path is feasible under all three hold masks. [Lean source](../../lean/UnivariateML/Family/GB2CModal.lean#L260)

```lean
theorem constant_sample_unbounded {n : ℕ} (hn : 0 < n) (y p q : ℝ) :
    Tendsto (fun a : ℝ ↦ ∑ _i : Fin n, GBTGB2.logDensity y a p q y) atTop atTop
```

### `GB2CCurvature`

#### `curvature_factor_bounds`

Generic. All-free escape argument. For either endpoint of the shape-ratio interval and all ratios between them, the dimensionless curvature factor is uniformly positive and bounded on each bounded interval of scaled distances from the mode. [Lean source](../../lean/UnivariateML/Generic/GB2CCurvature.lean#L24)

```lean
theorem curvature_factor_bounds {r t R : ℝ} (hr : 0 ≤ r) (hr' : r ≤ 1)
    (ht : |t| ≤ R) :
    exp (-3 * R) ≤ exp t / (1 - r + r * exp t) ^ 2 ∧
      exp t / (1 - r + r * exp t) ^ 2 ≤ exp (3 * R)
```

#### `potential_slope_deriv`

Generic. All-free escape argument. In the finite-power modal chart, the derivative of the potential slope is the modal curvature times the dimensionless factor. [Lean source](../../lean/UnivariateML/Generic/GB2CCurvature.lean#L66)

```lean
theorem potential_slope_deriv {a C r d : ℝ} (ha : 0 < a)
    (hr : 0 ≤ r) (hr' : r ≤ 1) :
    HasDerivAt (fun x : ℝ ↦ C * ((exp (a * x) - 1) / a) /
        (1 - r + r * exp (a * x)))
      (C * (exp (a * d) / (1 - r + r * exp (a * d)) ^ 2)) d
```

#### `inverse_slope_eq`

Generic. All-free escape argument. At positive distance from the mode, the reciprocal slope is written in terms of the two reciprocal tail rates and a decaying exponential. [Lean source](../../lean/UnivariateML/Generic/GB2CCurvature.lean#L87)

```lean
theorem inverse_slope_eq {a A D d : ℝ} (ha : 0 < a) (hA : 0 < A)
    (hD : 0 < D) (hd : 0 < d) :
    (A * D * (exp (a * d) - 1) / (D + A * exp (a * d)))⁻¹ =
      (D⁻¹ + exp (-(a * d)) / A) / (1 - exp (-(a * d)))
```

#### `inverse_slope_large_power`

Generic. All-free escape argument. Large power makes the reciprocal slope on the right converge to the limiting reciprocal right rate, including zero for an infinite rate. [Lean source](../../lean/UnivariateML/Generic/GB2CCurvature.lean#L103)

```lean
theorem inverse_slope_large_power {ι : Type*} {l : Filter ι} {a A D : ι → ℝ}
    {d u v : ℝ} (hd : 0 < d) (ha : Tendsto a l atTop)
    (hA₀ : ∀ᶠ j in l, 0 < A j) (hD₀ : ∀ᶠ j in l, 0 < D j)
    (hA : Tendsto (fun j ↦ (A j)⁻¹) l (𝓝 u))
    (hD : Tendsto (fun j ↦ (D j)⁻¹) l (𝓝 v)) :
    Tendsto (fun j ↦
      (A j * D j * (exp (a j * d) - 1) / (D j + A j * exp (a j * d)))⁻¹)
      l (𝓝 v)
```

#### `potential_secant_bounds`

Generic. All-free escape argument. Convexity converts outward slopes to two-sided bounds on the potential. A slope at half the distance suffices to force divergence, and a slope at an arbitrarily small positive distance gives the lower linear envelope when the right rate has a finite limit. [Lean source](../../lean/UnivariateML/Generic/GB2CCurvature.lean#L124)

```lean
theorem potential_secant_bounds {U : ℝ → ℝ} {δ d sδ sd : ℝ}
    (hU : ConvexOn ℝ univ U) (hU₀ : U 0 = 0) (hmin : 0 ≤ U δ)
    (hδ : 0 < δ) (hδd : δ < d) (hsδ : HasDerivAt U sδ δ)
    (hsd : HasDerivAt U sd d) :
    (d - δ) * sδ ≤ U d ∧ U d ≤ d * sd
```

#### `potential_finite_rate`

Generic. All-free escape argument. Convergence of the outward slopes to a positive finite rate at every positive distance yields a linear potential on that side. [Lean source](../../lean/UnivariateML/Generic/GB2CCurvature.lean#L140)

```lean
theorem potential_finite_rate {ι : Type*} {l : Filter ι} {U s : ι → ℝ → ℝ}
    {d D : ℝ} (hd : 0 < d) (hD : 0 < D)
    (hconv : ∀ᶠ j in l, ConvexOn ℝ univ (U j) ∧ U j 0 = 0 ∧ ∀ x, 0 ≤ U j x)
    (hderiv : ∀ x > 0, ∀ᶠ j in l, HasDerivAt (U j) (s j x) x)
    (hlim : ∀ x > 0, Tendsto (fun j ↦ s j x) l (𝓝 D)) :
    Tendsto (fun j ↦ U j d) l (𝓝 (d * D))
```

#### `potential_infinite_rate`

Generic. All-free escape argument. An infinite limiting outward rate makes the potential diverge at every positive distance on that side. [Lean source](../../lean/UnivariateML/Generic/GB2CCurvature.lean#L167)

```lean
theorem potential_infinite_rate {ι : Type*} {l : Filter ι} {U s : ι → ℝ → ℝ}
    {d : ℝ} (hd : 0 < d)
    (hconv : ∀ᶠ j in l, ConvexOn ℝ univ (U j) ∧ U j 0 = 0 ∧ ∀ x, 0 ≤ U j x)
    (hderiv : ∀ x > 0, ∀ᶠ j in l, HasDerivAt (U j) (s j x) x)
    (hlim : Tendsto (fun j ↦ s j (d / 2)) l atTop) :
    Tendsto (fun j ↦ U j d) l atTop
```

#### `normal_seam_slope`

Generic. All-free escape argument. In the vanishing-power chart, the full modal slope tends to the normal slope, even if the beta-shape ratio tends to an endpoint. [Lean source](../../lean/UnivariateML/Generic/GB2CCurvature.lean#L181)

```lean
theorem normal_seam_slope {ι : Type*} {l : Filter ι} {a C r : ι → ℝ}
    {C₀ r₀ d : ℝ} (ha : Tendsto a l (𝓝 0))
    (ha₀ : ∀ᶠ j in l, 0 < a j) (hC : Tendsto C l (𝓝 C₀))
    (hr : Tendsto r l (𝓝 r₀)) :
    Tendsto (fun j ↦ C j * ((exp (a j * d) - 1) / a j) /
      (1 - r j + r j * exp (a j * d))) l (𝓝 (C₀ * d))
```

#### `gamma_seam_slope`

Generic. All-free escape argument. At positive finite power, the left ratio endpoint gives the slope of the right-oriented log transformed-gamma potential. [Lean source](../../lean/UnivariateML/Generic/GB2CCurvature.lean#L205)

```lean
theorem gamma_seam_slope {ι : Type*} {l : Filter ι} {a C r : ι → ℝ}
    {a₀ C₀ d : ℝ} (ha₀ : 0 < a₀) (ha : Tendsto a l (𝓝 a₀))
    (hC : Tendsto C l (𝓝 C₀)) (hr : Tendsto r l (𝓝 0)) :
    Tendsto (fun j ↦ C j * ((exp (a j * d) - 1) / a j) /
      (1 - r j + r j * exp (a j * d))) l
      (𝓝 (C₀ * ((exp (a₀ * d) - 1) / a₀)))
```

#### `normalizing_integral_limit`

Generic. All-free escape argument. A uniform positive loss at unit distance on both sides of a centered convex potential supplies one integrable envelope. Once the pointwise kernel limits are known, their normalizing integrals converge. [Lean source](../../lean/UnivariateML/Generic/GB2CCurvature.lean#L259)

```lean
theorem normalizing_integral_limit {ι : Type*} {l : Filter ι}
    [l.IsCountablyGenerated] {U : ι → ℝ → ℝ} {g : ℝ → ℝ}
    {δ : ℝ} (hδ : 0 < δ)
    (hU : ∀ᶠ j in l, ConvexOn ℝ univ (U j) ∧ U j 0 = 0 ∧
      (∀ x, 0 ≤ U j x) ∧ δ ≤ U j (-1) ∧ δ ≤ U j 1)
    (hM : ∀ᶠ j in l, AEStronglyMeasurable (fun x ↦ exp (-U j x)) volume)
    (ht : ∀ᵐ x ∂volume, Tendsto (fun j ↦ exp (-U j x)) l (𝓝 (g x))) :
    Tendsto (fun j ↦ ∫ x, exp (-U j x)) l (𝓝 (∫ x, g x))
```
