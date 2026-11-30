# Normal inverse Gaussian likelihood proofs in Lean

TASK-601.4 · 2026-11-30 · Base `ab9531f3`

The first pass verifies the tilt and fixed-threshold IG profiles, the exponent and Bessel bounds, and the strict-collapse witnesses. It also verifies the held-location normal path, critical contact values under their stated regimes, pointwise regular face limits, and inward likelihood improvements. The exhaustive competitive subsequence theorem remains open in Lean. The attainment theorem states the compactness it needs as a hypothesis.

## Scope of the written proof

**Scope clarification.** The opening sentence of “The one-third contact value” in the escape proof should be read within the concentrating regime `δ → 0`, `h = αδ² → 0`, `μ → z`. Without that scope, the assertion that positive limits with `α → ∞` require bounded `t` is false. For example, the centered normal path has `β = 0` and `t = α → ∞`, and its finite sample likelihood tends to a positive value, including on a sample with a one-third extreme atom. I found no numerical or algebraic discrepancy in the formulas formalized here. [Escape proof](2026-11-30-nig-math-data/escape-proof.md#the-one-third-contact-value) · [Math report](2026-11-30-nig-math-report.md)

## Status and effort

Times are approximate active drafting and debugging time, rounded to the nearest few minutes. Shared CPU reservations also delayed checking during the contact work.

| Target | Checked scope | Effort |
| --- | --- | --- |
| 1 | Complete. Tilt optimum and strict concavity, equation (2), unique positive estimates and the constant-data branch. | About 5 min |
| 2 | Partial. Strict Gaussian-mixture comparison and explicit normalized NIG path, with the free-tilt normal optimum and nonconstant equal-radius variance test. The mixture-to-density identification remains separate. | About 5 min |
| 3 | Complete. Angle identity, curvature bound, and two-sided prefactors, with the exact Jensen estimate and both Bessel limits from the Laplace integral. | About 6 min |
| 4 | Complete for the requested witnesses. The one-third witness uses the held-location path with `a = 1` and works when location is free as well. The results concern sufficiency of strict mass excess. | About 5 min |
| 5 | Partial. Half-mass trace in the bounded-shape regime, both positive one-third traces, sharp free and held paths, and the unique held-contact root. Zero-trace bounds are available for the extreme residual-radius ratios. | About 15 min |
| 6 | Partial. Pointwise normal, Cauchy, skew-Cauchy and IG/Lévy traces, inward comparisons, and the conditional attainment criterion. | About 16 min |

## Remaining statements

- The mixture comparison starts from an integrable probability mixture with no atom at the maximizing variance. The equality of that mixture integral with the Laplace-integral NIG density, including normalization of the inverse Gaussian mixing law, still needs a change-of-variables proof.
- The contact limit theorems take the relevant regime and offset convergences as hypotheses. The one-third proof still needs to derive those regimes from a positive lower likelihood bound, rule out every nonpositive or escaping offset branch in the source chart, and cover the competing-rate path equivalence in equation (3). The half-mass envelope still needs the all-free remote coefficient optimization and its endpoint and score-root cases.
- The normal trace assumes convergence of the center and positive curvature. The competitive subsequence proof must extract these when the radius diverges, exclude the vanishing and exploding curvature cases as specified, and exclude exploding shape for a bounded radius and scale bounded below. The remaining small-scale sectors need the uniform bounds that select the regular side and concentrating traces. These are also the missing steps for necessity of the mass checks and compactness of the strict superlevels.
- The regular face results use pointwise density limits. The normalization, resulting `L¹` and Hellinger convergence, weak closure via characteristic functions, and exhaustive reachability for every hold mask are still unformalized. The improvement results treat Cauchy at zero tilt, both compatible skew-Cauchy retreats, and Lévy via a strictly improved regular IG limit and a finite NIG point. The source's signed first-order gain formulas are stronger than the strict inequalities supplied here.
- No result from the report's item 7 is included.

## Verification

The final `lake build` completed successfully with **9346 jobs**, with the new modules temporarily imported by the library root. The root imports were then removed and `git diff --exit-code dev/lean/UnivariateML.lean` passed. Checks ran in `dev/lean/` through the requested CPU wrapper with `LEAN_NUM_THREADS=1`. The delivered proof modules contain no placeholders or new axioms.

## Lean statements

The signatures below are copied from the checked files. Each theorem name is qualified by the namespace of its module.

### 1. Tilt and fixed-threshold inverse Gaussian

**`UnivariateML.NIGProfile.tilt_is_sample_log_term`**

Writing the tilt in terms of the average residual gives exactly the sample log-likelihood term. [NIGProfile.lean](../../lean/UnivariateML/Family/NIGProfile.lean)

```lean
theorem tilt_is_sample_log_term {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (α δ μ β : ℝ) :
    tilt n α δ (average (fun i ↦ x i-μ)) β =
      n*δ*√(α^2-β^2) + β*∑ i, (x i-μ)
```

**`UnivariateML.NIGProfile.tilt_strictConcave`**

The tilt term is strictly concave throughout the admissible interval for every nonempty sample. [NIGProfile.lean](../../lean/UnivariateML/Family/NIGProfile.lean)

```lean
theorem tilt_strictConcave {n : ℕ} (hn : 0 < n) {α δ : ℝ}
    (ha : 0 < α) (hd : 0 < δ) (y : ℝ) :
    StrictConcaveOn ℝ (Ioo (-α) α) (tilt n α δ y)
```

**`UnivariateML.NIGProfile.tilt_unique`**

The stated tilt lies in the open cone, uniquely maximizes the term and gives the stated profiled exponent. [NIGProfile.lean](../../lean/UnivariateML/Family/NIGProfile.lean)

```lean
theorem tilt_unique {n : ℕ} (hn : 0 < n) {α δ : ℝ} (ha : 0 < α)
    (hd : 0 < δ) (y : ℝ) :
    let q := √(δ ^ 2 + y ^ 2)
    let β₀ := α * y / q
    β₀ ∈ Ioo (-α) α ∧ tilt n α δ y β₀ = n * α * q ∧
      ∀ β ∈ Ioo (-α) α, β ≠ β₀ → tilt n α δ y β < tilt n α δ y β₀
```

**`UnivariateML.NIGProfile.threshold_ig_profile`**

On nonconstant data, the reciprocal gap is positive, both shape formulas agree, the mean distance matches the sample mean excess and the optimum has the value in equation (2). [NIGProfile.lean](../../lean/UnivariateML/Family/NIGProfile.lean)

```lean
theorem threshold_ig_profile {n : ℕ} (hn : 0 < n) (d : Fin n → ℝ) {g : ℝ}
    (hg : 0 < g) (hd : ∀ i, 0 ≤ d i) (hne : ∃ i j, d i ≠ d j) :
    let y := fun i ↦ d i + g
    let m := average y
    let h₀ := (average (fun i ↦ (y i)⁻¹) - m⁻¹)⁻¹
    let t₀ := h₀/(2*m^2)
    0 < h₀ ∧ 0 < t₀ ∧
      h₀ = m^2 / average (fun i ↦ (d i-average d)^2/(d i+g)) ∧
      √(h₀/(2*t₀)) = m ∧
      igMeanLog y h₀ t₀ =
        (1/2 : ℝ)*(log (h₀/(2*π))-1)-(3/2 : ℝ)*average (fun i ↦ log (d i+g)) ∧
      ∀ h t : ℝ, 0 < h → 0 < t → (h,t) ≠ (h₀,t₀) →
        igMeanLog y h t < igMeanLog y h₀ t₀
```

**`UnivariateML.NIGProfile.threshold_ig_constant_unbounded`**

At every positive constant excess, the mean log likelihood exceeds any prescribed bound with the mean parameter matched. [NIGProfile.lean](../../lean/UnivariateML/Family/NIGProfile.lean)

```lean
theorem threshold_ig_constant_unbounded {n : ℕ} (hn : 0 < n) {m : ℝ}
    (hm : 0 < m) (B : ℝ) :
    ∃ h t : ℝ, 0 < h ∧ 0 < t ∧ B < igMeanLog (fun _ : Fin n ↦ m) h t
```

### 2. Held-location normal comparison and path

**`UnivariateML.NIGNormal.kernel_positive_root`**

The deterministic variance equation has exactly one positive solution, including at zero tilt. [NIGNormal.lean](../../lean/UnivariateML/Family/NIGNormal.lean)

```lean
theorem kernel_positive_root {d : ℝ} (hd : 0 < d) (β : ℝ) :
    ∃! v : ℝ, 0 < v ∧ d^2 = v+β^2*v^2
```

**`UnivariateML.NIGNormal.kernel_unique_max`**

A deterministic mixing variance satisfying the quadratic equation strictly maximizes the conditional kernel. [NIGNormal.lean](../../lean/UnivariateML/Family/NIGNormal.lean)

```lean
theorem kernel_unique_max {d v : ℝ} (β : ℝ) (hv : 0 < v)
    (he : d^2 = v+β^2*v^2) {w : ℝ} (hw : w ≠ v) :
    kernel d β w < kernel d β v
```

**`UnivariateML.NIGNormal.tilted_mixture_strict_bound`**

A probability mixture without an atom at the optimal variance strictly loses to the deterministic bound. [NIGNormal.lean](../../lean/UnivariateML/Family/NIGNormal.lean)

```lean
theorem tilted_mixture_strict_bound {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {d β v : ℝ} (hv : 0 < v) (he : d^2 = v+β^2*v^2)
    (ν : Measure ℝ) [IsProbabilityMeasure ν]
    (hν : ∀ᵐ w ∂ν, w ≠ v) (hi : Integrable (kernel d β) ν) :
    exp (β*∑ i, y i)*(∫ w, kernel d β w ∂ν)^n <
      exp (β*∑ i, y i)*(kernel d β v)^n
```

**`UnivariateML.NIGNormal.equal_residual_gaussian_mixture_bound`**

The equal-absolute-residual sample bound applies directly to the product of the mixture densities. [NIGNormal.lean](../../lean/UnivariateML/Family/NIGNormal.lean)

```lean
theorem equal_residual_gaussian_mixture_bound {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {d β v : ℝ} (hy : ∀ i, |y i| = d) (hv : 0 < v) (he : d^2 = v+β^2*v^2)
    (ν : Measure ℝ) [IsProbabilityMeasure ν]
    (hν : ∀ᵐ w ∂ν, w ≠ v) (hi : Integrable (kernel d β) ν) :
    (∏ i, gaussianMixture ν β (y i)) <
      ∏ i, exp (β*y i)*kernel d β v
```

**`UnivariateML.NIGNormal.mean_sq_lt_radius_sq`**

A nonconstant sample with a common absolute residual has strictly positive fitted normal variance. [NIGNormal.lean](../../lean/UnivariateML/Family/NIGNormal.lean)

```lean
theorem mean_sq_lt_radius_sq {n : ℕ} (y : Fin n → ℝ) {d : ℝ}
    (_hd : 0 < d) (hy : ∀ i, |y i| = d) (hne : ∃ i j, y i ≠ y j) :
    ((∑ i, y i)/n)^2 < d^2
```

**`UnivariateML.NIGNormal.free_tilt_normal_unique`**

When the variance is positive after subtracting the squared mean residual, the normal optimum is unique in variance and tilt. [NIGNormal.lean](../../lean/UnivariateML/Family/NIGNormal.lean)

```lean
theorem free_tilt_normal_unique {d m : ℝ} (hm : m^2 < d^2) :
    let v₀ := d^2-m^2
    let β₀ := m/v₀
    ∀ v β : ℝ, 0 < v → (v,β) ≠ (v₀,β₀) →
      β*m + log (kernel d β v) < β₀*m + log (kernel d β₀ v₀)
```

**`UnivariateML.NIGNormal.held_location_normal_path`**

The explicit fixed-location, fixed-tilt path has the claimed Gaussian limit given convergence of the normalized Bessel factor. [NIGNormal.lean](../../lean/UnivariateML/Family/NIGNormal.lean)

```lean
theorem held_location_normal_path (J : ℝ → ℝ)
    (hJ : Tendsto J atTop (𝓝 1)) {v : ℝ} (hv : 0 < v) (β y : ℝ) :
    (∀ j, 0 < normalPathScale j ∧ |β| < normalPathShape v β j) ∧
    Tendsto (fun j ↦ density J (normalPathShape v β j) β (normalPathScale j) y)
      atTop (𝓝 (exp (β*y)*kernel |y| β v))
```

**`UnivariateML.NIGNormal.held_location_nig_normal_path`**

The proved normalized Bessel limit discharges the hypothesis in the previous theorem. [NIGNormal.lean](../../lean/UnivariateML/Family/NIGNormal.lean)

```lean
theorem held_location_nig_normal_path {v : ℝ} (hv : 0 < v) (β y : ℝ) :
    (∀ j, 0 < normalPathScale j ∧ |β| < normalPathShape v β j) ∧
    Tendsto (fun j ↦ density NIGBessel.normalized
      (normalPathShape v β j) β (normalPathScale j) y)
      atTop (𝓝 (exp (β*y)*kernel |y| β v))
```

**`UnivariateML.NIGNormal.held_location_nig_normal_likelihood_path`**

The same path converges to the limiting Gaussian likelihood on every finite sample. [NIGNormal.lean](../../lean/UnivariateML/Family/NIGNormal.lean)

```lean
theorem held_location_nig_normal_likelihood_path {n : ℕ} (x : Fin n → ℝ)
    (μ β : ℝ) {v : ℝ} (hv : 0 < v) :
    Tendsto (fun j ↦ ∏ i, density NIGBessel.normalized
      (normalPathShape v β j) β (normalPathScale j) (x i-μ))
      atTop (𝓝 (∏ i, exp (β*(x i-μ))*kernel |x i-μ| β v))
```

### 3. Exponent and Bessel prefactors

**`UnivariateML.NIGExponent.exponent_angle`**

The NIG penalty is the Bessel argument times one minus the cosine of the difference of the two chart angles. [NIGExponent.lean](../../lean/UnivariateML/Family/NIGExponent.lean)

```lean
theorem exponent_angle {α β δ : ℝ} (hd : 0 < δ) (hβ : |β| < α) (y : ℝ) :
    let γ := √(α^2-β^2)
    let θ := arctan (y/δ)-arctan (β/γ)
    exponent α β δ y = α*q δ y*(1-cos θ)
```

**`UnivariateML.NIGExponent.exponent_nonneg`**

The penalty is nonnegative throughout the open cone. [NIGExponent.lean](../../lean/UnivariateML/Family/NIGExponent.lean)

```lean
theorem exponent_nonneg {α β δ : ℝ} (hd : 0 < δ) (hβ : |β| < α) (y : ℝ) :
    0 ≤ exponent α β δ y
```

**`UnivariateML.NIGExponent.exponent_midpoint`**

A uniform curvature lower bound on the interval gives the exact midpoint gap with coefficient one quarter. [NIGExponent.lean](../../lean/UnivariateML/Family/NIGExponent.lean)

```lean
theorem exponent_midpoint {α β δ k a b : ℝ} (hd : 0 < δ) (hab : a ≤ b)
    (hk : ∀ x ∈ Icc a b, k ≤ α*δ^2/(q δ x)^3) :
    k*(b-a)^2/4 ≤ exponent α β δ a + exponent α β δ b -
      2*exponent α β δ ((a+b)/2)
```

**`UnivariateML.NIGBessel.scaled_small_bounds`**

The scaled order-one integral lies between one and one plus the argument. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem scaled_small_bounds {z : ℝ} (hz : 0 ≤ z) :
    1 ≤ scaled z ∧ scaled z ≤ 1+z
```

**`UnivariateML.NIGBessel.scaled_jensen_bounds`**

The Laplace integral gives the gamma-moment lower bound and the sharp Jensen upper bound. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem scaled_jensen_bounds {z : ℝ} (hz : 0 < z) :
    (√π/2)*√(2*z) ≤ scaled z ∧ scaled z ≤ (√π/2)*√(2*z+3/2)
```

**`UnivariateML.NIGBessel.normalized_bounds`**

The normalized order-one factor lies between one and its explicit square-root bound. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem normalized_bounds {z : ℝ} (hz : 0 < z) :
    1 ≤ normalized z ∧ normalized z ≤ √(1+3/(4*z))
```

**`UnivariateML.NIGBessel.normalized_tendsto_one`**

The normalized order-one factor tends to one at large argument. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem normalized_tendsto_one : Tendsto normalized atTop (𝓝 1)
```

**`UnivariateML.NIGBessel.z_mul_K1_tendsto_one`**

The order-one function multiplied by its argument tends to one at zero. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem z_mul_K1_tendsto_one : Tendsto (fun z ↦ z*K1 z) (𝓝[>] 0) (𝓝 1)
```

**`UnivariateML.NIGBessel.prefactor_bounds`**

The two prefactor terms bound the NIG prefactor within a factor of two in the displayed normalization. The tighter Jensen bound is also explicit. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem prefactor_bounds {α δ q : ℝ} (ha : 0 < α) (hd : 0 < δ) (hq : 0 < q) :
    (δ/(π*q^2)+√(α*δ^2/(2*π*q^3)))/2 ≤ prefactor α δ q ∧
    prefactor α δ q ≤ √(α*δ^2/(2*π*q^3)+3*δ^2/(8*π*q^4)) ∧
    prefactor α δ q ≤ δ/(π*q^2)+√(α*δ^2/(2*π*q^3))
```

**`UnivariateML.NIGCollapse.density_eq_normalized`**

The scaled Laplace-integral and normalized Bessel representations give the same NIG density. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem density_eq_normalized {α β δ y : ℝ} (ha : 0 < α) (hd : 0 < δ) :
    density α β δ y =
      √(α*δ^2/(2*π*(q δ y)^3))*exp (-exponent α β δ y)*normalized (α*q δ y)
```

### 4. Strict mass and constant-data collapse

**`UnivariateML.NIGCollapse.half_mass_collapse`**

A strict one-half atom gives an arbitrarily large likelihood with fixed admissible shape and tilt and location held at the atom. This includes interior and extreme atoms. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem half_mass_collapse {n : ℕ} (x : Fin n → ℝ) (z α β : ℝ)
    (hβ : |β| < α) (hm : n < 2*multiplicity x z) (B : ℝ) :
    ∃ δ ∈ Set.Ioo (0:ℝ) 1, B < likelihood x α β δ z
```

**`UnivariateML.NIGCollapse.extreme_mass_collapse`**

A strict one-third extreme atom gives an admissible arbitrarily large likelihood in either orientation, with location at the atom. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem extreme_mass_collapse {n : ℕ} (x : Fin n → ℝ) (z s : ℝ)
    (hs : s = 1 ∨ s = -1) (hx : ∀ i, 0 ≤ s*(x i-z))
    (hm : n < 3*multiplicity x z) (B : ℝ) :
    ∃ r ∈ Set.Ioo (0:ℝ) 1, |s*((r^2)⁻¹-r^2)| < (r^2)⁻¹ ∧
      B < likelihood x (r^2)⁻¹ (s*((r^2)⁻¹-r^2)) (r^2) z
```

**`UnivariateML.NIGCollapse.constant_collapse`**

Shrinking the scale at the common observation gives unbounded likelihood at fixed shape and tilt. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem constant_collapse {n : ℕ} (hn : 0 < n) (z α β : ℝ)
    (hβ : |β| < α) (B : ℝ) :
    ∃ δ ∈ Set.Ioo (0:ℝ) 1, B < likelihood (fun _ : Fin n ↦ z) α β δ z
```

**`UnivariateML.NIGCollapse.constant_fixed_scale_unbounded`**

With both shape and tilt free, the constant-data likelihood is unbounded even at a fixed positive scale and an arbitrary held location. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem constant_fixed_scale_unbounded {n : ℕ} (hn : 0 < n) (z μ : ℝ)
    {δ : ℝ} (hd : 0 < δ) (B : ℝ) :
    ∃ α β : ℝ, |β| < α ∧ B < likelihood (fun _ : Fin n ↦ z) α β δ μ
```

**`UnivariateML.NIGCollapse.constant_fixed_scale_tilt_unbounded`**

With scale and tilt held, increasing shape gives unbounded likelihood on matched constant data. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem constant_fixed_scale_tilt_unbounded {n : ℕ} (hn : 0 < n) (z β : ℝ)
    {δ : ℝ} (hd : 0 < δ) (B : ℝ) :
    ∃ α : ℝ, |β| < α ∧ B < likelihood (fun _ : Fin n ↦ z) α β δ z
```

**`UnivariateML.NIGCollapse.two_level_unbounded`**

At least one of the two levels has enough mass for the extreme-collapse construction. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem two_level_unbounded {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {a b : ℝ}
    (hab : a < b) (hx : ∀ i, x i = a ∨ x i = b) (B : ℝ) :
    ∃ α β δ μ : ℝ, 0 < δ ∧ |β| < α ∧ B < likelihood x α β δ μ
```

### 5. Critical contact traces and peaks

**`UnivariateML.NIGCollapse.density_reflect`**

Reflecting the residual and the tilt leaves the density unchanged. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem density_reflect (α β δ y : ℝ) : density α (-β) δ (-y) = density α β δ y
```

**`UnivariateML.NIGCollapse.likelihood_reflect`**

Reflecting the sample, location and tilt leaves the likelihood unchanged, so right-oriented likelihood limits give the left-oriented versions. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem likelihood_reflect {n : ℕ} (x : Fin n → ℝ) (α β δ μ : ℝ) :
    likelihood (fun i ↦ -x i) α (-β) δ (-μ) = likelihood x α β δ μ
```

**`UnivariateML.NIGCollapse.half_contact_factors`**

The bounded-shape collapse has the stated contact normalization and remote coefficients even when the scaled contact offset diverges. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem half_contact_factors {ι : Type*} {l : Filter ι} {α β δ μ : ι → ℝ}
    {a b z : ℝ} (ha : 0 ≤ a) (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 b))
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) (x : ℝ) :
    (if x = z then
      Tendsto (fun k ↦ δ k*(1+((z-μ k)/δ k)^2)*density (α k) (β k) (δ k) (z-μ k))
        l (𝓝 (1/π))
    else
      Tendsto (fun k ↦ density (α k) (β k) (δ k) (x-μ k)/δ k)
        l (𝓝 (remoteHalf a b (x-z))))
```

**`UnivariateML.NIGCollapse.critical_product_limit`**

At the critical count, the contact and remote powers of the common scale cancel in the finite product. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem critical_product_limit {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) (z : ℝ) (k : ℕ) {r : ι → ℝ}
    (hr : ∀ᶠ j in l, 0 < r j) (hm : n = (k+1)*multiplicity x z)
    (F : ι → Fin n → ℝ) (L : Fin n → ℝ)
    (hF : ∀ i, Tendsto (fun j ↦ if x i = z then (r j)^k*F j i else F j i/r j)
      l (𝓝 (L i))) :
    Tendsto (fun j ↦ ∏ i, F j i) l (𝓝 (∏ i, L i))
```

**`UnivariateML.NIGCollapse.half_contact_likelihood`**

The critical half-mass likelihood, multiplied by the offset factor to the power of the contact multiplicity, tends to the stated product. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem half_contact_likelihood {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {a b z : ℝ} (hm : n = 2*multiplicity x z)
    (ha : 0 ≤ a) (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 b))
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ (1+((z-μ k)/δ k)^2)^(multiplicity x z)*
      likelihood x (α k) (β k) (δ k) (μ k)) l
      (𝓝 ((1/π)^(multiplicity x z)*
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), remoteHalf a b (x i-z)))
```

**`UnivariateML.NIGCollapse.favored_side_factor`**

A strictly positive limiting oriented residual has the same normalized remote factor for one-third contact and for the regular IG/Lévy face. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem favored_side_factor {ι : Type*} {l : Filter ι} {α δ t y : ι → ℝ}
    {h₀ t₀ d : ℝ} (hd : 0 < d) (hα : Tendsto α l atTop)
    (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 h₀)) (hy : Tendsto y l (𝓝 d))
    (hparam : ∀ᶠ k in l, 0 < δ k) :
    Tendsto (fun k ↦ density (α k) (α k-t k) (δ k) (y k)/√(α k*(δ k)^2))
      l (𝓝 (√(1/(2*π*d^3))*exp (-(h₀/(2*d)+t₀*d-√(2*h₀*t₀)))))
```

**`UnivariateML.NIGCollapse.third_finite_contact_factor`**

With a finite positive limit of the scaled Bessel argument parameter and finite offset, the contact factor tends to the Bessel expression in the proof. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem third_finite_contact_factor {ι : Type*} {l : Filter ι} {α δ t y : ι → ℝ}
    {a u t₀ : ℝ} (ha : 0 < a)
    (hA : Tendsto (fun k ↦ α k*δ k) l (𝓝 a))
    (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hu : Tendsto (fun k ↦ y k/δ k) l (𝓝 u)) (hδpos : ∀ᶠ k in l, 0 < δ k) :
    Tendsto (fun k ↦ (α k*(δ k)^2)*density (α k) (α k-t k) (δ k) (y k))
      l (𝓝 (a^2/(π*√(1+u^2))*K1 (a*√(1+u^2))*exp (a*u)))
```

**`UnivariateML.NIGCollapse.third_large_contact_factor`**

With the scaled parameter diverging and the offset positive in h units, the contact factor tends to the explicit inverse-power exponential expression. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem third_large_contact_factor {ι : Type*} {l : Filter ι} {α δ t y : ι → ℝ}
    {w t₀ : ℝ} (hw : 0 < w)
    (hA : Tendsto (fun k ↦ α k*δ k) l atTop)
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hy : Tendsto (fun k ↦ y k/(α k*(δ k)^2)) l (𝓝 w))
    (hδpos : ∀ᶠ k in l, 0 < δ k) :
    Tendsto (fun k ↦ (α k*(δ k)^2)*density (α k) (α k-t k) (δ k) (y k))
      l (𝓝 (√(1/(2*π*w^3))*exp (-(1/(2*w)))))
```

**`UnivariateML.NIGCollapse.third_finite_contact_likelihood`**

Combining the finite-parameter contact factor with the remote factors gives the critical likelihood at any contact multiplicity. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem third_finite_contact_likelihood {ι : Type*} {l : Filter ι}
    {n : ℕ} (x : Fin n → ℝ) {α δ t μ : ι → ℝ} {z a u t₀ : ℝ}
    (hside : ∀ i, z ≤ x i) (hm : n = 3*multiplicity x z) (ha : 0 < a)
    (hα : Tendsto α l atTop) (hA : Tendsto (fun k ↦ α k*δ k) l (𝓝 a))
    (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hμ : Tendsto μ l (𝓝 z)) (hu : Tendsto (fun k ↦ (z-μ k)/δ k) l (𝓝 u))
    (hδpos : ∀ᶠ k in l, 0 < δ k) :
    Tendsto (fun k ↦ likelihood x (α k) (α k-t k) (δ k) (μ k)) l
      (𝓝 ((a^2/(π*√(1+u^2))*K1 (a*√(1+u^2))*exp (a*u))^(multiplicity x z)*
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote t₀ (x i-z)))
```

**`UnivariateML.NIGCollapse.third_large_contact_likelihood`**

The corresponding product formula holds in the positive infinite-parameter offset regime. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem third_large_contact_likelihood {ι : Type*} {l : Filter ι}
    {n : ℕ} (x : Fin n → ℝ) {α δ t μ : ι → ℝ} {z w t₀ : ℝ}
    (hside : ∀ i, z ≤ x i) (hm : n = 3*multiplicity x z) (hw : 0 < w)
    (hα : Tendsto α l atTop) (hA : Tendsto (fun k ↦ α k*δ k) l atTop)
    (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hμ : Tendsto μ l (𝓝 z)) (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (hw' : Tendsto (fun k ↦ (z-μ k)/(α k*(δ k)^2)) l (𝓝 w))
    (hδpos : ∀ᶠ k in l, 0 < δ k) :
    Tendsto (fun k ↦ likelihood x (α k) (α k-t k) (δ k) (μ k)) l
      (𝓝 ((√(1/(2*π*w^3))*exp (-(1/(2*w))))^(multiplicity x z)*
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote t₀ (x i-z)))
```

**`UnivariateML.NIGContactPeak.jensen_scalar_bound`**

The one-third peak polynomial and exponential envelope is bounded by the explicit maximum from the written proof. [NIGContactPeak.lean](../../lean/UnivariateML/Family/NIGContactPeak.lean)

```lean
theorem jensen_scalar_bound {S V : ℝ} (hS₁ : 1 ≤ S) (hS₂ : S ≤ 2) (hV : 0 < V) :
    (S*V)^3*exp (-2*V)*(1+3*(2-S)/(4*V)) ≤ 27*exp (-3)
```

**`UnivariateML.NIGContactPeak.finite_peak_upper`**

Every finite-parameter peak factor, with either sign of the offset, satisfies the free-location upper bound. [NIGContactPeak.lean](../../lean/UnivariateML/Family/NIGContactPeak.lean)

```lean
theorem finite_peak_upper {a : ℝ} (ha : 0 < a) (u : ℝ) :
    finitePeak a u ≤ √(27*exp (-3)/(2*π))
```

**`UnivariateML.NIGContactPeak.large_peak_upper`**

The infinite-parameter peak factor has the same upper bound on the positive offset branch. [NIGContactPeak.lean](../../lean/UnivariateML/Family/NIGContactPeak.lean)

```lean
theorem large_peak_upper {w : ℝ} (hw : 0 < w) :
    √(1/(2*π*w^3))*exp (-(1/(2*w))) ≤ √(27*exp (-3)/(2*π))
```

**`UnivariateML.NIGContactPeak.held_contact_unique_root`**

There is a single positive solution of the held-contact root equation, in the interval (1, 2), and it strictly maximizes the held-contact factor. [NIGContactPeak.lean](../../lean/UnivariateML/Family/NIGContactPeak.lean)

```lean
theorem held_contact_unique_root :
    ∃ a ∈ Ioo (1:ℝ) 2, a*K0 a/K1 a = 1 ∧
      (∀ b > 0, b*K0 b/K1 b = 1 → b = a) ∧
      ∀ b > 0, b ≠ a → b^2*K1 b/π < a^2*K1 a/π
```

**`UnivariateML.NIGCollapse.sharp_third_contact_path`**

The free-location path from the escape proof approaches the exact one-third value at zero remote decay. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem sharp_third_contact_path {n : ℕ} (x : Fin n → ℝ) {z : ℝ}
    (hside : ∀ i, z ≤ x i) (hm : n = 3*multiplicity x z) :
    (∀ᶠ a : ℝ in atTop, 0 < (a⁻¹)^2 ∧ |a^3-a⁻¹| < a^3) ∧
    Tendsto (fun a : ℝ ↦ likelihood x (a^3) (a^3-a⁻¹) ((a⁻¹)^2) (z-a⁻¹/3))
      atTop (𝓝 ((√(27*exp (-3)/(2*π)))^(multiplicity x z)*
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote 0 (x i-z)))
```

**`UnivariateML.NIGCollapse.held_third_contact_path`**

The fixed-location path reaches the displayed one-third value for each positive a, including the unique maximizing root. [NIGCollapse.lean](../../lean/UnivariateML/Family/NIGCollapse.lean)

```lean
theorem held_third_contact_path {n : ℕ} (x : Fin n → ℝ) {z a : ℝ}
    (hside : ∀ i, z ≤ x i) (hm : n = 3*multiplicity x z) (ha : 0 < a) :
    (∀ᶠ r : ℝ in atTop, 0 < (a*r)⁻¹ ∧ |a^2*r-r⁻¹| < a^2*r) ∧
    Tendsto (fun r : ℝ ↦ likelihood x (a^2*r) (a^2*r-r⁻¹) ((a*r)⁻¹) z)
      atTop (𝓝 ((a^2*K1 a/π)^(multiplicity x z)*
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote 0 (x i-z)))
```

### 5–6. Derivative and continuity lemmas for the Bessel factors

**`UnivariateML.NIGBessel.scaled_hasDerivAt`**

Differentiation under the Laplace integral gives the derivative at each positive argument. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem scaled_hasDerivAt {z : ℝ} (hz : 0 < z) : HasDerivAt scaled (slope z) z
```

**`UnivariateML.NIGBessel.slope_continuousWithinAt`**

The derivative integral varies continuously down to zero from the right. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem slope_continuousWithinAt {z : ℝ} (hz : 0 ≤ z) :
    ContinuousWithinAt slope (Ici 0) z
```

**`UnivariateML.NIGBessel.slope_at_zero`**

The derivative integral evaluates to one at zero. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem slope_at_zero : slope 0 = 1
```

**`UnivariateML.NIGBessel.slope_bounds`**

The derivative integral is positive and bounded above by the scaled order-one factor divided by twice its argument. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem slope_bounds {z : ℝ} (hz : 0 < z) : 0 < slope z ∧ slope z ≤ scaled z/(2*z)
```

**`UnivariateML.NIGBessel.scaled_mono`**

The scaled order-one integral is nondecreasing on the nonnegative half-line. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem scaled_mono : MonotoneOn scaled (Ici 0)
```

**`UnivariateML.NIGBessel.slope_antitone`**

The derivative integral is nonincreasing on that half-line. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem slope_antitone : AntitoneOn slope (Ici 0)
```

**`UnivariateML.NIGBessel.scaled_sub_slope`**

Integration by parts expresses the difference of the order-one factor and its derivative as the argument times the scaled order-zero integral. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem scaled_sub_slope {z : ℝ} (hz : 0 < z) :
    scaled z - slope z = z*scaledK0 z
```

**`UnivariateML.NIGBessel.scaled_zero`**

The scaled order-one integral equals one at zero. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem scaled_zero : scaled 0 = 1
```

**`UnivariateML.NIGBessel.scaled_continuousOn`**

The scaled order-one integral is continuous on the closed nonnegative half-line. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem scaled_continuousOn : ContinuousOn scaled (Ici 0)
```

**`UnivariateML.NIGBessel.scaled_right_derivative`**

The scaled order-one integral has right derivative one at zero, which supplies the Cauchy inward gain. [NIGBessel.lean](../../lean/UnivariateML/Generic/NIGBessel.lean)

```lean
theorem scaled_right_derivative : HasDerivWithinAt scaled 1 (Ioi 0) 0
```

### 6. Regular faces, inward improvements and attainment

**`UnivariateML.NIGFaces.bounded_shape_face`**

At positive limiting scale, the density is continuous up to finite shape and tilt on the boundary. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem bounded_shape_face {ι : Type*} {l : Filter ι} {α β δ y : ι → ℝ}
    {a b d u : ℝ} (ha : 0 ≤ a) (hd : 0 < d)
    (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 b))
    (hδ : Tendsto δ l (𝓝 d)) (hy : Tendsto y l (𝓝 u))
    (hcone : ∀ᶠ k in l, 0 ≤ α k) :
    Tendsto (fun k ↦ density (α k) (β k) (δ k) (y k)) l (𝓝 (density a b d u))
```

**`UnivariateML.NIGFaces.cauchy_face`**

Shape approaching zero in the open cone gives the Cauchy limit at positive limiting scale. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem cauchy_face {ι : Type*} {l : Filter ι} {α β δ y : ι → ℝ}
    {d u : ℝ} (hd : 0 < d) (hα : Tendsto α l (𝓝 0))
    (hδ : Tendsto δ l (𝓝 d)) (hy : Tendsto y l (𝓝 u))
    (hcone : ∀ᶠ k in l, |β k| < α k) :
    Tendsto (fun k ↦ density (α k) (β k) (δ k) (y k)) l (𝓝 (cauchyDensity d u))
```

**`UnivariateML.NIGFaces.skew_cauchy_face`**

Shape approaching a positive value and tilt approaching either signed boundary gives the corresponding skew-Cauchy density. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem skew_cauchy_face {ι : Type*} {l : Filter ι} {α β δ y : ι → ℝ}
    {a d u s : ℝ} (ha : 0 < a) (hd : 0 < d) (hs : s = 1 ∨ s = -1)
    (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 (s*a)))
    (hδ : Tendsto δ l (𝓝 d)) (hy : Tendsto y l (𝓝 u))
    (hcone : ∀ᶠ k in l, 0 ≤ α k) :
    Tendsto (fun k ↦ density (α k) (β k) (δ k) (y k)) l
      (𝓝 (prefactor a d (q d u)*exp (-(a*q d u-s*a*u))))
```

**`UnivariateML.NIGNormalFace.normal_escaping_radius_face`**

At diverging radius and convergent positive curvature and finite center, the penalty and normalized Bessel factor give the normal density. [NIGNormalFace.lean](../../lean/UnivariateML/Family/NIGNormalFace.lean)

```lean
theorem normal_escaping_radius_face {ι : Type*} {l : Filter ι}
    {α β δ μ c : ι → ℝ} {κ₀ c₀ : ℝ} (hk₀ : 0 < κ₀) (x : ℝ)
    (hQ : Tendsto (fun j ↦ q (δ j) (μ j)) l atTop)
    (hκ : Tendsto (fun j ↦ α j*(δ j)^2/(q (δ j) (μ j))^3) l (𝓝 κ₀))
    (hc : Tendsto c l (𝓝 c₀))
    (hparam : ∀ᶠ j in l, 0 < δ j ∧ |β j| < α j ∧
      β j = α j*(c j-μ j)/q (δ j) (c j-μ j)) :
    Tendsto (fun j ↦ density (α j) (β j) (δ j) (x-μ j)) l
      (𝓝 (√(κ₀/(2*π))*exp (-(κ₀*(x-c₀)^2/2))))
```

**`UnivariateML.NIGFaces.scaled_face_vanish_at_pole`**

When h divided by residual radius diverges and the square-root tilt term stays finite, the exponential dominates the pole. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem scaled_face_vanish_at_pole {ι : Type*} {l : Filter ι} {α β δ y : ι → ℝ}
    {G : ℝ}
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k)
    (hr : Tendsto (fun k ↦ α k*(δ k)^2/q (δ k) (y k)) l atTop)
    (hg : Tendsto (fun k ↦ δ k*√((α k)^2-(β k)^2)) l (𝓝 G)) :
    Tendsto (fun k ↦ α k*(δ k)^2*density (α k) (β k) (δ k) (y k)) l (𝓝 0)
```

**`UnivariateML.NIGFaces.scaled_face_vanish_at_infinite_offset`**

When h divided by residual radius tends to zero, the normalized peak vanishes by the prefactor bound. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem scaled_face_vanish_at_infinite_offset {ι : Type*} {l : Filter ι}
    {α β δ y : ι → ℝ}
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k)
    (hr : Tendsto (fun k ↦ α k*(δ k)^2/q (δ k) (y k)) l (𝓝 0)) :
    Tendsto (fun k ↦ α k*(δ k)^2*density (α k) (β k) (δ k) (y k)) l (𝓝 0)
```

**`UnivariateML.NIGFaces.regular_ig_face`**

The regular side chart gives IG or Lévy on the favored side and zero at or beyond the threshold, including when location moves. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem regular_ig_face {ι : Type*} {l : Filter ι} {α δ t y : ι → ℝ}
    {h₀ t₀ d : ℝ} (hh₀ : 0 < h₀) (hα : Tendsto α l atTop)
    (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 h₀)) (hy : Tendsto y l (𝓝 d))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |α k-t k| < α k) :
    Tendsto (fun k ↦ density (α k) (α k-t k) (δ k) (y k)) l (𝓝 (igDensity h₀ t₀ d))
```

**`UnivariateML.NIGFaces.ig_face_path`**

An explicit open-cone path approaches a regular threshold IG density. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem ig_face_path {h t : ℝ} (hh : 0 < h) (ht : 0 < t) (y : ℝ) :
    (∀ᶠ a : ℝ in atTop, 0 < √(h/a) ∧ |a-t| < a) ∧
    Tendsto (fun a : ℝ ↦ density a (a-t) (√(h/a)) y) atTop (𝓝 (igDensity h t y))
```

**`UnivariateML.NIGFaces.levy_improves`**

Giving the Lévy face a small positive IG rate raises its density at each strictly supported observation. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem levy_improves {h y : ℝ} (hh : 0 < h) (hy : 0 < y) :
    ∀ᶠ ε : ℝ in 𝓝[>] 0, igDensity h 0 y < igDensity h (ε^2) y
```

**`UnivariateML.NIGFaces.levy_likelihood_improves`**

For any nonempty sample, there is a finite NIG point above the Lévy likelihood at fixed threshold. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem levy_likelihood_improves {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (μ : ℝ) {h : ℝ} (hh : 0 < h) :
    ∃ α β δ : ℝ, 0 < δ ∧ |β| < α ∧
      (∏ i, igDensity h 0 (x i-μ)) < likelihood x α β δ μ
```

**`UnivariateML.NIGFaces.skew_cauchy_improves_free_tilt`**

At fixed positive shape, retreating from the positive skew-Cauchy tilt strictly improves the density. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem skew_cauchy_improves_free_tilt {a δ : ℝ} (ha : 0 < a) (hδ : 0 < δ) (y : ℝ) :
    ∀ᶠ ε : ℝ in 𝓝[>] 0, |a-ε^2| < a ∧ density a a δ y < density a (a-ε^2) δ y
```

**`UnivariateML.NIGFaces.skew_cauchy_improves_fixed_tilt`**

At fixed tilt, increasing shape strictly improves the density for small enough steps. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem skew_cauchy_improves_fixed_tilt {a δ : ℝ} (ha : 0 < a) (hδ : 0 < δ) (y : ℝ) :
    ∀ᶠ ε : ℝ in 𝓝[>] 0, |a| < a+ε^2 ∧ density a a δ y < density (a+ε^2) a δ y
```

**`UnivariateML.NIGFaces.skew_cauchy_likelihood_improves`**

Each compatible skew-Cauchy retreat strictly improves the likelihood, in both orientations and with ties allowed. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem skew_cauchy_likelihood_improves {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (μ : ℝ) {a δ s : ℝ} (ha : 0 < a) (hδ : 0 < δ) (hs : s = 1 ∨ s = -1) :
    ∀ᶠ ε : ℝ in 𝓝[>] 0,
      (|s*(a-ε^2)| < a ∧ likelihood x a (s*a) δ μ < likelihood x a (s*(a-ε^2)) δ μ) ∧
      (|s*a| < a+ε^2 ∧ likelihood x a (s*a) δ μ < likelihood x (a+ε^2) (s*a) δ μ)
```

**`UnivariateML.NIGFaces.cauchy_improves`**

A small positive shape at zero tilt strictly raises the density above the Cauchy value. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem cauchy_improves {δ : ℝ} (hδ : 0 < δ) (y : ℝ) :
    ∀ᶠ ε : ℝ in 𝓝[>] 0, cauchyDensity δ y < density ε 0 δ y
```

**`UnivariateML.NIGFaces.cauchy_likelihood_improves`**

One sufficiently small inward shape works simultaneously for every observation in a nonempty sample. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem cauchy_likelihood_improves {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (μ : ℝ) {δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ ε : ℝ in 𝓝[>] 0, 0 < ε ∧
      (∏ i, cauchyDensity δ (x i-μ)) < likelihood x ε 0 δ μ
```

**`UnivariateML.NIGFaces.compact_superlevel_attainment_iff`**

If all strict superlevels above the reachable boundary bound are compact, a feasible point tying or exceeding the boundary bound exists exactly when the interior maximum exists. [NIGFaces.lean](../../lean/UnivariateML/Family/NIGFaces.lean)

```lean
theorem compact_superlevel_attainment_iff {Θ : Type*} [TopologicalSpace Θ]
    (L : Θ → ℝ) (D : Set Θ) (b : ℝ)
    (hD : D.Nonempty) (hL : ContinuousOn L D)
    (hreach : b ≤ sSup (L '' D))
    (hK : ∀ c > b, IsCompact {θ ∈ D | c ≤ L θ}) :
    (∃ θ ∈ D, IsMaxOn L D θ) ↔ ∃ θ ∈ D, b ≤ L θ
```
