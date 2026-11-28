# Lean discrete likelihood pass 7

TASK-546 · 2026-11-28 · Base revision `a3728500`

Four target rows have joined statements at the requested mathematical scope. The other twelve have open entries below. The atlas fragment leaves coverage blank for independent review. I formalized mathematical comparisons and maximizing sets. I did not formalize quantifier-elimination, polynomial root-isolation, or algebraic-number algorithms. [Atlas fragment](../existence-atlas/lean-map.d/lean-disc7.csv)

## Results and effort by target

| Family | Held | Question | Result and proof effort |
| --- | --- | --- | --- |
| bbinom | all free | criterion | **Open.** Joined the all-zero and positive-constant cases, mixed binary and mixed endpoints, and both directions of the underdispersed comparison. Used the binomial profile limit to bound the supremum from below by Poisson. The growing-size upper bound in the equidispersed and overdispersed cases still needs joint count-mass normalization and compactness. Excluding finite equality at Poisson also needs algebraicity of the fitted fixed-size height and transcendence of the Poisson height. |
| bbinom | all free | failure | **Open.** The checked zero-data path allows size to grow while the size-zero ray attains the same height. Prior fixed-size results give the binomial, mixture and both endpoint traces. The growing-size proof still needs the positive-mass subsequence classification for moving alpha, including the normalization of the negative-binomial and Poisson limits and exclusion of defective traces on positive-count data. |
| bbinom | all free | uniqueness | **Open.** Recovered the entire underdispersed maximizing set by the strict cutoff and a weak comparison against the best binomial. This retains every prefix tie. The earlier exact separated-peak witness remains available. Missing are the finite algebraic conditional candidate lists and the exterior cutoff after a strict witness or a strictly losing Poisson tail. |
| bbinom | alpha | uniqueness | **Open.** Restricted the joint saturated fits to any positive alpha and recovered the zero ray and binary singleton. The earlier rational extension gives the input for integer holds. The decomposition of its continuous-size supremum into monotone and constant intervals, exact comparison at the NB face, and the gamma-ratio expansion and uniform remainder controlling the general held-shape tail remain open. The generic quadratic optimization lemma checks the profiling correction once the expansion holds uniformly on the required displacement domain. |
| bbinom | size | criterion | **Checked.** Joined the compatible size-zero, size-one and size-at-least-two branches into the same equivalence, with the full explicit maximizing ridges at sizes zero and one. |
| bbinom | size | failure | **Checked.** Joined the strictly better binomial at nonpositive dispersion, the two endpoint atoms, and the mixed-endpoint supremum. The same statement proves the size-one exclusion equivalence and the attained flat size-zero branch. |
| bbinom | size | uniqueness | **Open.** The new held-size criterion gives both shape ridges. The prior polynomial argmax identifies the entire set by a quantified comparison. The analytic conditional mean chart, isolated algebraic stationary candidates, and the curvature arguments through size eight and on the larger endpoint-rich class still need formalization. |
| bnbinom | all free | criterion | **Open.** Proved the zero branch, transport of canonical winners, all three labeled stationarity conditions on the seam, and the lower bound on the unrestricted supremum from each NB and Poisson law. The converse still needs an exhaustive upper bound on escaping sequences against the optimized face. The sign collars that give a compact stationary-height comparison at the active face are also open. |
| bnbinom | all free | failure | **Open.** Joined the strict all-zero supremum with three countwise paths. Log-convexity of Gamma and the exact successive-cell ratios exclude positive count mass uniformly when either numerator shape vanishes. Recovery of NB and Poisson likelihood heights is checked. The remaining simultaneous shape escapes, their normalized limiting laws, and their comparison with the optimized NB or Poisson height need a joined proof. |
| bnbinom | all free | uniqueness | **Open.** Proved exact swap restoration, the strict adjacent-count supporting inequality away from the fitted mean, and the supporting-line argument for an abstract probability mixture. The latter assumes positive integrals and a positive-measure strict deficit. The family-specific identity with the law of the gamma-product intensity and the proof of the strict deficit for general passing samples remain open. The exact finite critical-point test also needs transcendence at its algebraic roots. |
| bnbinom | alpha | uniqueness | **Open.** Differentiated each diagonal Euler-product summand in the log first-cell-ratio coordinate and proved its derivative strictly increases. The summed score still needs local uniform derivative control or an equivalent strict convexity argument for the product limit. Off-diagonal improvement for binary data and the exact `(0,200)` tie are already checked in earlier files. The all-diagonal exclusion on the 500-count golden histogram needs a Lean replay. |
| bnbinom | beta | uniqueness | **Open.** Wrote the exact integer-hold argmax as a comparison of rational products with all ties retained. The same theorem includes the all-zero exclusion and a weak comparison to the optimized fixed-size NB face on positive-count data. Finiteness of the general-hold stationary list under the strict conditions and the uniform quadratic coefficient and remainder at relative equidispersion remain open. |
| bnbinom | size | uniqueness | **Open.** The integer-hold theorem gives the entire maximizing set in both symmetric charts, with the same face comparison and zero branch. The missing held-beta stationary-list and uniform second-order arguments also prevent the full size-hold statement. |
| cmb | all free | uniqueness | **Checked.** Joined constants, mixed binary, excluded pair supports and the identifiable conditional comparisons. On full support, matched normalized frequencies to the actual sample likelihood and excluded every larger size by the mass it assigns outside the observed cells. Proved the size-two and size-three tests and the rational prime-exponent test in the same statement. |
| cmb | nu | uniqueness | **Checked.** Joined the finite set of algebraic profile heights, algebraic positive odds and unique conditional probabilities at interior means, retention of every co-winner, endpoint constants, the minimal feasible size at zero, and the exact first real crossing for `(7,8,13)`. |
| dgamma | all free | uniqueness | **Open.** Joined the constant and adjacent-cell exclusion to an argmax characterization conditional on analytic score and compact root confinement. Proved the fixed-zero-fraction arithmetic trace limit and the generic Schur complement and stationary uniqueness implications. The actual Gamma-cell nuisance-rate analyticity, the actual differentiated tail signs, and the covariance bound linking the statistical trace to the two-cell arithmetic expression remain open. The earlier uniform rectangle bound is arithmetic. |

The criterion and failure comparisons use log heights for beta-binomial and use either probability products or the labeled log objective for beta-negative-binomial as indicated in each statement. The beta-negative-binomial recovery theorem bounds every finite-likelihood upper bound from below. The converse would require exhaustion of joint escapes. The CMB cap is a parameter in Lean and can be specialized to the supported cap. The dgamma arithmetic result supplies the eventual inequality for each fixed zero fraction. Turning that inequality into a likelihood uniqueness certificate requires the covariance bound described above.

I found no new mathematical contradiction in the targeted written claims. At integer held alpha, the written beta-binomial decomposition permits constant intervals and an entire constant integer ray. A finite description of such a set can represent infinitely many winners. [Criterion proofs](2026-11-27-crit-open-math-report.md) · [Uniqueness proofs](2026-11-27-uniq-discrete-math-report.md) · [Coverage review](2026-11-28-atlas-coverage7-report.md)

## Verification

- All six new modules passed the specified `lake env lean` check on the workstation.
- The cold baseline `lake build` passed with **8,898 jobs**. The final build with all six temporary imports passed with **8,910 jobs** and nonfatal linter warnings. The temporary imports were removed and `git diff --exit-code dev/lean/UnivariateML.lean` passed.
- `python3 dev/tools/existence_atlas.py --check` passed with the 25-entry fragment. The source declarations contain no placeholders or native decision proofs.

## Checked statements

### `UnivariateML.D7BBinom.held_size_criterion`

`bbinom` · `size` · criterion. Gives the exact compatible held-size attainment criterion and the complete zero-size and mixed-binary shape ridges. [Lean source](../../lean/UnivariateML/Family/D7BBinom.lean#L30)

```lean
theorem held_size_criterion {m n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ m) :
    let L := fun q : ℝ × ℝ ↦ logLik m x q.1 q.2
    ((∃ q ∈ domain, IsMaxOn L domain q) ↔
      m = 0 ∨ (m = 1 ∧ (∃ i, x i = 0) ∧ ∃ i, x i = 1) ∨
        (2 ≤ m ∧ (∃ i, 0 < x i ∧ x i < m) ∧
          (m : ℝ) * proportion m x * (1 - proportion m x) < variance x)) ∧
    (m = 0 → ∀ q ∈ domain, IsMaxOn L domain q) ∧
    (m = 1 → (∃ i, x i = 0) → (∃ i, x i = 1) →
      ∀ q ∈ domain, IsMaxOn L domain q ↔ q.1 / (q.1 + q.2) = proportion m x)
```

### `UnivariateML.D7BBinom.held_size_failure`

`bbinom` · `size` · failure. Identifies the excluded binomial, point, and endpoint-mixture heights, and gives the complete size-one failure and size-zero flat branches. [Lean source](../../lean/UnivariateML/Family/D7BBinom.lean#L56)

```lean
theorem held_size_failure {m n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ m) :
    let L := fun q : ℝ × ℝ ↦ logLik m x q.1 q.2
    let Excluded := fun v ↦ IsLUB (L '' domain) v ∧ ∀ q ∈ domain, L q < v
    ((∃ i, 0 < x i ∧ x i < m) →
      variance x ≤ (m : ℝ) * proportion m x * (1 - proportion m x) →
      Excluded (binomialLogLik m x (proportion m x)) ∧
      Tendsto (fun s : ℝ ↦ logLik m x (proportion m x / s)
        ((1 - proportion m x) / s)) (𝓝[>] 0) (𝓝 (binomialLogLik m x (proportion m x)))) ∧
    (0 < m → (∀ i, x i = 0) → Excluded 0) ∧
    (0 < m → (∀ i, x i = m) → Excluded 0) ∧
    (2 ≤ m → (∀ i, x i = 0 ∨ x i = m) → (∃ i, x i = 0) → (∃ i, x i = m) →
      let y : Fin n → ℕ := fun i ↦ if x i = 0 then 0 else 1
      let p := proportion 1 y
      let B := binomialLogLik 1 y p
      Excluded B ∧
        Tendsto (fun s : ℝ ↦ logLik m x (p*s) ((1-p)*s)) (𝓝[>] 0) (𝓝 B)) ∧
    (m = 0 → ∀ q ∈ domain, L q = 0 ∧ IsMaxOn L domain q) ∧
    (m = 1 → ((¬ ∃ q ∈ domain, IsMaxOn L domain q) ↔
      (∀ i, x i = 0) ∨ (∀ i, x i = 1)))
```

### `UnivariateML.D7BBinom.all_free_criterion_branches`

`bbinom` · `all free` · criterion, uniqueness. Joins constants, mixed binary data, mixed endpoints, and the underdispersed cutoff comparison. [Lean source](../../lean/UnivariateML/Family/D7BBinom.lean#L119)

```lean
theorem all_free_criterion_branches {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    let Attains := ∃ q ∈ D, IsMaxOn L D q
    (∀ c : ℕ, (∀ i, x i = c) → (Attains ↔ c = 0) ∧
      ∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0) ∧
    ((∀ i, x i ≤ 1) → (∃ i, x i = 0) → (∃ i, x i = 1) →
      Attains ∧ ∀ q ∈ D, IsMaxOn L D q ↔
        q.1 = 1 ∧ q.2.1/(q.2.1+q.2.2) = proportion 1 x) ∧
    (∀ M : ℕ, 2 ≤ M → (∀ i, x i = 0 ∨ x i = M) →
      (∃ i, x i = 0) → (∃ i, x i = M) → ¬ Attains) ∧
    (∀ M : ℕ, (∃ i, x i = M) → (∃ i, 0 < x i ∧ x i < M) →
      variance x < mean x →
      (Attains ↔ ∃ q ∈ D, (q.1 : ℝ) < mean x ^ 2 / (mean x - variance x) ∧
        sSup (BinomialSize.profile x '' BinomialSize.feasible x) ≤ L q))
```

### `UnivariateML.D7BBinom.underdispersed_maximizers`

`bbinom` · `all free` · uniqueness. Retains every prefix maximizer at or above the best binomial height. [Lean source](../../lean/UnivariateML/Family/D7BBinom.lean#L158)

```lean
theorem underdispersed_maximizers {n M : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M)
    (hv : variance x < mean x) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    let cutoff := mean x ^ 2 / (mean x - variance x)
    let B := sSup (BinomialSize.profile x '' BinomialSize.feasible x)
    let C : Set (ℕ × ℝ × ℝ) := {q ∈ D | (q.1 : ℝ) < cutoff}
    ∀ q ∈ D, IsMaxOn L D q ↔ q ∈ C ∧ B ≤ L q ∧ IsMaxOn L C q
```

### `UnivariateML.D7BBinom.held_alpha_elementary_maximizers`

`bbinom` · `alpha` · uniqueness. Gives the all-zero ray, positive-constant empty set, and mixed-binary singleton at every positive held alpha. [Lean source](../../lean/UnivariateML/Family/D7BBinom.lean#L189)

```lean
theorem held_alpha_elementary_maximizers {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    {a : ℝ} (ha : 0 < a) :
    let D : Set (ℕ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ 0 < q.2}
    let L := fun q : ℕ × ℝ ↦ logLik q.1 x a q.2
    ((∀ i, x i = 0) → ∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0) ∧
    (∀ c > 0, (∀ i, x i = c) → ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
    ((∀ i, x i ≤ 1) → (∃ i, x i = 0) → (∃ i, x i = 1) →
      (∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 1 ∧ a/(a+q.2) = proportion 1 x) ∧
      ∃! q, q ∈ D ∧ IsMaxOn L D q)
```

### `UnivariateML.D7BBinom.all_zero_growing_escape`

`bbinom` · `all free` · failure, uniqueness. Gives all zero-data winners and a growing-size path to the same likelihood. [Lean source](../../lean/UnivariateML/Family/D7BBinom.lean#L235)

```lean
theorem all_zero_growing_escape {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hz : ∀ i, x i = 0) {a : ℝ} (ha : 0 < a) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    IsLUB (L '' D) 0 ∧
      (∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0) ∧
      Tendsto (fun N : ℕ ↦ exp (L (N,a,((N : ℝ)+1)^2))) atTop (𝓝 1)
```

### `UnivariateML.D7BBinom.poisson_height_le_upper_bound`

`bbinom` · `all free` · criterion, failure. Shows that the fitted Poisson height is a lower bound on the unrestricted supremum by successive binomial limits. [Lean source](../../lean/UnivariateML/Family/D7BBinom.lean#L259)

```lean
theorem poisson_height_le_upper_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hμ : 0 < mean x) {C : ℝ}
    (hC : ∀ (N : ℕ), (∀ i, x i ≤ N) → ∀ a > 0, ∀ b > 0, logLik N x a b ≤ C) :
    BinomialSize.poissonLogLik x ≤ C
```

### `UnivariateML.D7BNBinom.all_free_zero_failure`

`bnbinom` · `all free` · criterion, failure. Gives the excluded all-zero supremum and three pointwise recovery paths. [Lean source](../../lean/UnivariateML/Family/D7BNBinom.lean#L30)

```lean
theorem all_free_zero_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i = 0) :
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ × ℝ ↦ exp (logLikelihood x q.1 q.2.1 q.2.2)
    IsLUB (L '' D) 1 ∧ (∀ q ∈ D, L q < 1) ∧
      ∀ (k : ℕ) (r a b : ℝ), 0 < r → 0 < a → 0 < b →
        let m := Discrete5BNBinom.countMass k
        let z : ℝ := if k = 0 then 1 else 0
        Tendsto (fun t ↦ m t a b) (𝓝[>] 0) (𝓝 z) ∧
        Tendsto (fun t ↦ m r a t) (𝓝[>] 0) (𝓝 z) ∧
        Tendsto (fun t ↦ m r t b) atTop (𝓝 z)
```

### `UnivariateML.D7BNBinom.all_free_face_lower_bounds`

`bnbinom` · `all free` · criterion, failure. Shows that the unrestricted likelihood supremum is at least every NB and Poisson face height. [Lean source](../../lean/UnivariateML/Family/D7BNBinom.lean#L47)

```lean
theorem all_free_face_lower_bounds {n : ℕ} (x : Fin n → ℕ) {H : ℝ}
    (hH : ∀ r > 0, ∀ a > 0, ∀ b > 0,
      (∏ i, Base8bBNBinom.gammaMass (x i) r a b) ≤ H) :
    (∀ b > 0, ∀ p ∈ Ioo (0 : ℝ) 1, (∏ i, Base8bBNBinom.faceMass (x i) b p) ≤ H) ∧
      ∀ μ > 0, (∏ i, exp (-μ)*μ^(x i)/(x i).factorial) ≤ H
```

### `UnivariateML.D7BNBinom.canonical_maximizers`

`bnbinom` · `all free` · uniqueness. Transports the full argmax between canonical and labeled charts and identifies precisely when the swap fixes a winner. [Lean source](../../lean/UnivariateML/Family/D7BNBinom.lean#L113)

```lean
theorem canonical_maximizers {n : ℕ} (x : Fin n → ℕ) :
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let C : Set (ℝ × ℝ × ℝ) := {q ∈ D | q.1 ≤ q.2.2}
    let L := fun q : ℝ × ℝ × ℝ ↦ logLikelihood x q.1 q.2.1 q.2.2
    let swap := fun q : ℝ × ℝ × ℝ ↦ (q.2.2,q.2.1,q.1)
    (∀ q ∈ D, IsMaxOn L D q ↔
      ∃ c ∈ C, IsMaxOn L C c ∧ (q = c ∨ q = swap c)) ∧
    (∀ c ∈ C, swap c = c ↔ c.1 = c.2.2)
```

### `UnivariateML.D7BNBinom.canonical_stationary`

`bnbinom` · `all free` · criterion. Gives all three labeled stationarity conditions at every canonical winner, including the seam. [Lean source](../../lean/UnivariateML/Family/D7BNBinom.lean#L144)

```lean
theorem canonical_stationary {n : ℕ} (x : Fin n → ℕ)
    {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) (hle : r ≤ b)
    (hm : IsMaxOn
      (fun q : ℝ × ℝ × ℝ ↦ logLikelihood x q.1 q.2.1 q.2.2)
      {q ∈ Ioi (0 : ℝ) ×ˢ Ioi 0 ×ˢ Ioi 0 | q.1 ≤ q.2.2} (r,a,b)) :
    deriv (fun t ↦ logLikelihood x t a b) r = 0 ∧
      deriv (fun t ↦ logLikelihood x r t b) a = 0 ∧
      deriv (fun t ↦ logLikelihood x r a t) b = 0
```

### `UnivariateML.D7BNBinom.small_numerator_mass_bound`

`bnbinom` · `all free` · failure. Uniformly bounds every fixed positive count mass by either small numerator shape. [Lean source](../../lean/UnivariateML/Family/D7BNBinom.lean#L199)

```lean
theorem small_numerator_mass_bound {k : ℕ} (hk : 0 < k) {r a b : ℝ}
    (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) :
    (r ≤ 1 → Base8bBNBinom.gammaMass k r a b ≤ r) ∧
      (b ≤ 1 → Base8bBNBinom.gammaMass k r a b ≤ b)
```

### `UnivariateML.D7BNBinom.adjacent_poisson_support`

`bnbinom` · `all free` · uniqueness. Proves the supporting inequality for adjacent counts and positive constants, with strict inequality away from the mean at positive rates. [Lean source](../../lean/UnivariateML/Family/D7BNBinom.lean#L235)

```lean
theorem adjacent_poisson_support (j : ℕ) {w : ℝ} (hw : w ∈ Icc 0 1)
    (hμ : 0 < (j : ℝ) + w) :
    let μ := (j : ℝ) + w
    let F := fun t ↦ exp (μ-t) * (t/μ)^j * (1-w+w*(t/μ))
    (∀ t ≥ 0, F t ≤ 1) ∧ (∀ t > 0, t ≠ μ → F t < 1)
```

### `UnivariateML.D7BNBinom.poisson_mixture_support`

`bnbinom` · `all free` · uniqueness. Proves strict Poisson preference for a mixture under the supporting inequality and a positive-measure strict deficit. [Lean source](../../lean/UnivariateML/Family/D7BNBinom.lean#L292)

```lean
theorem poisson_mixture_support {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (μ : ℝ) (ν : Measure ℝ) [IsProbabilityMeasure ν] :
    let Q := fun (i : Fin n) (t : ℝ) ↦ exp (μ-t) * (t/μ)^(x i)
    let D := fun t ↦ (∑ i, Q i t)/n
    (∀ i, Integrable (Q i) ν) →
    (∀ i, 0 < ∫ t, Q i t ∂ν) →
    (∀ᵐ t ∂ν, D t ≤ 1) →
    0 < ν {t | D t < 1} →
    ∑ i, log (∫ t, Q i t ∂ν) < 0
```

### `UnivariateML.D7BNBinom.diagonal_summand_score`

`bnbinom` · `alpha` · uniqueness. Computes the diagonal Euler-product summand score in the log ratio chart and proves its strict increase. [Lean source](../../lean/UnivariateML/Family/D7BNBinom.lean#L327)

```lean
theorem diagonal_summand_score {a c : ℝ} (ha : 0 < a) (hc : 0 < c) :
    let g := fun t : ℝ ↦ log (1+t^2/(c*(c+2*t)))
    let h := fun t : ℝ ↦ log (t^2/(a+2*t))
    let D := fun t : ℝ ↦ t/(c+t)*(t/(c+2*t))*((a+2*t)/(a+t))
    (∀ t > 0, 0 < deriv h t ∧ deriv g t / deriv h t = D t) ∧
    StrictMonoOn D (Ioi 0)
```

### `UnivariateML.D7BNBinom.integer_held_size_beta_maximizers`

`bnbinom` · `beta` and `size` · uniqueness. Characterizes both integer-hold argmax sets by the same exact rational comparison, with the zero branch and weak comparison to the NB face. [Lean source](../../lean/UnivariateML/Family/D7BNBinom.lean#L396)

```lean
theorem integer_held_size_beta_maximizers {n B : ℕ} (hn : 0 < n) (hB : 0 < B)
    (x : Fin n → ℕ) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi 0
    let Q := fun (q : ℝ × ℝ) (k : ℕ) ↦
      ((∏ j ∈ Finset.range B, (q.2 + j)) /
        (∏ j ∈ Finset.range B, (q.2 + q.1 + j))) *
      (((∏ j ∈ Finset.range k, (q.1+j)) *
        (∏ j ∈ Finset.range k, ((B : ℝ)+j))) /
        ((∏ j ∈ Finset.range k, (q.2+q.1+(B : ℝ)+j)) * k.factorial))
    let L := fun q : ℝ × ℝ ↦ ∏ i, Base8bBNBinom.gammaMass (x i) q.1 q.2 B
    let R := fun q : ℝ × ℝ ↦ ∏ i, Base8bBNBinom.gammaMass (x i) B q.2 q.1
    let F := ∏ i, Base8bBNBinom.faceMass (x i) B (NegBinomial.prob x B)
    (∀ q ∈ D, (IsMaxOn L D q ↔
      ∀ t ∈ D, (∏ i, Q t (x i)) ≤ ∏ i, Q q (x i)) ∧
      (IsMaxOn R D q ↔ ∀ t ∈ D, (∏ i, Q t (x i)) ≤ ∏ i, Q q (x i))) ∧
    ((∀ i, x i = 0) → (¬ ∃ q ∈ D, IsMaxOn L D q) ∧ (¬ ∃ q ∈ D, IsMaxOn R D q)) ∧
    ((∃ i, 0 < x i) →
      ((∃ q ∈ D, IsMaxOn L D q) ↔ ∃ q ∈ D, F ≤ L q) ∧
      ((∃ q ∈ D, IsMaxOn R D q) ↔ ∃ q ∈ D, F ≤ R q))
```

### `UnivariateML.D7CMB.held_dispersion_maximizers`

`cmb` · `nu` · uniqueness. Gives finite algebraic comparison, all tied fits, the constant branches, the smallest size at dispersion zero, and the first exact real crossing. [Lean source](../../lean/UnivariateML/Family/D7CMB.lean#L31)

```lean
theorem held_dispersion_maximizers {B n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let S : Set ℕ := {N | N ≤ B ∧ ∀ i, x i ≤ N}
    let D : Set (ℕ × ℝ) := {q | q.1 ∈ S ∧ q.2 ∈ Icc 0 1}
    let L := fun ν (q : ℕ × ℝ) ↦ sizeLikelihood x q.1 q.2 ν
    S.Finite ∧
    (∀ (d : ℕ), 0 < d → ∀ a : ℤ, ∃ H : ℕ → ℝ,
      (∀ N ∈ S, IsAlgebraic ℚ (H N) ∧
        (∃ p ∈ Icc 0 1, L ((a : ℝ)/d) (N,p) = H N) ∧
        ∀ p ∈ Icc 0 1, L ((a : ℝ)/d) (N,p) ≤ H N) ∧
      ∀ q ∈ D, IsMaxOn (L ((a : ℝ)/d)) D q ↔
        L ((a : ℝ)/d) q = H q.1 ∧ ∀ N ∈ S, H N ≤ H q.1) ∧
    (∀ (d : ℕ), 0 < d → ∀ (a : ℤ) (N : ℕ), N ∈ S →
      (∃ i, 0 < x i) → (∃ i, x i < N) →
      let ν := (a : ℝ)/d
      let w := fun k : Fin (N+1) ↦ exp (ν*height N k)
      let μ := (∑ i, (x i : ℝ))/n
      ∃ r > 0, IsAlgebraic ℚ r ∧
        (∑ k, ((k.val : ℝ)-μ)*w k*r^k.val) = 0 ∧
        ∀ p ∈ Icc (0 : ℝ) 1,
          IsMaxOn (fun q ↦ L ν (N,q)) (Icc 0 1) p ↔ p = r/(1+r)) ∧
    (∀ c : ℕ, c ≤ B → (∀ i, x i = c) → ∀ ν : ℝ, ∀ q ∈ D,
      IsMaxOn (L ν) D q ↔
        (q.1 = 0 ∧ c = 0) ∨ (q.2 = 0 ∧ c = 0) ∨ (q.2 = 1 ∧ q.1 = c)) ∧
    ((∀ i, x i ≤ B) → (∃ i, 0 < x i) →
      (∃ q ∈ D, IsMaxOn (L 0) D q) ∧
      ∀ q ∈ D, IsMaxOn (L 0) D q → q.1 = Finset.univ.sup x) ∧
    (∀ hB : 38 ≤ B,
      let y : Fin 3 → ℕ := ![7,8,13]
      let E : Set (ℕ × ℝ) := {q | q.1 ≤ B ∧ (∀ i, y i ≤ q.1) ∧ q.2 ∈ Icc 0 1}
      let F := fun ν (q : ℕ × ℝ) ↦ sizeLikelihood y q.1 q.2 ν
      let H := fun N ν ↦ sSup ((fun p ↦ sizeLikelihood y N p ν) '' Icc 0 1)
      let J := Finset.Icc 14 B
      let hJ : J.Nonempty := ⟨38,Finset.mem_Icc.mpr ⟨by decide,hB⟩⟩
      ∃ ν ∈ Ioo (0 : ℝ) 1,
        IsLeast {v ∈ Icc 0 1 | J.sup' hJ (fun N ↦ H N v) = H 13 v} ν ∧
        ∃ p, ∃ q ∈ E, 13 < q.1 ∧ (13,p) ∈ E ∧
          IsMaxOn (F ν) E (13,p) ∧ IsMaxOn (F ν) E q)
```

### `UnivariateML.D7CMB.full_support_saturation`

`cmb` · `all free` · uniqueness. Characterizes exact normalized mass matching by endpoint odds and interior frequency ratios. [Lean source](../../lean/UnivariateML/Family/D7CMB.lean#L107)

```lean
theorem full_support_saturation {M : ℕ} (hM : 0 < M) (f : ℕ → ℝ)
    (hf : ∀ j ≤ M, 0 < f j) {r : ℝ} (hr : 0 < r) (ν : ℝ) :
    let W := fun j : ℕ ↦ r^j * (M.choose j : ℝ)^ν
    (∀ j ≤ M, W j / (∑ k ∈ Finset.range (M+1), W k) =
      f j / (∑ k ∈ Finset.range (M+1), f k)) ↔
      r^M = f M / f 0 ∧
        ∀ j, 0 < j → j < M → (f j / f 0) / r^j = (M.choose j : ℝ)^ν
```

### `UnivariateML.D7CMB.saturated_maximizer`

`cmb` · `all free` · uniqueness. Shows that a saturated full-support histogram has exactly one winner in the positive-odds chart. [Lean source](../../lean/UnivariateML/Family/D7CMB.lean#L160)

```lean
theorem saturated_maximizer {M B : ℕ} (hM : 2 ≤ M) (hB : M ≤ B) (f : ℕ → ℝ)
    (hf : ∀ j ≤ M, 0 < f j) (hSum : ∑ j ∈ Finset.range (M+1), f j = 1)
    {r ν : ℝ} (hr : 0 < r)
    (hEnd : r^M = f M/f 0)
    (hInt : ∀ j, 0 < j → j < M → (f j/f 0)/r^j = (M.choose j : ℝ)^ν) :
    let D : Set (ℕ × ℝ × ℝ) := {q | M ≤ q.1 ∧ q.1 ≤ B ∧ 0 < q.2.1}
    let W := fun (q : ℕ × ℝ × ℝ) (j : ℕ) ↦ q.2.1^j * (q.1.choose j : ℝ)^q.2.2
    let P := fun q j ↦ W q j / (∑ k ∈ Finset.range (q.1+1), W q k)
    let L := fun q ↦ ∑ j ∈ Finset.range (M+1), f j * log (P q j)
    ∀ q ∈ D, IsMaxOn L D q ↔ q = (M,r,ν)
```

### `UnivariateML.D7CMB.saturation_small_sizes`

`cmb` · `all free` · uniqueness. Proves size-two saturation and the size-three cubic frequency test. [Lean source](../../lean/UnivariateML/Family/D7CMB.lean#L263)

```lean
theorem saturation_small_sizes {u v w : ℝ} (hu : 0 < u) (hv : 0 < v) (_hw : 0 < w) :
    (∃ r > 0, ∃ ν : ℝ, u = r * (2 : ℝ) ^ ν ∧ v = r^2) ∧
    ((∃ r > 0, ∃ ν : ℝ, u = r * (3 : ℝ) ^ ν ∧
      v = r^2 * (3 : ℝ) ^ ν ∧ w = r^3) ↔ (v/u)^3 = w)
```

### `UnivariateML.D7CMB.rational_saturation_prime_exponents`

`cmb` · `all free` · uniqueness. Gives an exact prime-exponent comparison for equality to a rational power. [Lean source](../../lean/UnivariateML/Family/D7CMB.lean#L296)

```lean
theorem rational_saturation_prime_exponents {u v C d a b : ℕ}
    (hu : 0 < u) (hv : 0 < v) (hC : 0 < C) (hd : 0 < d) :
    (u : ℝ)/v = (C : ℝ)^(((a : ℝ)-b)/d) ↔
      ∀ p, d*u.factorization p + b*C.factorization p =
        d*v.factorization p + a*C.factorization p
```

### `UnivariateML.D7CMB.all_free_maximizers`

`cmb` · `all free` · uniqueness. Joins all capped argmax branches with global saturation uniqueness, both small-size tests, and exact rational prime-exponent comparisons. [Lean source](../../lean/UnivariateML/Family/D7CMB.lean#L514)

```lean
theorem all_free_maximizers {n B : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let S : Set ℕ := {N | N ≤ B ∧ ∀ i, x i ≤ N}
    let P := Icc (0 : ℝ) 1 ×ˢ (univ : Set ℝ)
    let D : Set (ℕ × ℝ × ℝ) := {q | q.1 ∈ S ∧ q.2 ∈ P}
    let E : Set (ℕ × ℝ × ℝ) := {q | q.1 ≤ B ∧ q.2.1 ∈ Icc 0 1}
    let L := fun q : ℕ × ℝ × ℝ ↦ sizeLikelihood x q.1 q.2.1 q.2.2
    let Nonconstant := ∀ c : ℕ, ¬ ∀ i, x i = c
    let ExcludedPair := ∃ l u : ℕ, 2 ≤ u ∧ l < u ∧ (l = 0 ∨ u = l+1) ∧
      (∀ i, x i = l ∨ x i = u) ∧ (∃ i, x i = l) ∧ (∃ i, x i = u)
    (∀ c : ℕ, c ≤ B → (∀ i, x i = c) → ∀ q ∈ E,
      IsMaxOn L E q ↔
        (q.1 = 0 ∧ c = 0) ∨ (q.2.1 = 0 ∧ c = 0) ∨ (q.2.1 = 1 ∧ q.1 = c)) ∧
    (1 ≤ B → (∀ i, x i ≤ 1) → (∃ i, x i = 0) → (∃ i, x i = 1) →
      let z := (Finset.univ.filter fun i ↦ x i = 0).card
      let o := (Finset.univ.filter fun i ↦ x i = 1).card
      ∀ q ∈ E, IsMaxOn L E q ↔ q.1 = 1 ∧ q.2.1 = (o : ℝ)/(o+z)) ∧
    (S.Nonempty → ExcludedPair → ¬ ∃ q ∈ E, IsMaxOn L E q) ∧
    (Nonconstant → (∃ i, 2 ≤ x i) → ¬ ExcludedPair →
      ∃ best : ℕ → ℝ × ℝ,
        (∀ N ∈ S, ∀ q ∈ P, IsMaxOn (fun q : ℝ × ℝ ↦ L (N,q)) P q ↔ q = best N) ∧
        (∀ N ∈ S, best N ∈ P) ∧
        ∀ q ∈ D, IsMaxOn L D q ↔
          q.2 = best q.1 ∧ IsMaxOn (fun N ↦ L (N, best N)) S q.1) ∧
    (∀ M : ℕ, 2 ≤ M → M ≤ B → (∀ i, x i ≤ M) → (∀ j ≤ M, ∃ i, x i = j) →
      let count := fun j ↦ (Finset.univ.filter fun i ↦ x i = j).card
      let f := fun j ↦ (count j : ℝ)/n
      let Sat := fun r ν : ℝ ↦ 0 < r ∧ r^M = f M/f 0 ∧
        ∀ j, 0 < j → j < M → (f j/f 0)/r^j = (M.choose j : ℝ)^ν
      (∀ r ν, Sat r ν → ∀ q ∈ E, IsMaxOn L E q ↔ q = (M,r/(1+r),ν)) ∧
      (M = 2 → ∃ r ν, Sat r ν) ∧
      (M = 3 → ((∃ r ν, Sat r ν) ↔ (f 2/f 1)^3 = f 3/f 0)) ∧
      (∀ d : ℕ, 0 < d → ∀ (a b : ℕ) (r : ℝ), 0 < r → r^M = f M/f 0 →
        (Sat r (((a : ℝ)-b)/(d*(M : ℝ))) ↔
          ∀ j, 0 < j → j < M → ∀ p,
            d*(count j^M*count 0^j).factorization p + b*(M.choose j).factorization p =
            d*(count 0^M*count M^j).factorization p + a*(M.choose j).factorization p)))
```

### `UnivariateML.D7DGamma.all_free_maximizers_of_profile`

`dgamma` · `all free` · uniqueness. Excludes the nonattaining ranges and recovers the full finite argmax from a rate profile with analytic score and confined roots. [Lean source](../../lean/UnivariateML/Family/D7DGamma.lean#L27)

```lean
theorem all_free_maximizers_of_profile {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (R : ℝ → ℝ)
    (hR : (∃ i j, x i + 1 < x j) → ∀ a > 0,
      R a ∈ Ioi 0 ∧ IsMaxOn (likelihood x a) (Ioi 0) (R a))
    (hscore : (∃ i j, x i + 1 < x j) →
      let P := fun a ↦ likelihood x a (R a)
      AnalyticOnNhd ℝ (deriv P) (Ioi 0) ∧
        (∃ t > 0, deriv P t ≠ 0) ∧
        ∃ l > 0, ∃ u, ∀ t > 0, deriv P t = 0 → t ∈ Icc l u) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ ↦ likelihood x q.1 q.2
    let P := fun a ↦ likelihood x a (R a)
    (¬ (∃ i j, x i + 1 < x j) → ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
    ((∃ i j, x i + 1 < x j) →
      ∃ C : Set ℝ, C.Finite ∧
        ∀ q, (q ∈ D ∧ IsMaxOn L D q) ↔
          q.1 ∈ C ∧ q.2 = R q.1 ∧ IsMaxOn P C q.1)
```

### `UnivariateML.D7DGamma.two_cell_trace_limit`

`dgamma` · `all free` · uniqueness. Proves convergence of the two-cell arithmetic trace bound to the fixed zero fraction and eventual strictness below one. [Lean source](../../lean/UnivariateML/Family/D7DGamma.lean#L82)

```lean
theorem two_cell_trace_limit {w : ℝ} (hw : w ∈ Ioo 0 1) :
    let m := fun K : ℕ ↦ (1 - w) * (K : ℝ)
    let δ := fun K ↦ log (w + m K) - (1 - w) * log (K : ℝ)
    let A := fun K ↦ 1 / δ K
    let B := fun K : ℕ ↦ max |1 / (K : ℝ) - 1 / (m K + 1)|
      |1 / ((K : ℝ) + 1) - 1 / m K|
    let G := fun K ↦ (1 + (1 + A K)⁻¹ ^ 2) / 2
    let T := fun K ↦ (w + (A K ^ 2 / 4) * (1 - w) * B K ^ 2) / G K +
      A K / (4 * m K ^ 2)
    Tendsto T atTop (𝓝 w) ∧ ∀ᶠ K in atTop, T K < 1
```

### `UnivariateML.D7SecondOrder.profiled_error`

Held-shape second-order comparison. Completing the square preserves the uniform error bound when optimizing the rescaled nuisance displacement. [Lean source](../../lean/UnivariateML/Generic/D7SecondOrder.lean#L19)

```lean
theorem profiled_error {D : Set ℝ} {f : ℝ → ℝ}
    {F A B c I ε R : ℝ} (hI : 0 < I) (hc : c/I ∈ D)
    (uniform : ∀ t ∈ D, |f t-(F+A*ε+ε^2*(B+c*t-I*t^2/2))| ≤ R) :
    |sSup (f '' D)-(F+A*ε+ε^2*(B+c^2/(2*I)))| ≤ R
```

### `UnivariateML.D7Trace.schur_complement_neg`

Discretized-gamma trace criterion. The trace bound makes the standardized profiled curvature strictly negative. [Lean source](../../lean/UnivariateML/Generic/D7Trace.lean#L18)

```lean
theorem schur_complement_neg {v w c : ℝ} (hv : 0 ≤ v) (hw : 0 ≤ w)
    (hc : c^2 ≤ v*w) (htrace : v+w < 1) :
    v-1+c^2/(1-w) < 0
```

### `UnivariateML.D7Trace.stationary_unique_of_trace`

Discretized-gamma trace criterion. A negative upper tail and the stated trace-controlled derivative bound allow at most one positive stationary shape. [Lean source](../../lean/UnivariateML/Generic/D7Trace.lean#L34)

```lean
theorem stationary_unique_of_trace (P : ℝ → ℝ) {A : ℝ}
    (hupper : ∀ a ≥ A, 0 < a → deriv P a < 0)
    (hcurv : ∀ a ∈ Ioo 0 A, ∃ v w c s : ℝ,
      0 ≤ v ∧ 0 ≤ w ∧ c^2 ≤ v*w ∧ v+w < 1 ∧ 0 < s ∧
        HasDerivAt (deriv P) (s * (v-1+c^2/(1-w))) a) :
    {a ∈ Ioi (0 : ℝ) | deriv P a = 0}.Subsingleton
```
