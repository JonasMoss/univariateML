# AE15 fixed-count analytic incidence

TASK-568. Eight public family theorems cover eight of the fifteen masks. Five give the joined results below. Three establish additional branches or reductions with a specific remaining gap. Seven masks have open entries with no new public theorem.

## Verification

All six modules passed individual Lean checks on the workstation using the single-slot lock and `LEAN_NUM_THREADS=1`. The integrated workstation build temporarily imported all six modules into the root module. Lake reported `Build completed successfully (9088 jobs).` The root module was restored byte for byte and checked with `git diff --exit-code`. The atlas check `python3 dev/tools/existence_atlas.py --check` passed. The new atlas map gives each public declaration one row with the review field empty.

## Scope and source discrepancies

The generic incidence results from AE5, AE7, AE9 and AE11 already establish the measure-zero tie claims at the listed level thresholds. They use analytic spatial-score differences and a bound on the number of their zeros to rule out equal gradients at distinct parameter pairs. This argument also handles the Bhattacharjee normal seam. The remaining gaps identified by the coverage reviews concern the pointwise hypotheses and conclusions joined to those measure claims.

The Fréchet uniqueness summary abbreviates the held-scale sample as `(0,1,r_S)`. The atlas and the crossing proof use eight observations with counts `(3,4,1)` at `(0,1/20,r_S)`. AE15 uses that eight-observation path. The held-scale Fréchet tail above 10 and the held-scale skew-normal constant face were already available in W1 and J2, respectively, although the earlier inventory still listed them as gaps.

## Target log

Effort descriptions record the work attempted for each mask. Each open entry names the extra result required to reach the atlas statement.

| Family | Held | Effort and result |
|---|---|---|
| bhatt | all free | Traced AE9 through the finite normal seam and reduced the symmetric witness to center zero by strict location profiling. At the anchor the variance is `1 + (1-2⁻²⁰)t²` and the fourth moment is at least `2²⁰`. The proposed small-width argument uses the excess fourth moment after nuisance-scale profiling. **Open:** an analytic extension of the profiled width score through width zero, the global sparse-spike anchor, a uniform strict small-width expansion, and the finite challenger comparison at `t=10`. These are needed before taking the first normal/width equality. |
| bhatt | mu | Reduced the held-center witness to the same one-dimensional width path at center zero and traced the existing nonattainment and seam incidence results. The anchor requires the log-sinh bound up to 72 and bounds outside that compact range. **Open:** the global anchor, uniform strict width-zero neighborhood and challenger CDF bounds. The finite stationary-width list also needs the analytic profile through zero and nonconstancy. |
| bhatt | sigma | Examined the two-window crossing at `d∈[332,333]` and reduced the monotonicity of the height difference to the order of the spatial scores on the two windows. **Open:** strict comparative and curvature bounds in the short and long windows, exclusion between the windows and above `d`, and endpoint height inequalities giving a crossing with exactly two winners. The variance-threshold proof also needs the strict tilted truncated-normal variance bound and the local width-zero expansion. |
| emg | all free | Matched the moment-adjusted construction to the checked limiting polynomial and window-crossing theorem in LocScaleEMG. Windows `(7/8,9/8)` and `(15/8,17/8)` separate its two limiting winners. **Open:** a Lean construction of the adjusted sample from the Vandermonde Jacobian, the uniform differentiated expansion, the exterior and face exclusions, and strict curvature and transverse crossing of the two finite peak heights. |
| emg | lambda | Used the analytic inverse function theorem for the conditional location score and profiled the scale derivative. Small stationary scales are excluded by the contribution at the smallest observation, and large stationary scales by a uniform Gaussian tail estimate over residuals in the sample hull. Compactness and analytic isolation yield finiteness. |
| emg | lambda+mu | Proved the second-order Mills limit by l’Hôpital, derived score asymptotics for positive, negative and zero residuals, and proved monotonicity of the normalized score for the nonpositive singleton. Both endpoint collars are included in the stationary-set finiteness argument. Pinned observations enter through their exact multiplicities. |
| emg | mu | Reduced the constant-positive fit to one scalar crossing using both scores. The score at a critical point can cross only in the negative direction at a maximum, with a separate rational exclusion at the degenerate point. Proved the unique conditional inverse scale for nonzero residual data. **Open:** confinement or definability giving finitely many stationary dimensionless shapes for the remaining bounded samples. |
| emg | sigma | Eliminating the location score from the rate score gives `μ = mean(x) − 1/r` at a stationary point. For `k=rσ`, the remaining equation is `∑ᵢ M((xᵢ−mean(x))/σ + 1/k−k) = nk`, with `M=φ/Φ`. The left side tends to zero faster than `k` as `k↓0`. **Open:** a nonzero large-rate collar after the leading cancellation, including samples where successive centered moment coefficients vanish, or a definability proof of global finiteness. The second-order Mills limit used for held rate alone does not control that cancellation. |
| expweibull | all free | Reduced the exact replicated crossing to two profile windows split at shape one in log-two units. The first-equality lemma can handle the crossing after the windows are compactified. **Open:** joint continuity at the moving inverse-Weibull seam, the inward derivative bound, the endpoint height bounds and the strict valley and power-face inequalities. The 72-cell and 4051-cell comparisons in the source were identified as arithmetic inputs, and remain unported. |
| fatigue | alpha | Cleared positive denominators to obtain two polynomial equations for the stationary set. Proved by the chain rule that the likelihood is constant along every differentiable path in that set. Searched the installed Mathlib for semialgebraic component and path results. **Open:** finite decomposition into semialgebraically connected components and the piecewise differentiable connection result needed to transfer constancy to each component. |
| fatigue | beta | Encoded the stationary polynomial and critical trace over the real algebraic numbers, proved algebraicity and rational isolation of roots, and joined the finite highest-root comparison and the exact named example. The algebraic comparison is a classical reduction in Lean with rational isolating intervals. It supplies no executable root isolation or sign procedure. |
| frechet | all free | Reduced the three-level witness to the compactified reciprocal shape split at `13/20`, with crossing parameter in `[13/5,27/10]`. Existing fixed-sample continuity and the first-equality lemma were checked against that reduction. **Open:** joint continuity through the moving Gumbel face, the positive inward derivative there, the strict separator and the two endpoint comparisons from the interval certificate. These inputs are needed to guarantee two finite winners. |
| frechet | sigma | Verified the uniform compact location reduction for the eight-point path, proved joint continuity of the optimized height and applied the existing tail bound. **Open:** opposing endpoint inequalities at 39 and 40 and the uniform gap at shape `6/5`. The written counts are 357 and 631 endpoint boxes and three separator cells. The least equality and two-winner conclusion depend on those inequalities. |
| sn | all free | Proved exact normal CDF bounds using rational estimates for the exponential and π. Compared the witness to the best zero-slant fit and both endpoint faces and transferred by reflection. The theorem gives distinct global co-winners on the specified sample. |
| sn | omega | Used the exact ratio `437/250`, repeated the strict rational comparison at that standardized scale, and joined the finite stationary formulation with the J2 constant face and occupied-chart result. The theorem gives distinct global co-winners at the exact specified scale. |

## Theorems

Statements below are taken from the Lean sources. Zero-count cells are removed before forming the occupied chart. Repeated physical observations are retained with their exact multiplicities. The positive-size hypotheses, where present, select the atlas's nonempty physical samples. The almost-everywhere clauses apply to injective occupied levels, and the pointwise attainment clauses also allow coincident levels.

### UnivariateML.AE15EMG.held_lambda_mu

emg, lambda+mu. Three distinct free levels. Finite stationary scale set and exact singleton for nonpositive residuals with a negative residual.

```lean
theorem held_lambda_mu {k l : ℕ} (counts : Fin k → ℕ)
    (v : Fin l → ℕ) (y : Fin l → ℝ)
    (hN : 0 < Fintype.card (Σ i, Fin (Fin.append v (AE11Occupied.counts counts) i)))
    {r : ℝ} (hr : 0 < r) (m : ℝ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let z := fun x : Fin n → ℝ ↦ AE5Lomax.expanded (Fin.append v w) (Fin.append y x)
    let L := fun x s ↦ ∏ i, SkewLSEMG.density r m s (z x i)
    let S : Set ℝ := Ioi 0
    (∀ x,
      let B := SkewLSEMG.exponentialTrace (z x) r m
      let T := {s ∈ S | deriv (fun t ↦ ∑ i, log (SkewLSEMG.density r m t (z x i))) s = 0}
      T.Finite ∧
      (∀ s ∈ S, IsMaxOn (L x) S s → s ∈ T) ∧
      ((∃ s ∈ S, IsMaxOn (L x) S s) ↔ ∃ s ∈ S, B ≤ L x s) ∧
      ((¬ ∃ s ∈ S, IsMaxOn (L x) S s) ↔
        (∀ s ∈ S, L x s < B) ∧ IsLUB (L x '' S) B) ∧
      ((∀ i, z x i ≤ m) → (∃ i, z x i < m) →
        ∃! s, s ∈ S ∧ IsMaxOn (L x) S s) ∧
      ((∀ i, z x i = m) → ∀ s ∈ S,
        L x s < (r/2)^Fintype.card (Σ i, Fin (Fin.append v w i)))) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      (∃! s, s ∈ S ∧ IsMaxOn (L x) S s) ↔
        ∃ s ∈ S, SkewLSEMG.exponentialTrace (z x) r m ≤ L x s)
```

[AE15EMG.lean](../../lean/UnivariateML/Family/AE15EMG.lean#L707)

### UnivariateML.AE15EMG.held_lambda

emg, lambda. Five distinct free levels. Finite stationary profile scales with unique conditional location and the exact exponential comparison.

```lean
theorem held_lambda {k l : ℕ} (counts : Fin k → ℕ)
    (v : Fin l → ℕ) (y : Fin l → ℝ) {r : ℝ} (hr : 0 < r) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    (∀ x : Fin n → ℝ,
      let z := AE5Lomax.expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, SkewLSEMG.density r p.1 p.2 (z j)
      ∀ i, (∀ j, z i ≤ z j) →
        let B := ∏ j, r * exp (-r * (z j - z i))
        ((∃ p ∈ S, IsMaxOn L S p) ↔ ∃ p ∈ S, B ≤ L p) ∧
        ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔ (∀ p ∈ S, L p < B) ∧ IsLUB (L '' S) B) ∧
        (∀ s > 0, ∃! m, IsMaxOn (fun m ↦ L (m,s)) univ m) ∧
        ∃ g : ℝ → ℝ,
          (∀ s > 0, ∀ m, IsMaxOn (SkewLSEMG.locationLogLik z r s) univ m ↔ m = g s) ∧
          {s ∈ Ioi (0 : ℝ) | deriv (fun t ↦ SkewLSEMG.locationLogLik z r t (g t)) s = 0}.Finite ∧
          ∀ p ∈ S, IsMaxOn L S p → p.1 = g p.2 ∧
            deriv (fun t ↦ SkewLSEMG.locationLogLik z r t (g t)) p.2 = 0) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := AE5Lomax.expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, SkewLSEMG.density r p.1 p.2 (z j)
      ∀ i, (∀ j, z i ≤ z j) →
        ((∃! p, p ∈ S ∧ IsMaxOn L S p) ↔ ∃ p ∈ S, (∏ j, r * exp (-r * (z j - z i))) ≤ L p))
```

[AE15EMG.lean](../../lean/UnivariateML/Family/AE15EMG.lean#L1226)

### UnivariateML.AE15EMGConstant.held_mu

emg, mu. Five distinct free levels. Unique positive-constant fit and unique conditional inverse scale for nonzero data. Finiteness of the remaining stationary shapes is open.

```lean
theorem held_mu {k l : ℕ} (counts : Fin k → ℕ)
    (v : Fin l → ℕ) (y : Fin l → ℝ)
    (hN : 0 < Fintype.card (Σ i, Fin (Fin.append v (AE11Occupied.counts counts) i)))
    (m : ℝ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    (∀ x : Fin n → ℝ,
      let z := AE5Lomax.expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, SkewLSEMG.density p.1 m p.2 (z j)
      let N := SkewLSEMG.normalTrace z m (Normal.sd z m)
      let E := if ∀ j, m ≤ z j then
        SkewLSEMG.exponentialTrace z (Exponential.rate (fun j ↦ z j - m)) m else 0
      ((∃ p ∈ S, IsMaxOn L S p) ↔ (∃ j, z j ≠ m) ∧ ∃ p ∈ S, max N E ≤ L p) ∧
      ((∀ j, z j = m) → ¬ BddAbove (L '' S)) ∧
      ((∃ j, z j ≠ m) →
        ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔
          (∀ p ∈ S, L p < max N E) ∧ IsLUB (L '' S) (max N E))) ∧
      ((∀ j, z j ≤ m) → ¬ ∃ p ∈ S, IsMaxOn L S p) ∧
      (∀ d > 0, (∀ j, z j = m+d) → ∃! p, p ∈ S ∧ IsMaxOn L S p) ∧
      ((∃ j, z j ≠ m) → ∀ k > 0, ∃! b, b ∈ Ioi (0 : ℝ) ∧
        IsMaxOn (fun b ↦ ∑ j, log (SkewLSEMG.density (k*b) m b⁻¹ (z j))) (Ioi 0) b)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := AE5Lomax.expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, SkewLSEMG.density p.1 m p.2 (z j)
      let N := SkewLSEMG.normalTrace z m (Normal.sd z m)
      let E := if ∀ j, m ≤ z j then
        SkewLSEMG.exponentialTrace z (Exponential.rate (fun j ↦ z j - m)) m else 0
      (∃! p, p ∈ S ∧ IsMaxOn L S p) ↔ (∃ j, z j ≠ m) ∧ ∃ p ∈ S, max N E ≤ L p)
```

[AE15EMGConstant.lean](../../lean/UnivariateML/Family/AE15EMGConstant.lean#L661)

### UnivariateML.AE15FatigueAlpha.held_alpha

fatigue, alpha. Five distinct occupied levels. Stationary locus is polynomial after clearing positive denominators. Heights are constant on differentiable stationary arcs. The component theorem is open.

```lean
theorem held_alpha {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts)) {a : ℝ} (ha : 0 < a) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let G := fun (x : Fin n → ℝ) (m : ℝ) ↦ AE5Lomax.expanded w (fun i ↦ x i - m)
    let L := fun (x : Fin n → ℝ) (m : ℝ) (p : ℝ × ℝ) ↦
      Fatigue.logLik (PGWFatigue.shifted (G x m) p.1) a p.2
    (∀ (x : Fin n → ℝ) m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      ((∃ p ∈ Fatigue.domain, IsMaxOn (L x m) Fatigue.domain p) ↔ ∃ i, m < x i) ∧
      ((∀ i, x i = m) →
        Tendsto (fun d ↦ Fatigue.logLik (PGWFatigue.shifted (G x m) d) a d) (𝓝[>] 0) atTop) ∧
      (∃ P Q : MvPolynomial (Fin 2) ℝ, ∀ p : ℝ × ℝ, p ∈ Fatigue.domain →
        (fderiv ℝ (L x m) p = 0 ↔
          MvPolynomial.eval ![p.1,p.2] P = 0 ∧ MvPolynomial.eval ![p.1,p.2] Q = 0)) ∧
      (∀ u v, u ≤ v → ∀ p : ℝ → ℝ × ℝ, DifferentiableOn ℝ p (Icc u v) →
        (∀ t ∈ Icc u v, p t ∈ Fatigue.domain ∧ fderiv ℝ (L x m) (p t) = 0) →
        L x m (p u) = L x m (p v))) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      ((∃! p, p ∈ Fatigue.domain ∧ IsMaxOn (L x m) Fatigue.domain p) ↔ ∃ i, m < x i))
```

[AE15FatigueAlpha.lean](../../lean/UnivariateML/Family/AE15FatigueAlpha.lean#L194)

### UnivariateML.AE15Fatigue.held_beta

fatigue, beta. Five distinct occupied levels. Finite polynomial list, one conditional shape, exact algebraic height and critical-face comparison, and the unique named example.

```lean
theorem held_beta {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts)) {b : ℝ} (hb : 0 < b) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := AE5Lomax.expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) p.2 b
      let N := Fintype.card (Σ i, Fin (w i))
      let k := PGWFatigue.multiplicity g
      ((∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) ↔
        (∃ i j, x i ≠ x j) ∧
          (3 * k < N ∨ (3 * k = N ∧
            ∃ d > 0, PGWFatigue.rationalProfile g b d = PGWFatigue.edgeFactor g b 0))) ∧
      ((∀ i, x i = m) →
        Tendsto (fun a ↦ Fatigue.logLik (PGWFatigue.shifted g b) a b) (𝓝[>] 0) atTop) ∧
      (N < 3 * k → Tendsto (PGWFatigue.rationalProfile g b) (𝓝[>] 0) atTop) ∧
      (N = 3 * k → 0 < PGWFatigue.edgeFactor g b 0 ∧
        Tendsto (PGWFatigue.rationalProfile g b) (𝓝[>] 0) (𝓝 (PGWFatigue.edgeFactor g b 0))) ∧
      ((∃ i j, x i ≠ x j) →
        let F := PGWFatigue.rationalProfile g b
        let S := {d ∈ Ioi (0 : ℝ) | deriv F d = 0}
        (∃ P : Polynomial ℝ, P ≠ 0 ∧ ∀ d > 0, deriv F d = 0 ↔ P.eval d = 0) ∧ S.Finite ∧
        ((∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) →
          S.Nonempty ∧ ∀ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p ↔
            p.1 ∈ S ∧ p.2 = Fatigue.shape (PGWFatigue.shifted g p.1) b ∧
              IsMaxOn F S p.1))) ∧
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      (∃ i j, x i ≠ x j) → (∀ i, IsAlgebraic ℚ (x i)) → IsAlgebraic ℚ b →
      let g := AE5Lomax.expanded w (fun i ↦ x i - m)
      (∀ d > 0, deriv (PGWFatigue.rationalProfile g b) d = 0 →
        IsAlgebraic ℚ d ∧ IsAlgebraic ℚ (PGWFatigue.rationalProfile g b d)) ∧
        IsAlgebraic ℚ (PGWFatigue.edgeFactor g b 0) ∧
      (∃ P : Polynomial ℝ, P ≠ 0 ∧ (∀ j, IsAlgebraic ℚ (P.coeff j)) ∧
        (∀ d > 0, deriv (PGWFatigue.rationalProfile g b) d = 0 ↔ P.eval d = 0) ∧
        ∀ d : ℝ, ∃ u v : ℚ, (u : ℝ) < d ∧ d < (v : ℝ) ∧
          ∀ t ∈ Ioo (u : ℝ) (v : ℝ), P.eval t = 0 → t = d) ∧
      (3 * PGWFatigue.multiplicity g = Fintype.card (Σ i, Fin (w i)) →
        let F := PGWFatigue.rationalProfile g b
        let L := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) p.2 b
        (∃ p ∈ Fatigue.domain, IsMaxOn L Fatigue.domain p) ↔
          ∃ d > 0, deriv F d = 0 ∧ PGWFatigue.edgeFactor g b 0 ≤ F d)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := AE5Lomax.expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) p.2 b
      (∃! p, p ∈ Fatigue.domain ∧ IsMaxOn ell Fatigue.domain p) ↔
        ∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) ∧
    (b = 1 →
      let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun z : ℝ × ℝ ↦ AE2Fatigue.likelihood (fun p : ℝ × ℝ ↦ ⟨p.1, b, -p.2⟩)
        (fun i : Fin 2 ↦ if i = 0 then 1 else 2) z (fun i ↦ if i = 0 then 0 else 1)
      ∃! z, z ∈ S ∧ IsMaxOn L S z)
```

[AE15Fatigue.lean](../../lean/UnivariateML/Family/AE15Fatigue.lean#L293)

### UnivariateML.AE15Frechet.held_sigma

frechet, sigma. Five distinct occupied levels. Compact location reduction, joint profile continuity, and exact tail exclusion on the named crossing path. The crossing is open.

```lean
theorem held_sigma {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts)) {s : ℝ} (hs : 0 < s) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let L := fun (x : Fin n → ℝ) (m : ℝ) (p : ℝ × ℝ) ↦
      Frechet.logLik (AE5Lomax.expanded w (fun i ↦ x i-m)) p.1 p.2 s
    let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
    (∀ (x : Fin n → ℝ) m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      ((∃ p ∈ D, IsMaxOn (L x m) D p) ↔ ∃ i, m < x i) ∧
      ((∀ i, x i = m) → Tendsto (fun k ↦ L x m (k,s)) atTop atTop) ∧
      ((∃ i, m < x i) → ∀ v, IsCompact (D ∩ L x m ⁻¹' Ici v)) ∧
      ∀ k ≥ 1, ∃! d, d ∈ Ioi 0 ∧ IsMaxOn (fun e ↦ L x m (k,e)) (Ioi 0) d) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      ((∃! p, p ∈ D ∧ IsMaxOn (L x m) D p) ↔ ∃ i, m < x i)) ∧
    (let G := fun r k d ↦ Frechet.logLik (W1Frechet.sample r) k d 1
     let F := fun r k ↦ sSup (G r k '' Icc (1/16) 1)
     ContinuousOn (fun p : ℝ × ℝ ↦ F p.1 p.2) (Icc 39 40 ×ˢ Ici 1) ∧
     (∀ r ∈ Icc 39 40, ∀ k ≥ 1, ∃ e ∈ Icc (1/16) 1,
       G r k e = F r k ∧ IsMaxOn (G r k) (Ioi 0) e) ∧
     ∀ r ∈ Icc 39 40, ∀ k ≥ 10, F r k < F r 1)
```

[AE15Frechet.lean](../../lean/UnivariateML/Family/AE15Frechet.lean#L203)

### UnivariateML.AE15SN.all_free

sn, all free. Seven distinct occupied levels. Exact attainment and distinct reflected finite global winners on the named sample.

```lean
theorem all_free {k : ℕ} (counts : Fin k → ℕ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    (
    (∀ x : Fin n → ℝ,
      let z := AE5Lomax.expanded w x
      let L := fun p : ℝ × LocationScale.inverseDomain ↦ FinishSN.objective z p.1 p.2
      ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
        let B := max (FinishSN.face z (z i)) (FinishSN.face z (z j))
        ((∃ p, IsMaxOn L univ p) ↔ LocationScale.Nonconstant z ∧ ∃ p, B ≤ L p) ∧
        (¬ LocationScale.Nonconstant z → ¬ BddAbove (range L)) ∧
        (LocationScale.Nonconstant z →
          ((¬ ∃ p, IsMaxOn L univ p) ↔ ∀ p, L p < B) ∧
          ((¬ ∃ p, IsMaxOn L univ p) → IsLUB (range L) B))) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := AE5Lomax.expanded w x
      let L := fun p : ℝ × LocationScale.inverseDomain ↦ FinishSN.objective z p.1 p.2
      ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
        ((∃! p, IsMaxOn L univ p) ↔ LocationScale.Nonconstant z ∧
          ∃ p, max (FinishSN.face z (z i)) (FinishSN.face z (z j)) ≤ L p))) ∧
    (let x : Fin 7 → ℝ := ![-1, 0, 0, 0, 0, 0, 1]
     let D : Set (ℝ × ℝ × ℝ) := univ ×ˢ LocationScale.domain
     let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSSN.logLik p.1 x p.2
     ∃ a m s, a ≠ 0 ∧ 0 < s ∧
       IsMaxOn L D (a,m,s) ∧ IsMaxOn L D (-a,-m,s))
```

[AE15SN.lean](../../lean/UnivariateML/Family/AE15SN.lean#L387)

### UnivariateML.AE15SN.held_omega

sn, omega. Five distinct occupied levels. Exact attainment, finite stationary formulation, and distinct reflected finite global winners at scale 250.

```lean
theorem held_omega {k : ℕ} (counts : Fin k → ℕ) {s : ℝ} (hs : 0 < s) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let z := fun x : Fin n → ℝ ↦ AE5Lomax.expanded w x
    let L := fun x (p : ℝ × ℝ) ↦ SkewLSSN.logLik p.2 (z x) (p.1,s)
    (∀ x i j, (∀ k, z x i ≤ z x k) → (∀ k, z x k ≤ z x j) →
      let A := SkewLSSN.halfNormalEnvelope (z x) (z x i) s
      let B := SkewLSSN.halfNormalEnvelope (z x) (z x j) s
      let F := max (log A) (log B)
      ((∃ p, IsMaxOn (L x) univ p) ↔ ∃ p : ℝ × ℝ, F ≤ L x p ∧
        deriv (fun m ↦ L x (m,p.2)) p.1 = 0 ∧ deriv (fun a ↦ L x (p.1,a)) p.2 = 0) ∧
      ((∀ k, z x k = z x i) → A = B ∧ ¬ ∃ p, IsMaxOn (L x) univ p)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ i j, (∀ k, z x i ≤ z x k) → (∀ k, z x k ≤ z x j) →
        let F := max (log (SkewLSSN.halfNormalEnvelope (z x) (z x i) s))
          (log (SkewLSSN.halfNormalEnvelope (z x) (z x j) s))
        ((∃! p, IsMaxOn (L x) univ p) ↔ ∃ p, F ≤ L x p) ∧
        (Function.Injective x → ∀ p, IsMaxOn (L x) univ p → F < L x p)) ∧
    (s = 250 →
      let x : Fin 7 → ℝ := ![-437, 0, 0, 0, 0, 0, 437]
      let L := fun p : ℝ × ℝ ↦ SkewLSSN.logLik p.2 x (p.1,s)
      ∃ m a, a ≠ 0 ∧ IsMaxOn L univ (m,a) ∧ IsMaxOn L univ (-m,-a))
```

[AE15SN.lean](../../lean/UnivariateML/Family/AE15SN.lean#L531)
