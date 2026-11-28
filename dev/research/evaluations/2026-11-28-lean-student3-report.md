# Student likelihood attainment and escape exhaustion

TASK-548 adds six checked declarations for the all-free and held-centre Student charts. The attainment tests compare feasible candidate values weakly against the excluded heights. The failure tests separate unboundedness from finite nonattainment, identify the possible winning limits and include the sample-specific escape screens. [Lean source](../../lean/UnivariateML/Family/ST3Student.lean) · [Atlas map](../existence-atlas/lean-map.d/lean-student3.csv)

## Scope and source wording

- The standard Student results use ordinary scale. For each admissible df above two, the public standard deviation gives the same likelihood through its positive scale conversion. The ordinary-scale chart includes the positive-width Student-two limit. For all-free `lst` the positive-width Cauchy floor is feasible. Holding the `lst` location allows every positive df. [Written joint envelope](2026-11-27-tfree-atlas-math-report.md#joint-likelihood-envelope)
- `WinningExit` records a subsequence of an escaping sequence whose likelihood tends to a finite supremum. Its parameter limits identify the normal, the excluded positive-scale floor when applicable, or the critical atom. `DivergentExit` records the limiting coordinates of a divergent subsequence. Applying the same result to a subsequence with specified compactified coordinate limits classifies those limits. The critical finite-df branch gives a necessary side of approach. The rate of scale collapse also matters for divergence along any particular path. [Escape definitions](../../lean/UnivariateML/Family/ST3Student.lean)
- The distant-observation test is expressed in log units. The critical count makes the equation for `log g` the mean log distance over the noncontacts. The theorem accepts any observation with qualifying normalized distance, including a farthest one as used in the written proof. Both finite fits and the entire normal face lose strictly to the critical collapse value in this screen. [Written sufficient tests](2026-11-27-checkable-math-report.md#a-critical-atom-with-a-distant-observation)
- The stated fourteen-observation `std` sample has an exact Student-two optimizer at squared kernel width `7/32`, or squared ordinary scale `7/64`. Substituting into the conditional scale score eliminates the need for an interval bracket at that step. The witness comparison uses rational enclosures of the logarithms and one recurrence step for the log normalizer. [Written sample comparison](2026-11-27-checkable-math-report.md#std-held-all-free)
- The indexed samples include repeated observations, absent support levels and constants. In the symmetric three-level case the center count can be zero. At critical mass the normal height is strictly below collapse. Above one-third off-center mass the boundary supremum is the maximum of the fitted normal and the explicit Student-two profile height. Equality retains both heights and still excludes every feasible finite shape. [Written three-level comparison](2026-11-27-checkable-math-report.md#a-shape-comparison-for-two-residual-levels)

## Proof work by target

| Target | Proof work |
|---|---|
| `std` all free, criterion | Joined the stationary test to the optimized normal and lower face comparisons. Used the fitted RMS identity in the quartic inward witness. Proved the low-kurtosis sample by reflection, geodesic uniqueness at df two, the exact scale-score root and rational log bounds. |
| `std` all free, failure | Used compactified coordinates and the available individual face limits to classify winning and divergent sequences. Proved the symmetric normal screen by a binary-width comparison. Proved the distant screen over the small-width, bounded-shape and large-shape regions. For the three-level subcase, optimized the scale exactly and used Frullani's integral to represent the shape score. Strict concavity of its kernel gives the sign order and the strict endpoint comparison. |
| `std` mean, failure | Transferred the boundedness and nonattainment comparison to the held-centre chart. Optimized the same-mean Gaussian and the positive-scale Student-two objective, and used strict floor loss at critical mass. Specialized the joint sequence classification to the supplied mean. |
| `lst` all free, criterion | Joined the stationary-or-Cauchy criterion to the actual fitted normal height and the critical atom values. Proved the strict and critical kurtosis screens. Reduced the clustered twelve-point witness to a strict rational product inequality using certified bounds on `π` and `exp 1`. |
| `lst` all free, failure | Specialized the compactified classification to the included floor. Used the exact Cauchy half-mass bound in the distant screen and excluded its equality case using distinct noncontacts. Applied the common normal screen at df one by a right limit. |
| `lst` mu, failure | Classified the shape and scale limits in the compactified product. For critical positive df, restricted to the indices on the upper side to rule out a divergent path that returns there infinitely often. Joined the explicit divergence paths to the unique same-centre RMS Gaussian comparison. |

## Verification

The cold workstation build completed with 8,930 jobs. The direct check of the new module passed. The final workstation integration build with its temporary umbrella import exited zero with **8,932 jobs**, without rebuilding Mathlib. Lake emitted advisory diagnostics. The temporary import was removed and `git diff --exit-code -- dev/lean/UnivariateML.lean` passed. The atlas checker passed with six ungraded map rows. A source scan found zero proof placeholders or unchecked decision commands.

Independent coverage review remains. All six atlas targets have checked public declarations, and the map leaves the coverage cells blank for that review.

## Checked statements

### `UnivariateML.ST3Student.std_all_free_criterion`

A standard Student maximizer exists exactly when the mass test passes and a feasible stationary point reaches the fitted normal and lower heights. The declaration also gives the sufficient kurtosis screen and the exact fourteen-point attainment example. [Declaration](../../lean/UnivariateML/Family/ST3Student.lean#L3058)

```lean
theorem std_all_free_criterion {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    let D := chart univ 2 false
    let L := value x
    let P := ∃ p ∈ D, IsMaxOn L D p
    let T := sSup (twoFace x)
    (P ↔ (∀ b, 3*TDist.multiplicity x b ≤ 2*n) ∧ ∃ p ∈ D,
      fderiv ℝ (fun z : ℝ × ℝ × ℝ ↦ TDist.logLik x z.1 z.2.2 z.2.1) p = 0 ∧
        normalPeak x ≤ L p ∧ T ≤ L p) ∧
    ((∀ b, 3*TDist.multiplicity x b ≤ 2*n) → 3*(n : ℝ) < fourth x →
      (∃ U, T ≤ U ∧ (U < normalPeak x ∨ ∃ p ∈ D, U < L p)) → P) ∧
    (let y : Fin 14 → ℝ :=
      ![-1,-1,-3/16,-3/16,-3/16,-3/16,-3/16,3/16,3/16,3/16,3/16,3/16,1,1]
     fourth y < 3*(14 : ℝ) ∧
       ∃ p ∈ chart univ 2 false, IsMaxOn (value y) (chart univ 2 false) p)
```

### `UnivariateML.ST3Student.std_all_free_failure`

The negative floor exponent detects unboundedness. For bounded likelihoods, positive-scale Student-two and critical collapse occupy the strict and critical lower branches. The declaration adds the general exit classification and the symmetric normal, distant-observation and three-level decisions. [Declaration](../../lean/UnivariateML/Family/ST3Student.lean#L2656)

```lean
theorem std_all_free_failure {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    let D := chart univ 2 false
    let L := value x
    let E := fun b ↦ TDist.exponent x b 2
    let B := max (normalPeak x) (sSup (twoFace x))
    ((¬ BddAbove (L '' D)) ↔ ∃ b, E b < 0) ∧
    (∀ b, E b < 0 → ∃ q > 2, Tendsto (TDist.likelihood x b q) (𝓝[>] 0) atTop) ∧
    ((∀ b, 0 < E b) →
      ∃ b s, 0 < s ∧ TDist.likelihood x b 2 s = sSup (twoFace x)) ∧
    (∀ b, E b = 0 →
      sSup (twoFace x) = exp (TDist.collapseLogValue x b 2) ∧
      (∀ m s, 0 < s → TDist.likelihood x m 2 s < sSup (twoFace x)) ∧
      Tendsto (fun t : ℝ ↦ TDist.likelihood x b (2+t) t) (𝓝[>] 0)
        (𝓝 (sSup (twoFace x)))) ∧
    ((∀ b, 0 ≤ E b) →
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B) ∧
      (∀ p : ℕ → ℝ × ℝ × ℝ, (∀ j, p j ∈ D) → Escapes D p →
        ∀ A > 0, IsLUB (L '' D) A → Tendsto (L ∘ p) atTop (𝓝 A) →
          WinningExit x univ 2 false p A ∧
          (∀ b s, 0 < s → (∏ i, TDist.normalDensity b s (x i)) = A →
            (b,s) = (Normal.mean x,Normal.sd x (Normal.mean x))) ∧
          (∀ b s, 0 < s → TDist.likelihood x b 2 s = A → ∀ m, 0 < E m))) ∧
    (∀ p : ℕ → ℝ × ℝ × ℝ, (∀ j, p j ∈ D) → Tendsto (L ∘ p) atTop atTop →
      DivergentExit x univ 2 p) ∧
    (NormalScreen x → IsLUB (L '' D) (normalPeak x) ∧
      (∀ p ∈ D, L p < normalPeak x) ∧
      (∀ b, E b = 0 → exp (TDist.collapseLogValue x b 2) < normalPeak x) ∧
      (∀ b s, 0 < s → TDist.likelihood x b 2 s < normalPeak x)) ∧
    (∀ b, DistantScreen x 2 b →
      IsLUB (L '' D) (exp (TDist.collapseLogValue x b 2)) ∧
        (∀ p ∈ D, L p < exp (TDist.collapseLogValue x b 2)) ∧
        (∀ m s, 0 < s → (∏ i, TDist.normalDensity m s (x i)) <
          exp (TDist.collapseLogValue x b 2))) ∧
    (∀ b d, ThreeLevels x b d →
      let h := ((n:ℝ)-TDist.multiplicity x b)/n
      let C := exp (TDist.collapseLogValue x b 2)
      let T := exp ((n:ℝ)*radialShape h d 2)
      let N := normalPeak x
      (h < 1/3 → ¬ BddAbove (L '' D)) ∧
      (h = 1/3 → N < C ∧ IsLUB (L '' D) C ∧ ∀ p ∈ D, L p < C) ∧
      (1/3 < h → sSup (twoFace x) = T ∧
        IsLUB (L '' D) (max N T) ∧ ∀ p ∈ D, L p < max N T))
```

### `UnivariateML.ST3Student.std_mean_failure`

The held mean determines the atom count and both nuisance face comparisons. The exact nonattainment test compares every feasible value to the larger face. Every winning or divergent escape has a subsequence with the stated limits. [Declaration](../../lean/UnivariateML/Family/ST3Student.lean#L529)

```lean
theorem std_mean_failure {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (b : ℝ) :
    let M : Set ℝ := {b}
    let D := chart M 2 false
    let L := value x
    let E := TDist.exponent x b 2
    let N := ∏ i, TDist.normalDensity b (Normal.sd x b) (x i)
    let T := sSup (TDist.likelihood x b 2 '' Ioi 0)
    let C := exp (TDist.collapseLogValue x b 2)
    let B := max N (if E = 0 then C else T)
    ((¬ BddAbove (L '' D)) ↔ E < 0) ∧
    (E < 0 → ∃ q > 2, Tendsto (TDist.likelihood x b q) (𝓝[>] 0) atTop) ∧
    (0 ≤ E →
      (0 < E → ∃ a > 0, TDist.likelihood x b 2 a = T ∧
        ∀ s > 0, TDist.likelihood x b 2 s ≤ T) ∧
      (E = 0 → (∀ s > 0, TDist.likelihood x b 2 s < C) ∧
        Tendsto (fun t : ℝ ↦ TDist.likelihood x b (2+t) t) (𝓝[>] 0) (𝓝 C)) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B) ∧
      (∀ p : ℕ → ℝ × ℝ × ℝ, (∀ j, p j ∈ D) → Escapes D p →
        ∀ A > 0, IsLUB (L '' D) A → Tendsto (L ∘ p) atTop (𝓝 A) →
          WinningExit x M 2 false p A ∧
          (∀ s > 0, (∏ i, TDist.normalDensity b s (x i)) = A → s = Normal.sd x b) ∧
          (∀ s > 0, TDist.likelihood x b 2 s = A → 0 < E))) ∧
    (∀ p : ℕ → ℝ × ℝ × ℝ, (∀ j, p j ∈ D) → Tendsto (L ∘ p) atTop atTop →
      DivergentExit x M 2 p)
```

### `UnivariateML.ST3Student.lst_all_free_criterion`

The included Cauchy floor supplies feasible candidates alongside interior stationary points. The declaration gives both positive-kurtosis sufficient conditions and the exact negative-kurtosis clustered example. [Declaration](../../lean/UnivariateML/Family/ST3Student.lean#L896)

```lean
theorem lst_all_free_criterion {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    let D := chart univ 1 true
    let L := value x
    let P := ∃ p ∈ D, IsMaxOn L D p
    let C := fun b ↦ exp (TDist.collapseLogValue x b 1)
    (P ↔ (∀ b, 2*TDist.multiplicity x b ≤ n) ∧ ∃ p ∈ D,
      ((1 < p.2.2 ∧
          fderiv ℝ (fun z : ℝ × ℝ × ℝ ↦ TDist.logLik x z.1 z.2.2 z.2.1) p = 0) ∨
        (p.2.2 = 1 ∧ ∀ b s, 0 < s → TDist.likelihood x b 1 s ≤ L p)) ∧
      normalPeak x ≤ L p ∧ (∀ b, TDist.exponent x b 1 = 0 → C b ≤ L p)) ∧
    ((∀ b, 2*TDist.multiplicity x b < n) → 3*(n : ℝ) < fourth x → P) ∧
    ((∀ b, 2*TDist.multiplicity x b ≤ n) →
      (∀ b, TDist.exponent x b 1 = 0 → C b ≤ normalPeak x) →
      3*(n : ℝ) < fourth x → P) ∧
    (let y : Fin 12 → ℝ :=
      ![-101/100,-99/100,-4/100,-3/100,-2/100,-1/100,
         1/100,2/100,3/100,4/100,99/100,101/100]
     fourth y < 3*(12 : ℝ) ∧
       ∃ p ∈ chart univ 1 true, IsMaxOn (value y) (chart univ 1 true) p)
```

### `UnivariateML.ST3Student.lst_all_free_failure`

Strict majority is equivalent to unboundedness. Otherwise the fitted normal and any critical atom determine the excluded height. The normal and distant-observation screens give strict loss for all fitted parameters and separate the other specified boundary heights. [Declaration](../../lean/UnivariateML/Family/ST3Student.lean#L2783)

```lean
theorem lst_all_free_failure {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    let D := chart univ 1 true
    let L := value x
    let E := fun b ↦ TDist.exponent x b 1
    let B := max (normalPeak x) (sSup (cauchyCollapseFace x))
    ((¬ BddAbove (L '' D)) ↔ ∃ b, n < 2 * TDist.multiplicity x b) ∧
    (∀ b, E b < 0 → Tendsto (TDist.likelihood x b 1) (𝓝[>] 0) atTop) ∧
    (∀ b, E b = 0 →
      Tendsto (fun t : ℝ ↦ TDist.likelihood x b (1+t) t) (𝓝[>] 0)
        (𝓝 (exp (TDist.collapseLogValue x b 1)))) ∧
    ((∀ b, 0 ≤ E b) →
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B) ∧
      (∀ p : ℕ → ℝ × ℝ × ℝ, (∀ j, p j ∈ D) → Escapes D p →
        ∀ A > 0, IsLUB (L '' D) A → Tendsto (L ∘ p) atTop (𝓝 A) →
          WinningExit x univ 1 true p A ∧
          (∀ b s, 0 < s → (∏ i, TDist.normalDensity b s (x i)) = A →
            (b,s) = (Normal.mean x,Normal.sd x (Normal.mean x))))) ∧
    (∀ p : ℕ → ℝ × ℝ × ℝ, (∀ j, p j ∈ D) → Tendsto (L ∘ p) atTop atTop →
      DivergentExit x univ 1 p) ∧
    (NormalScreen x → IsLUB (L '' D) (normalPeak x) ∧
      (∀ p ∈ D, L p < normalPeak x) ∧
      (∀ b, E b = 0 → exp (TDist.collapseLogValue x b 1) < normalPeak x) ∧
      (∀ b s, 0 < s → TDist.likelihood x b 1 s < normalPeak x)) ∧
    (∀ b, DistantScreen x 1 b →
      IsLUB (L '' D) (exp (TDist.collapseLogValue x b 1)) ∧
        (∀ p ∈ D, L p < exp (TDist.collapseLogValue x b 1)) ∧
        (∀ m s, 0 < s → (∏ i, TDist.normalDensity m s (x i)) <
          exp (TDist.collapseLogValue x b 1)))
```

### `UnivariateML.ST3Student.lst_mu_failure`

Any contact gives unboundedness. The statement identifies every divergent compactified limit, supplies paths at all four types, and gives the unique RMS normal as the only positive maximizing escape on tie-free data. [Declaration](../../lean/UnivariateML/Family/ST3Student.lean#L117)

```lean
theorem lst_mu_failure {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (b : ℝ) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ TDist.likelihood x b p.1 p.2
    let N := SkewLSHalfT.normalFace x b / (2 : ℝ)^n
    let contact := ∃ i, x i = b
    ((¬ BddAbove (L '' D)) ↔ contact) ∧
    ((¬ contact) →
      (∀ s > 0, (∏ i, TDist.normalDensity b s (x i)) ≤ N ∧
        ((∏ i, TDist.normalDensity b s (x i)) = N ↔ s = Normal.sd x b)) ∧
      Tendsto (fun v : ℝ ↦ L (v,Normal.sd x b)) atTop (𝓝 N) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) → IsLUB (L '' D) N)) ∧
    (∀ v a : ℕ → ℝ, (∀ j, (v j, a j) ∈ D) →
      ∀ q s : EReal,
      Tendsto (fun j ↦ (v j : EReal)) atTop (𝓝 q) →
      Tendsto (fun j ↦ (a j : EReal)) atTop (𝓝 s) →
      (Tendsto (fun j ↦ L (v j, a j)) atTop atTop →
        contact ∧ s = (0 : ℝ) ∧
        (q = (0 : ℝ) ∨
          (q = ⊤ ∧ ∀ i, x i = b) ∨
          ∃ r : ℝ, 0 < r ∧ q = r ∧
            (TDist.exponent x b r < 0 ∨
              TDist.exponent x b r = 0 ∧ ∀ᶠ j in atTop, v j < r)))) ∧
    (∀ q > 0, TDist.exponent x b q < 0 →
      Tendsto (fun a : ℝ ↦ L (q,a)) (𝓝[>] 0) atTop) ∧
    ((∀ i, x i = b) → Tendsto (fun t : ℝ ↦ L (t,t⁻¹)) atTop atTop) ∧
    (contact → Tendsto (fun t : ℝ ↦ L (t, Real.exp (-(t^2)⁻¹))) (𝓝[>] 0) atTop) ∧
    (∀ q > 0, TDist.exponent x b q = 0 →
      Tendsto (fun t : ℝ ↦ L (q-t, Real.exp (-(t^2)⁻¹))) (𝓝[>] 0) atTop) ∧
    ((∀ i, x i ≠ b) → ∀ v a : ℕ → ℝ, (∀ j, (v j, a j) ∈ D) →
      ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ((∃ p ∈ D, Tendsto (fun j ↦ (v (φ j), a (φ j))) atTop (𝓝 p)) ∨
          Tendsto (fun j ↦ L (v (φ j), a (φ j))) atTop (𝓝 0) ∨
          ∃ s > 0, Tendsto (v ∘ φ) atTop atTop ∧ Tendsto (a ∘ φ) atTop (𝓝 s) ∧
            Tendsto (fun j ↦ L (v (φ j), a (φ j))) atTop
              (𝓝 (∏ i, TDist.normalDensity b s (x i)))))
```
