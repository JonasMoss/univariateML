# Almost-everywhere uniqueness for Student fits

TASK-508 · 2026-11-28 · baseline `e17582bb` · `codex/lean-ae7`

Lean checks the weighted finite uniqueness result and the applicable strict comparisons with excluded faces for all thirteen regimes. Six rows have their requested branches joined in Lean. Five rows still need the specified replicated crossing certificates, and two half-t rows still need global stationary-root finiteness. The atlas map has thirteen entries with empty coverage cells for independent review. [Family declarations](../../lean/UnivariateML/Family/AE7Student.lean) · [Generic comparison](../../lean/UnivariateML/Generic/AE7Envelope.lean) · [Atlas map](../existence-atlas/lean-map.d/lean-ae7.csv)

## Fixed-count charts and face comparisons

`expanded` realizes each multiplicity by a finite index fiber. The proofs identify its sum with the weighted log likelihood. The measure is Lebesgue measure on the level coordinates for the given counts. Each occupied coordinate has positive weight. A zero nominal count contributes an empty fiber. Coincident levels with their counts combined have their own chart, and the one- and two-level location classifications explicitly permit an unused level. At held centers, `withCenter` adds any fixed count at the center, with its contribution retained in the height. The fit criteria concern nonempty expanded samples. [Weighted baseline](2026-11-28-lean-ae5-report.md)

The proof uses the compact-envelope argument underlying AE5 through `AE3WeightedChart.ae_winning_class`. Locally compact df subtypes keep an included floor on the same finite chart. Multiplication by the count in each derivative cancels by strict positivity. The Student rational identities then give the four-level, three-level or two-radii comparisons as appropriate. Free-scale `std` uses ordinary-scale coordinates, related to the public sd chart by `TDist.std_reparametrization`. [Shared envelope](../../lean/UnivariateML/Generic/AE3WeightedChart.lean) · [Student parameterization](../../lean/UnivariateML/Family/TDist.lean)

A common compact comparison gives equality of derivatives at tied winners from separate smooth charts. The Gaussian branch uses this result with its nuisance parameters in its own chart. Positive-scale Student-two candidates extend the finite `std` chart to its closed df floor. The collapse proof uses the log trace on the physical sample chamber. Its derivative includes the motion of the atom coordinate. Along each noncontact direction that derivative is the weighted pole score. Eligible atoms are checked by a finite intersection over observed levels. Existing limiting paths give the weak inequality at an actual finite winner, and the score proof makes it strict off a null set. The pointwise attainment criteria retain the weak comparison, including finite equality with an excluded face. [Coverage review](2026-11-28-atlas-coverage10-report.md) · [Student score identities](../../lean/UnivariateML/Family/Student2LocationScore.lean)

**Scope refinement for `lst` held df.** The written proof leaves collapse equality open at three levels when it counts the roots of a quadratic at the two noncontacts. At fixed df the finite and collapse scores have the same coefficient. Clearing denominators at a noncontact gives `(x - m) * (m - b) = Q`, where `m` is the finite location, `b` is the atom, and `Q > 0` is squared width. At two distinct noncontacts subtraction forces `m = b` and then `Q = 0`. Lean uses this cancellation to exclude collapse equality almost everywhere already at three levels. [Written comparison](2026-11-27-uniq-locscale-math-report.md#lst-held-df)

At held half-t scale, any designated minimum level can anchor the chart. Subtracting the anchor from the other coordinates preserves the required a.e. assertion by product measure and translation. Profiling puts the threshold at that anchor. In the normal comparison with scale held, a nonzero residual can have equal finite and normal scores only when its square is the squared scale. If all positive residuals equal the scale, the pointwise moment inequality excludes attainment. The low-level clause gives both the subsingleton property and the exact existence test, also for a constant sample. [Half-t profile and low levels](../../lean/UnivariateML/Family/Student2Half.lean)

For the held-width reflected examples, the open regions are pairs of the form `(b - h, b + h)` for every `b` and `100 < h < R` with some `R > 100`. The right-hand neighborhood suffices because an increase in separation preserves the upper bound for centered fits. A finite witness continues to beat the boundary and centered bounds. Reflection gives two distinct winners. The prescribed ordinary-scale pair retains its exact set, and the open-region statement gives at least two winners. [Written held-width comparisons](2026-11-27-uniq-locscale-math-report.md#std-held-sd)

## Reading and effort by atlas row

| Family | Held | Checked proof and effort | Remaining branch |
| --- | --- | --- | --- |
| `ht` | `mu` | Used the ordinary Student center comparison with the half-density factor. Joined the conditional scale optimum, the contact and one-magnitude escapes, and the existing stationary height test. Proved nonconstancy of the squared-width profile by taking width to zero. | Global stationary finiteness |
| `ht` | `mu+sigma` | Kept the pinned endpoint count in the objective. Used the small-shape limit to transfer the positive-floor moment result to the full positive-shape chart. Joined the stationary criterion and proved analytic compact-interval finiteness. | Global stationary finiteness |
| `ht` | `sigma` | Profiled the endpoint to the minimum, pulled the residual-chart result back to physical levels by measurable splitting and translation, and joined the floor-or-stationary test and exact moment decision. | Joined |
| `lst` | `all free` | Used the closed df subtype to retain the Cauchy floor and compared both excluded faces. Joined the exact stationary test and the at-most-two-level nonattainment theorem. | Joint replicated crossing |
| `lst` | `df` | Applied the fixed-shape quadratic and the equal-coefficient collapse calculation. Joined the strict-atom singleton for df at least one, the critical subunit test, the Cauchy arc and the checked reflection witness. | Joined |
| `lst` | `df+sigma` | Transported the exact two-level cost classification through the common squared width and used the checked nonzero location polynomial with its full product comparison. | Joined |
| `lst` | `mu` | Kept zero residuals in the expanded height, compared the finite and normal scores at unequal radii, and joined the held-location criterion and exact nonattainment branches. | Joint replicated crossing |
| `lst` | `sigma` | Kept df one on the finite chart and compared every matched-scale Gaussian. Obtained a uniform centered bound from a compact df interval and a normal tail bound, then transported the reflected winners over an open region. | Joined |
| `std` | `all free` | Closed the ordinary-scale chart at df two for the score comparison. Joined all excluded heights, the constant-data divergence result, and geodesic conditional nuisance uniqueness at held df. | Joint replicated crossing |
| `std` | `mean` | Used the two-radii score identities against finite, Gaussian, Student-two and collapse heights. Retained the optional fixed mean count and joined the full weak stationary comparison. | Joint replicated crossing |
| `std` | `mean+sd` | Pulled the ordinary-scale score back along the held-sd shape curve. Joined the matched normal and critical collapse, the stationary comparison and the supercritical divergence path. | Scalar replicated crossing |
| `std` | `nu+sd` | Used the held-sd width in the polynomial root and product test and the pointwise all-count location theorem. Transferred the weighted envelope through the ordinary-scale formula. | Joined |
| `std` | `sd` | Used the held-sd scale curve for the four-level comparison and the critical-collapse trace. Extended the two-point witness using the uniform remote density bound, the Gaussian bound and continuity. | Joined |

## Open proof obligations

### Replicated paths

The joint path is shared by `std` all free, `std` mean, `lst` all free and `lst` mu. The scalar path concerns `std` mean+sd. The proof attempt reduced the comparison to the two compact shape intervals separated at df 30. Subtracting the separator height along the path gives a common separator scale for `Student2Crossing.separated_real_crossing`. The right-interval witness supplies the positive separator gap. Reversing the path parameter puts that interval on the side used by the generic lemma's uniform-height premise. The least-root specification would then use compactness of the equality set of the two continuous profile maxima. [Generic crossing lemma](../../lean/UnivariateML/Family/Student2Crossing.lean) · [Exact paths and samples](2026-11-27-tfree-atlas-math-report.md#exact-crossing-proofs)

The joint attempt stops at the shape-profile comparison certificates. The centered scale-score root and geodesic nuisance uniqueness are available, while the exact path still needs joint profile continuity and Lean proofs of the endpoint reversals, the uniform df-30 gap, and exclusion of both exterior shape tails. The interval source uses bounds for the log Gamma ratio and its derivative, positive scale brackets verified by score signs, and derivative bounds on dyadic cells. The scalar path removes the scale root. It still needs checked log Gamma and log enclosures for the endpoint reversals, the uniform separator comparison and the tails adjoining df two and the Gaussian end. The written interval checkers provide the cited margins. [Joint interval checker](2026-11-27-tfree-atlas-math-data/crossing.py) · [Scalar interval checker](2026-11-27-tfree-atlas-math-data/scalar_crossing.py)

### Half-t stationary lists

The `ht` mu proof works on the scale-score locus in squared width. As width approaches zero with every residual nonzero, the shape tends to zero and the profile tends to zero. Positivity at an interior width then rules out the constant analytic branch. At held scale the same compact finiteness argument uses analyticity of positive-shape Gamma and the zero-shape likelihood limit. A finite list on the entire positive chart needs an eventual signed score at both ends, including samples for which leading normal-end coefficients vanish. A value limit plus interior analyticity supplies compact finiteness. [Half-t root analysis](2026-11-25-halft-math-report.md#finite-root-list-for-general-inputs) · [Lean compact-profile input](../../lean/UnivariateML/Family/Student2Half.lean)

For held scale, differentiating the scalar log kernel and using the checked Gamma half-step formula suggests a direct route at the normal end. With squared standardized residuals `q_i`, the Laplace kernel of twice the per-observation log score is the inverse logistic term `2 / (1 + exp (-t))` plus the average of `(q_i - 1) * exp (-q_i * t) - (1 - exp (-q_i * t)) / t`. The removable value at zero allows an analytic first-nonzero-order argument. The limit at large positive `t` is at least one, which rules out the identically zero kernel. A checked integral representation for the heterogeneous sum and domination of the far part by a signed near-zero interval are still needed to conclude eventual sign in Lean. For scale free, the corresponding normal collar must control the profiled width, including coefficient cancellation. [Gamma half-step derivative and compact check](../../lean/UnivariateML/Family/Student2Half.lean)

## Verification

Both new modules passed direct `lake env lean` checks on the workstation through the CPU slot lock. The first integration build and the final cached recheck each completed successfully with **8668 jobs**. The final build includes the explicit low-level half-t existence tests and the strict-mass fixed-df singleton. The temporary imports were removed and `git diff --exit-code dev/lean/UnivariateML.lean` passed. The atlas checker passed with all thirteen expected regime keys. The axiom inspection of the thirteen family and three generic theorems reports only `propext`, `Classical.choice`, and `Quot.sound`.

## Checked public statements

The family declarations below are in `UnivariateML.AE7Student` with implicit `{n : ℕ}`. The names, hypotheses and conclusions are copied from the checked module.

### `ht` held `mu`

```lean
theorem ht_mu (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, b ≤ x i) →
      (∃ i j, b < x i ∧ b < x j ∧ x i ≠ x j) →
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood (withCenter w x b k) b p.1 p.2
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → ∀ a > 0,
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity b a (withCenter w x b k i)) < L p) ∧
    (∀ x : Fin n → ℝ, (∀ i, b ≤ x i) →
      let y := withCenter w x b k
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
      ((∀ i, y i ≠ b) → ∀ a c : ℝ, 0 < a →
        Set.Finite {u ∈ Icc a c | deriv (Student2Half.kernelProfile y b) u = 0}))
```

### `ht` held `mu+sigma`

```lean
theorem ht_mu_sigma (b : ℝ) (k : ℕ) {s : ℝ} (hs : 0 < s)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, b ≤ x i) →
      (∃ i j, b < x i ∧ b < x j ∧ x i ≠ x j) →
      let L := fun v ↦ SkewLSHalfT.likelihood (withCenter w x b k) b v s
      (∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) →
      (∃! v, v ∈ Ioi 0 ∧ IsMaxOn L (Ioi 0) v) ∧
      ∀ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v →
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity b s (withCenter w x b k i)) < L v) ∧
    (∀ x : Fin n → ℝ,
      let y := withCenter w x b k
      let L := fun v ↦ SkewLSHalfT.likelihood y b v s
      let G := ∏ i, 2 * SkewLSGaussian.φ ((y i-b)/s)/s
      ((∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) ↔
        ∃ v > 0, HasDerivAt L 0 v ∧ G ≤ L v) ∧
      (∀ a c : ℝ, 0 < a → Set.Finite {v ∈ Icc a c | deriv L v = 0})) ∧
    (∀ x : Fin n → ℝ, ∀ d : ℝ, (∀ i, x i = b ∨ x i = b+d) →
      let y := withCenter w x b k
      let N := Fintype.card (Σ i, Fin (w i)) + k
      let Q := d^2/s^2
      let W := ((Finset.univ.filter (fun i ↦ y i ≠ b)).card : ℝ)/N
      let L := fun v ↦ SkewLSHalfT.likelihood y b v s
      Set.Subsingleton {v ∈ Ioi 0 | IsMaxOn L (Ioi 0) v} ∧
      ((∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) ↔ 1 < W*(Q^2-2*Q)))
```

### `ht` held `sigma`

```lean
theorem ht_sigma {s : ℝ} (hs : 0 < s) (j : Fin (n + 1))
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (k : ℕ) (hk : 0 < k) :
    (∀ᵐ x : Fin (n+1) → ℝ ∂volume, (∀ i, x j ≤ x i) →
      let y := withCenter w (fun i ↦ x (j.succAbove i)) (x j) k
      let D := {p : ℝ × ℝ | (∀ i, p.1 ≤ y i) ∧ 1 ≤ p.2}
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → p.1 = x j ∧
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity (x j) s (y i)) < L p) ∧
    (∀ {N : ℕ} (y : Fin N → ℝ), 0 < N → ∀ i, (∀ j, y i ≤ y j) →
      ∀ d : ℝ, (∀ j, y j = y i ∨ y j = y i+d) →
      let Q := d^2/s^2
      let W := ((Finset.univ.filter (fun j ↦ y j ≠ y i)).card : ℝ)/N
      let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 1 ≤ p.2}
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
      Set.Subsingleton {p ∈ D | IsMaxOn L D p} ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ 1 < W*(Q^2-2*Q))) ∧
    (∀ {N : ℕ} (y : Fin N → ℝ) (i : Fin N), (∀ j, y i ≤ y j) →
      let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 1 ≤ p.2}
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
      let P := fun v ↦ SkewLSHalfT.likelihood y (y i) v s
      let G := ∏ j, 2 * SkewLSGaussian.φ ((y j-y i)/s)/s
      (∃ p ∈ D, IsMaxOn L D p) ↔ ∃ v ≥ 1, (v = 1 ∨ HasDerivAt P 0 v) ∧ G ≤ P v)
```

### `lst` held `all free`

```lean
theorem lst_all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood (expanded w x) p.1 p.2.2 p.2.1
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p →
        (∀ b s, 0 < s → (∏ i, TDist.normalDensity b s (expanded w x i)) < L p) ∧
        ∀ b, TDist.exponent (expanded w x) b 1 = 0 →
          exp (TDist.collapseLogValue (expanded w x) b 1) < L p) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := Fintype.card (Σ i, Fin (w i))
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood y p.1 p.2.2 p.2.1
      let F : Set ℝ := {z | (∃ b s, 0 < s ∧ z = ∏ i, TDist.normalDensity b s (y i)) ∨
        (∃ b, TDist.exponent y b 1 = 0 ∧ z = exp (TDist.collapseLogValue y b 1))}
      (∃ p ∈ D, IsMaxOn L D p) ↔ (∀ b, 2 * TDist.multiplicity y b ≤ N) ∧ ∃ p ∈ D,
        ((1 < p.2.2 ∧
            fderiv ℝ (fun z : ℝ × ℝ × ℝ ↦ TDist.logLik y z.1 z.2.2 z.2.1) p = 0) ∨
          (p.2.2 = 1 ∧ ∀ b s, 0 < s → TDist.likelihood y b 1 s ≤ L p)) ∧ sSup F ≤ L p) ∧
    (∀ x : Fin n → ℝ, ∀ a b : ℝ, (∀ i, x i = a ∨ x i = b) →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood (expanded w x) p.1 p.2.2 p.2.1
      ¬ ∃ p ∈ D, IsMaxOn L D p)
```

### `lst` held `df`

```lean
theorem lst_df {v : ℝ} (hv : 0 < v)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood (expanded w x) p.1 v p.2
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → ∀ b, TDist.exponent (expanded w x) b v = 0 →
        exp (TDist.collapseLogValue (expanded w x) b v) < L p) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := Fintype.card (Σ i, Fin (w i))
      let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood y p.1 v p.2
      (∃ p ∈ D, IsMaxOn L D p) ↔
        (∀ b, 0 < TDist.exponent y b v) ∨
        (v = 1 ∧ ∃ a b, a ≠ b ∧ 2 * TDist.multiplicity y a = N ∧
          ∀ i, y i = a ∨ y i = b) ∨
        (v < 1 ∧ (∀ b, 0 ≤ TDist.exponent y b v) ∧
          ∃ p ∈ D, fderiv ℝ (fun q : ℝ × ℝ ↦ TDist.logLik y q.1 v q.2) p = 0 ∧
            ∀ b, TDist.exponent y b v = 0 → exp (TDist.collapseLogValue y b v) ≤ L p)) ∧
    (∀ x : Fin n → ℝ, 1 ≤ v →
      let y := expanded w x
      let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood y p.1 v p.2
      (∀ b, 0 < TDist.exponent y b v) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ x : Fin n → ℝ, ∀ a b : ℝ, a < b →
      2 * TDist.multiplicity (expanded w x) a = Fintype.card (Σ i, Fin (w i)) →
      (∀ i, x i = a ∨ x i = b) → ∀ p,
      (p ∈ Cauchy.domain ∧ IsMaxOn
        (fun u : ℝ × ℝ ↦ TDist.logLik (expanded w x) u.1 1 u.2) Cauchy.domain p) ↔
        a < p.1 ∧ p.1 < b ∧ 0 < p.2 ∧ p.2^2 = (p.1 - a) * (b - p.1)) ∧
    (let x := Student2LocationScaleHeldDf.reflectedSubunitSample
     let L := fun p : ℝ × ℝ ↦ TDist.likelihood x p.1 (1/2) p.2
     let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
     ∃ m s : ℝ, m ≠ 0 ∧ 0 < s ∧ IsMaxOn L D (m,s) ∧ IsMaxOn L D (-m,s))
```

### `lst` held `df+sigma`

```lean
theorem lst_df_sigma {v s : ℝ} (hv : 0 < v) (hs : 0 < s)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃! m, IsMaxOn (fun u ↦ TDist.logLik (expanded w x) u v s) univ m) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let Q := v*s^2
      let P := locationNumerator y Q
      let R := {m : ℝ | P.IsRoot m}
      let K := fun m ↦ ∏ i, ((m-y i)^2+Q)
      P ≠ 0 ∧ R.Finite ∧ R.Nonempty ∧
        ∀ m, IsMaxOn (fun u ↦ TDist.logLik y u v s) univ m ↔
          m ∈ R ∧ ∀ u ∈ R, K m ≤ K u) ∧
    (∀ x : Fin n → ℝ, ∀ b c : ℝ, b < c → (∀ i, x i = b ∨ x i = c) →
      let y := expanded w x
      let Q := v*s^2
      let h := (c-b)/2
      let k := TDist.multiplicity y b
      let l := TDist.multiplicity y c
      let best := fun m ↦ IsMaxOn (fun u ↦ TDist.logLik y u v s) univ m
      ((k = l ∧ Q < h^2) →
        ∀ m, best m ↔ m = b+h+sqrt (h^2-Q) ∨ m = b+h-sqrt (h^2-Q)) ∧
      (¬ (k = l ∧ Q < h^2) → ∃! m, best m) ∧
      (k = 0 → ∀ m, best m ↔ m = c) ∧ (l = 0 → ∀ m, best m ↔ m = b)) ∧
    (∀ m, IsMaxOn (fun u ↦ TDist.logLik ![-5, 5] u 1 3) univ m ↔
      m = 4 ∨ m = -4) :=
  ⟨location_ae hv hs w hw hn,
    fun x ↦ lst_held_shape_scale_finite_roots (expanded w x) (expanded_pos w hw hn) hv hs,
    fun x _ _ hbc hx ↦ std_two_level_transfer (expanded w x) (expanded_pos w hw hn)
      hbc hv hs (fun _ ↦ hx _), StudentLocation.lst_two_point_maximizers⟩

/-- Weighted three-level uniqueness for standard Student location, joined
to the cleared-score prescription and the exact low-level optimizer sets. -/
theorem std_nu_sd {v σ : ℝ} (hv : 2 < v) (hσ : 0 < σ)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃! m, IsMaxOn (fun u ↦ TDist.stdLogLik (expanded w x) u v σ) univ m) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let Q := (v-2)*σ^2
      let P := locationNumerator y Q
      let R := {m : ℝ | P.IsRoot m}
      let K := fun m ↦ ∏ i, ((m-y i)^2+Q)
      P ≠ 0 ∧ R.Finite ∧ R.Nonempty ∧
        ∀ m, IsMaxOn (fun u ↦ TDist.stdLogLik y u v σ) univ m ↔
          m ∈ R ∧ ∀ u ∈ R, K m ≤ K u) ∧
    (∀ x : Fin n → ℝ, ∀ b c : ℝ, b < c → (∀ i, x i = b ∨ x i = c) →
      let y := expanded w x
      let Q := (v-2)*σ^2
      let h := (c-b)/2
      let k := TDist.multiplicity y b
      let l := TDist.multiplicity y c
      let best := fun m ↦ IsMaxOn (fun u ↦ TDist.stdLogLik y u v σ) univ m
      ((k = l ∧ Q < h^2) →
        ∀ m, best m ↔ m = b+h+sqrt (h^2-Q) ∨ m = b+h-sqrt (h^2-Q)) ∧
      (¬ (k = l ∧ Q < h^2) → ∃! m, best m) ∧
      (k = 0 → ∀ m, best m ↔ m = c) ∧ (l = 0 → ∀ m, best m ↔ m = b)) ∧
    (∀ m, IsMaxOn (fun u ↦ TDist.stdLogLik ![-2, 2] u 3 1) univ m ↔
      m = sqrt 3 ∨ m = -sqrt 3)
```

### `lst` held `mu`

```lean
theorem lst_mu (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) →
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood (withCenter w x b k) b p.1 p.2
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → ∀ a > 0,
        (∏ i, TDist.normalDensity b a (withCenter w x b k i)) < L p) ∧
    (∀ x : Fin n → ℝ,
      let y := withCenter w x b k
      let N := Fintype.card (Σ i, Fin (w i)) + k
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood y b p.1 p.2
      ((¬ BddAbove (L '' D)) ↔ ∃ i, y i = b) ∧
      ((∀ i, y i ≠ b) → (¬ ∃ p ∈ D, IsMaxOn L D p) →
        IsLUB (L '' D) (SkewLSHalfT.normalFace y b / (2 : ℝ)^N)) ∧
      ((¬ ∃ i j, y i ≠ b ∧ y j ≠ b ∧ (y i-b)^2 ≠ (y j-b)^2) →
        ¬ ∃ p ∈ D, IsMaxOn L D p) ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ i, y i ≠ b) ∧ ∃ v > 0, ∃ a > 0,
        TDist.scaleScore y b v a = 0 ∧
        HasDerivAt (fun u ↦ TDist.likelihood y b u a) 0 v ∧
        SkewLSHalfT.normalFace y b / (2 : ℝ)^N ≤ L (v,a)))
```

### `lst` held `sigma`

```lean
theorem lst_sigma {s : ℝ} (hs : 0 < s)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      let D := (univ : Set ℝ) ×ˢ Ici (1 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood (expanded w x) p.1 p.2 s
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → ∀ b,
        (∏ i, TDist.normalDensity b s (expanded w x i)) < L p) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := Fintype.card (Σ i, Fin (w i))
      let D := (univ : Set ℝ) ×ˢ Ici (1 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood y p.1 p.2 s
      let G := ∏ i, TDist.normalDensity ((∑ j, y j) / N) s (y i)
      (∃ p ∈ D, IsMaxOn L D p) ↔ ∃ p ∈ D,
        ((1 < p.2 ∧ fderiv ℝ (fun q : ℝ × ℝ ↦ TDist.logLik y q.1 q.2 s) p = 0) ∨
          (p.2 = 1 ∧ ∀ b, TDist.likelihood y b 1 s ≤ L p)) ∧ G ≤ L p) ∧
    (∀ p : ℝ × ℝ,
      let D := (univ : Set ℝ) ×ˢ Ici (1 : ℝ)
      let L := fun z : ℝ × ℝ ↦ TDist.logLik ![-100,100] z.1 z.2 1
      (p ∈ D ∧ IsMaxOn L D p) ↔
        p.2 = 1 ∧ (p.1 = sqrt 9999 ∨ p.1 = -sqrt 9999)) ∧
    (∃ R > (100 : ℝ), ∀ b h : ℝ, 100 < h → h < R →
      let D := (univ : Set ℝ) ×ˢ Ici (1 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood ![b-h,b+h] p.1 p.2 1
      ∃ m q : ℝ, m ≠ 0 ∧ 1 ≤ q ∧ IsMaxOn L D (b+m,q) ∧ IsMaxOn L D (b-m,q))
```

### `std` held `all free`

```lean
theorem std_all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 2 < p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood (expanded w x) p.1 p.2.2 p.2.1
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p →
        (∀ b s, 0 < s → (∏ i, TDist.normalDensity b s (expanded w x i)) < L p ∧
          TDist.likelihood (expanded w x) b 2 s < L p) ∧
        ∀ b, TDist.exponent (expanded w x) b 2 = 0 →
          exp (TDist.collapseLogValue (expanded w x) b 2) < L p) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := Fintype.card (Σ i, Fin (w i))
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 2 < p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood y p.1 p.2.2 p.2.1
      (∃ p ∈ D, IsMaxOn L D p) ↔
        (∀ b, 3 * TDist.multiplicity y b ≤ 2 * N) ∧
        ∃ p ∈ D,
          fderiv ℝ (fun z : ℝ × ℝ × ℝ ↦ TDist.logLik y z.1 z.2.2 z.2.1) p = 0 ∧
          (∀ b s, 0 < s → (∏ i, TDist.normalDensity b s (y i)) ≤ L p) ∧
          (∀ b s, 0 < s → TDist.likelihood y b 2 s ≤ L p) ∧
          (∀ b, TDist.exponent y b 2 = 0 → exp (TDist.collapseLogValue y b 2) ≤ L p)) ∧
    (∀ x : Fin n → ℝ, ∀ b : ℝ, (∀ i, x i = b) →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 2 < p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood (expanded w x) p.1 p.2.2 p.2.1
      ¬ BddAbove (L '' D)) ∧
    (∀ x : Fin n → ℝ, ∀ v > 2, ∀ p q : ℝ × ℝ, 0 < p.2 → 0 < q.2 →
      let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun u : ℝ × ℝ ↦ TDist.stdLogLik (expanded w x) u.1 v u.2
      IsMaxOn L D p → IsMaxOn L D q → p = q)
```

### `std` held `mean`

```lean
theorem std_mean (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) →
      let D := Ioi (0 : ℝ) ×ˢ Ioi (2 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood (withCenter w x b k) b p.2 p.1
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p →
        (∀ a > 0, (∏ i, TDist.normalDensity b a (withCenter w x b k i)) < L p ∧
          TDist.likelihood (withCenter w x b k) b 2 a < L p) ∧
        (TDist.exponent (withCenter w x b k) b 2 = 0 →
          exp (TDist.collapseLogValue (withCenter w x b k) b 2) < L p)) ∧
    (∀ x : Fin n → ℝ,
      let y := withCenter w x b k
      let D := Ioi (0 : ℝ) ×ˢ Ioi (2 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood y b p.2 p.1
      let E := TDist.exponent y b 2
      let F : Set ℝ := {z | (∃ a > 0, z = ∏ i, TDist.normalDensity b a (y i)) ∨
        (∃ a > 0, z = TDist.likelihood y b 2 a) ∨
        (E = 0 ∧ z = exp (TDist.collapseLogValue y b 2))}
      (∃ p ∈ D, IsMaxOn L D p) ↔ 0 ≤ E ∧ ∃ p ∈ D,
        fderiv ℝ (fun q : ℝ × ℝ ↦ TDist.logLik y b q.2 q.1) p = 0 ∧ sSup F ≤ L p)
```

### `std` held `mean+sd`

```lean
theorem std_mean_sd (b : ℝ) (k : ℕ) {σ : ℝ} (hσ : 0 < σ)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) →
      let L := fun v ↦ exp (TDist.stdLogLik (withCenter w x b k) b v σ)
      (∃ v ∈ Ioi 2, IsMaxOn L (Ioi 2) v) →
      (∃! v, v ∈ Ioi 2 ∧ IsMaxOn L (Ioi 2) v) ∧
      ∀ v ∈ Ioi 2, IsMaxOn L (Ioi 2) v →
        (∏ i, TDist.normalDensity b σ (withCenter w x b k i)) < L v ∧
        (TDist.exponent (withCenter w x b k) b 2 = 0 →
          exp (StudentFaces.fixedSdCollapseLog (withCenter w x b k) b) < L v)) ∧
    (∀ x : Fin n → ℝ,
      let y := withCenter w x b k
      let N := Fintype.card (Σ i, Fin (w i)) + k
      let M := 3 * TDist.multiplicity y b
      let L := fun v ↦ exp (TDist.stdLogLik y b v σ)
      let C := if TDist.exponent y b 2 = 0 then exp (StudentFaces.fixedSdCollapseLog y b) else 0
      let G := ∏ i, TDist.normalDensity b σ (y i)
      (2*N < M → Tendsto L (𝓝[>] 2) atTop) ∧
      ((∃ v ∈ Ioi 2, IsMaxOn L (Ioi 2) v) ↔
        0 ≤ TDist.exponent y b 2 ∧ ∃ v > 2, HasDerivAt L 0 v ∧ max C G ≤ L v))
```

### `std` held `nu+sd`

```lean
theorem std_nu_sd {v σ : ℝ} (hv : 2 < v) (hσ : 0 < σ)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃! m, IsMaxOn (fun u ↦ TDist.stdLogLik (expanded w x) u v σ) univ m) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let Q := (v-2)*σ^2
      let P := locationNumerator y Q
      let R := {m : ℝ | P.IsRoot m}
      let K := fun m ↦ ∏ i, ((m-y i)^2+Q)
      P ≠ 0 ∧ R.Finite ∧ R.Nonempty ∧
        ∀ m, IsMaxOn (fun u ↦ TDist.stdLogLik y u v σ) univ m ↔
          m ∈ R ∧ ∀ u ∈ R, K m ≤ K u) ∧
    (∀ x : Fin n → ℝ, ∀ b c : ℝ, b < c → (∀ i, x i = b ∨ x i = c) →
      let y := expanded w x
      let Q := (v-2)*σ^2
      let h := (c-b)/2
      let k := TDist.multiplicity y b
      let l := TDist.multiplicity y c
      let best := fun m ↦ IsMaxOn (fun u ↦ TDist.stdLogLik y u v σ) univ m
      ((k = l ∧ Q < h^2) →
        ∀ m, best m ↔ m = b+h+sqrt (h^2-Q) ∨ m = b+h-sqrt (h^2-Q)) ∧
      (¬ (k = l ∧ Q < h^2) → ∃! m, best m) ∧
      (k = 0 → ∀ m, best m ↔ m = c) ∧ (l = 0 → ∀ m, best m ↔ m = b)) ∧
    (∀ m, IsMaxOn (fun u ↦ TDist.stdLogLik ![-2, 2] u 3 1) univ m ↔
      m = sqrt 3 ∨ m = -sqrt 3)
```

### `std` held `sd`

```lean
theorem std_sd {σ : ℝ} (hσ : 0 < σ)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
      let L := fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik (expanded w x) p.1 p.2 σ)
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → ∀ b,
        (∏ i, TDist.normalDensity b σ (expanded w x i)) < L p ∧
        (TDist.exponent (expanded w x) b 2 = 0 →
          exp (StudentFaces.fixedSdCollapseLog (expanded w x) b) < L p)) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
      let L := fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik y p.1 p.2 σ)
      let E := fun b ↦ TDist.exponent y b 2
      let F : Set ℝ := {z | (∃ b, z = ∏ i, TDist.normalDensity b σ (y i)) ∨
        (∃ b, E b = 0 ∧ z = exp (StudentFaces.fixedSdCollapseLog y b))}
      (∃ p ∈ D, IsMaxOn L D p) ↔ (∀ b, 0 ≤ E b) ∧ ∃ p ∈ D,
        fderiv ℝ (fun q : ℝ × ℝ ↦ TDist.stdLogLik y q.1 q.2 σ) p = 0 ∧ sSup F ≤ L p) ∧
    (let L := fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik ![-100,100] p.1 p.2 1)
     let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
     ∃ m q : ℝ, m ≠ 0 ∧ 2 < q ∧ IsMaxOn L D (m,q) ∧ IsMaxOn L D (-m,q)) ∧
    (∃ R > (100 : ℝ), ∀ b h : ℝ, 100 < h → h < R →
      let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
      let L := fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik ![b-h,b+h] p.1 p.2 1)
      ∃ m q : ℝ, m ≠ 0 ∧ 2 < q ∧ IsMaxOn L D (b+m,q) ∧ IsMaxOn L D (b-m,q))
```

### Generic comparison statements

These declarations are in `UnivariateML.AE7Envelope`. The first compares sample derivatives at equal-height winners of two charts. The second cancels positive counts to compare spatial scores. The third compares a weighted finite fit with a height that can depend on all sample coordinates, including an atom that moves with one coordinate.

```lean
variable {E P Q : Type*}
  [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]
  [TopologicalSpace P] [LocallyCompactSpace P] [SecondCountableTopology P]
  [TopologicalSpace Q] [LocallyCompactSpace Q] [SecondCountableTopology Q]
```

```lean
theorem ae_cross_derivative {S : Set (P × E)} {T : Set (Q × E)}
    {L : P → E → ℝ} {G : Q → E → ℝ}
    {D : P → E → E →L[ℝ] ℝ} {B : Q → E → E →L[ℝ] ℝ}
    (hS : IsOpen S) (hT : IsOpen T)
    (hL : ContinuousOn (fun z : P × E ↦ L z.1 z.2) S)
    (hG : ContinuousOn (fun z : Q × E ↦ G z.1 z.2) T)
    (hD : ContinuousOn (fun z : P × E ↦ D z.1 z.2) S)
    (hB : ContinuousOn (fun z : Q × E ↦ B z.1 z.2) T)
    (hd : ∀ p x, (p,x) ∈ S → HasFDerivAt (L p) (D p x) x)
    (hb : ∀ q x, (q,x) ∈ T → HasFDerivAt (G q) (B q x) x)
    (μ : Measure E) [Measure.IsAddHaarMeasure μ] :
    ∀ᵐ x ∂μ, ∀ p q,
      UniqueAE.Winner S L x p → UniqueAE.Winner T G x q →
      L p x = G q x → D p x = B q x
```

The two weighted statements use implicit `{n : ℕ}`.

```lean
theorem ae_cross_scores {U : Set (P × ℝ)} {V : Set (Q × ℝ)}
    {f d : P × ℝ → ℝ} {g b : Q × ℝ → ℝ} {c : P → ℝ} {a : Q → ℝ}
    (hU : IsOpen U) (hV : IsOpen V)
    (hf : ContinuousOn f U) (hg : ContinuousOn g V)
    (hd : ContinuousOn d U) (hb : ContinuousOn b V)
    (hc : ContinuousOn (fun z : P × ℝ ↦ c z.1) U)
    (ha : ContinuousOn (fun z : Q × ℝ ↦ a z.1) V)
    (hfd : ∀ p t, (p,t) ∈ U → HasDerivAt (fun s ↦ f (p,s)) (d (p,t)) t)
    (hgb : ∀ q t, (q,t) ∈ V → HasDerivAt (fun s ↦ g (q,s)) (b (q,t)) t)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q,
      UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f c w) x p →
      UniqueAE.Winner (AE3WeightedChart.domain V) (AE3WeightedChart.likelihood g a w) x q →
      AE3WeightedChart.likelihood f c w p x = AE3WeightedChart.likelihood g a w q x →
      ∀ i, d (p,x i) = b (q,x i)
```

```lean
theorem ae_cross_height {U : Set (P × ℝ)} {f d : P × ℝ → ℝ} {c : P → ℝ}
    (hU : IsOpen U) (hf : ContinuousOn f U) (hd : ContinuousOn d U)
    (hc : ContinuousOn (fun z : P × ℝ ↦ c z.1) U)
    (hfd : ∀ p t, (p,t) ∈ U → HasDerivAt (fun s ↦ f (p,s)) (d (p,t)) t)
    (w : Fin n → ℕ) {W : Set (Fin n → ℝ)} {G : (Fin n → ℝ) → ℝ}
    {B : (Fin n → ℝ) → (Fin n → ℝ) →L[ℝ] ℝ}
    (hW : IsOpen W) (hG : ContinuousOn G W) (hB : ContinuousOn B W)
    (hGB : ∀ x ∈ W, HasFDerivAt G (B x) x) :
    ∀ᵐ x : Fin n → ℝ ∂volume, x ∈ W → ∀ p,
      UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f c w) x p →
      AE3WeightedChart.likelihood f c w p x = G x →
      ∀ i, (w i : ℝ) * d (p,x i) = B x (Pi.single i 1)
```
