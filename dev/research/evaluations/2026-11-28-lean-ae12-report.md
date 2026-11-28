# Almost-everywhere uniqueness for skew Student

TASK-552 · 2026-11-28 · baseline `9f6f5bab`

Lean checks 13 held-mask declarations in occupied-level coordinates. Each joins the attainment criterion to an almost-everywhere finite winner result. The all-free theorem also gives nonattainment on one or two observed levels, the equally replicated three-level branch, and uniqueness when attained in ordinary sample coordinates at every positive sample size. The atlas fragment leaves coverage grades for independent review. [Family module](../../lean/UnivariateML/Family/AE12SSTD.lean) · [Atlas map](../existence-atlas/lean-map.d/lean-ae12.csv)

## Proof and scope

The count vector can contain zeros. `AE11Occupied.counts` restricts the experiment to its occupied indices, and `expanded_compression` identifies the physical sample up to permutation. The measure is Lebesgue measure in those occupied-level coordinates. Pointwise criteria quantify over every level vector, including constants and collisions. The a.e. branches use injectivity when counting distinct observed levels. A positive total count is the nonempty-sample condition.

In denominator widths the left fraction is `a = 1 / (1 + ξ^2)`, and the inverse width is the reciprocal of the sum of those widths. The Lean transports preserve the public mean, squared sd and squared skew. The finite objective on the expanded sample is the exponential of the weighted log likelihood. The squared positive parts have a common first derivative at the join, so the comparison includes join observations. At tied winners the compact comparison identifies their weighted sample derivatives. Cancelling the positive counts gives the rational score equations. [Earlier score proof](2026-11-27-lean-ae4-report.md#skew-student) · [Weighted envelope](2026-11-28-lean-ae5-report.md#shared-theorem) · [Cross-chart comparison](2026-11-28-lean-ae7-report.md#generic-tools)

The balanced three-level proof uses the location and both width equations. A join at the middle level forces that observation to be the midpoint of the outer two. The union of those hyperplanes over permutations is null. On a strict split, the common scores give a strictly monotone spacing equation and then determine the shape and both widths. The pointwise criterion still covers samples on the midpoint hyperplane. The two-level proof keeps the shape and total width fixed. It moves the join onto one observation and assigns almost all the width to the other side, strictly decreasing the weighted residual penalty. This covers bounded and divergent likelihoods. [Written small-sample proof](2026-11-27-uniq-generic-math-report.md#pilot-2-skew-student-all-free)

For the normal branches, the exterior score cubics allow at most two intersections on one side and one on the other. At unit skew and fixed mean, two distinct nonzero radii suffice. For half faces with free mean and held shape, the proof differentiates `x i - x j` where `j` is the contacted extreme. Scores at the other levels determine the join and broad width at an alleged tie. The finite fit then loses by its positive narrow width, which lowers its peak. At held skew and free mean, the moving critical atom is handled on its noncollision chart using the logarithmic collapse scores at the other levels. At held mean, the critical exponent is positive off a null set. [Piecewise separation](2026-11-27-uniq-skew2-math-report.md#skew-student-separation)

## Open obligations

- The six-level reflected witness for the eight free-skew masks requires the strict height certificate at the given dyadic sample and hold values. Lean checks the reflected finite likelihood identity and the hold charts. Forcing a finite winner away from the reflection fixed set still requires comparing the prescribed shape-31 witness to that fixed set and all compatible ends. At free shape and width, this includes a soundness proof and replay of the 35,819-box rational cover for the shape-two bulk, plus the analytic and outward real bounds on the other heights. [Exact six-level certificate](2026-11-27-sstd-atlas-math-report.md#six-level-sample-and-exact-separation)
- The fixed-shape score and height results characterize the maximizing set by comparison over stationary points in the masks that give such a comparison. A finite representative list needs the partition at the join equations, the positive square-root relation for held variance, and a proof of finitely many connected semialgebraic components with constant height on each. The scalar scale-only mask already has a checked finite root list. [Written component prescription](2026-11-27-sstd-atlas-math-report.md#fixed-shape-component-comparison)
- Strict comparison to positive-width shape-two faces requires a chart at `q = 2` with the appropriate mean and skew relations. The existing finite-score theorem uses `q > 2`. Its exterior polynomial argument indicates how to extend the score comparison, but this chart and its height comparison remain open. Free-skew critical collapse needs the skew profile on each sign cell, including endpoint fractions. The moving-atom result here treats an interior held fraction.
- Held-mean half comparisons require a strict-support chart and the moving-contact chart that substitutes the compatible width or shape. With mean and sd held, the forced contact penalties remain in the pointwise criterion. The general written face comparison uses six levels after discarding active contact levels, so it supplies no blanket strict-face result at the smaller finite-winner thresholds. The all-free normal comparison at three levels also remains open. [Joint envelope and contacts](2026-11-27-sstd-atlas-math-report.md#joint-envelope) · [Source threshold](2026-11-27-uniq-skew2-math-report.md#skew-student-separation)
- The source also discusses an isolated finite/collapse crossing for `mean+nu+xi` and a separate strict-attainment example for `mean+sd+xi`. The pointwise criteria retain equality where appropriate. These supplementary examples were not re-certified here. [Critical crossing](2026-11-25-sstdsged-math-report.md#which-model-wins)

The all-free starting point already contains an exact abstract boundary-envelope criterion in `SS3AllFree.envelope_criterion`. The additional shape-two dual and half-cell certificate in the existence atlas remains a separate obligation. The checked thresholds agree with the written finite-uniqueness claims. [Existing all-free criterion](../../lean/UnivariateML/Family/SS3AllFree.lean#L349) · [Coverage audit](2026-11-28-atlas-audit1-report.md#how-coverage-was-judged)

## Effort by target

| Held | Work checked | Remaining at atlas scope |
| --- | --- | --- |
| `all free` | Exact joint boundary criterion, direct ordinary-sample statement, and strict comparison with positive-width normal profiles at four levels. | The named six-level reflection certificate, strict shape-two, half-law and critical-collapse comparisons, and the three-level normal comparison remain open. |
| `mean` | Ordinary-width and held-mean transport, exact SS3 boundary criterion, strict normal separation, and the pinned collapse exponent. | The named six-level witness and strict shape-two and moving half-face comparisons remain open. |
| `mean+nu` | Held-mean inverse-width chart. Exact ranking of all feasible stationary solutions against both half profiles and compatible collapse. The pinned collapse exponent is positive off a null set. | The finite stationary-component enumeration, strict half-profile separation, and the named six-level witness remain open. |
| `mean+nu+sd` | Variance determines inverse width, and the mean then determines the join. The exact stationary skew comparison retains the two penalized half-contact values on their pointwise branches. | The stationary-component enumeration, strict half-profile separation, and the named six-level witness remain open. |
| `mean+nu+xi` | Finite scale-score roots and the exact maximizing set, the outward and unit-skew singleton and nonattainment alternatives, and exclusion of critical collapse off a null set. | The listed uniqueness and attainment branches are checked. |
| `mean+sd` | Both physical moment identities, exact contact-aware boundary criterion, strict normal separation, and exclusion of pinned critical collapse off a null set. | The strict half-face comparisons and the named six-level witness remain open. |
| `mean+sd+xi` | The scalar shape criterion includes the exact held normal and collapse heights. The normal height is strictly lower at finite winners off a null set, and the critical collapse exponent is positive there. | The listed uniqueness and attainment branches are checked. |
| `mean+xi` | The joint scale and shape criterion uses the physical held mean. The normal height is strictly lower off a null set, and pinned collapse is absent there. | Strict comparison against the positive-width shape-two profiles remains open. |
| `nu` | Exact ranking of all stationary solutions and compatible ends. The two moving half profiles at extreme observations are strictly below finite winners almost everywhere. | The stationary-component enumeration, moving critical-collapse comparison with free skew, and the named six-level witness remain open. |
| `nu+sd` | Exact stationary ranking and strict comparison with both moving extreme half faces at the prescribed widths. | The stationary-component enumeration and named six-level witness remain open. |
| `nu+xi` | Exact stationary and collapse criterion, strict comparison with the moving critical atom almost everywhere, and the unit-skew Student equivalence on all samples. | The finite stationary-component enumeration remains open. |
| `sd` | Exact variance-preserving criterion and strict positive-width normal separation. | The moving half-face and critical-collapse comparisons and the named six-level witness remain open. |
| `sd+xi` | Exact boundary criterion and strict comparison with the normal and moving critical-collapse heights. The two-sided neighborhood holds for every positive held sd. | The listed uniqueness and attainment branches are checked. |

## Verification

Both new modules passed standalone Lean checks on the workstation using one locked CPU slot, `nice -n 10` and `LEAN_NUM_THREADS=1`. The existing tree built with 8,994 jobs. The final `lake build` with both temporary root imports completed successfully with **8,998 jobs**. The root import file was restored and the diff check exited zero. The atlas check exited zero with 13 new map entries.

## Checked family statements

The code blocks copy the declarations. Each passage names the atlas hold and describes the scope of the result.

### `all free`

Four occupied levels or three equally replicated levels give an almost-everywhere singleton when attained. At most two observed levels preclude attainment. Exact joint boundary criterion, direct ordinary-sample statement, and strict comparison with positive-width normal profiles at four levels. [`UnivariateML.AE12SSTD.allFree`](../../lean/UnivariateML/Family/AE12SSTD.lean#L2512)

```lean
theorem allFree {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts)) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let hy := expanded_card_pos hw hn
      let L := SS3AllFree.objective y
      (∃ p ∈ SS3AllFree.domain, IsMaxOn L SS3AllFree.domain p) ↔
        BddAbove (L '' SS3AllFree.domain) ∧ ∃ p ∈ SS3AllFree.domain,
          fderiv ℝ L p = 0 ∧ ∀ B, SS3AllFree.boundaryValue y hy B → B ≤ L p) ∧
    (∀ (x : Fin n → ℝ) (l r : ℝ), (∀ i, x i = l ∨ x i = r) →
      ¬ ∃ p ∈ SS3AllFree.domain,
        IsMaxOn (SS3AllFree.objective (expanded w x)) SS3AllFree.domain p) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let y := expanded w x
      let hy := expanded_card_pos hw hn
      let L := SS3AllFree.objective y
      (∃! p, p ∈ SS3AllFree.domain ∧ IsMaxOn L SS3AllFree.domain p) ↔
        BddAbove (L '' SS3AllFree.domain) ∧ ∃ p ∈ SS3AllFree.domain,
          fderiv ℝ L p = 0 ∧ ∀ B, SS3AllFree.boundaryValue y hy B → B ≤ L p) ∧
    (n = 3 → (∃ c > 0, ∀ i, w i = c) →
      ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let y := expanded w x
      let hy := expanded_card_pos hw hn
      let L := SS3AllFree.objective y
      (∃! p, p ∈ SS3AllFree.domain ∧ IsMaxOn L SS3AllFree.domain p) ↔
        BddAbove (L '' SS3AllFree.domain) ∧ ∃ p ∈ SS3AllFree.domain,
          fderiv ℝ L p = 0 ∧ ∀ B, SS3AllFree.boundaryValue y hy B → B ≤ L p) ∧
    (∀ (N : ℕ), 0 < N → ∀ᵐ x : Fin N → ℝ ∂volume,
      (∃! p, p ∈ SS3AllFree.domain ∧ IsMaxOn (SS3AllFree.objective x) SS3AllFree.domain p) ↔
        ∃ p ∈ SS3AllFree.domain, IsMaxOn (SS3AllFree.objective x) SS3AllFree.domain p) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let y := expanded w x
      let L := SS3AllFree.objective y
      ∀ p ∈ SS3AllFree.domain, IsMaxOn L SS3AllFree.domain p →
        ∀ c s, 0 < s → ∀ a ∈ Ioo (0 : ℝ) 1, SS3Normal.normalValue y a c (1/s) < L p)
```

### `mean`

Four occupied levels give almost-everywhere uniqueness when the held-mean fit attains. Ordinary-width and held-mean transport, exact SS3 boundary criterion, strict normal separation, and the pinned collapse exponent. [`UnivariateML.AE12SSTD.heldMean`](../../lean/UnivariateML/Family/AE12SSTD.lean#L3370)

```lean
theorem heldMean {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m : ℝ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldMean.objective y m
      (∃ p ∈ SS3HeldMean.domain, IsMaxOn L SS3HeldMean.domain p) ↔
        BddAbove (L '' SS3HeldMean.domain) ∧ ∃ p ∈ SS3HeldMean.domain, fderiv ℝ L p = 0 ∧
        ∀ B, SS3HeldMean.boundaryValue y m B → B ≤ L p) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldMean.objective (expanded w x) m
      0 < TDist.exponent (expanded w x) m 2 ∧
      ((∃! p, p ∈ SS3HeldMean.domain ∧ IsMaxOn L SS3HeldMean.domain p) ↔
        (∃ p ∈ SS3HeldMean.domain, IsMaxOn L SS3HeldMean.domain p)) ∧
      ∀ p ∈ SS3HeldMean.domain, IsMaxOn L SS3HeldMean.domain p →
        ∀ t : ℝ × ℝ, t ∈ (Ioi 0 ×ˢ Ioo 0 1 : Set (ℝ × ℝ)) →
          SS3Normal.normalValue (expanded w x) (t.2) (m-SS3Normal.normalHalfMoment*(1-2*t.2)*t.1) (1/t.1) < L p)
```

### `mean+nu`

Three occupied levels give almost-everywhere uniqueness with mean and shape held. Held-mean inverse-width chart. Exact ranking of all feasible stationary solutions against both half profiles and compatible collapse. The pinned collapse exponent is positive off a null set. [`UnivariateML.AE12SSTD.heldMeanShape`](../../lean/UnivariateML/Family/AE12SSTD.lean#L2994)

```lean
theorem heldMeanShape {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m q : ℝ) (hq : 2 < q) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldMeanShape.objective y m q
      let H := fun p ↦ ∀ B, SS3HeldMeanShape.boundaryValue y m q B → B ≤ L p
      ((∃ p ∈ SS3HeldMeanShape.domain, IsMaxOn L SS3HeldMeanShape.domain p) ↔
        BddAbove (L '' SS3HeldMeanShape.domain) ∧ ∃ p ∈ SS3HeldMeanShape.domain, fderiv ℝ L p = 0 ∧ H p) ∧
      ∀ p ∈ SS3HeldMeanShape.domain, IsMaxOn L SS3HeldMeanShape.domain p ↔
        BddAbove (L '' SS3HeldMeanShape.domain) ∧ fderiv ℝ L p = 0 ∧ H p ∧
          ∀ r ∈ SS3HeldMeanShape.domain, fderiv ℝ L r = 0 → L r ≤ L p) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldMeanShape.objective (expanded w x) m q
      0 < TDist.exponent (expanded w x) m q ∧
      ((∃! p, p ∈ SS3HeldMeanShape.domain ∧ IsMaxOn L SS3HeldMeanShape.domain p) ↔
        (∃ p ∈ SS3HeldMeanShape.domain, IsMaxOn L SS3HeldMeanShape.domain p)))
```

### `mean+nu+sd`

Three occupied levels give almost-everywhere uniqueness with both moments and shape held. Variance determines inverse width, and the mean then determines the join. The exact stationary skew comparison retains the two penalized half-contact values on their pointwise branches. [`UnivariateML.AE12SSTD.heldMeanShapeSd`](../../lean/UnivariateML/Family/AE12SSTD.lean#L3177)

```lean
theorem heldMeanShapeSd {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m q σ : ℝ) (hq : 2 < q) (hσ : 0 < σ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let L := SS3HeldMomentsShape.objective y m q σ
      let H := fun p ↦ max (SS3HeldMomentsShape.halfFace y m q σ false) (SS3HeldMomentsShape.halfFace y m q σ true) ≤ L p
      ((∃ p ∈ (Ioo (0 : ℝ) 1), IsMaxOn L (Ioo (0 : ℝ) 1) p) ↔
        BddAbove (L '' (Ioo (0 : ℝ) 1)) ∧ ∃ p ∈ (Ioo (0 : ℝ) 1), deriv L p = 0 ∧ H p) ∧
      ∀ p ∈ (Ioo (0 : ℝ) 1), IsMaxOn L (Ioo (0 : ℝ) 1) p ↔
        BddAbove (L '' (Ioo (0 : ℝ) 1)) ∧ deriv L p = 0 ∧ H p ∧
          ∀ r ∈ (Ioo (0 : ℝ) 1), deriv L r = 0 → L r ≤ L p) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldMomentsShape.objective (expanded w x) m q σ
      (∃! p, p ∈ (Ioo (0 : ℝ) 1) ∧ IsMaxOn L (Ioo (0 : ℝ) 1) p) ↔
        (∃ p ∈ (Ioo (0 : ℝ) 1), IsMaxOn L (Ioo (0 : ℝ) 1) p))
```

### `mean+nu+xi`

Three occupied levels give an almost-everywhere singleton when the inverse-width fit attains. Finite scale-score roots and the exact maximizing set, the outward and unit-skew singleton and nonattainment alternatives, and exclusion of critical collapse off a null set. [`UnivariateML.AE12SSTD.heldMeanShapeSkew`](../../lean/UnivariateML/Family/AE12SSTD.lean#L4158)

```lean
theorem heldMeanShapeSkew {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m q a : ℝ) (hq : 2 < q) (ha : a ∈ Ioo (0 : ℝ) 1) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let e := TwoPieceStudent.halfMoment q * (1-2*a)
      let f := TwoPieceStudent.logAlongAtom y m q a e
      let E := TDist.exponent y m q
      let C := TwoPieceStudent.collapseLogHeight y m q a e
      let R := {u : ℝ | 0 < u ∧ TwoPieceStudent.scaleScore y m q a e u = 0}
      R.Finite ∧
        {u ∈ Ioi 0 | IsMaxOn f (Ioi 0) u} =
          {u ∈ R | (0 < E ∨ E = 0 ∧ C ≤ f u) ∧ ∀ v ∈ R, f v ≤ f u} ∧
        ((∀ i, 0 ≤ (x i-m)*e) →
          ((∃! u, 0 < u ∧ IsMaxOn f (Ioi 0) u) ↔ 0 < E) ∧
            (E ≤ 0 → ∀ u > 0, ¬ IsMaxOn f (Ioi 0) u))) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let y := expanded w x
      let e := TwoPieceStudent.halfMoment q * (1-2*a)
      let f := TwoPieceStudent.logAlongAtom y m q a e
      let E := TDist.exponent y m q
      let C := TwoPieceStudent.collapseLogHeight y m q a e
      let R := {u : ℝ | 0 < u ∧ TwoPieceStudent.scaleScore y m q a e u = 0}
      0 < E ∧ ((∃! u, 0 < u ∧ IsMaxOn f (Ioi 0) u) ↔
        ∃ u ∈ R, 0 < E ∨ E = 0 ∧ C ≤ f u))
```

### `mean+sd`

Four occupied levels give almost-everywhere uniqueness when the fit with both moments held attains. Both physical moment identities, exact contact-aware boundary criterion, strict normal separation, and exclusion of pinned critical collapse off a null set. [`UnivariateML.AE12SSTD.heldMeanSd`](../../lean/UnivariateML/Family/AE12SSTD.lean#L3922)

```lean
theorem heldMeanSd {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m σ : ℝ) (hσ : 0 < σ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let L := SS3HeldMoments.objectiveChart y m σ
      (∃ p ∈ SS3HeldMoments.domain, IsMaxOn L SS3HeldMoments.domain p) ↔
        BddAbove (L '' SS3HeldMoments.domain) ∧ ∃ p ∈ SS3HeldMoments.domain, fderiv ℝ L p = 0 ∧
        ∀ B, SS3HeldMoments.boundaryValue y m σ B → B ≤ L p) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldMoments.objectiveChart (expanded w x) m σ
      0 < TDist.exponent (expanded w x) m 2 ∧
      ((∃! p, p ∈ SS3HeldMoments.domain ∧ IsMaxOn L SS3HeldMoments.domain p) ↔
        (∃ p ∈ SS3HeldMoments.domain, IsMaxOn L SS3HeldMoments.domain p)) ∧
      ∀ p ∈ SS3HeldMoments.domain, IsMaxOn L SS3HeldMoments.domain p →
        ∀ t : ℝ, t ∈ (Ioo 0 1 : Set (ℝ)) →
          SS3Normal.normalValue (expanded w x) (t) (SS3HeldMoments.normalJoin m σ t) (SS3Normal.normalInverseWidth σ t) < L p)
```

### `mean+sd+xi`

Four occupied levels or two distinct nonzero radii at unit skew give almost-everywhere uniqueness with mean, sd and skew held. The scalar shape criterion includes the exact held normal and collapse heights. The normal height is strictly lower at finite winners off a null set, and the critical collapse exponent is positive there. [`UnivariateML.AE12SSTD.heldMeanSdSkew`](../../lean/UnivariateML/Family/AE12SSTD.lean#L4038)

```lean
theorem heldMeanSdSkew {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m σ a : ℝ) (hσ : 0 < σ) (ha : a ∈ Ioo (0 : ℝ) 1) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let L := (fun q ↦ SS3HeldMomentsShape.objective y m q σ a)
      (∃ p ∈ SS3HeldMomentsSkew.shapeDomain, IsMaxOn L SS3HeldMomentsSkew.shapeDomain p) ↔
        BddAbove (L '' SS3HeldMomentsSkew.shapeDomain) ∧ ∃ p ∈ SS3HeldMomentsSkew.shapeDomain, deriv L p = 0 ∧
        max (SS3HeldMomentsSkew.lowerFace y m a) (SS3HeldMomentsSkew.normalFace y m σ a) ≤ L p) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (4 ≤ n ∧ Function.Injective x ∨
        a = 1/2 ∧ ∃ i j, x i ≠ m ∧ x j ≠ m ∧ (x i-m)^2 ≠ (x j-m)^2) →
      let L := (fun q ↦ SS3HeldMomentsShape.objective (expanded w x) m q σ a)
      0 < TDist.exponent (expanded w x) m 2 ∧
      ((∃! p, p ∈ SS3HeldMomentsSkew.shapeDomain ∧ IsMaxOn L SS3HeldMomentsSkew.shapeDomain p) ↔
        (∃ p ∈ SS3HeldMomentsSkew.shapeDomain, IsMaxOn L SS3HeldMomentsSkew.shapeDomain p)) ∧
      ∀ p ∈ SS3HeldMomentsSkew.shapeDomain, IsMaxOn L SS3HeldMomentsSkew.shapeDomain p →
        SS3HeldMomentsSkew.normalFace (expanded w x) m σ a < L p)
```

### `mean+xi`

Four occupied levels or two distinct nonzero radii at unit skew give almost-everywhere uniqueness with mean and skew held. The joint scale and shape criterion uses the physical held mean. The normal height is strictly lower off a null set, and pinned collapse is absent there. [`UnivariateML.AE12SSTD.heldMeanSkew`](../../lean/UnivariateML/Family/AE12SSTD.lean#L3502)

```lean
theorem heldMeanSkew {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m a : ℝ) (ha : a ∈ Ioo (0 : ℝ) 1) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldMeanSkew.objective y m a
      (∃ p ∈ SS3HeldMeanSkew.domain, IsMaxOn L SS3HeldMeanSkew.domain p) ↔
        BddAbove (L '' SS3HeldMeanSkew.domain) ∧ ∃ p ∈ SS3HeldMeanSkew.domain, fderiv ℝ L p = 0 ∧
        ∀ B, SS3HeldMeanSkew.boundaryValue y m a B → B ≤ L p) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (4 ≤ n ∧ Function.Injective x ∨
        a = 1/2 ∧ ∃ i j, x i ≠ m ∧ x j ≠ m ∧ (x i-m)^2 ≠ (x j-m)^2) →
      let L := SS3HeldMeanSkew.objective (expanded w x) m a
      0 < TDist.exponent (expanded w x) m 2 ∧
      ((∃! p, p ∈ SS3HeldMeanSkew.domain ∧ IsMaxOn L SS3HeldMeanSkew.domain p) ↔
        (∃ p ∈ SS3HeldMeanSkew.domain, IsMaxOn L SS3HeldMeanSkew.domain p)) ∧
      ∀ p ∈ SS3HeldMeanSkew.domain, IsMaxOn L SS3HeldMeanSkew.domain p →
        ∀ t : ℝ, t ∈ (Ioi 0 : Set (ℝ)) →
          SS3Normal.normalValue (expanded w x) (a) (m-SS3Normal.normalHalfMoment*(1-2*a)*t) (1/t) < L p)
```

### `nu`

Three occupied levels give almost-everywhere uniqueness when the held-shape fit attains. Exact ranking of all stationary solutions and compatible ends. The two moving half profiles at extreme observations are strictly below finite winners almost everywhere. [`UnivariateML.AE12SSTD.heldShape`](../../lean/UnivariateML/Family/AE12SSTD.lean#L2892)

```lean
theorem heldShape {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (q : ℝ) (hq : 2 < q) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldShape.objective y q
      let H := fun p ↦ ∀ B, SS3HeldShape.boundaryValue y N q B → B ≤ L p
      ((∃ p ∈ SS3HeldShape.domain, IsMaxOn L SS3HeldShape.domain p) ↔
        BddAbove (L '' SS3HeldShape.domain) ∧ ∃ p ∈ SS3HeldShape.domain, fderiv ℝ L p = 0 ∧ H p) ∧
      ∀ p ∈ SS3HeldShape.domain, IsMaxOn L SS3HeldShape.domain p ↔
        BddAbove (L '' SS3HeldShape.domain) ∧ fderiv ℝ L p = 0 ∧ H p ∧
          ∀ r ∈ SS3HeldShape.domain, fderiv ℝ L r = 0 → L r ≤ L p) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldShape.objective (expanded w x) q
      ((∃! p, p ∈ SS3HeldShape.domain ∧ IsMaxOn L SS3HeldShape.domain p) ↔
        (∃ p ∈ SS3HeldShape.domain, IsMaxOn L SS3HeldShape.domain p)) ∧
      ∀ p ∈ SS3HeldShape.domain, IsMaxOn L SS3HeldShape.domain p →
        ∀ u > 0, ∀ left,
          SS3HeldShape.halfProfile (expanded w x) (expanded_card_pos hw hn) q u left < L p)
```

### `nu+sd`

Three occupied levels give almost-everywhere uniqueness with shape and sd held. Exact stationary ranking and strict comparison with both moving extreme half faces at the prescribed widths. [`UnivariateML.AE12SSTD.heldShapeSd`](../../lean/UnivariateML/Family/AE12SSTD.lean#L3069)

```lean
theorem heldShapeSd {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (q σ : ℝ) (hq : 2 < q) (hσ : 0 < σ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldShapeSd.objective y q σ
      let H := fun p ↦ ∀ left, SS3HeldShapeSd.halfPeak y N q σ left ≤ L p
      ((∃ p ∈ SS3HeldShapeSd.domain, IsMaxOn L SS3HeldShapeSd.domain p) ↔
        BddAbove (L '' SS3HeldShapeSd.domain) ∧ ∃ p ∈ SS3HeldShapeSd.domain, fderiv ℝ L p = 0 ∧ H p) ∧
      ∀ p ∈ SS3HeldShapeSd.domain, IsMaxOn L SS3HeldShapeSd.domain p ↔
        BddAbove (L '' SS3HeldShapeSd.domain) ∧ fderiv ℝ L p = 0 ∧ H p ∧
          ∀ r ∈ SS3HeldShapeSd.domain, fderiv ℝ L r = 0 → L r ≤ L p) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldShapeSd.objective (expanded w x) q σ
      ((∃! p, p ∈ SS3HeldShapeSd.domain ∧ IsMaxOn L SS3HeldShapeSd.domain p) ↔
        (∃ p ∈ SS3HeldShapeSd.domain, IsMaxOn L SS3HeldShapeSd.domain p)) ∧
      ∀ p ∈ SS3HeldShapeSd.domain, IsMaxOn L SS3HeldShapeSd.domain p →
        ∀ left,
          SS3HeldShapeSd.halfPeak (expanded w x) (expanded_card_pos hw hn) q σ left < L p)
```

### `nu+xi`

Three occupied levels give almost-everywhere uniqueness with shape and skew held. At unit skew the strict mass criterion characterizes a singleton and its failure rules out attainment. Exact stationary and collapse criterion, strict comparison with the moving critical atom almost everywhere, and the unit-skew Student equivalence on all samples. [`UnivariateML.AE12SSTD.heldShapeSkew`](../../lean/UnivariateML/Family/AE12SSTD.lean#L3250)

```lean
theorem heldShapeSkew {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (q a : ℝ) (hq : 2 < q) (ha : a ∈ Ioo (0 : ℝ) 1) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldShapeSkew.value y q a
      (∃ p ∈ SS3HeldShapeSkew.domain, IsMaxOn L SS3HeldShapeSkew.domain p) ↔
        (∀ z, 0 ≤ TDist.exponent y z q) ∧ ∃ p ∈ SS3HeldShapeSkew.domain,
        DifferentiableAt ℝ (SS3HeldShapeSkew.logLik y q a) p ∧
        fderiv ℝ (SS3HeldShapeSkew.logLik y q a) p = 0 ∧
        ∀ z, TDist.exponent y z q = 0 →
          exp (TwoPieceStudent.collapseLogHeight y z q a 0) ≤ L p) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldShapeSkew.value (expanded w x) q a
      ((∃! p, p ∈ SS3HeldShapeSkew.domain ∧ IsMaxOn L SS3HeldShapeSkew.domain p) ↔
        (∃ p ∈ SS3HeldShapeSkew.domain, IsMaxOn L SS3HeldShapeSkew.domain p)) ∧
      ∀ p ∈ SS3HeldShapeSkew.domain, IsMaxOn L SS3HeldShapeSkew.domain p →
        ∀ z, TDist.exponent (expanded w x) z q = 0 →
          exp (TwoPieceStudent.collapseLogHeight (expanded w x) z q a 0) < L p) ∧
    (a = 1/2 → ∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := Fintype.card (Σ j, Fin (w j))
      let S := ∀ i, (TDist.multiplicity y (y i) : ℝ) < q * ((N : ℝ) - TDist.multiplicity y (y i))
      let D := SS3HeldShapeSkew.domain
      let L := SS3HeldShapeSkew.value y q a
      ((∃! p, p ∈ D ∧ IsMaxOn L D p) ↔ S) ∧ ((∃ p ∈ D, IsMaxOn L D p) ↔ S))
```

### `sd`

Four occupied levels give almost-everywhere uniqueness when the held-sd fit attains. Exact variance-preserving criterion and strict positive-width normal separation. [`UnivariateML.AE12SSTD.heldSd`](../../lean/UnivariateML/Family/AE12SSTD.lean#L3650)

```lean
theorem heldSd {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (σ : ℝ) (hσ : 0 < σ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldSd.objective y σ
      (∃ p ∈ SS3HeldSd.domain, IsMaxOn L SS3HeldSd.domain p) ↔
        BddAbove (L '' SS3HeldSd.domain) ∧ ∃ p ∈ SS3HeldSd.domain, fderiv ℝ L p = 0 ∧
        ∀ B, SS3HeldSd.boundaryValue y N σ B → B ≤ L p) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldSd.objective (expanded w x) σ
      ((∃! p, p ∈ SS3HeldSd.domain ∧ IsMaxOn L SS3HeldSd.domain p) ↔
        (∃ p ∈ SS3HeldSd.domain, IsMaxOn L SS3HeldSd.domain p)) ∧
      ∀ p ∈ SS3HeldSd.domain, IsMaxOn L SS3HeldSd.domain p →
        ∀ t : ℝ × ℝ, t ∈ (univ ×ˢ Ioo 0 1 : Set (ℝ × ℝ)) →
          SS3Normal.normalValue (expanded w x) (t.2) (t.1) (SS3Normal.normalInverseWidth σ t.2) < L p)
```

### `sd+xi`

Four occupied levels give almost-everywhere uniqueness with sd and skew held. At unit skew the prescribed two-point sample and a neighborhood in scaled half-gap have reflected finite global winners. Exact boundary criterion and strict comparison with the normal and moving critical-collapse heights. The two-sided neighborhood holds for every positive held sd. [`UnivariateML.AE12SSTD.heldSdSkew`](../../lean/UnivariateML/Family/AE12SSTD.lean#L3760)

```lean
theorem heldSdSkew {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (σ a : ℝ) (hσ : 0 < σ) (ha : a ∈ Ioo (0 : ℝ) 1) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldSdSkew.objective y σ a
      (∃ p ∈ SS3HeldSdSkew.domain, IsMaxOn L SS3HeldSdSkew.domain p) ↔
        BddAbove (L '' SS3HeldSdSkew.domain) ∧ ∃ p ∈ SS3HeldSdSkew.domain, fderiv ℝ L p = 0 ∧
        ∀ B, SS3HeldSdSkew.boundaryValue y σ a B → B ≤ L p) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldSdSkew.objective (expanded w x) σ a
      ((∃! p, p ∈ SS3HeldSdSkew.domain ∧ IsMaxOn L SS3HeldSdSkew.domain p) ↔
        (∃ p ∈ SS3HeldSdSkew.domain, IsMaxOn L SS3HeldSdSkew.domain p)) ∧
      ∀ p ∈ SS3HeldSdSkew.domain, IsMaxOn L SS3HeldSdSkew.domain p →
        (∀ c, SS3Normal.normalValue (expanded w x) a c (SS3Normal.normalInverseWidth σ a) < L p) ∧
        (∀ z, TDist.exponent (expanded w x) z 2 = 0 →
          SS3Collapse.freeMeanHeight (expanded w x) z 2 a < L p)) ∧
    (∃ m q : ℝ, m ≠ 0 ∧ 2 < q ∧
      IsMaxOn (SS3HeldSdSkew.objective ![-100,100] 1 (1/2))
        SS3HeldSdSkew.domain (m,q) ∧
      IsMaxOn (SS3HeldSdSkew.objective ![-100,100] 1 (1/2))
        SS3HeldSdSkew.domain (-m,q)) ∧
    (∀ᶠ h in 𝓝 (100 : ℝ), ∀ b : ℝ,
      let L := SS3HeldSdSkew.objective ![b-σ*h,b+σ*h] σ (1/2)
      ∃ m q : ℝ, m ≠ 0 ∧ 2 < q ∧
        IsMaxOn L SS3HeldSdSkew.domain (b+σ*m,q) ∧
        IsMaxOn L SS3HeldSdSkew.domain (b-σ*m,q))
```


## Checked spacing statements

The spacing lemmas give the algebra of the three-level comparison. The contact log inequality also checks the elementary estimate used in the source's pointwise shape-improvement argument.

### `spacing_strictMono`

The spacing equation identifies at most one positive normalized displacement. [`UnivariateML.AE12Spacing.spacing_strictMono`](../../lean/UnivariateML/Generic/AE12Spacing.lean#L27)

```lean
theorem spacing_strictMono {k : ℝ} (hk : 0 < k) :
    StrictMonoOn (fun u : ℝ ↦ u+(2*u+1)*(u+k)^2/(4*u^2+(3+2*k)*u+k)) (Ioi 0)
```

### `stationary_spacing`

Eliminating the two right-side score equations and the width equation gives the spacing formula. [`UnivariateML.AE12Spacing.stationary_spacing`](../../lean/UnivariateML/Generic/AE12Spacing.lean#L78)

```lean
theorem stationary_spacing {d u k A B P : ℝ} (hd : 0 < d) (hu : 0 < u)
    (hk : 0 < k) (hk' : k < 1)
    (hleft : A+d^2 = P*d)
    (hmiddle : (1-k)*(B+u^2) = P*u)
    (hright : k*(B+(u+1)^2) = P*(u+1))
    (hwidth : A*(u+k)^2 = B*d^2) :
    d+u = u+(2*u+1)*(u+k)^2/(4*u^2+(3+2*k)*u+k)
```

### `contact_square`

The balanced middle contact forces equal standardized outer radii and equal outer distances. [`UnivariateML.AE12Spacing.contact_square`](../../lean/UnivariateML/Generic/AE12Spacing.lean#L110)

```lean
theorem contact_square {q a b l r h : ℝ} (hq : 2 < q) (ha : 0 < a) (hb : 0 < b)
    (hl : 0 < l) (hr : 0 < r) (hh : 0 < h)
    (hleft : 3*a/(a+b) = h*l) (hright : 3*b/(a+b) = h*r)
    (hscoreL : h = (q+1)*l/(a^2+l^2))
    (hscoreR : h = (q+1)*r/(b^2+r^2)) :
    l/a = r/b ∧ (l/a)^2 = 3/(2*q-1) ∧ l = r
```

### `stationary_coefficients`

Once the displacement agrees, the same equations determine both widths and the shape coefficient. [`UnivariateML.AE12Spacing.stationary_coefficients`](../../lean/UnivariateML/Generic/AE12Spacing.lean#L147)

```lean
theorem stationary_coefficients {d u k A B P A' B' P' : ℝ}
    (hu : 0 < u) (hk : 0 < k) (hk' : k < 1)
    (hleft : A+d^2 = P*d) (hleft' : A'+d^2 = P'*d)
    (hmiddle : (1-k)*(B+u^2) = P*u) (hmiddle' : (1-k)*(B'+u^2) = P'*u)
    (hright : k*(B+(u+1)^2) = P*(u+1))
    (hright' : k*(B'+(u+1)^2) = P'*(u+1)) :
    A = A' ∧ B = B' ∧ P = P'
```

### `contact_log_gap`

At the contact radius the log penalty in the shape score lies below the reciprocal-shape bound. [`UnivariateML.AE12Spacing.contact_log_gap`](../../lean/UnivariateML/Generic/AE12Spacing.lean#L204)

```lean
theorem contact_log_gap {q : ℝ} (hq : 2 < q) :
    (2:ℝ)/3 * Real.log (1+3/(2*q-1)) < 1/q
```
