# Almost-everywhere uniqueness for GB2 and the gamma tree

TASK-511 · 2026-11-28 · baseline `18688888`

Lean checks physical-likelihood joins for all 15 requested regimes. The held-location-and-scale generalized-gamma join includes unconditional attainment and the all-contact normal singleton. The transformed-gamma pair includes exact held-scale attainment and centered uniqueness, all-free finite-witness attainment, one- and two-observation nonattainment, ordinary and fixed-count a.e. uniqueness, and off-null strict separation from the lognormal face. The table records obligations still open at the full atlas scope. The new mapping leaves grading to review. [Atlas rows](../existence-atlas/lean-map.d/lean-ae8.csv)

## Scope and source discrepancies

The a.e. assertions use Lebesgue measure on the level coordinates with the counts fixed before taking the exceptional set. The expansion proof keeps every replication, and the distinct-level tests also allow coincident coordinates. A zero-count coordinate is omitted when defining a stratum of observed levels. The declarations quantify over those compressed strata. They do not formalize the null-set pullback for an uncompressed vector with zero-count coordinates. Statements that use a mean likelihood assume a nonempty physical sample.

The fixed-endpoint generalized-beta source uses four levels for the finite-to-finite comparison and six for its free-upper-shape gamma comparison. The four-level atlas threshold is the finite uniqueness threshold. It cannot be applied to that gamma-face argument directly. [Written fixed-endpoint comparison](2026-11-27-uniq-shape-math-report.md#genbeta-held-scale)

The existing arbitrary-weight Prentice bound compares a signed profile with the better of the two endpoint faces. A transformed-gamma fit has only one of those endpoint faces. For unequal counts the common bound alone cannot rule out a fit within either individual orientation. Equal counts give the same endpoint height for both orientations, which is why the balanced transport works. The ordinary two-observation experiment has equal counts when the observations differ. [Prentice two-level calculation](2026-11-27-uniq-generic-math-report.md#pilot-3-prentice-generalized-gamma-all-free)

The held-scale transformed-gamma comparison uses the *reachable* cutoff trace at contact. Each endpoint observation contributes one unit to the trace penalty in the summed objective. The ordinary closed-endpoint density omits that penalty and gives a different height. [Held-scale derivation](2026-11-25-trgamma-math-report.md#held-scale-and-both-shapes-free)

## Effort and remaining obligations by target

| Atlas target | Proof work | Open at atlas scope |
| --- | --- | --- |
| Feller–Pareto, min | Expanded the GB2 chart in the unshifted level coordinates and identified it with the physical excess likelihood term by term. Joined conditional power and scale uniqueness for each positive beta-shape pair. | Need a finite stationary-component argument in Lean and a comparison that handles the optimized normal, signed gamma, cutoff and log-asymmetric-Laplace faces, including moving contacts. The strict chart starts above the held minimum. The threshold-spike result needs an explicit bridge to the endpoint density closure. |
| Feller–Pareto, min+shape1 | Specialized the positive-excess likelihood to the held upper shape and joined conditional power and scale uniqueness over every lower shape. | Need the inverse-gamma and power height comparison, stationary-component finiteness, the reciprocal Burr crossing at min zero and the threshold contact closure. |
| Feller–Pareto, min+shape3 | Specialized the positive-excess likelihood to the held lower shape and joined conditional power and scale uniqueness over every upper shape. | Need the gamma and Pareto height comparison, stationary-component finiteness, the Burr crossing at min zero and the threshold contact closure. |
| GB2, shape1 | At threshold zero, rewrote the physical excess likelihood as the GB2 sum on the original expanded observations and transported both directions of the maximizer test. | The written criterion remains the attainment scope. Need to compare the optimized inverse transformed-gamma height and moving power height and check the reciprocal unit-shape Burr crossing. |
| GB2, shape3 | Performed the threshold-zero likelihood transfer with lower shape held. | The written criterion remains the attainment scope. Need to compare the optimized transformed-gamma and moving Pareto heights and check the unit lower-shape Burr crossing. |
| Generalized beta, scale | Rewrote the powered beta objective as the weighted physical chart. Used the finite comparison that excludes the upper-shape-one alias among winners. Joined the exact conditional two-shape test at each fixed power. | Need to show global attainment at stationary heights reaching both faces, finiteness of the powers under a strict witness and the optimized gamma and moving-power height comparisons. |
| Generalized beta, scale+shape2 | Restricted the expansion identity to the held upper shape, transferred the unit ridge after subtracting the common log Jacobian and computed the exact two-observation example. | For nonunit upper shape, need the constant-data nonattainment and global stationary-versus-face test. The fixed-shape gamma comparison requires mixed-chart analytic incidence at four levels. The subunit power comparison needs the endpoint height join. |
| Generalized gamma, all free | Identified the expanded mean likelihood with the signed and normal chart using the positive expanded cardinality. Joined the constant collapse and the equally replicated two-level result. | For unequal counts, the signed profile bound needs a transfer to physical data, a comparison for the fitted normal and a realizing endpoint path. Need the finite signed-list criterion, both moving cutoff comparisons, the ordinary-size a.e. corollary as a separate statement and the exact reflected outlier example. |
| Generalized gamma, mu | Joined the exact normal-or-signed attainment test and the sign-symmetric normal theorem in the physical held-location fit. | Need finiteness of the signed stationary lists and null height equality with each compatible held-location trace. The existing criterion gives height comparison at equality but does not give off-null strictness. |
| Generalized gamma, mu+sigma | Joined unconditional attainment, the all-contact normal singleton and the positive-count physical a.e. theorem. | No extra atlas branch identified for this hold. |
| Generalized gamma, sigma | Joined unconditional attainment to the physical normal-and-signed a.e. comparison. | Need the exact nonnormal improvement for the two-observation example and an open-region reflected-winner result. |
| Inverse transformed gamma, all free | Joined the finite witness criterion and constant divergence. Built the signed-density transfer for the balanced bound, used the reciprocal permutation and transferred the no-fit conclusion back. Checked the ordinary-size statement and the lognormal comparison. | Need finite stationary-list coverage, the moving Pareto height comparison, the exact replicated-outlier crossing and a separate unequal-count argument if extending the two-level result beyond ordinary size two. |
| Inverse transformed gamma, scale | Joined the exact reciprocal constant-side test, centered singleton, unique conditional shape and strict improvement of every supported reachable trace. | Need analyticity and strict end signs for the shape-profiled power score to obtain a finite stationary list, including bounded constant samples. |
| Transformed gamma, all free | Joined the finite witness criterion and constant divergence. Identified the positive signed Prentice density and transferred the balanced bound, then exhibited the realizing power path. Checked the ordinary-size statement and used the exponential-versus-affine score bound to rule out lognormal ties. | Need finite stationary-list coverage, the moving power height comparison, the exact twelve-level finite/power equality and the reflected outlier crossing. An unequal-count result needs an orientation-specific two-level argument. |
| Transformed gamma, scale | Joined the exact constant-side test, centered singleton, unique conditional shape and strict improvement of every supported reachable trace. | Need the finite stationary-power proof on all bounded samples. A strict gap at the face does not give a finite list of suboptimal stationary points. |

For the GB2 and Feller–Pareto stationary-component step, the cited written proof uses positive gamma definability in an o-minimal expansion. The imported Lean results give conditional maximization or individual face paths. They do not supply that definability or a replacement global component argument. For mixed cutoff comparisons one must differentiate with the selected endpoint coordinate moving. The relevant noncontact derivatives then have to separate the finite score on the same feasible sample chamber. [Written component proof](2026-11-27-lsheld-atlas-math-report.md#feller-pareto)

## Verification

- Each new module passed the workstation's slot-locked `lake env lean` check.
- The workstation's integrated `lake build` passed with temporary imports and reported **8692 jobs**. Mathlib was reused from cache. The temporary imports were removed and `git diff --exit-code dev/lean/UnivariateML.lean` was clean.
- `python3 dev/tools/existence_atlas.py --check` passed. Coverage is empty for all added rows.
- The new Lean declarations contain no proofs with `sorry`, `admit`, `axiom` or `native_decide`.

## Checked Lean statements

The statement text below is copied from the declarations. The names above each block include the public namespace.

### `UnivariateML.AE8GB2.fpareto_held_min`

At held minimum, each positive beta-shape pair has a unique conditional power and scale on nonconstants, and the physical fit is a singleton almost everywhere when attained on four-level strata.

Atlas target fpareto, min. [Lean declaration](../../lean/UnivariateML/Family/AE8GB2.lean#L84)

```lean
theorem fpareto_held_min (m : ℝ) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
      ∀ l u : ℝ, 0 < l → 0 < u →
      let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood x m p.1 p.2 (l, u)
      ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → 4 ≤ (Finset.univ.image x).card →
        let D : Set (AE3GB2.Parameters) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2}
        let L := fun p : AE3GB2.Parameters ↦ ShapeFacesFellerPareto.logLikelihood
          (AE5Lomax.expanded w x) m p.2.1 p.2.2.2 (p.2.2.1, p.1)
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p)
```

### `UnivariateML.AE8GB2.fpareto_held_min_shape1`

At held minimum and upper shape, each positive lower shape has a unique conditional power and scale on nonconstants, and the physical fit is a singleton almost everywhere when attained on four-level strata.

Atlas target fpareto, min+shape1. [Lean declaration](../../lean/UnivariateML/Family/AE8GB2.lean#L103)

```lean
theorem fpareto_held_min_shape1 (m u : ℝ) (hu : 0 < u) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
      ∀ l : ℝ, 0 < l →
      let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood x m p.1 p.2 (l, u)
      ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → 4 ≤ (Finset.univ.image x).card →
        let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : ℝ × ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood
          (AE5Lomax.expanded w x) m p.1 p.2.2 (p.2.1, u)
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p)
```

### `UnivariateML.AE8GB2.fpareto_held_min_shape3`

At held minimum and lower shape, each positive upper shape has a unique conditional power and scale on nonconstants, and the physical fit is a singleton almost everywhere when attained on four-level strata.

Atlas target fpareto, min+shape3. [Lean declaration](../../lean/UnivariateML/Family/AE8GB2.lean#L122)

```lean
theorem fpareto_held_min_shape3 (m l : ℝ) (hl : 0 < l) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
      ∀ u : ℝ, 0 < u →
      let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood x m p.1 p.2 (l, u)
      ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → 4 ≤ (Finset.univ.image x).card →
        let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : ℝ × ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood
          (AE5Lomax.expanded w x) m p.2.1 p.2.2 (l, p.1)
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p)
```

### `UnivariateML.AE8GB2.gb2_held_shape1`

With the upper shape held, the physical GB2 fit is a singleton almost everywhere when attained on positive four-level strata.

Atlas target gb2, shape1. [Lean declaration](../../lean/UnivariateML/Family/AE8GB2.lean#L142)

```lean
theorem gb2_held_shape1 (u : ℝ) (hu : 0 < u) {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → 4 ≤ (Finset.univ.image x).card →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ Shape2GB2.logLik (AE5Lomax.expanded w x) p.2.2 p.1 (p.2.1, u)
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p
```

### `UnivariateML.AE8GB2.gb2_held_shape3`

With the lower shape held, the physical GB2 fit is a singleton almost everywhere when attained on positive four-level strata.

Atlas target gb2, shape3. [Lean declaration](../../lean/UnivariateML/Family/AE8GB2.lean#L178)

```lean
theorem gb2_held_shape3 (l : ℝ) (hl : 0 < l) {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → 4 ≤ (Finset.univ.image x).card →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ Shape2GB2.logLik (AE5Lomax.expanded w x) p.2.2 p.2.1 (l, p.1)
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p
```

### `UnivariateML.AE8GenBeta.held_scale`

At fixed endpoint, the physical fit is a singleton almost everywhere when attained on interior four-level strata. The conditional beta-shape fit at fixed positive power is unique exactly on nonconstant data.

Atlas target genbeta, scale. [Lean declaration](../../lean/UnivariateML/Family/AE8GenBeta.lean#L86)

```lean
theorem held_scale (s : ℝ) (hs : 0 < s) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, x i ∈ Ioo 0 s) →
      ∀ c > 0,
      let L := fun p : ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik x s p.1 p.2 c
      ((∃ p ∈ Beta.domain, IsMaxOn L Beta.domain p) ↔ ∃ i j, x i ≠ x j) ∧
        ((∃! p, p ∈ Beta.domain ∧ IsMaxOn L Beta.domain p) ↔ ∃ i j, x i ≠ x j)) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, x i ∈ Ioo 0 s) →
        4 ≤ (Finset.univ.image x).card →
        let D : Set AE3GenBeta.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : AE3GenBeta.Parameters ↦ Endpoint2GeneralizedBeta.logLik
          (AE5Lomax.expanded w x) s p.1 p.2.1 p.2.2
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p)
```

### `UnivariateML.AE8GenBeta.held_scale_shape2`

The unit upper shape has the full physical rate ridge. A nonunit upper shape has an almost-everywhere singleton on attaining interior four-level strata.

Atlas target genbeta, scale+shape2. [Lean declaration](../../lean/UnivariateML/Family/AE8GenBeta.lean#L151)

```lean
theorem held_scale_shape2 (s : ℝ) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, x i ∈ Ioo 0 s) →
      let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik x s p.1 1 p.2
      {p ∈ D | IsMaxOn L D p} =
        {p ∈ D | p.1 * p.2 = (n : ℝ) / ∑ i, (log s - log (x i))}) ∧
    (∀ u : ℝ, 0 < u → u ≠ 1 → ∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, x i ∈ Ioo 0 s) → 4 ≤ (Finset.univ.image x).card →
        let D : Set (ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2}
        let L := fun p : ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik
          (AE5Lomax.expanded w x) s p.1 u p.2
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p)
```

### `UnivariateML.AE8GenBeta.unit_ridge_example`

At endpoint and upper shape one, the physical fit for 1/2 and 1/4 is exactly the ridge of rate 2/(3 log 2).

Atlas target genbeta, scale+shape2. [Lean declaration](../../lean/UnivariateML/Family/AE8GenBeta.lean#L170)

```lean
theorem unit_ridge_example :
    let x : Fin 2 → ℝ := ![1 / 2, 1 / 4]
    let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
    let L := fun p : ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik x 1 p.1 1 p.2
    {p ∈ D | IsMaxOn L D p} =
      {p ∈ D | p.1 * p.2 = 2 / (3 * log 2)}
```

### `UnivariateML.AE8GenGamma.all_free`

The unrestricted physical fit is a singleton almost everywhere on attaining three-level strata. Constants and equally replicated positive pairs do not attain.

Atlas target gengamma, all free. [Lean declaration](../../lean/UnivariateML/Family/AE8GenGamma.lean#L72)

```lean
theorem all_free :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      (∀ i j, x i = x j) →
      ¬ ∃ p ∈ GenGammaTwoPoint.domain,
        IsMaxOn (GenGammaTwoPoint.sampleLogLik x) GenGammaTwoPoint.domain p) ∧
    (∀ {n m : ℕ}, 0 < m → ∀ e : Fin n ≃ Fin 2 × Fin m,
      ∀ (x : Fin n → ℝ) (a b : ℝ), 0 < a → a < b →
      (∀ i, x i = if (e i).1 = 0 then a else b) →
      ¬ ∃ p ∈ GenGammaTwoPoint.domain,
        IsMaxOn (GenGammaTwoPoint.sampleLogLik x) GenGammaTwoPoint.domain p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3GenGamma.Parameters := {p | 0 < p.2.1}
        let L := GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x)
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p)
```

### `UnivariateML.AE8GenGamma.held_mu`

The held-location fit has the normal-or-signed attainment test, is uniquely normal on symmetric nonzero residuals, and is a singleton almost everywhere on attaining three-level strata.

Atlas target gengamma, mu. [Lean declaration](../../lean/UnivariateML/Family/AE8GenGamma.lean#L102)

```lean
theorem held_mu (μ : ℝ) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
      let L := fun p : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik x (μ, p.1, p.2)
      (∃ p ∈ D, IsMaxOn L D p) ↔
        (∃ i, log (x i) ≠ μ) ∧
        ∃ p ∈ D,
          ((p.2 = 0 ∧ IsMaxOn (fun s ↦ L (s, 0)) (Ioi 0) p.1) ∨
            (p.2 ≠ 0 ∧ deriv (fun s ↦ L (s, p.2)) p.1 = 0 ∧
              deriv (fun q ↦ L (p.1, q)) p.2 = 0)) ∧
          ∀ ε, |ε| = 1 → ∀ a > 0, (∀ i, ε * (log (x i) - μ) ≤ 0) →
            log a + (∑ i : Fin n, (a * (ε * (log (x i) - μ)) - log (x i))) / n ≤ L p) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∃ i, log (x i) ≠ μ) →
      ∀ e : Fin n ≃ Fin n, (∀ i, log (x (e i)) - μ = -(log (x i) - μ)) →
      let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
      let L := fun p : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik x (μ, p.1, p.2)
      ∃ s > 0, {p ∈ D | IsMaxOn L D p} = {(s, 0)}) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set (ℝ × ℝ) := {p | 0 < p.1}
        let L := fun p : ℝ × ℝ ↦
          GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x) (μ, p.1, p.2)
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p)
```

### `UnivariateML.AE8GenGamma.held_mu_sigma`

At held location and positive scale the fit always attains, is uniquely normal at all-contact data, and is a singleton almost everywhere on positive three-level strata.

Atlas target gengamma, mu+sigma. [Lean declaration](../../lean/UnivariateML/Family/AE8GenGamma.lean#L132)

```lean
theorem held_mu_sigma (μ σ : ℝ) (hσ : 0 < σ) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n →
      let L := fun Q ↦ GenGammaTwoPoint.sampleLogLik x (μ, σ, Q)
      (∃ Q, IsMaxOn L univ Q) ∧
      ((∀ i, log (x i) = μ) → {Q | IsMaxOn L univ Q} = {0})) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        ∃! Q, IsMaxOn
          (fun q ↦ GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x) (μ, σ, q))
          univ Q)
```

### `UnivariateML.AE8GenGamma.held_sigma`

At held positive scale the fit always attains and is a singleton almost everywhere on positive three-level strata.

Atlas target gengamma, sigma. [Lean declaration](../../lean/UnivariateML/Family/AE8GenGamma.lean#L160)

```lean
theorem held_sigma (σ : ℝ) (hσ : 0 < σ) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n →
      ∃ p : ℝ × ℝ, IsMaxOn
        (fun q : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik x (q.1, σ, q.2)) univ p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        ∃! p : ℝ × ℝ, IsMaxOn
          (fun q : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x)
            (q.1, σ, q.2)) univ p)
```

### `UnivariateML.AE8TrGammaFaces.finite_normal_height_ne`

Tied finite and lognormal winning heights form a null set on positive count strata with at least three distinct levels. The theorem admits both signed orientations.

Atlas target trgamma, all free and invtrgamma, all free. [Lean declaration](../../lean/UnivariateML/Family/AE8TrGammaFaces.lean#L72)

```lean
theorem finite_normal_height_ne {n : ℕ} (ε : ℝ) (hε : ε ≠ 0)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j k, x i < x j ∧ x j < x k) →
      ∀ p q,
        UniqueAE.Winner (AE3WeightedChart.domain (AE3TrGamma.support id))
          (AE3WeightedChart.likelihood (fun z ↦
            AE3TrGamma.normalizer id z.1 + AE3TrGamma.kernel ε id z) (fun _ ↦ 0) w) x p →
        UniqueAE.Winner (AE3WeightedChart.domain normalSupport)
          (AE3WeightedChart.likelihood normalDensity (fun _ ↦ 0) w) x q →
        AE3WeightedChart.likelihood (fun z ↦ AE3TrGamma.normalizer id z.1 +
          AE3TrGamma.kernel ε id z) (fun _ ↦ 0) w p x ≠
          AE3WeightedChart.likelihood normalDensity (fun _ ↦ 0) w q x
```

### `UnivariateML.AE8TrGamma.trgamma_held_scale`

The held-scale fit has an exact attainment criterion, a centered singleton and a unique conditional shape. Every supported reachable cutoff trace is strictly beaten. The finite fit is a singleton almost everywhere when attained on positive three-level strata.

Atlas target trgamma, scale. [Lean declaration](../../lean/UnivariateML/Family/AE8TrGamma.lean#L322)

```lean
theorem trgamma_held_scale (a : ℝ) (ha : 0 < a) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      let L := fun p : ℝ × ℝ ↦ TransformedGamma.logLik x p.1 p.2 a
      ((∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) ↔
        ¬ ∃ v ≥ a, ∀ i, x i = v) ∧
      ((∃ i, x i ≠ a) → Gamma.avg (fun i ↦ log (x i) - log a) = 0 →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p)) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      ∀ t > 0, ∃! k, k ∈ Ioi (0 : ℝ) ∧
        IsMaxOn (fun q ↦ TransformedGamma.logLik x q t a) (Ioi 0) k) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      (∀ i, x i ≤ a) → ∀ d > 0,
      let B := log d - Gamma.avgLog x + d * Gamma.avg (fun i ↦ log (x i) - log a) -
        Gamma.avg (fun i ↦ if x i = a then 1 else 0)
      ∃ k > 0, ∃ t > 0, B < TransformedGamma.logLik x k t a) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let L := fun p : ℝ × ℝ ↦ TransformedGamma.logLik (AE5Lomax.expanded w x) p.1 p.2 a
        (∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p)
```

### `UnivariateML.AE8TrGamma.invtrgamma_held_scale`

The inverse held-scale fit has an exact attainment criterion, a centered singleton and a unique conditional shape. Every supported reachable cutoff trace is strictly beaten. The finite fit is a singleton almost everywhere when attained on positive three-level strata.

Atlas target invtrgamma, scale. [Lean declaration](../../lean/UnivariateML/Family/AE8TrGamma.lean#L353)

```lean
theorem invtrgamma_held_scale (a : ℝ) (ha : 0 < a) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      let L := fun p : ℝ × ℝ ↦ InverseTransformedGamma.logLik x p.1 p.2 a
      ((∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) ↔
        ¬ ∃ v ≤ a, ∀ i, x i = v) ∧
      ((∃ i, x i ≠ a) → Gamma.avg (fun i ↦ log a - log (x i)) = 0 →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p)) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      ∀ t > 0, ∃! k, k ∈ Ioi (0 : ℝ) ∧
        IsMaxOn (fun q ↦ InverseTransformedGamma.logLik x q t a) (Ioi 0) k) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      (∀ i, a ≤ x i) → ∀ d > 0,
      let B := log d - Gamma.avgLog x + d * Gamma.avg (fun i ↦ log a - log (x i)) -
        Gamma.avg (fun i ↦ if x i = a then 1 else 0)
      ∃ k > 0, ∃ t > 0, B < InverseTransformedGamma.logLik x k t a) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let L := fun p : ℝ × ℝ ↦
          InverseTransformedGamma.logLik (AE5Lomax.expanded w x) p.1 p.2 a
        (∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p)
```

### `UnivariateML.AE8TrGamma.trgamma_all_free`

The all-free fit has an exact finite-witness criterion, nonattainment at sizes one and two and on balanced positive pairs, a singleton almost everywhere when attained at every larger ordinary size and on three-level count strata, and almost-everywhere strict separation from the lognormal face.

Atlas target trgamma, all free. [Lean declaration](../../lean/UnivariateML/Family/AE8TrGamma.lean#L510)

```lean
theorem trgamma_all_free :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      ∀ j : Fin n, (∀ i, log (x i) ≤ log (x j)) →
      let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
      let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
      let P := log (log (x j) - Gamma.avgLog x)⁻¹ - Gamma.avgLog x - 1
      ((∃ i j, x i ≠ x j) →
        ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
          TransformedGamma.logLik x k' t' a' ≤ TransformedGamma.logLik x k t a) ↔
          ∃ k > 0, ∃ t > 0, ∃ a > 0, max N P ≤ TransformedGamma.logLik x k t a)) ∧
      ((∀ i j, x i = x j) →
        ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < TransformedGamma.logLik x k t a)) ∧
    (∀ {n m : ℕ}, 0 < m → ∀ e : Fin n ≃ Fin 2 × Fin m,
      ∀ (x : Fin n → ℝ) (a b : ℝ), 0 < a → a < b →
      (∀ i, x i = if (e i).1 = 0 then a else b) →
      ¬ ∃ k > 0, ∃ t > 0, ∃ s > 0, ∀ k' > 0, ∀ t' > 0, ∀ s' > 0,
        TransformedGamma.logLik x k' t' s' ≤ TransformedGamma.logLik x k t s) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → n ≤ 2 → (∀ i, 0 < x i) →
      ¬ ∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
        TransformedGamma.logLik x k' t' a' ≤ TransformedGamma.logLik x k t a) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : AE3TrGamma.Parameters ↦ TransformedGamma.logLik
          (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let y := AE5Lomax.expanded w x
        let L := fun p : AE3TrGamma.Parameters ↦ TransformedGamma.logLik y p.1 p.2.1 p.2.2
        ∀ p ∈ D, IsMaxOn L D p →
          ∀ (μ σ : ℝ), 0 < σ →
            Gamma.avg (fun i ↦ AE8TrGammaFaces.normalDensity ((μ, σ), y i)) < L p) ∧
    (∀ {n : ℕ}, 3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : AE3TrGamma.Parameters ↦ TransformedGamma.logLik x p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p)
```

### `UnivariateML.AE8TrGamma.invtrgamma_all_free`

The inverse all-free fit has an exact finite-witness criterion, nonattainment at sizes one and two and on balanced positive pairs, a singleton almost everywhere when attained at every larger ordinary size and on three-level count strata, and almost-everywhere strict separation from the lognormal face.

Atlas target invtrgamma, all free. [Lean declaration](../../lean/UnivariateML/Family/AE8TrGamma.lean#L573)

```lean
theorem invtrgamma_all_free :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      ∀ j : Fin n, (∀ i, x j ≤ x i) →
      let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
      let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
      let P := log (Gamma.avgLog x - log (x j))⁻¹ - Gamma.avgLog x - 1
      ((∃ i j, x i ≠ x j) →
        ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
          InverseTransformedGamma.logLik x k' t' a' ≤ InverseTransformedGamma.logLik x k t a) ↔
          ∃ k > 0, ∃ t > 0, ∃ a > 0, max N P ≤ InverseTransformedGamma.logLik x k t a)) ∧
      ((∀ i j, x i = x j) →
        ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < InverseTransformedGamma.logLik x k t a)) ∧
    (∀ {n m : ℕ}, 0 < m → ∀ e : Fin n ≃ Fin 2 × Fin m,
      ∀ (x : Fin n → ℝ) (a b : ℝ), 0 < a → a < b →
      (∀ i, x i = if (e i).1 = 0 then a else b) →
      ¬ ∃ k > 0, ∃ t > 0, ∃ s > 0, ∀ k' > 0, ∀ t' > 0, ∀ s' > 0,
        InverseTransformedGamma.logLik x k' t' s' ≤ InverseTransformedGamma.logLik x k t s) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → n ≤ 2 → (∀ i, 0 < x i) →
      ¬ ∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
        InverseTransformedGamma.logLik x k' t' a' ≤ InverseTransformedGamma.logLik x k t a) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : AE3TrGamma.Parameters ↦ InverseTransformedGamma.logLik
          (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let y := AE5Lomax.expanded w x
        let L := fun p : AE3TrGamma.Parameters ↦ InverseTransformedGamma.logLik y p.1 p.2.1 p.2.2
        ∀ p ∈ D, IsMaxOn L D p →
          ∀ (μ σ : ℝ), 0 < σ →
            Gamma.avg (fun i ↦ AE8TrGammaFaces.normalDensity ((μ, σ), y i)) < L p) ∧
    (∀ {n : ℕ}, 3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : AE3TrGamma.Parameters ↦ InverseTransformedGamma.logLik x p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p)
```

### `UnivariateML.AE8Heights.ae_weighted_cross`

The compact comparison envelope can compare two disjoint open parameter charts. If the scores must differ at an observed level, tied winning heights are null in level measure. The family application verifies this pointwise score condition. [Generic Lean declaration](../../lean/UnivariateML/Generic/AE8Heights.lean)

```lean
theorem ae_weighted_cross [LocallyCompactSpace P] [SecondCountableTopology P]
    [LocallyCompactSpace Q] [SecondCountableTopology Q] {n : ℕ}
    {S : Set (P × ℝ)} {T : Set (Q × ℝ)} (hS : IsOpen S) (hT : IsOpen T)
    {f d : P × ℝ → ℝ} {g s : Q × ℝ → ℝ}
    (hf : ContinuousOn f S) (hd : ContinuousOn d S)
    (hg : ContinuousOn g T) (hs : ContinuousOn s T)
    (hfd : ∀ p t, (p, t) ∈ S → HasDerivAt (fun v ↦ f (p, v)) (d (p, t)) t)
    (hgs : ∀ q t, (q, t) ∈ T → HasDerivAt (fun v ↦ g (q, v)) (s (q, t)) t)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (good : (Fin n → ℝ) → Prop)
    (hsep : ∀ x, good x → ∀ p q, (∀ i, (p, x i) ∈ S ∧ (q, x i) ∈ T) →
      ∃ i, d (p, x i) ≠ s (q, x i)) :
    ∀ᵐ x : Fin n → ℝ ∂volume, good x → ∀ p q,
      UniqueAE.Winner (AE3WeightedChart.domain S)
        (AE3WeightedChart.likelihood f (fun _ ↦ 0) w) x p →
      UniqueAE.Winner (AE3WeightedChart.domain T)
        (AE3WeightedChart.likelihood g (fun _ ↦ 0) w) x q →
      AE3WeightedChart.likelihood f (fun _ ↦ 0) w p x ≠
        AE3WeightedChart.likelihood g (fun _ ↦ 0) w q x
```
