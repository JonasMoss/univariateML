# Lean AE9 fixed-count uniqueness

TASK-513 covers 17 family and hold combinations. Each combination has a joined public Lean theorem proving almost-everywhere uniqueness in the specified dimension, with the indicated attainment criterion. The statements below distinguish those uniqueness results from additional exact witnesses, stationary lists and boundary comparisons that remain open.

## Scope and sources

The measure is Lebesgue measure on the free observation levels, separately for each vector of positive multiplicities. Coordinates of multiplicity zero are removed from the occupied stratum. The folded-normal and held-center/scale Bhattacharjee statements also represent pinned observations with explicit zero counts allowed. Collisions of occupied free levels are handled by their lower-level strata. The pointwise clauses apply to the raw expanded sample, including the constant cases stated in each theorem. Parameter positivity and strictly positive excesses are the physical support conditions.

The work used the atlas inventory and written claims, the weighted-chart theorem from AE5, the change-of-coordinates and competitor lemmas from AE6, and the existing family attainment formalizations. Face comparisons are proved when listed as strict below. The exact global attainment equivalences can also be used independently of a strict off-null result. [Atlas](../existence-atlas/atlas.csv) · [AE5 inventory](2026-11-28-lean-ae5-data/claims.csv) · [AE5 report](2026-11-28-lean-ae5-report.md) · [AE6 report](2026-11-28-lean-ae6-report.md) · [Atlas coverage review](2026-11-28-atlas-coverage10-report.md)

The regime label `bhatt` with `mu+sigma` uses the newer pinned-stratum statement. A proof on the free chart alone would miss the pointwise all-center case. For EMG, analyticity and finite endpoint heights alone give no finite stationary list. The written proof supplies a definability argument, which remains outside the Lean result here. The folded-normal outlier crossing is expressed after a rescaling of the written sample. [Shape claims](2026-11-27-uniq-shape-math-report.md) · [Location and scale claims](2026-11-27-uniq-locscale-math-report.md) · [Held location and scale](2026-11-27-lsheld-atlas-math-report.md)

The effort entries describe the work per target. The chart constructions share proof work across regimes, so separate wall-clock estimates would double count those parts.

## Verification

All seven modules passed direct `lake env lean` checks on the workstation. The final `lake build` with temporary root imports completed successfully with **8,716 jobs**. Lake emitted style warnings and the build exited zero. The imports were removed and `git diff --exit-code -- dev/lean/UnivariateML.lean` passed. The axiom audit of the 17 public declarations reported only `propext`, `Classical.choice` and `Quot.sound`. The atlas consistency check passed.

All 17 declarations have entries with an empty coverage grade. [Lean map fragment](../existence-atlas/lean-map.d/lean-ae9.csv)

## Public theorems

### betapr, all free

Three-level finite uniqueness, exact compact ratio attainment, and strict separation from both optimized Gamma faces off a null set. [Lean declaration](../../lean/UnivariateML/Family/AE9BetaPrime.lean#L646)

**Atlas target.** Three-level uniqueness with Gamma and reciprocal Gamma competitors, including the exact four-way tie.

**Scope and open work.** The quadratic score difference has at most two crossings with either Gamma face. Its leading or constant coefficient rules out the identically zero case. The compact scalar criterion covers the finite/two-endpoint height decision, as well as collapse on constants. The four-way crossing remains open. The written construction fixes T = 10⁶ and varies the middle level in [0.81, 0.83]. Formalizing it requires the global two-collar exclusion, strict bounds at both bracket ends and the within-collar uniqueness checks.

**Effort.** Quadratic score proof, both face parametrizations, compact-profile join and inspection of the crossing certificate.

```lean
theorem all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let S : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ (Ioi 0 ×ˢ Ioi 0)
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ × ℝ) ↦
      BetaPrime.logLik (AE5Lomax.expanded w x) v.2.2 (v.1, v.2.1)
    (∀ x, (∀ i, 0 < x i) →
      let z := AE5Lomax.expanded w x
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔
        (∃ i j, x i ≠ x j) ∧ ∃ r ∈ Ioo (0 : ℝ) 1,
          max (BPJoint.ratioProfile z 0) (BPJoint.ratioProfile z 1) ≤ BPJoint.ratioProfile z r)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (∃ i j k, x i < x j ∧ x j < x k) →
      (((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v) ∧
        ∀ p ∈ S, IsMaxOn (L x) S p →
          max (BPJoint.ratioProfile (AE5Lomax.expanded w x) 0)
            (BPJoint.ratioProfile (AE5Lomax.expanded w x) 1) < L x p))
```

### betapr, shape1

A finite stationary profile decides attainment against Gamma. At three levels finite uniqueness is almost everywhere. The unit first-shape sample has exactly two winners. [Lean declaration](../../lean/UnivariateML/Family/AE9BetaPrime.lean#L536)

**Atlas target.** Three-level uniqueness, finite profile decision and the unit-shape tie.

**Scope and open work.** The fixed-shape chart gives a quadratic comparison with the Gamma face. Its strict off-null height result uses the optimized held Gamma face. The exact Lomax crossing transports through inversion of the public scale.

**Effort.** Stationary list and unit-shape transfer, followed by a separate held-face derivative calculation.

```lean
theorem held_shape1 (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {a : ℝ} (ha : 0 < a) :
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ) ↦
      BetaPrime.logLik (AE5Lomax.expanded w x) v.2 (a, v.1)
    (∀ x, (∀ i, 0 < x i) →
      let z := AE5Lomax.expanded w x
      let G := ∑ i, Gamma.logDensity a (Gamma.rate z a) (z i)
      ∃ s : ℝ → ℝ, AnalyticOnNhd ℝ s (Ioi 0) ∧
        (∀ q > 0, 0 < s q ∧ IsMaxOn (fun t ↦ L x (q, t)) (Ioi 0) (s q)) ∧
        let P := fun q ↦ L x (q, s q)
        let C := {q | 0 < q ∧ deriv P q = 0}
        C.Finite ∧ ((∃ v ∈ Beta.domain, IsMaxOn (L x) Beta.domain v) ↔
          ∃ q ∈ C, G ≤ P q)) ∧
    ((∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (∃ i j k, x i < x j ∧ x j < x k) →
      (((∃! v, v ∈ Beta.domain ∧ IsMaxOn (L x) Beta.domain v) ↔
        ∃ v ∈ Beta.domain, IsMaxOn (L x) Beta.domain v) ∧
       let z := AE5Lomax.expanded w x
       ∀ p ∈ Beta.domain, IsMaxOn (L x) Beta.domain p → (∑ i, Gamma.logDensity a (Gamma.rate z a) (z i)) < L x p)) ∧
    (∃ a ∈ Ioo ((2 : ℝ)^512)⁻¹ ((2 : ℝ)^32)⁻¹,
      let x := AE3LomaxTies.crossingSample a
      let K := fun v : ℝ × ℝ ↦ BetaPrime.logLik x v.2 (1,v.1)
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ Beta.domain | IsMaxOn K Beta.domain v} = {p,q}))
```

### betapr, shape2

A finite stationary profile decides attainment against reciprocal Gamma. At three levels finite uniqueness is almost everywhere. The reciprocal unit second-shape sample has exactly two winners. [Lean declaration](../../lean/UnivariateML/Family/AE9BetaPrime.lean#L591)

**Atlas target.** Three-level uniqueness, finite profile decision and the reciprocal unit-shape tie.

**Scope and open work.** The reciprocal chart carries the density Jacobian, uses the optimized reciprocal Gamma face, and gives strict off-null height separation. The unit-shape witness is the reciprocal of the Lomax transfer above.

**Effort.** Reciprocal chart, fixed-shape restriction, support and Jacobian checks, and direct Lean verification.

```lean
theorem held_shape2 (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {b : ℝ} (hb : 0 < b) :
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ) ↦
      BetaPrime.logLik (AE5Lomax.expanded w x) v.2 (v.1, b)
    (∀ x, (∀ i, 0 < x i) →
      let z := AE5Lomax.expanded w x
      let y := fun i ↦ (z i)⁻¹
      let G := (∑ i, Gamma.logDensity b (Gamma.rate y b) (y i)) - ∑ i, 2 * log (z i)
      ∃ s : ℝ → ℝ, AnalyticOnNhd ℝ s (Ioi 0) ∧
        (∀ q > 0, 0 < s q ∧ IsMaxOn (fun t ↦ L x (q, t)) (Ioi 0) (s q)) ∧
        let P := fun q ↦ L x (q, s q)
        let C := {q | 0 < q ∧ deriv P q = 0}
        C.Finite ∧ ((∃ v ∈ Beta.domain, IsMaxOn (L x) Beta.domain v) ↔
          ∃ q ∈ C, G ≤ P q)) ∧
    ((∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (∃ i j k, x i < x j ∧ x j < x k) →
      (((∃! v, v ∈ Beta.domain ∧ IsMaxOn (L x) Beta.domain v) ↔
        ∃ v ∈ Beta.domain, IsMaxOn (L x) Beta.domain v) ∧
       let z := AE5Lomax.expanded w x
       let y := fun i ↦ (z i)⁻¹
       ∀ p ∈ Beta.domain, IsMaxOn (L x) Beta.domain p → ((∑ i, Gamma.logDensity b (Gamma.rate y b) (y i)) - ∑ i, 2 * log (z i)) < L x p)) ∧
    (∃ a ∈ Ioo ((2 : ℝ)^512)⁻¹ ((2 : ℝ)^32)⁻¹,
      let x := fun i ↦ (AE3LomaxTies.crossingSample a i)⁻¹
      let K := fun v : ℝ × ℝ ↦ BetaPrime.logLik x v.2 (v.1,1)
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ Beta.domain | IsMaxOn K Beta.domain v} = {p,q}))
```

### bhatt, all free

The exact uniform comparison handles constant collapse and nonattainment. At seven levels finite uniqueness includes width zero and strict separation from the covering uniform. [Lean declaration](../../lean/UnivariateML/Family/AE9Bhatt.lean#L664)

**Atlas target.** Seven distinct levels with the width-zero member, the moving covering uniform and the exact symmetric crossing.

**Scope and open work.** The physical finite winner strictly beats the covering uniform off a null set. Differentiating the uniform value on a marked distinct-level stratum leaves zero derivative at noncontact observations, where the finite score vanishes only at the center. The written finite stationary inventory and symmetric normal/positive-width crossing remain open. The crossing at ±1024 with repeated ±t needs the uniform-gap and compactness bounds through first contact. The finite inventory requires analytic profiling through width zero and exclusion of accumulation at both competitive ends.

**Effort.** Common spatial-score proof through width zero, moving-face derivative and exact all-free attainment join.

```lean
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let z := AE5Lomax.expanded w
    let S := Ici (0 : ℝ) ×ˢ Normal.domain
    let L := fun (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) ↦
      SkewLSBhatt.likelihood (z x) p.1 p.2.1 p.2.2
    (∀ x, ∀ i j, (∀ k, z x i ≤ z x k) → (∀ k, z x k ≤ z x j) →
      let r := (z x j - z x i) / 2
      let B := (1 / (2 * r)) ^ Fintype.card (Σ i, Fin (w i))
      ((∃ p ∈ S, IsMaxOn (L x) S p) ↔
        0 < r ∧ ∃ a ≥ 0, ∃ m s : ℝ, 0 < s ∧ RBBhatt.ConditionalCandidate (z x) univ a m s ∧
          B ≤ SkewLSBhatt.likelihood (z x) a m s) ∧
      ((¬ ∃ p ∈ S, IsMaxOn (L x) S p) ↔
        (r = 0 ∧ ¬ BddAbove (L x '' S)) ∨
        (0 < r ∧ (∀ p ∈ S, L x p < B) ∧ IsLUB (L x '' S) B))) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      (((∃! p, p ∈ S ∧ IsMaxOn (L x) S p) ↔ ∃ p ∈ S, IsMaxOn (L x) S p) ∧
        (Function.Injective x → ∀ i j, (∀ k, x i ≤ x k) → (∀ k, x k ≤ x j) →
          ∀ p ∈ S, IsMaxOn (L x) S p →
            (1 / (x j - x i)) ^ Fintype.card (Σ i, Fin (w i)) < L x p)))
```

### bhatt, mu

The exact held-center uniform comparison handles collapse and nonattainment. At five levels finite uniqueness includes width zero and strict separation from the covering uniform. [Lean declaration](../../lean/UnivariateML/Family/AE9Bhatt.lean#L731)

**Atlas target.** Five distinct levels for fixed center, normal and moving uniform comparisons, and the symmetric crossing.

**Scope and open work.** The held-center radius has a single active coordinate locally off the equal-distance hyperplanes. The exact height comparison and constant-at-center collapse follow from the held-center attainment theorem. The exact crossing and complete stationary-width inventory remain open. For the crossing, the written symmetric sample also needs a uniform-gap bound and a competitive compact width interval.

**Effort.** Held-center scalar radius, null hyperplanes, score comparison and explicit constant branch.

```lean
theorem held_mu {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) (m : ℝ) :
    let z := AE5Lomax.expanded w
    let S := Ici (0 : ℝ) ×ˢ ({m} ×ˢ Ioi 0)
    let L := fun (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) ↦
      SkewLSBhatt.likelihood (z x) p.1 p.2.1 p.2.2
    (∀ x, ∀ i, (∀ j, |z x j - m| ≤ |z x i - m|) →
      let r := |z x i - m|
      let B := (1 / (2 * r)) ^ Fintype.card (Σ i, Fin (w i))
      ((∃ p ∈ S, IsMaxOn (L x) S p) ↔
        0 < r ∧ ∃ a ≥ 0, ∃ s > 0, RBBhatt.ConditionalCandidate (z x) {m} a m s ∧
          B ≤ SkewLSBhatt.likelihood (z x) a m s) ∧
      ((¬ ∃ p ∈ S, IsMaxOn (L x) S p) ↔
        (r = 0 ∧ ¬ BddAbove (L x '' S)) ∨
        (0 < r ∧ (∀ p ∈ S, L x p < B) ∧ IsLUB (L x '' S) B))) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      (((∃! p, p ∈ S ∧ IsMaxOn (L x) S p) ↔ ∃ p ∈ S, IsMaxOn (L x) S p) ∧
        (Function.Injective x → ∀ i, (∀ j, |x j-m| ≤ |x i-m|) →
          ∀ p ∈ S, IsMaxOn (L x) S p →
            (1 / (2 * |x i-m|)) ^ Fintype.card (Σ i, Fin (w i)) < L x p)))
```

### bhatt, sigma

A fit always exists at held scale. At five levels it is almost everywhere unique across positive widths and the normal member. [Lean declaration](../../lean/UnivariateML/Family/AE9Bhatt.lean#L805)

**Atlas target.** Five distinct levels for the fixed-scale center and width, including normal and exact width-pair nonuniqueness.

**Scope and open work.** The proof identifies center by the score zero, then width by the strict tilted-mean comparison at a positive residual. It includes zero width and proves attainment. The d ∈ (332, 333) exact two-width sample remains open. Lean still needs the two exclusive width windows, curvature in each window and opposite height signs at the bracket endpoints. The empirical-variance decision at fixed scale also remains open.

**Effort.** Fixed-scale finite chart and width-zero classification, with comparison against the written two-window construction.

```lean
theorem held_sigma {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {s : ℝ} (hs : 0 < s) :
    let S := Ici (0 : ℝ) ×ˢ (univ ×ˢ ({s} : Set ℝ))
    let L := fun (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) ↦
      SkewLSBhatt.likelihood (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
    (∀ x, ∃ p ∈ S, IsMaxOn (L x) S p) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, ∃! p, p ∈ S ∧ IsMaxOn (L x) S p)
```

### bhatt, mu+sigma

At fixed center and scale, a fit always exists, is almost everywhere unique with a free off-center observation and arbitrary pinned counts, and is a singleton on the all-center sample. [Lean declaration](../../lean/UnivariateML/Family/AE9Bhatt.lean#L836)

**Atlas target.** Every admitted fixed-count stratum, including pinned observations, the all-center sample and the exact width pair.

**Scope and open work.** Pinned residuals contribute an arbitrary weighted offset with zero counts allowed. Any free coordinate away from the center identifies width, including zero. The all-center maximizing width is exactly zero. The exact width pair and second-moment decision remain open. The latter needs the strict truncated-normal variance bound for positive width and the local quadratic expansion at zero.

**Effort.** Pinned-offset chart, pointwise attainment and all-center calculation; examined the shared exact width-pair construction.

```lean
theorem held_mu_sigma {n k : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (v : Fin k → ℕ) (y : Fin k → ℝ) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    let W := Fin.append v w
    let z := fun x ↦ AE5Lomax.expanded W (Fin.append y x)
    let S := Ici (0 : ℝ)
    let L := fun (x : Fin n → ℝ) (a : ℝ) ↦ SkewLSBhatt.likelihood (z x) a m s
    (∀ x, ∃ a ∈ S, IsMaxOn (L x) S a) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∃ i, x i ≠ m) → ∃! a, a ∈ S ∧ IsMaxOn (L x) S a) ∧
    (∀ x, (∀ j, z x j = m) → {a ∈ S | IsMaxOn (L x) S a} = {0})
```

### burr, all free

The optimized Pareto and Weibull heights determine attainment. An attained fit is almost everywhere unique on four-level strata. [Lean declaration](../../lean/UnivariateML/Family/AE9BurrFree.lean#L114)

**Atlas target.** Four-level a.e. uniqueness, the two optimized faces and the replicated-log tie.

**Scope and open work.** The attainment equivalence includes both optimized faces and rules out finite attainment on constants. Strict off-null separation from those faces remains open. In log excess, clearing the finite/Weibull score comparison gives exponents 0, c, d and c+d with a nonzero top coefficient. The four-level exponential root bound still needs to account for exponent collisions. The moving Pareto score is constant at noncontacts and the finite score strictly decreases, so the comparison needs a face-value derivative in two noncontact directions. The replicated sample with N = 2⁹⁰ still needs the exact low/high window enclosure and opposite height signs.

**Effort.** Physical score chart, optimized boundary criterion, and separate score calculations for each unfinished face.

```lean
theorem burr_all_free_shapes (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let z := AE5Lomax.expanded w
    let S := physicalDomain
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ × ℝ) ↦ BurrHeld.logLik (z x) v.1 v.2.1 v.2.2
    (∀ x, (∀ i, 0 < x i) → ∀ j, (∀ i, z x j ≤ z x i) →
      let y := logExcess (z x) j
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔
        (∃ i k, z x i ≠ z x k) ∧
        ∃ c > 0, ∃ b, (∀ d > 0, ∀ t, weibullLik y d t ≤ weibullLik y c b) ∧
          ∃ v ∈ S, max (paretoValue y) (weibullLik y c b) -
            (BurrHeld.avg (fun i ↦ log (z x i))) ≤ L x v)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → 4 ≤ (Finset.univ.image x).card →
      ((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v))
```

### burr, shape2

An exact sign test decides attainment. At two or more levels the fit almost everywhere is unique and strictly beats the Weibull face. Attained two-level fits are pointwise unique and the unit-power crossing has two winners. [Lean declaration](../../lean/UnivariateML/Family/AE9Burr.lean#L271)

**Atlas target.** Two-level a.e. uniqueness, pointwise uniqueness when two levels attain and the exact powered exceptions.

**Scope and open work.** The powered-Lomax sign criterion includes Weibull escape, with strict off-null separation from the optimized Weibull. There is an exact unit-power three-level tie. The additional powered four-level crossing for log levels 0, 5.1, r and 8 remains open. Its exact low/high-region comparison still needs formal bounds.

**Effort.** Powered chart, Weibull cancellation in log coordinates, pointwise two-level root decision and exact tie transfer.

```lean
theorem burr_held_power (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {c : ℝ} (hc : 0 < c) :
    let z := AE5Lomax.expanded w
    let S := Lomax.domain
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ) ↦
      let z := z x
      Burr.logLik z c v.1 v.2
    (∀ x, (∀ i, 0 < x i) →
      let z := z x
      let y := Burr.powered (z) c
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔ ∃ u ∈ Ioo 0 (Lomax.uBar y), Lomax.psi y u ≤ 0) ∧
      ((∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
        (∃ v ∈ S, IsMaxOn (L x) S v) → ∃! v, v ∈ S ∧ IsMaxOn (L x) S v)) ∧
    ((∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
      (((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v) ∧
       ∀ v ∈ S, IsMaxOn (L x) S v → Burr.bestWeibull (z x) c < L x v)) ∧
    (∃ a ∈ Ioo ((2 : ℝ) ^ 512)⁻¹ ((2 : ℝ) ^ 32)⁻¹,
      let y : Fin 21 → ℝ := fun i ↦ if i.val = 0 then a else if i.val ≤ 10 then (1 : ℝ) else 100
      let K := fun v : ℝ × ℝ ↦ Burr.logLik y 1 v.1 v.2
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ S | IsMaxOn K S v} = {p, q}))
```

### invburr, all free

The reciprocal face heights give the exact attainment test. An attained fit is almost everywhere unique on four-level strata. [Lean declaration](../../lean/UnivariateML/Family/AE9BurrFree.lean#L147)

**Atlas target.** Four-level a.e. uniqueness and reciprocal face and tie clauses.

**Scope and open work.** Reciprocal observations carry their log Jacobian in the physical likelihood. The open optimized-face and replicated-crossing tasks reduce to the corresponding Burr comparisons, with the reciprocal derivative factor nonzero on the observation domain.

**Effort.** Reciprocal transport, scale inversion and chart-level check against the family criterion.

```lean
theorem invburr_all_free_shapes (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    let z := AE5Lomax.expanded w
    let S := physicalDomain
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ × ℝ) ↦ ShapeFacesInverseBurr.logLik (z x) v.1 v.2.1 v.2.2
    (∀ x, (∀ i, 0 < x i) → ∀ j, (∀ i, z x i ≤ z x j) →
      let y := logExcess (Transfer.reciprocal (z x)) j
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔
        (∃ i k, z x i ≠ z x k) ∧
        ∃ c > 0, ∃ b, (∀ d > 0, ∀ t, weibullLik y d t ≤ weibullLik y c b) ∧
          ∃ v ∈ S, (Fintype.card (Σ i, Fin (w i)) : ℝ) * max (paretoValue y) (weibullLik y c b) -
            (∑ i, log (z x i)) ≤ L x v)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → 4 ≤ (Finset.univ.image x).card →
      ((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v))
```

### invburr, shape2

The reciprocal-power sign test decides attainment. Finite uniqueness holds almost everywhere at two levels and pointwise on attaining two-level samples. The exact reciprocal unit-power sample ties. [Lean declaration](../../lean/UnivariateML/Family/AE9Burr.lean#L327)

**Atlas target.** Two-level a.e. uniqueness and the reciprocal unit-power tie.

**Scope and open work.** The reciprocal-power chart proves pointwise uniqueness on attaining two-level data and strict separation from the optimized reciprocal Weibull off a null set. The exact unit-power transfer proves two global co-winners.

**Effort.** Positive reciprocal/power chart, Jacobian, full hold and exact crossing transfer.

```lean
theorem invburr_held_power (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {c : ℝ} (hc : 0 < c) :
    let z := AE5Lomax.expanded w
    let S := Lomax.domain
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ) ↦
      let z := z x
      ShapeFacesInverseBurr.logLik z v.1 c v.2
    (∀ x, (∀ i, 0 < x i) →
      let z := z x
      let y := Burr.powered (reciprocal z) c
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔ ∃ u ∈ Ioo 0 (Lomax.uBar y), Lomax.psi y u ≤ 0) ∧
      ((∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
        (∃ v ∈ S, IsMaxOn (L x) S v) → ∃! v, v ∈ S ∧ IsMaxOn (L x) S v)) ∧
    ((∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
      (((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v) ∧
       ∀ v ∈ S, IsMaxOn (L x) S v → Burr.bestWeibull (reciprocal (z x)) c + reciprocalJac (z x) < L x v)) ∧
    (∃ a ∈ Ioo ((2 : ℝ) ^ 512)⁻¹ ((2 : ℝ) ^ 32)⁻¹,
      let y : Fin 21 → ℝ := fun i ↦ (if i.val = 0 then a else if i.val ≤ 10 then (1 : ℝ) else 100)⁻¹
      let K := fun v : ℝ × ℝ ↦ ShapeFacesInverseBurr.logLik y v.1 1 v.2
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ S | IsMaxOn K S v} = {p, q}))
```

### pareto4, min

On positive excesses the optimized face comparison characterizes attainment, with almost-everywhere uniqueness at four levels. [Lean declaration](../../lean/UnivariateML/Family/AE9BurrFree.lean#L178)

**Atlas target.** Four-level a.e. uniqueness at a fixed minimum, the optimized faces and replicated crossing.

**Scope and open work.** The translated physical chart applies on strictly positive excesses. The same Burr face-separation and replicated-crossing obligations remain open, after translating the level coordinates by the held minimum.

**Effort.** Fixed-minimum chart, regime boundary criterion and check of the strict support.

```lean
theorem pareto4_all_free_shapes (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (m : ℝ) :
    let z := AE5Lomax.expanded w
    let S := physicalDomain
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ × ℝ) ↦ ShapeFacesParetoIV.logLik (z x) m v.1 v.2.1 v.2.2
    (∀ x, (∀ i, m < x i) → ∀ j, (∀ i, z x j ≤ z x i) →
      let y := logExcess (ShapeFacesParetoIV.excess (z x) m) j
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔
        (∃ i k, z x i ≠ z x k) ∧
        ∃ c > 0, ∃ b, (∀ d > 0, ∀ t, weibullLik y d t ≤ weibullLik y c b) ∧
          ∃ v ∈ S, (Fintype.card (Σ i, Fin (w i)) : ℝ) * max (paretoValue y) (weibullLik y c b) -
            (∑ i, log (ShapeFacesParetoIV.excess (z x) m i)) ≤ L x v)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → 4 ≤ (Finset.univ.image x).card →
      ((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v))
```

### pareto4, min+shape2

The powered-excess sign test decides attainment. The fit is almost everywhere unique and strictly above the Weibull face at two or more levels, with pointwise two-level uniqueness and the exact zero-minimum unit-power tie. [Lean declaration](../../lean/UnivariateML/Family/AE9Burr.lean#L382)

**Atlas target.** Two-level a.e. uniqueness, pointwise two-level branch and the unit-power exact tie.

**Scope and open work.** Translation and powering preserve the number of distinct positive excess levels. The theorem includes the exact sign test and strict off-null separation from the translated Weibull. The minimum-zero unit-power witness has two global co-winners.

**Effort.** Translated chart, pointwise two-level decision, optimized face transfer and check of the exact witness.

```lean
theorem pareto4_held_power (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (m : ℝ) {c : ℝ} (hc : 0 < c) :
    let z := AE5Lomax.expanded w
    let S := Lomax.domain
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ) ↦
      let z := z x
      ShapeFacesParetoIV.logLik z m v.1 c v.2
    (∀ x, (∀ i, m < x i) →
      let z := z x
      let y := Burr.powered (ShapeFacesParetoIV.excess z m) c
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔ ∃ u ∈ Ioo 0 (Lomax.uBar y), Lomax.psi y u ≤ 0) ∧
      ((∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
        (∃ v ∈ S, IsMaxOn (L x) S v) → ∃! v, v ∈ S ∧ IsMaxOn (L x) S v)) ∧
    ((∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
      (((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v) ∧
       ∀ v ∈ S, IsMaxOn (L x) S v → Burr.bestWeibull (ShapeFacesParetoIV.excess (z x) m) c < L x v)) ∧
    (∃ a ∈ Ioo ((2 : ℝ) ^ 512)⁻¹ ((2 : ℝ) ^ 32)⁻¹,
      let y : Fin 21 → ℝ := fun i ↦ if i.val = 0 then a else if i.val ≤ 10 then (1 : ℝ) else 100
      let K := fun v : ℝ × ℝ ↦ ShapeFacesParetoIV.logLik y 0 v.1 1 v.2
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ S | IsMaxOn K S v} = {p, q}))
```

### fatigue, alpha+beta

A threshold is attained, is almost everywhere unique at three levels, and is pointwise unique at small shape or on constants. The entire maximizing set is given by the best positive polynomial roots. [Lean declaration](../../lean/UnivariateML/Family/AE9Fatigue.lean#L281)

**Atlas target.** Three-level a.e. uniqueness for threshold fitting with exact stationary and exceptional branches.

**Scope and open work.** All maximizers are the positive polynomial roots of greatest real log likelihood after reparametrizing the threshold by the gap below the minimum. Attainment, constant samples and the small-shape singleton are proved. An effective comparison on algebraic inputs is open. The written Hermite–Lindemann reduction would give a decision on height equality beyond the exact real comparison.

**Effort.** Threshold chart with moving endpoint, derivative numerator, nonzero polynomial and maximal-root argument.

```lean
theorem held_alpha_beta (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    let S := fun x : Fin n → ℝ ↦ {c | ∀ i, c < x i}
    let L := fun (x : Fin n → ℝ) (c : ℝ) ↦
      Fatigue.logLik (fun j ↦ AE5Lomax.expanded w x j - c) a b
    (∀ x, ∃ c ∈ S x, IsMaxOn (L x) (S x) c) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j k, x i < x j ∧ x j < x k) →
      ∃! c, c ∈ S x ∧ IsMaxOn (L x) (S x) c) ∧
    (∀ x, (a ^ 2 ≤ 1 / 2 ∨ ∀ i j, x i = x j) →
      ∃! c, c ∈ S x ∧ IsMaxOn (L x) (S x) c) ∧
    (∀ x (m : Fin n), (∀ i, x m ≤ x i) →
      let K := fun d : ℝ ↦ L x (x m - d)
      ∃ P : ℝ[X], P ≠ 0 ∧
        let R := {d ∈ Ioi (0 : ℝ) | P.eval d = 0}
        R.Finite ∧ {d ∈ Ioi (0 : ℝ) | IsMaxOn K (Ioi 0) d} = {d ∈ R | IsMaxOn K R d})
```

### fatigue, alpha+mu

A scale is attained on positive excesses and is almost everywhere unique at three levels, with exact constant solutions, the exact two-level tie, and the finite polynomial root comparison. [Lean declaration](../../lean/UnivariateML/Family/AE9Fatigue.lean#L213)

**Atlas target.** Three-level a.e. uniqueness for scale fitting, the exact constant branches and a two-level tie.

**Scope and open work.** The positive polynomial stationary list and highest-height rule give the full maximizing set on admissible positive excesses. The scale can be one value or a reciprocal pair on constants, and the (1/2, 2) excess sample gives an exact tie at the stated held shape. Effective algebraic height comparison remains open as in the threshold case.

**Effort.** Scale derivative numerator, finite root list, constant regimes, and exact tie transfer.

```lean
theorem held_alpha_mu (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {a c : ℝ} (ha : 0 < a) :
    (∀ x : Fin n → ℝ, (∀ i, c < x i) →
      let L := Fatigue.logLik (fun j ↦ AE5Lomax.expanded w x j - c) a
      ∃ b ∈ Ioi 0, IsMaxOn L (Ioi 0) b) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (∀ i, c < x i) → (∃ i j k, x i < x j ∧ x j < x k) →
      let L := Fatigue.logLik (fun j ↦ AE5Lomax.expanded w x j - c) a
      ∃! b, b ∈ Ioi 0 ∧ IsMaxOn L (Ioi 0) b) ∧
    (∀ t > 0,
      let r := a ^ 2 - 2
      let L := Fatigue.logLik (fun _ : Fin (Fintype.card (Σ i, Fin (w i))) ↦ t) a
      {b ∈ Ioi (0 : ℝ) | IsMaxOn L (Ioi 0) b} =
        if a ≤ 2 then {t} else
          {t * ((r - Real.sqrt (r ^ 2 - 4)) / 2), t * ((r + Real.sqrt (r ^ 2 - 4)) / 2)}) ∧
    {b ∈ Ioi (0 : ℝ) | IsMaxOn (Fatigue.logLik ![(1 : ℝ) / 2, 2] 3) (Ioi 0) b} =
      {((47 : ℝ) - Real.sqrt 1809) / 20, ((47 : ℝ) + Real.sqrt 1809) / 20} ∧
    (∀ x : Fin n → ℝ, (∀ i, c < x i) →
      let L := Fatigue.logLik (fun j ↦ AE5Lomax.expanded w x j - c) a
      ∃ P : ℝ[X], P ≠ 0 ∧
        let R := {b ∈ Ioi (0 : ℝ) | P.eval b = 0}
        R.Finite ∧ {b ∈ Ioi (0 : ℝ) | IsMaxOn L (Ioi 0) b} = {b ∈ R | IsMaxOn L R b})
```

### emg, mu+sigma

Finite rates are almost everywhere unique when attained and strictly beat the matched normal off a null set. The exact nonattainment and nonpositive-residual branches give the normal supremum. [Lean declaration](../../lean/UnivariateML/Family/AE9EMG.lean#L139)

**Atlas target.** Every occupied fixed-count stratum at held center and scale, with the normal competitor and pointwise rate decision.

**Scope and open work.** Mills positivity gives pointwise spatial-score inequality against the normal for each observation. The full attainment comparison includes the all-nonpositive-residual normal supremum. The complete finite list of rate stationary points is open. The written argument uses o-minimal definability of the Gaussian CDF using Pfaffian closure. A derivative approach would need a signed collar at both excluded rate ends and exclusion of an identically flat germ. The positive constant-residual singleton is also open. The Laplace argument needs a formally justified integration by parts, the one-sign-change lemma and an inward height expansion at the normal end.

**Effort.** Rate score identification, matched-normal score separation, physical attainment transfer and investigation of the constant branch.

```lean
theorem held_mu_sigma (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (m : ℝ) {s : ℝ} (hs : 0 < s) :
    let z := AE5Lomax.expanded w
    let S := Ioi (0 : ℝ)
    let L := fun (x : Fin n → ℝ) (r : ℝ) ↦ ∏ j, density r m s (z x j)
    let B := fun x ↦ ∏ j, φ ((z x j - m) / s) / s
    (∀ x, (¬ ∃ r ∈ S, IsMaxOn (L x) S r) ↔
      (∀ r ∈ S, L x r < B x) ∧
      IsLUB (L x '' S) (B x)) ∧
    (∀ x, (∀ i, x i ≤ m) → (∀ r ∈ S, L x r < B x) ∧ IsLUB (L x '' S) (B x)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃! r, r ∈ S ∧ IsMaxOn (L x) S r) ↔ ∃ r ∈ S, IsMaxOn (L x) S r) ∧
      ∀ r ∈ S, IsMaxOn (L x) S r → B x < L x r)
```

### foldnorm, all free

Nonconstant samples attain. With two distinct positive levels and any fixed zero count the fit is almost everywhere unique. Zeros plus one positive level give a pointwise singleton and the exact one-third threshold. The outlier crossing includes a half-normal and a positive-location winner. [Lean declaration](../../lean/UnivariateML/Family/AE9FoldedNormal.lean#L984)

**Atlas target.** All admitted fixed-count strata, including the half-normal seam and one-positive-level case, and exact nonuniqueness in general.

**Scope and open work.** The signed location chart represents the half-normal and identifies physical parameters using two distinct positive levels. An integral-ratio proof handles zeros and one positive level at every occupied count. It gives the exact threshold at one third. The outlier tie uses the source construction in units where the other 99 observations equal one. Its parameter t is the variance σ².

**Effort.** Spatial tanh score, seam and zero-count chart, exact scaling transfer, and a separate integral-ratio proof of the one-positive-level singleton.

```lean
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (k : ℕ) :
    let S : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioi 0
    let L := fun {N : ℕ} (x : Fin N → ℝ) (p : ℝ × ℝ) ↦ FoldedNormal.logLik x p.1 p.2
    (∀ {N : ℕ}, 0 < N → ∀ x : Fin N → ℝ, (∀ i, 0 ≤ x i) →
      ((∃ p ∈ S, IsMaxOn (L x) S p) ↔ ∃ i j, x i ≠ x j) ∧
      ((∀ i j, x i = x j) → ¬ BddAbove ((L x) '' S))) ∧
    (let W := Fin.append (fun _ : Fin 1 ↦ k) w
     let z := fun x ↦ AE5Lomax.expanded W (Fin.append (fun _ : Fin 1 ↦ (0 : ℝ)) x)
     ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i < x j) →
       ∃! p, p ∈ S ∧ IsMaxOn (L (z x)) S p) ∧
    (∀ {N : ℕ}, 0 < N → ∀ (x : Fin N → ℝ) (v : ℝ), 0 < v →
      (∀ i, x i = 0 ∨ x i = v) → (∃ i, x i = 0) → (∃ i, x i = v) →
      let f := FoldedNormal.avg (fun i ↦ x i / v)
      (∃! p, p ∈ S ∧ IsMaxOn (L x) S p) ∧
      (IsMaxOn (L x) S (0,v^2*f) ↔ f ≤ 1/3) ∧
      (1/3 < f → ∃ u ∈ Ioo (0 : ℝ) 1, (1-u/artanh u)/u^2 = f ∧
        {p ∈ S | IsMaxOn (L x) S p} = {(v*(f*u), v^2*(f-(f*u)^2))})) ∧
    (∃! c, c ∈ Ioi (5 : ℝ) ∧
      let x : Fin 100 → ℝ := fun i ↦ if i = 0 then c else 1
      (0,FoldedNormal.m₂ x) ∈ S ∧ IsMaxOn (L x) S (0,FoldedNormal.m₂ x) ∧
        ∃ μ > 0, ∃ t > 0, IsMaxOn (L x) S (μ,t))
```
