# SGED joint shape and skew formalization

TASK-521 · 2026-11-28 · `codex/lean-sged4`

Nine of the eleven requested atlas rows have checked Lean comparisons or failure classifications. The all-free finite-witness equivalence also checks, but its full atlas row remains open because the six-observation equality example has a starting witness, a high-shape cutoff and a power-mean bound. The general fixed-moment, fixed-shape uniqueness row remains open at score-root finiteness. The atlas fragment leaves coverage blank for independent review. [Atlas fragment](../existence-atlas/lean-map.d/lean-sged4.csv)

## Targets

| Held | Question | Result | Proof effort |
| --- | --- | --- | --- |
| mean+sd | criterion | Checked. `SG4HeldMoments.criterion_failure` takes the supremum of the centered uniform and both finite-shape constrained half envelopes. Finite equality suffices. | Proved compact localization with the moment equations, the signed contact bound, and recovery through both types of endpoint. |
| mean+sd | failure | Checked. The same theorem identifies every maximizing cluster with a winning face. `tied_face_sequences` gives one approach to any two positive tied faces. | Used shape variation from below in reciprocal shape to remove the fixed-shape contact loss at half ends. At uniform corners, bounded each contact along arbitrary paths and used a diagonal path for sharpness. |
| sd | criterion | Checked. `SG4HeldSd.criterion_failure` compares finite fits with both held-sd half profiles and the uniform with its range-dependent benchmark. | Proved the moving-skew extreme-count lower bound and reached the exact-contact optimum by sending the skew toward the favorable endpoint. |
| sd | failure | Checked. Uniform winners occur only at exact width contact and have the smaller broad-side count. Half winners have their join at the corresponding sample extreme. `constants_no_max` covers constant samples, and `tied_winning_sequences` gives tied approaches. | Used strict finite dominance for an interior range, support exclusion for an exterior range, and an improved count bound to exclude interior skews and the wrong endpoint at contact. |
| sd+xi | criterion | Checked. `SG4HeldSdSkew.criterion_failure` handles strict containment, strict exclusion and exact contact. At contact the benchmark uses both extreme counts and the held weights. | Proved the two-term weighted power optimum, used the Gamma uniform limit, and constructed the optimizing join path. |
| sd+xi | failure | Checked. The joined theorem identifies the unique supported uniform point and its penalized supremal height under nonattainment. | Proved that every positive superlevel has a compact localization and that only reciprocal shape zero can leave the chart at the held skew. |
| mean | criterion | Checked. `SG4FreeWidth.heldMean_criterion_failure` handles zero-residual collapse and otherwise gives the finite-witness equivalence. `centered_uniform_best` gives width twice the largest centered distance. | Built one free-width comparison for both mean choices. With the mean held, the half path keeps the join fixed by compensating skew with width. |
| mean | failure | Checked. Every maximizing cluster under nonattainment wins among the supported centered uniform and the two mean-constrained half ends. Tied points admit a common approach sequence. | Used a width-inflation diagonal path at every supported uniform point, including the two simultaneous corners, and sharp zero-contact recovery at finite shape. |
| all free | criterion | **Open at full atlas scope.** `SG4FreeWidth.allFree_criterion_failure`, `range_uniform_best` and `strict_witness_suffices` prove the witness equivalence and strict comparison given valid upper bounds for the two half profiles. `SG4Deformation.initial_witness` and `high_shape_excluded` advance the exact equality example. The power-mean lower bound is checked along the whole deformation. | The remaining proof needs the explicit half-profile cover from the written screen, the coarsening end bracket, and the crossing proof along the varying six-observation sample. The checked high-shape cutoff eliminates the uniform shape end in that crossing argument. A joint sample-and-parameter compactness argument and a strict half bound on the remaining shape interval still have to be connected. |
| all free | failure | Checked. `SG4TwoLevel.allFree_failure` joins constant collapse, nonconstant boundary exhaustion, the two-level mass test, and its limiting shapes and joins. `SG4FreeWidth.tied_face_sequences` supplies the tied approaches. | Proved the convex reciprocal-shape profile via telescoping finite Gamma-product bounds. Profiled width against the strict extreme loss and constructed the exact uniform and half-Laplace lower bounds. |
| mean+nu+sd | uniqueness | **Open at full atlas scope.** `SG4FixedMomentsShape.join_knots_finite` proves finite knots and `maximizing_candidates` identifies all winning candidates, allowing equality with either penalized half end. The existing `SG3FixedMoments.exact_reciprocal_pair` is the exact two-maximizer example. | Differentiated the moving join and proved it strictly antitone. The candidate comparison uses the fixed-shape trace theorem to turn a witness into a finite maximizer. Finiteness of the score-root portion still needs endpoint expansions with real-power leading terms and exclusion of constant cells, including the integer-shape algebraic/logarithmic case. |

## Scope and source notes

The chart uses join `c`, total width `S`, reciprocal shape `t` and signed skew `z`. Finite shape fits have `0 < t ≤ 1` when shape is free. The fixed-shape candidate comparison and finite-knot theorem allow any positive held shape. The likelihood is a product, so a boundary with impossible support has height zero. On positive heights the logarithm gives the stated log-likelihood comparisons. A positive superlevel lies in a compact real chart region away from zero width, which rules out infinite join and width for any maximizing sequence with positive limiting likelihood. The limit theorems describe chart coordinates. [Written SGED proof](2026-11-27-sged-atlas-math-report.md)

For held sd, the uniform value used in exhaustion is the optimized benchmark. At contact an interior skew has a strictly greater penalty than the optimum. The theorem rules it out before assigning a winning uniform point. At exact centered contact under both moment holds, the count penalty applies at either skew corner. Width-free uniform recovery approaches support from the strictly containing side. These statements use the joint envelope, since an arbitrary path to the same point can have a smaller limit.

The held-sd constant-data result proves nonattainment and specializes the cluster classification to finite-shape half ends. It leaves the written source's further identification of the winning shape as one on constant data. The fixed-moment uniqueness characterization is a statement about exact real heights. As the prior review notes, the written argument for a finite candidate set by itself supplies no effective equality test for arbitrary real inputs. [Prior scope review](2026-11-28-atlas-coverage11-report.md) · [Written candidate argument](2026-11-27-uniq-skew2-math-report.md#sged-held-meannusd)

The exact six-observation path uses the written values at the two outer observations and the two pairs of inner observations. The bound proved here for shape at least six uses the extreme mass one sixth and the tangent to log Gamma at one. Extending the half bound through the remaining reciprocal-shape interval would allow the compact comparison argument to be applied to the crossing. [Written screen and equality construction](2026-11-27-checkable-math-report.md#sged-held-all-free)

## Verification

The workstation ran the individual Lean checks through the single-slot lock. The final `lake build` with temporary root imports succeeded (**8,786 jobs**) with style lint warnings. The imports were removed afterward, and the root module matched Git. `python3 dev/tools/existence_atlas.py --check` passed. The new Lean files passed the proof-placeholder and added-axiom scan. The worktree changes are the SG4 modules, the atlas fragment, and this report.

## Lean declarations

### `UnivariateML.SG4Chart.dispersion_pos`

The held-sd width is positive on the whole closed skew and reciprocal-shape rectangle. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L82)

```lean
theorem dispersion_pos {t : ℝ} (ht : 0 ≤ t) (z : ℝ) :
    0 < dispersion t z
```

### `UnivariateML.SG4Chart.dispersion_symm_le`

At a fixed shape the dispersion is smallest at zero signed skew. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L88)

```lean
theorem dispersion_symm_le {t : ℝ} (ht : 0 ≤ t) (z : ℝ) :
    dispersion t 0 ≤ dispersion t z
```

### `UnivariateML.SG4Chart.log_peak_gain`

The peak at fixed sd has a positive quadratic log gain over the limiting uniform peak, uniformly in skew. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L114)

```lean
theorem log_peak_gain {t : ℝ} (ht : t ∈ Ioc (0 : ℝ) 1) (z : ℝ) :
    t^2/8 ≤ log (dispersion t z / normalizer t) - log (sqrt (1/3 : ℝ))
```

### `UnivariateML.SG4Chart.normalizer_continuous`

The Gamma normalizer is continuous at all nonnegative reciprocal shapes. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L149)

```lean
theorem normalizer_continuous {t : ℝ} (ht : 0 ≤ t) : ContinuousAt normalizer t
```

### `UnivariateML.SG4Chart.normalizer_limit_zero`

The normalizing Gamma factor tends to one at reciprocal shape zero. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L155)

```lean
theorem normalizer_limit_zero : Tendsto normalizer (𝓝 0) (𝓝 1)
```

### `UnivariateML.SG4Chart.nonconstant_superlevel`

A nonconstant sample forces a fixed residual away from zero, independently of the join. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L304)

```lean
theorem nonconstant_superlevel {n : ℕ} {x : Fin n → ℝ}
    (hx : ∃ i j, x i ≠ x j) {a : ℝ} (ha : 0 < a) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ closedShapeSkew ∧ {p ∈ finite | a ≤ value x p} ⊆ K
```

### `UnivariateML.SG4Chart.constant_collapse`

If the data agree at the symmetric join, the likelihood diverges along scale collapse at reciprocal shape one. This path also holds that mean. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L325)

```lean
theorem constant_collapse {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {c : ℝ}
    (hx : ∀ i, x i = c) :
    (∀ u > (0 : ℝ), (c,u⁻¹,1,0) ∈ finite ∩ heldMean c) ∧
    Tendsto (fun u : ℝ ↦ value x (c,u⁻¹,1,0)) atTop atTop
```

### `UnivariateML.SG4Chart.heldMean_no_max_on_collapse`

On a constant sample equal to the held mean the scale can collapse and there is no finite maximizing parameter. Proof component for the mean regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L352)

```lean
theorem heldMean_no_max_on_collapse {n : ℕ} {x : Fin n → ℝ} {μ : ℝ}
    (hn : 0 < n) (hx : ∀ i, x i = μ) :
    ¬ ∃ p ∈ finite ∩ heldMean μ, IsMaxOn (value x) (finite ∩ heldMean μ) p
```

### `UnivariateML.SG4Chart.allFree_no_max_on_collapse`

Every constant nonempty sample has unbounded likelihood in the all-free fit, and hence no finite maximizing parameter. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L359)

```lean
theorem allFree_no_max_on_collapse {n : ℕ} {x : Fin n → ℝ} {c : ℝ}
    (hn : 0 < n) (hx : ∀ i, x i = c) :
    Tendsto (fun u : ℝ ↦ value x (c,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ finite, IsMaxOn (value x) finite p
```

### `UnivariateML.SG4Chart.moment_cont`

Gamma moments are continuous on the closed nonnegative shape interval. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L366)

```lean
theorem moment_cont (j : ℝ) (hj : 0 < j) {t : ℝ} (ht : 0 ≤ t) :
    ContinuousAt (moment j) t
```

### `UnivariateML.SG4Chart.continuous_dispersion`

At fixed skew the dispersion extends continuously to the uniform end. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L373)

```lean
theorem continuous_dispersion {t : ℝ} (ht : 0 ≤ t) (z : ℝ) :
    ContinuousAt (fun u : ℝ ↦ dispersion u z) t
```

### `UnivariateML.SG4Chart.ratio_nonneg`

Finite scaled observation distances are nonnegative. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L381)

```lean
theorem ratio_nonneg {x c S z : ℝ} (hS : 0 < S) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    0 ≤ ratio x c S z
```

### `UnivariateML.SG4Chart.heldSd_superlevel`

Holding a positive sd gives compact localization also for constant samples and for all feasible skews simultaneously. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L395)

```lean
theorem heldSd_superlevel {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ a : ℝ} (hσ : 0 < σ) (ha : 0 < a) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ closedShapeSkew ∧
      {p ∈ finite ∩ heldSd σ | a ≤ value x p} ⊆ K
```

### `UnivariateML.SG4Chart.heldMean_superlevel`

A nonzero residual to the imposed mean prevents scale escape, including when every observation agrees away from that mean. Proof component for the mean regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L424)

```lean
theorem heldMean_superlevel {n : ℕ} (x : Fin n → ℝ)
    {μ a : ℝ} (hx : ∃ i, x i ≠ μ) (ha : 0 < a) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ closedShapeSkew ∧
      {p ∈ finite ∩ heldMean μ | a ≤ value x p} ⊆ K
```

### `UnivariateML.SG4Chart.continuous_value`

The finite likelihood is continuous even at observation joins. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L464)

```lean
theorem continuous_value {n : ℕ} (x : Fin n → ℝ) : ContinuousOn (value x) finite
```

### `UnivariateML.SG4Chart.uniform_outside_right`

The upper interval endpoint must contain the sample at every positive-likelihood uniform limit. The estimate permits moving skew, including both limiting ends. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L488)

```lean
theorem uniform_outside_right {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S z : ℝ} (hS : 0 < S) (hz : z ∈ Icc (-1 : ℝ) 1)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,0,z)))
    (i : Fin n) (hi : c+S*((1+z)/2) < x i) :
    Tendsto (value x ∘ p) atTop (𝓝 0)
```

### `UnivariateML.SG4Chart.uniform_peak_upper`

At a positive-width uniform limit the peak bounds all paths, including paths with degenerate skew. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L544)

```lean
theorem uniform_peak_upper {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S z : ℝ} (hS : 0 < S)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,0,z))) :
    ∀ A > S⁻¹ ^ n, ∀ᶠ j in atTop, value x (p j) < A
```

### `UnivariateML.SG4Chart.reflect_value`

Reflection switches the half orientations with unchanged likelihood. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L562)

```lean
theorem reflect_value {n : ℕ} (x : Fin n → ℝ) (p : Chart) :
    value (fun i ↦ -x i) (-p.1,p.2.1,p.2.2.1,-p.2.2.2) = value x p
```

### `UnivariateML.SG4Chart.uniform_outside_left`

A positive sample residual beyond the left uniform endpoint forces the likelihood to zero, including at limiting endpoint skews. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L575)

```lean
theorem uniform_outside_left {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S z : ℝ} (hS : 0 < S) (hz : z ∈ Icc (-1 : ℝ) 1)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,0,z)))
    (i : Fin n) (hi : x i < c-S*((1-z)/2)) :
    Tendsto (value x ∘ p) atTop (𝓝 0)
```

### `UnivariateML.SG4Chart.uniform_support`

At a positive uniform limit the entire sample belongs to the limiting interval, also when the join is an endpoint. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L593)

```lean
theorem uniform_support {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S z B : ℝ} (hS : 0 < S) (hz : z ∈ Icc (-1 : ℝ) 1)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,0,z)))
    (hB : 0 < B) (hv : Tendsto (value x ∘ p) atTop (𝓝 B)) :
    ∀ i, x i ∈ Icc (c-S*((1-z)/2)) (c+S*((1+z)/2))
```

### `UnivariateML.SG4Chart.dispersion_zero`

Dispersion at reciprocal shape zero is the same for every skew. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L605)

```lean
theorem dispersion_zero (z : ℝ) : dispersion 0 z = sqrt (1/3)
```

### `UnivariateML.SG4Chart.heldMean_preserved`

A held mean persists under any finite-width chart limit. Proof component for the mean regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L609)

```lean
theorem heldMean_preserved {p : ℕ → Chart} {b : Chart} {μ : ℝ}
    (hp : ∀ j, p j ∈ finite) (hμ : ∀ j, p j ∈ heldMean μ)
    (hb : Tendsto p atTop (𝓝 b)) : b ∈ heldMean μ
```

### `UnivariateML.SG4Chart.heldSd_preserved`

Held sd persists in real-coordinate limits, even at reciprocal shape zero or at degenerate skew. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L625)

```lean
theorem heldSd_preserved {p : ℕ → Chart} {b : Chart} {σ : ℝ}
    (hp : ∀ j, p j ∈ finite) (hσ : ∀ j, p j ∈ heldSd σ)
    (hb : Tendsto p atTop (𝓝 b)) : b ∈ heldSd σ
```

### `UnivariateML.SG4Chart.extreme_pair_bound`

The two extreme losses have a skew-uniform lower bound. The estimate holds even if the join lies outside the sample range. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L641)

```lean
theorem extreme_pair_bound {L H c S t z : ℝ} (hLH : L ≤ H) (hS : 0 < S)
    (ht : t ∈ Ioc (0 : ℝ) 1) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    ((H-L)/S)^(1/t) ≤
      ((1-z)/2)*(ratio L c S z)^(1/t) + ((1+z)/2)*(ratio H c S z)^(1/t)
```

### `UnivariateML.SG4Chart.rightHalf_join_best`

At positive width and finite shape the supported right half has its unique best join at the lowest observation. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L735)

```lean
theorem rightHalf_join_best {n : ℕ} (x : Fin n → ℝ) (i : Fin n) {S t : ℝ}
    (hS : 0 < S) (ht : 0 < t) (hmin : ∀ k, x i ≤ x k) (c : ℝ) :
    rightHalf x c S t ≤ rightHalf x (x i) S t ∧
      (rightHalf x c S t = rightHalf x (x i) S t ↔ c = x i)
```

### `UnivariateML.SG4Chart.leftHalf_join_best`

The left half is optimized at the largest observation. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L762)

```lean
theorem leftHalf_join_best {n : ℕ} (x : Fin n → ℝ) (i : Fin n) {S t : ℝ}
    (hS : 0 < S) (ht : 0 < t) (hmax : ∀ k, x k ≤ x i) (c : ℝ) :
    leftHalf x c S t ≤ leftHalf x (x i) S t ∧
      (leftHalf x c S t = leftHalf x (x i) S t ↔ c = x i)
```

### `UnivariateML.SG4Chart.rightHalf_moving_trace`

If every observation stays on the broad side, moving joins, widths, shapes and skews reach the unpenalized right half likelihood. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L771)

```lean
theorem rightHalf_moving_trace {ι : Type*} {l : Filter ι} {n : ℕ} (x : Fin n → ℝ)
    {c S t : ℝ} {cs s τ z : ι → ℝ} (hS : 0 < S) (ht : 0 < t)
    (hx : ∀ᶠ j in l, ∀ i, cs j ≤ x i) (hx₀ : ∀ i, c ≤ x i) (hc : Tendsto cs l (𝓝 c))
    (hs : Tendsto s l (𝓝 S)) (hτ : Tendsto τ l (𝓝 t)) (hz : Tendsto z l (𝓝 1))
    (hp : ∀ᶠ j in l, (cs j,s j,τ j,z j) ∈ finite) :
    Tendsto (fun j ↦ value x (cs j,s j,τ j,z j)) l (𝓝 (rightHalf x c S t))
```

### `UnivariateML.SG4Chart.rightHalf_trace`

The constant-join specialization permits exact observation ties. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L804)

```lean
theorem rightHalf_trace {ι : Type*} {l : Filter ι} {n : ℕ} (x : Fin n → ℝ)
    {c S t : ℝ} {s τ z : ι → ℝ} (hS : 0 < S) (ht : 0 < t) (hx : ∀ i, c ≤ x i)
    (hs : Tendsto s l (𝓝 S)) (hτ : Tendsto τ l (𝓝 t)) (hz : Tendsto z l (𝓝 1))
    (hp : ∀ᶠ j in l, (c,s j,τ j,z j) ∈ finite) :
    Tendsto (fun j ↦ value x (c,s j,τ j,z j)) l (𝓝 (rightHalf x c S t))
```

### `UnivariateML.SG4Chart.rightHalf_envelope_upper`

All approaches to a finite-shape right half are bounded by its zero-contact envelope, with zero height for impossible support. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L856)

```lean
theorem rightHalf_envelope_upper {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S t : ℝ} (hS : 0 < S) (ht : 0 < t)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,t,1))) :
    ∀ A > rightHalf x c S t, ∀ᶠ j in atTop, value x (p j) < A
```

### `UnivariateML.SG4Chart.leftHalf_envelope_upper`

The reflected zero-contact envelope gives the analogous joint upper bound at the finite-shape left half end. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L877)

```lean
theorem leftHalf_envelope_upper {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S t : ℝ} (hS : 0 < S) (ht : 0 < t)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,t,-1))) :
    ∀ A > leftHalf x c S t, ∀ᶠ j in atTop, value x (p j) < A
```

### `UnivariateML.SG4Chart.leftHalf_trace`

If the sample is on or below the join, the finite-shape left half likelihood is reachable with moving width, shape, and skew. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L892)

```lean
theorem leftHalf_trace {ι : Type*} {l : Filter ι} {n : ℕ} (x : Fin n → ℝ)
    {c S t : ℝ} {s τ z : ι → ℝ} (hS : 0 < S) (ht : 0 < t) (hx : ∀ i, x i ≤ c)
    (hs : Tendsto s l (𝓝 S)) (hτ : Tendsto τ l (𝓝 t)) (hz : Tendsto z l (𝓝 (-1)))
    (hp : ∀ᶠ j in l, (c,s j,τ j,z j) ∈ finite) :
    Tendsto (fun j ↦ value x (c,s j,τ j,z j)) l (𝓝 (leftHalf x c S t))
```

### `UnivariateML.SG4Chart.uniform_strict_trace`

Strict containment at a positive-width uniform point with interior skew gives the uniform height along every convergent feasible path. Proof component for the all free regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L904)

```lean
theorem uniform_strict_trace {ι : Type*} {l : Filter ι} {n : ℕ} (x : Fin n → ℝ)
    {p : ι → Chart} {c S z : ℝ} (hS : 0 < S) (hz : z ∈ Ioo (-1 : ℝ) 1)
    (hp : ∀ᶠ j in l, p j ∈ finite) (hlim : Tendsto p l (𝓝 (c,S,0,z)))
    (hx : ∀ i, x i ∈ Ioo (c-S*((1-z)/2)) (c+S*((1+z)/2))) :
    Tendsto (value x ∘ p) l (𝓝 (S⁻¹ ^ n))
```

### `UnivariateML.SG4Chart.continuous_sdWidth`

The held-sd width is continuous through the shape and skew endpoints. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L943)

```lean
theorem continuous_sdWidth {σ : ℝ} {u : ℝ × ℝ} (ht : 0 ≤ u.1) :
    ContinuousAt (fun q : ℝ × ℝ ↦ sdWidth σ q.1 q.2) u
```

### `UnivariateML.SG4Chart.continuous_centerJoin`

The join preserving both moments is continuous on the closed chart. Proof component for the mean+sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L948)

```lean
theorem continuous_centerJoin {μ σ : ℝ} {u : ℝ × ℝ} (ht : 0 ≤ u.1) :
    ContinuousAt (fun q : ℝ × ℝ ↦ centerJoin μ σ q.1 q.2) u
```

### `UnivariateML.SG4Chart.sdWidth_pos`

The normalized width is positive whenever sd is positive. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L956)

```lean
theorem sdWidth_pos {σ t : ℝ} (hσ : 0 < σ) (ht : 0 ≤ t) (z : ℝ) :
    0 < sdWidth σ t z
```

### `UnivariateML.SG4Chart.sdWidth_zero`

At reciprocal shape zero the width is that of the uniform law with the prescribed standard deviation. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L962)

```lean
theorem sdWidth_zero (σ z : ℝ) : sdWidth σ 0 z = 2*sqrt 3*σ
```

### `UnivariateML.SG4Chart.heldSd_width`

The moment equation uniquely determines the positive width. Proof component for the sd regime. [SG4Chart.lean](../../lean/UnivariateML/Family/SG4Chart.lean#L974)

```lean
theorem heldSd_width {p : Chart} {σ : ℝ} (ht : 0 ≤ p.2.2.1) :
    p ∈ heldSd σ ↔ p.2.1 = sdWidth σ p.2.2.1 p.2.2.2
```

### `UnivariateML.SG4Deformation.initial_witness`

The deformation starts above the unit uniform height, at an interior join with unit shape and symmetric skew. The initial point of the exact six-observation example. [SG4Deformation.lean](../../lean/UnivariateML/Family/SG4Deformation.lean#L58)

```lean
theorem initial_witness :
    (1/2,1/3,1,0) ∈ finite ∧ 1 < value (sample 0) (1/2,1/3,1,0)
```

### `UnivariateML.SG4Deformation.high_shape_excluded`

Shape at least six cannot improve on the range-uniform likelihood anywhere on the open six-observation deformation. The high-shape cutoff along the six-observation example. [SG4Deformation.lean](../../lean/UnivariateML/Family/SG4Deformation.lean#L70)

```lean
theorem high_shape_excluded {a : ℝ} (ha : a ∈ Ico (0 : ℝ) 1) {p : Chart}
    (hp : p ∈ finite) (ht : p.2.2.1 ≤ 1/6) :
    value (sample a) p < 1
```

### `UnivariateML.SG4Deformation.half_power_mean_lower`

The six-observation deformation gives a parameter-uniform lower bound on the power mean used by the right half profile. Proof component for the all free regime. [SG4Deformation.lean](../../lean/UnivariateML/Family/SG4Deformation.lean#L98)

```lean
theorem half_power_mean_lower {a p : ℝ} (ha : a ∈ Icc (0 : ℝ) 1) (hp : 1 ≤ p) :
    (1/6 : ℝ)+(2/3)*(1/2 : ℝ)^p ≤ (∑ i, (sample a i)^p)/6
```

### `UnivariateML.SG4FixedMomentsShape.join_knots_finite`

The feasible join knots form a finite set. A distinct sample level has at most one feasible skew at which it is the join. Finiteness of feasible joins for mean+nu+sd. [SG4FixedMomentsShape.lean](../../lean/UnivariateML/Family/SG4FixedMomentsShape.lean#L96)

```lean
theorem join_knots_finite {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) :
    {z ∈ Ioo (-1 : ℝ) 1 | ∃ i, join μ p σ z = x i}.Finite
```

### `UnivariateML.SG4FixedMomentsShape.maximizing_candidates`

The global finite maximizers are precisely the candidates whose likelihood reaches both half traces and dominates every candidate. Equality with a half trace is allowed. Maximizing-set comparison for mean+nu+sd. [SG4FixedMomentsShape.lean](../../lean/UnivariateML/Family/SG4FixedMomentsShape.lean#L117)

```lean
theorem maximizing_candidates {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) (z : ℝ) :
    let I := Ioo (-1 : ℝ) 1
    let H := height x μ p σ
    let C := candidates x μ p σ
    let R := rightHalfHeight x μ p σ
    let L := rightHalfHeight (fun i ↦ -x i) (-μ) p σ
    (z ∈ I ∧ IsMaxOn H I z) ↔
      z ∈ C ∧ R ≤ H z ∧ L ≤ H z ∧ IsMaxOn H C z
```

### `UnivariateML.SG4FreeWidth.uniform_reaches`

At a supporting uniform point, every limiting skew, including a half corner, reaches the uniform peak by width inflation and a diagonal approach that holds the prescribed mean if present. Proof component for the all free regime. [SG4FreeWidth.lean](../../lean/UnivariateML/Family/SG4FreeWidth.lean#L158)

```lean
theorem uniform_reaches {n : ℕ} (x : Fin n → ℝ) {μ : Option ℝ} {c S z : ℝ}
    (hS : 0 < S) (hz : z ∈ Icc (-1 : ℝ) 1) (hμ : (c,S,0,z) ∈ condition μ)
    (hx : ∀ i, x i ∈ support (c,S,0,z)) :
    SG4Envelope.Reaches (domain μ) (value x) (c,S,0,z) (S⁻¹ ^ n)
```

### `UnivariateML.SG4FreeWidth.positive_face_reaches`

Every positively supported boundary height in the free-width chart is reachable, including the corner where shape and skew reach their ends together. Proof component for the all free regime. [SG4FreeWidth.lean](../../lean/UnivariateML/Family/SG4FreeWidth.lean#L202)

```lean
theorem positive_face_reaches {n : ℕ} (x : Fin n → ℝ) {μ : Option ℝ}
    {b : Chart} (hb : b ∈ limitDomain μ \ domain μ) (hpos : 0 < face x b) :
    SG4Envelope.Reaches (domain μ) (value x) b (face x b)
```

### `UnivariateML.SG4FreeWidth.tied_face_sequences`

Any two boundary points with the same positive height occur as subsequential limits along a single sequence approaching that height. Proof component for the all free regime. [SG4FreeWidth.lean](../../lean/UnivariateML/Family/SG4FreeWidth.lean#L248)

```lean
theorem tied_face_sequences {n : ℕ} (x : Fin n → ℝ) {μ : Option ℝ} {a b : Chart}
    (ha : a ∈ limitDomain μ \ domain μ) (hb : b ∈ limitDomain μ \ domain μ)
    (he : face x a = face x b) (hpos : 0 < face x a) :
    ∃ p : ℕ → Chart, (∀ j, p j ∈ domain μ) ∧
      Tendsto (value x ∘ p) atTop (𝓝 (face x a)) ∧
      Tendsto (fun j : ℕ ↦ p (2*j)) atTop (𝓝 a) ∧
      Tendsto (fun j : ℕ ↦ p (2*j+1)) atTop (𝓝 b)
```

### `UnivariateML.SG4FreeWidth.heldMean_criterion_failure`

With mean held, zero residuals give scale collapse. Otherwise the finite-witness test includes all supported centered uniform and mean-constrained half envelopes, and every maximizing cluster wins. Criterion and failure for mean. [SG4FreeWidth.lean](../../lean/UnivariateML/Family/SG4FreeWidth.lean#L311)

```lean
theorem heldMean_criterion_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    let D := domain (some μ)
    let C := limitDomain (some μ)
    let f := value x
    let F := sSup (SG4Envelope.faceHeights D C (face x))
    ((∀ i, x i = μ) ∧ Tendsto (fun u : ℝ ↦ f (μ,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn f D p) ∨
    ((∃ i, x i ≠ μ) ∧ IsLUB (SG4Envelope.faceHeights D C (face x)) F ∧
      ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) →
        IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
          (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ face x b = F))
```

### `UnivariateML.SG4FreeWidth.allFree_criterion_failure`

On the fitted shape domain constant data collapse. For nonconstant data the uniform and both finite-shape half faces give the exact joint comparison. Every convergent maximizing subsequence at nonattainment lies on an excluded face with the supremal height. General finite-witness comparison for all free. [SG4FreeWidth.lean](../../lean/UnivariateML/Family/SG4FreeWidth.lean#L335)

```lean
theorem allFree_criterion_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let D := domain none
    let C := limitDomain none
    let f := value x
    let F := sSup (SG4Envelope.faceHeights D C (face x))
    (∃ c, (∀ i, x i = c) ∧ Tendsto (fun u : ℝ ↦ f (c,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn f D p) ∨
    ((∃ i j, x i ≠ x j) ∧ IsLUB (SG4Envelope.faceHeights D C (face x)) F ∧
      ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) →
        IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
          (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ face x b = F))
```

### `UnivariateML.SG4FreeWidth.centered_uniform_best`

For a nonzero centered radius, the centered uniform benchmark over all supported widths and skews is attained at width twice that radius. Empty support does not add any positive height. Proof component for the mean regime. [SG4FreeWidth.lean](../../lean/UnivariateML/Family/SG4FreeWidth.lean#L359)

```lean
theorem centered_uniform_best {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) (i : Fin n)
    (hρ : 0 < |x i-μ|) (hx : ∀ j, |x j-μ| ≤ |x i-μ|) :
    let S₀ := 2*|x i-μ|
    IsGreatest
      (face x '' {p ∈ limitDomain (some μ) | p.2.2.1 = 0}) (S₀⁻¹ ^ n)
```

### `UnivariateML.SG4FreeWidth.range_uniform_best`

The best all-free uniform likelihood is the peak at the sample range, counting a sample tied at either extreme as supported. Proof component for the all free regime. [SG4FreeWidth.lean](../../lean/UnivariateML/Family/SG4FreeWidth.lean#L393)

```lean
theorem range_uniform_best {n : ℕ} (x : Fin n → ℝ) (i j : Fin n)
    (hR : x i < x j) (hx : ∀ k, x k ∈ Icc (x i) (x j)) :
    let R := x j-x i
    IsGreatest (face x '' {p ∈ limitDomain none | p.2.2.1 = 0}) (R⁻¹ ^ n)
```

### `UnivariateML.SG4FreeWidth.strict_witness_suffices`

A feasible witness beating the range-uniform value and certified upper bounds for both optimized half profiles forces a finite maximum. Proof component for the all free regime. [SG4FreeWidth.lean](../../lean/UnivariateML/Family/SG4FreeWidth.lean#L420)

```lean
theorem strict_witness_suffices {n : ℕ} (x : Fin n → ℝ) (i j : Fin n)
    (hR : x i < x j) (hx : ∀ k, x k ∈ Icc (x i) (x j))
    {p : Chart} (hp : p ∈ finite) {L R : ℝ}
    (hL : ∀ t ∈ Ioc (0 : ℝ) 1, ∀ S > 0, leftHalf x (x j) S t ≤ L)
    (hR' : ∀ t ∈ Ioc (0 : ℝ) 1, ∀ S > 0, rightHalf x (x i) S t ≤ R)
    (h : max ((x j-x i)⁻¹ ^ n) (max L R) < value x p) :
    ∃ q ∈ finite, IsMaxOn (value x) finite q
```

### `UnivariateML.SG4HeldMoments.right_half_reaches`

With both moments held, every supported right half at finite shape is reachable with zero loss at observation ties. The recovery approaches reciprocal shape from below, including at shape one. Proof component for the mean+sd regime. [SG4HeldMoments.lean](../../lean/UnivariateML/Family/SG4HeldMoments.lean#L114)

```lean
theorem right_half_reaches {n : ℕ} (x : Fin n → ℝ) {μ σ t : ℝ}
    (hσ : 0 < σ) (ht : t ∈ Ioc (0 : ℝ) 1) (hx : ∀ i, centerJoin μ σ t 1 ≤ x i) :
    SG4Envelope.Reaches (domain μ σ) (value x) (atMoments μ σ t 1)
      (rightHalf x (centerJoin μ σ t 1) (sdWidth σ t 1) t)
```

### `UnivariateML.SG4HeldMoments.uniform_reaches`

The centered fixed-width uniform height is reachable at every limiting skew, with a separate log penalty for every contact. Proof component for the mean+sd regime. [SG4HeldMoments.lean](../../lean/UnivariateML/Family/SG4HeldMoments.lean#L374)

```lean
theorem uniform_reaches {n : ℕ} (x : Fin n → ℝ) {μ σ z : ℝ} (hσ : 0 < σ)
    (hz : z ∈ Icc (-1 : ℝ) 1) (hx : ∀ i, |x i-μ| ≤ sqrt 3*σ) :
    SG4Envelope.Reaches (domain μ σ) (value x) (atMoments μ σ 0 z)
      (uniformHeight x μ σ)
```

### `UnivariateML.SG4HeldMoments.uniform_upper`

Joint approach to the centered uniform cannot reduce the penalty for any contact, even at a simultaneous skew endpoint. Proof component for the mean+sd regime. [SG4HeldMoments.lean](../../lean/UnivariateML/Family/SG4HeldMoments.lean#L405)

```lean
theorem uniform_upper {n : ℕ} (x : Fin n → ℝ) {μ σ z : ℝ} (hσ : 0 < σ)
    (hz : z ∈ Icc (-1 : ℝ) 1) {p : ℕ → Chart}
    (hp : ∀ j, p j ∈ domain μ σ) (hl : Tendsto p atTop (𝓝 (atMoments μ σ 0 z))) :
    ∀ A > uniformHeight x μ σ, ∀ᶠ j in atTop, value x (p j) < A
```

### `UnivariateML.SG4HeldMoments.criterion_failure`

With both moments held, attainment is exactly a finite witness reaching the largest of the centered uniform and the two optimized finite-shape half envelopes. On failure the supremum is the face benchmark and every maximizing cluster is a winning boundary point. Criterion and failure for mean+sd. [SG4HeldMoments.lean](../../lean/UnivariateML/Family/SG4HeldMoments.lean#L560)

```lean
theorem criterion_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {μ σ : ℝ} (hσ : 0 < σ) :
    let D := domain μ σ
    let C := limitDomain μ σ
    let f := value x
    let E := face x μ σ
    let F := sSup (SG4Envelope.faceHeights D C E)
    IsLUB (SG4Envelope.faceHeights D C E) F ∧
    ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
    ((¬ ∃ p ∈ D, IsMaxOn f D p) →
      IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
        (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ E b = F)
```

### `UnivariateML.SG4HeldMoments.tied_face_sequences`

Tied positive faces can be approached along the even and odd subsequences of a single fit sequence respecting both moment holds. Proof component for the mean+sd regime. [SG4HeldMoments.lean](../../lean/UnivariateML/Family/SG4HeldMoments.lean#L597)

```lean
theorem tied_face_sequences {n : ℕ} (x : Fin n → ℝ) {μ σ : ℝ} (hσ : 0 < σ) {a b : Chart}
    (ha : a ∈ limitDomain μ σ \ domain μ σ) (hb : b ∈ limitDomain μ σ \ domain μ σ)
    (he : face x μ σ a = face x μ σ b) (hpos : 0 < face x μ σ a) :
    ∃ p : ℕ → Chart, (∀ j, p j ∈ domain μ σ) ∧
      Tendsto (value x ∘ p) atTop (𝓝 (face x μ σ a)) ∧
      Tendsto (fun j : ℕ ↦ p (2*j)) atTop (𝓝 a) ∧
      Tendsto (fun j : ℕ ↦ p (2*j+1)) atTop (𝓝 b)
```

### `UnivariateML.SG4HeldSd.contact_upper`

At exact range contact, a count bounded by both counts divided by their current weights gives a lower bound for the joint contact loss. The bound permits arbitrary movement of both join and skew. Proof component for the sd regime. [SG4HeldSd.lean](../../lean/UnivariateML/Family/SG4HeldSd.lean#L56)

```lean
theorem contact_upper {n : ℕ} (x : Fin n → ℝ) {σ c z κ : ℝ} (hσ : 0 < σ) (hκ : 0 ≤ κ)
    {i j : Fin n} (hspan : x j-x i = 2*sqrt 3*σ) {p : ℕ → Chart}
    (hp : ∀ k, p k ∈ domain σ) (hl : Tendsto p atTop (𝓝 (c,2*sqrt 3*σ,0,z)))
    (hcount : ∀ᶠ k in atTop,
      κ*((1-(p k).2.2.2)/2) ≤ count x (x i) ∧
      κ*((1+(p k).2.2.2)/2) ≤ count x (x j)) :
    ∀ A > (2*sqrt 3*σ)⁻¹ ^ n * exp (-(κ*exp (-eulerMascheroniConstant))),
      ∀ᶠ k in atTop, value x (p k) < A
```

### `UnivariateML.SG4HeldSd.contact_faces_reach`

At exact width contact, each endpoint skew is reachable with the limiting penalty of the broad-side extreme alone. Proof component for the sd regime. [SG4HeldSd.lean](../../lean/UnivariateML/Family/SG4HeldSd.lean#L161)

```lean
theorem contact_faces_reach {n : ℕ} (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ)
    {i j : Fin n} (hspan : x j-x i = 2*sqrt 3*σ) (hx : ∀ l, x l ∈ Icc (x i) (x j)) :
    let S := 2*sqrt 3*σ
    let A := count x (x i)
    let B := count x (x j)
    SG4Envelope.Reaches (domain σ) (value x) (x i,S,0,1)
      (S⁻¹ ^ n * exp (-(B*exp (-eulerMascheroniConstant)))) ∧
    SG4Envelope.Reaches (domain σ) (value x) (x j,S,0,-1)
      (S⁻¹ ^ n * exp (-(A*exp (-eulerMascheroniConstant))))
```

### `UnivariateML.SG4HeldSd.criterion_failure`

At held positive sd, attainment compares the finite witness with the optimized width-uniform height and both shape-dependent half heights. Without attainment, a uniform winner requires exact range contact and the endpoint with the smaller broad-side count. Criterion and failure for sd. [SG4HeldSd.lean](../../lean/UnivariateML/Family/SG4HeldSd.lean#L494)

```lean
theorem criterion_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ) :
    ∃ i j : Fin n, (∀ k, x k ∈ Icc (x i) (x j)) ∧
      let S := 2*sqrt 3*σ
      let a := count x (x i)
      let b := count x (x j)
      let U := uniformHeight S (x j-x i) a b n
      let D := domain σ
      let C := limitDomain σ
      let E := faceBound x U
      let f := value x
      let F := sSup (SG4Envelope.faceHeights D C E)
      IsLUB (SG4Envelope.faceHeights D C E) F ∧
      ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) →
        IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) q, Tendsto p atTop (𝓝 q) →
          (∀ k, p k ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) →
          q ∈ C \ D ∧ E q = F ∧
            ((0 < q.2.2.1 ∧ ((q.2.2.2 = 1 ∧ q.1 = x i) ∨ (q.2.2.2 = -1 ∧ q.1 = x j))) ∨
              (x j-x i = S ∧
                ((q = (x i,S,0,1) ∧ b ≤ a) ∨ (q = (x j,S,0,-1) ∧ a ≤ b)))))
```

### `UnivariateML.SG4HeldSd.constants_no_max`

Constant data at held positive sd have no finite maximizing skew. Keeping shape fixed, a more asymmetric fit at the common join raises the positive peak. Proof component for the sd regime. [SG4HeldSd.lean](../../lean/UnivariateML/Family/SG4HeldSd.lean#L626)

```lean
theorem constants_no_max {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ c : ℝ}
    (hσ : 0 < σ) (hx : ∀ i, x i = c) :
    ¬ ∃ p ∈ domain σ, IsMaxOn (value x) (domain σ) p
```

### `UnivariateML.SG4HeldSd.tied_winning_sequences`

Any two positive tied half or optimal uniform faces at held sd can occur as limits of one sequence at their common height. Proof component for the sd regime. [SG4HeldSd.lean](../../lean/UnivariateML/Family/SG4HeldSd.lean#L672)

```lean
theorem tied_winning_sequences {n : ℕ} (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ)
    {i j : Fin n} (hx : ∀ k, x k ∈ Icc (x i) (x j)) {a b : Chart}
    (ha : a ∈ limitDomain σ \ domain σ) (hb : b ∈ limitDomain σ \ domain σ) :
    let S := 2*sqrt 3*σ
    let A := count x (x i)
    let B := count x (x j)
    let U := uniformHeight S (x j-x i) A B n
    let E := faceBound x U
    let good (q : Chart) := q.2.2.1 ≠ 0 ∨
      (x j-x i = S ∧ ((q = (x i,S,0,1) ∧ B ≤ A) ∨ (q = (x j,S,0,-1) ∧ A ≤ B)))
    good a → good b → E a = E b → 0 < E a →
      ∃ p : ℕ → Chart, (∀ j, p j ∈ domain σ) ∧ Tendsto (value x ∘ p) atTop (𝓝 (E a)) ∧
        Tendsto (fun j : ℕ ↦ p (2*j)) atTop (𝓝 a) ∧
        Tendsto (fun j : ℕ ↦ p (2*j+1)) atTop (𝓝 b)
```

### `UnivariateML.SG4HeldSdSkew.attains_outside`

If two observations are farther apart than the uniform width, a finite fit attains at held positive sd and held interior skew. Proof component for the sd+xi regime. [SG4HeldSdSkew.lean](../../lean/UnivariateML/Family/SG4HeldSdSkew.lean#L104)

```lean
theorem attains_outside {n : ℕ} (x : Fin n → ℝ) {σ z : ℝ} (hσ : 0 < σ)
    (hz : z ∈ Ioo (-1 : ℝ) 1) (i j : Fin n)
    (hspan : 2*sqrt 3*σ < x j-x i) :
    ∃ p ∈ domain σ z, IsMaxOn (value x) (domain σ z) p
```

### `UnivariateML.SG4HeldSdSkew.beats_uniform_inside`

At a strictly supporting uniform interval, the finite peak gain at held sd beats the likelihood of the uniform face. Proof component for the sd+xi regime. [SG4HeldSdSkew.lean](../../lean/UnivariateML/Family/SG4HeldSdSkew.lean#L137)

```lean
theorem beats_uniform_inside {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ z c : ℝ} (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1)
    (hx : ∀ i, x i ∈ Ioo (c-(2*sqrt 3*σ)*((1-z)/2)) (c+(2*sqrt 3*σ)*((1+z)/2))) :
    ∃ p ∈ domain σ z, (2*sqrt 3*σ)⁻¹ ^ n < value x p
```

### `UnivariateML.SG4HeldSdSkew.attains_inside`

Every interior-range sample, including constant samples, attains when sd and skew are held. The hypothesis gives a strictly supporting interval. Proof component for the sd+xi regime. [SG4HeldSdSkew.lean](../../lean/UnivariateML/Family/SG4HeldSdSkew.lean#L224)

```lean
theorem attains_inside {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ z c : ℝ} (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1)
    (hx : ∀ i, x i ∈ Ioo (c-(2*sqrt 3*σ)*((1-z)/2)) (c+(2*sqrt 3*σ)*((1+z)/2))) :
    ∃ p ∈ domain σ z, IsMaxOn (value x) (domain σ z) p
```

### `UnivariateML.SG4HeldSdSkew.count_pos`

A level that occurs in the sample has positive multiplicity. Proof component for the sd+xi regime. [SG4HeldSdSkew.lean](../../lean/UnivariateML/Family/SG4HeldSdSkew.lean#L242)

```lean
theorem count_pos {n : ℕ} (x : Fin n → ℝ) (i : Fin n) : 0 < count x (x i)
```

### `UnivariateML.SG4HeldSdSkew.sum_levels`

Decompose the sample loss by two distinct levels and their complement. Proof component for the sd+xi regime. [SG4HeldSdSkew.lean](../../lean/UnivariateML/Family/SG4HeldSdSkew.lean#L248)

```lean
theorem sum_levels {n : ℕ} (x : Fin n → ℝ) {L H : ℝ} (hh : L ≠ H) (f : ℝ → ℝ) :
    ∑ i, f (x i) = count x L*f L + count x H*f H +
      ∑ i ∈ Finset.univ.filter (fun i ↦ x i ≠ L ∧ x i ≠ H), f (x i)
```

### `UnivariateML.SG4HeldSdSkew.contact_upper`

At exact width contact, the fixed-weight penalty bounds likelihood even when the join drifts. Proof component for the sd+xi regime. [SG4HeldSdSkew.lean](../../lean/UnivariateML/Family/SG4HeldSdSkew.lean#L345)

```lean
theorem contact_upper {n : ℕ} (x : Fin n → ℝ) {σ z : ℝ} (hσ : 0 < σ)
    {i j : Fin n} (hspan : x j-x i = 2*sqrt 3*σ) {s : ℕ → Chart} {c : ℝ}
    (hs : ∀ k, s k ∈ domain σ z) (hlim : Tendsto s atTop (𝓝 (c,2*sqrt 3*σ,0,z))) :
    let w := (1-z)/2
    ∀ U > contactHeight (2*sqrt 3*σ) w (count x (x i)) (count x (x j)) n,
      ∀ᶠ k in atTop, value x (s k) < U
```

### `UnivariateML.SG4HeldSdSkew.contact_reaches`

The optimized exact-width contact likelihood is reachable at the supported interval. Proof component for the sd+xi regime. [SG4HeldSdSkew.lean](../../lean/UnivariateML/Family/SG4HeldSdSkew.lean#L392)

```lean
theorem contact_reaches {n : ℕ} (x : Fin n → ℝ) {σ z : ℝ} (hσ : 0 < σ)
    (hz : z ∈ Ioo (-1 : ℝ) 1) {i j : Fin n}
    (hspan : x j-x i = 2*sqrt 3*σ) (hx : ∀ k, x k ∈ Icc (x i) (x j)) :
    SG4Envelope.Reaches (domain σ z) (value x)
      (x i+(2*sqrt 3*σ)*((1-z)/2),2*sqrt 3*σ,0,z)
      (contactHeight (2*sqrt 3*σ) ((1-z)/2) (count x (x i)) (count x (x j)) n)
```

### `UnivariateML.SG4HeldSdSkew.criterion_failure`

With sd and skew held, all off-contact samples attain. At exact contact a finite witness must reach the count-weighted uniform trace. If none does, the trace is the supremum and every convergent maximizing subsequence ends at the uniform interval on the sample range. Criterion and failure for sd+xi. [SG4HeldSdSkew.lean](../../lean/UnivariateML/Family/SG4HeldSdSkew.lean#L567)

```lean
theorem criterion_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ z : ℝ} (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    ∃ i j : Fin n, (∀ k, x k ∈ Icc (x i) (x j)) ∧
      let R := x j-x i
      let S := 2*sqrt 3*σ
      let w := (1-z)/2
      let F := contactHeight S w (count x (x i)) (count x (x j)) n
      let D := domain σ z
      let f := value x
      ((∃ p ∈ D, IsMaxOn f D p) ↔ R ≠ S ∨ ∃ p ∈ D, F ≤ f p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) → R = S ∧ IsLUB (f '' D) F ∧
        ∀ p : ℕ → Chart, ∀ b, (∀ k, p k ∈ D) → Tendsto p atTop (𝓝 b) →
          Tendsto (f ∘ p) atTop (𝓝 F) → b = (x i+S*w,S,0,z))
```

### `UnivariateML.SG4TwoLevel.shape_profile_convex`

The two-extreme profiled log height is convex in reciprocal shape down to zero. A finite Gamma-product approximation gives the inverse-square sum bound without differentiating an infinite series. Proof component for the all free regime. [SG4TwoLevel.lean](../../lean/UnivariateML/Family/SG4TwoLevel.lean#L115)

```lean
theorem shape_profile_convex (m : ℝ) : ConvexOn ℝ (Icc 0 1) (shapeProfile m)
```

### `UnivariateML.SG4TwoLevel.shape_profile_chord`

Every shape lies below the chord joining the uniform and Laplace values in the two-extreme profile. Proof component for the all free regime. [SG4TwoLevel.lean](../../lean/UnivariateML/Family/SG4TwoLevel.lean#L128)

```lean
theorem shape_profile_chord (m : ℝ) {t : ℝ} (ht : t ∈ Icc 0 1) :
    shapeProfile m t ≤ t*(-1-log m)
```

### `UnivariateML.SG4TwoLevel.finite_strict_bound`

Every finite fit is strictly below the width-profiled bound from the smaller multiplicity at two distinct sample levels. Proof component for the all free regime. [SG4TwoLevel.lean](../../lean/UnivariateML/Family/SG4TwoLevel.lean#L181)

```lean
theorem finite_strict_bound {n : ℕ} (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j)
    {p : Chart} (hp : p ∈ finite) :
    let m := min (count x (x i)) (count x (x j)) / (n : ℝ)
    value x p < profileHeight n (x j-x i) m p.2.2.1
```

### `UnivariateML.SG4TwoLevel.two_level_escape`

For two distinct levels, the supremum is the larger of the uniform and the favored half-Laplace profiles. No finite fit attains it. The mass threshold compares these two heights exactly. Proof component for the all free regime. [SG4TwoLevel.lean](../../lean/UnivariateML/Family/SG4TwoLevel.lean#L298)

```lean
theorem two_level_escape {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) (hx : ∀ k, x k = x i ∨ x k = x j) :
    let R := x j-x i
    let m := min (count x (x i)) (count x (x j))/(n : ℝ)
    let U := profileHeight n R m 0
    let H := profileHeight n R m 1
    IsLUB (value x '' finite) (max U H) ∧
      (∀ p ∈ finite, value x p < max U H) ∧
      (U < H ↔ m < exp (-1)) ∧ (H < U ↔ exp (-1) < m)
```

### `UnivariateML.SG4TwoLevel.two_level_winners`

On the strict side of the two-level mass threshold, every maximizing cluster has the corresponding winning face. Above the threshold it is a uniform on the range. Below it, reciprocal shape is one and the join is the more frequent endpoint. Proof component for the all free regime. [SG4TwoLevel.lean](../../lean/UnivariateML/Family/SG4TwoLevel.lean#L445)

```lean
theorem two_level_winners {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) (hx : ∀ k, x k = x i ∨ x k = x j)
    (p : ℕ → Chart) (b : Chart) (hp : ∀ k, p k ∈ finite)
    (hb : Tendsto p atTop (𝓝 b)) :
    let R := x j-x i
    let a := count x (x i)
    let d := count x (x j)
    let m := min a d/(n : ℝ)
    let F := max (profileHeight n R m 0) (profileHeight n R m 1)
    Tendsto (value x ∘ p) atTop (𝓝 F) →
      ((exp (-1) < m) → b.2.2.1 = 0 ∧ b.2.1 = R ∧
        ∀ k, x k ∈ SG4FreeWidth.support b) ∧
      ((m < exp (-1)) → b.2.2.1 = 1 ∧
        ((b.1 = x i ∧ b.2.2.2 = 1 ∧ d ≤ a) ∨ (b.1 = x j ∧ b.2.2.2 = -1 ∧ a ≤ d)))
```

### `UnivariateML.SG4TwoLevel.allFree_failure`

All-free SGED failure on the fitted shape domain. Constants collapse. Otherwise unattained likelihood is the strongest joint boundary height, and a two-level sample has the exact mass threshold and winning limiting shapes and joins. Failure for all free, including the exact two-level threshold. [SG4TwoLevel.lean](../../lean/UnivariateML/Family/SG4TwoLevel.lean#L623)

```lean
theorem allFree_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let D := SG4FreeWidth.domain none
    let C := SG4FreeWidth.limitDomain none
    let E := SG4FreeWidth.face x
    let F := sSup (SG4Envelope.faceHeights D C E)
    ((∃ c, (∀ i, x i = c) ∧ Tendsto (fun u : ℝ ↦ value x (c,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn (value x) D p) ∨
    ((∃ i j, x i ≠ x j) ∧
      ((¬ ∃ p ∈ D, IsMaxOn (value x) D p) →
        IsLUB (value x '' D) F ∧
          ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
            (∀ j, p j ∈ D) → Tendsto (value x ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ E b = F))) ∧
    ∀ i j : Fin n, x i < x j → (∀ k, x k = x i ∨ x k = x j) →
      let R := x j-x i
      let a := count x (x i)
      let d := count x (x j)
      let m := min a d/(n : ℝ)
      let U := profileHeight n R m 0
      let H := profileHeight n R m 1
      IsLUB (value x '' D) (max U H) ∧ (∀ p ∈ D, value x p < max U H) ∧
        (U < H ↔ m < exp (-1)) ∧ (H < U ↔ exp (-1) < m) ∧
        ∀ (p : ℕ → Chart) b, (∀ k, p k ∈ D) → Tendsto p atTop (𝓝 b) →
          Tendsto (value x ∘ p) atTop (𝓝 (max U H)) →
          ((exp (-1) < m) → b.2.2.1 = 0 ∧ b.2.1 = R ∧
            ∀ k, x k ∈ SG4FreeWidth.support b) ∧
          ((m < exp (-1)) → b.2.2.1 = 1 ∧
            ((b.1 = x i ∧ b.2.2.2 = 1 ∧ d ≤ a) ∨ (b.1 = x j ∧ b.2.2.2 = -1 ∧ a ≤ d)))
```
