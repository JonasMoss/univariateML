# TASK-509 · Skew Student criterion and failure in Lean

The pass checks joined criterion and failure theorems for 12 held masks, covering 24 of the 26 targets. The general all-free envelope and attainment comparison also check. The two all-free atlas targets remain open at their full written scope because they include sample-specific assertions. The map contains 105 public family declarations with empty coverage cells for independent review. [Atlas](../existence-atlas/atlas.csv) · [Lean fragment](../existence-atlas/lean-map.d/lean-sstd3.csv)

**Scope discrepancy in the half-profile wording.** The `nu`, `nu+sd` and `sd` failure rows describe the half profiles at the supporting sample extremes. A strictly supported join further outside the sample can also have positive likelihood. At fixed limiting width and shape, the supporting extreme gives the maximal height. The Lean bounds apply to arbitrary limiting joins and reach that height at the extreme. Unit skew is an interior fraction, so its symmetric Student fit participates in the finite comparison. [Written joint envelope](2026-11-27-sstd-atlas-math-report.md#joint-envelope)

## Target ledger and effort

The two columns record the proof work for each target. The time estimates describe shared work blocks for each pair and overlap where a lemma supports several masks. The mathematical and Lean development took about 80 minutes before integration.

| Held | Criterion | Failure | Shared effort |
|---|---|---|---|
| all free | **Open.** `SS3AllFree.envelope_criterion` checks the unrestricted score comparison. `strict_mass_witness` reduces the sufficient witness test to three supplied upper bounds. The concrete covers and twenty-observation replay remain open. | **Open.** `SS3AllFree.envelope_failure` classifies divergence and the bounded envelope. `two_level_divergence` checks the minority-count threshold. Exact winner classification for the other two-level branches and critical extremes remains open. | About 7 minutes on four-coordinate exhaustion, sharp traces and the two added reductions, plus the shared shape and half bounds. |
| mean | `SS3HeldMean.criterion` compares a finite shape, width and skew score zero against the held-mean envelope. | `SS3HeldMean.failure` with all four face types. The half paths vary width to keep the join fixed, including at shape two, at the Gaussian end and at tied contacts. | About 7 minutes. |
| mean+nu | `SS3HeldMeanShape.criterion` uses compact joint width and skew superlevels. | `SS3HeldMeanShape.failure` proves sharp collapse at the held mean and both compatible half profiles. The critical remnant includes disappearing-side weights and the broad-side tie factor. | About 5 minutes plus the shared product factorization. |
| mean+nu+sd | `SS3HeldMomentsShape.criterion` applies the closed-interval comparison to the free skew score. | `SS3HeldMomentsShape.failure` proves a compact positive width range and both exact half traces, including a forced penalty for each contact. | About 6 minutes. |
| mean+sd | `SS3HeldMoments.criterion` compares a shape and skew score zero to the normal, constrained half and lower-shape heights. | `SS3HeldMoments.failure` proves exact exhaustion. The finite half join moves outward with shape. At a normal contact the join comparison controls the penalty uniformly in the two approaching coordinates. | About 12 minutes, mostly on moment-ratio monotonicity, contact transfer and the paired upper and reachability arguments. |
| mean+sd+xi | `SS3HeldMomentsSkew.criterion` compares the scalar shape score against its two traces. | `SS3HeldMomentsSkew.failure` classifies the matched normal endpoint and the three lower-shape multiplicity branches. | About 7 minutes including shared shape endpoint lemmas. |
| mean+xi | `SS3HeldMeanSkew.criterion` uses joint shape and width exhaustion. | `SS3HeldMeanSkew.failure` retains the moving join at each positive-width shape face and the corrected collapse height at the held mean. | About 4 minutes after the held-skew chart and collapse power proofs. |
| nu | `SS3HeldShape.criterion` compares the joint finite score against both half profiles and the critical atom heights. | `SS3HeldShape.failure` treats arbitrary moving joins and skews at collapse. `critical_extreme` specializes to the unattained supremum at a critical supporting extreme. | About 5 minutes plus the shared fixed-shape bounds. |
| nu+sd | `SS3HeldShapeSd.criterion` uses compact join and skew superlevels above the two half heights. | `SS3HeldShapeSd.failure` proves full height at the sample extremes, zero on remote-join paths and a compact positive width range. | About 7 minutes including the fixed-shape half bound. |
| nu+xi | `SS3HeldShapeSkew.criterion` compares the location and inverse-width score with every critical atom height. | `SS3HeldShapeSkew.failure` proves the exact divergence test, vanishing positive-exponent collapses and sharp critical heights under moving joins. | About 5 minutes. |
| sd | `SS3HeldSd.criterion` compacts join, shape and skew through the held variance equation. | `SS3HeldSd.failure` compares the normal and supported half profiles, including their normal corners, and the sharp lower-shape collapse at an atom. | About 7 minutes plus the moving-shape half lemmas. |
| sd+xi | `SS3HeldSdSkew.criterion` compacts the free join and shape. | `SS3HeldSdSkew.failure` proves the matched normal and sharp lower-shape collapse profiles and excludes remote joins uniformly in shape. | About 5 minutes after the shared endpoint bounds. |
| xi | `SS3HeldSkew.criterion` compares the joint score against the held-skew normal, shape-two and atom heights. | `SS3HeldSkew.failure` classifies divergence and bounded nonattainment. Its exhaustion includes the shrinking-width Gaussian corner. | About 6 minutes including the free-width floor-rate argument. |

The ledger follows the complete `criterion_claim` and `failure_claim` fields in the saved atlas and their corresponding written proofs. The stationary candidate comparison concerns attainment and failure. The related stationary-component and uniqueness questions have their own atlas rows. [Written regimes](2026-11-27-sstd-atlas-math-report.md#regimes) · [Earlier Lean pass](2026-11-27-lean-twopiece2-report.md) · [Coverage review 6a](2026-11-27-atlas-coverage6a-report.md) · [Coverage review 6b](2026-11-27-atlas-coverage6b-report.md)

## Envelope and coordinate details

- The finite chart uses left-width fraction `w = 1/(1+xi²)`, shape `q > 2`, and either ordinary total width or inverse denominator width. The appropriate moment equations eliminate held coordinates. Some statements take the derivative of the product and others of its log. Their finite score zeros agree by positivity. The Lean scores are in these charts.
- `SS3Collapse.factorization` extracts the full atom exponent from the product. Off-atom factors keep their side fractions, including a zero limiting fraction. The exact join realizes the free-mean critical height. With a held mean the tied residual uses the broad side. Held standard deviation forces inverse denominator width to grow at the square-root rate as shape approaches two. The shape gap times log inverse width tends to zero.
- A finite witness may tie every face. If a higher finite point exists, its superlevel lies above the admitted heights and is compact. The scalar two-sided comparison uses `Generic.Compactification`. The joint proofs use the sequential compact-superlevel and strict-loss results in `Generic.SS3Sequence`. A pointwise comparison with every reachable face height is used where the theorem does not explicitly write their supremum.
- With both moments held and shape free, the checked proof uses monotonicity of the squared half mean divided by variance. The public Student normalizer derivative bound gives a positive derivative for the log ratio. At finite shape one can first move to a strictly supported half join, then let skew reach the endpoint. At the normal corner, the finite-shape join is at least the matching normal join in the right collar. This yields the joint upper penalty. Taking the normal trace at interior skew and then its half trace proves the opposite height inequality. The proof uses these iterated bounds in place of an explicit differentiable contact path and does not require a first-order expansion in inverse shape.
- Derivatives across tied joins use a squared positive-part calculation. All counts in the product and limits are actual finite-set counts. Constant samples, absent held means, ties and zero off-atom counts are covered by the same case splits.

## Open all-free assertions

### Criterion

The strict-mass witness theorem is checked given the normal, shape-two and half upper bounds. The missing Lean work is to justify the join-cell normal upper bounds, the dual entropy bounds on the shape-two cells, and the profiled half-shape bounds including the unbounded terminal shape interval. The stated 20-point normalized sample then needs exact comparisons with the candidate at shape `41/20`, join `77/200`, and the two specified rational widths, as well as the comparison for the pilot stencil. The written proof uses a numerical replay of those covers. The Lean proof stops at the reduction to the inequalities that the replay must establish. [Written all-free criterion and exact sample](2026-11-27-checkable-math-report.md#sstd-held-all-free)

### Failure

The general escape exhaustion includes both half corners and the sharp critical atom height. The minority-count divergence inequality is checked for support of size at most two, including a zero count. The remaining two-level proof needs strict finite likelihood domination by the oriented half profile, the critical-collapse decision at a minority count of exactly one third, and the comparison between the optimized normal and shape-two half heights above one third, preserving equal winners. The written multilevel critical-extreme argument also needs the common triple regrouping and the uniform strict finite comparison for those triples. The fixed-shape critical-extreme result applies at a different multiplicity threshold once shape exceeds two, so it does not supply this comparison in the all-free chart. [Written all-free failure branches](2026-11-27-checkable-math-report.md#sstd-held-all-free)

## Verification

- Standalone checks used `lake env lean` on the new modules during development.
- The workstation ran the final integrated `lake build` through the one-slot launcher with `LEAN_NUM_THREADS=1`. It exited zero with **8,708 jobs**. All 22 new modules were imported for that run. The output includes linter warnings.
- The temporary imports were removed after the build. `git diff --exit-code -- dev/lean/UnivariateML.lean` exited zero.
- `python3 dev/tools/existence_atlas.py --check` exited zero on the workstation. Every coverage cell in the new fragment is blank.

The appendix copies the declarations in their file namespaces. Names such as `domain` and `objective` refer to the definitions in each linked module. The family declarations use the file-local sample index `n`.

## Family declarations

### SS3AllFree

`UnivariateML.SS3AllFree.exhausts`

Held mask `all free`, criterion and failure. The four-coordinate compactification exhausts the unrestricted sampled likelihood when all floor exponents are nonnegative. [Lean declaration](../../lean/UnivariateML/Family/SS3AllFree.lean#L119)

```lean
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) (he : ∀ y, 0 ≤ TDist.exponent x y 2) :
    SS3Sequence.Exhausts domain (objective x) (boundaryValue x hn)
```

`UnivariateML.SS3AllFree.envelope_failure`

Held mask `all free`, failure. The unrestricted envelope classifies unboundedness and bounded nonattainment at the four named kinds of exclusion. [Lean declaration](../../lean/UnivariateML/Family/SS3AllFree.lean#L327)

```lean
theorem envelope_failure (x : Fin n → ℝ) (hn : 0 < n) :
    let D := domain
    let f := objective x
    let F := {B | boundaryValue x hn B}
    ((¬ BddAbove (f '' D)) ↔ ∃ y, TDist.exponent x y 2 < 0) ∧
    ((∀ y, 0 ≤ TDist.exponent x y 2) →
      IsLUB F (sSup F) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) ↔ IsLUB (f '' D) (sSup F) ∧ ∀ p ∈ D, f p < sSup F))
```

`UnivariateML.SS3AllFree.envelope_criterion`

Held mask `all free`, criterion. The bounded unrestricted envelope admits a fit exactly when a finite score zero matches or beats every excluded height. [Lean declaration](../../lean/UnivariateML/Family/SS3AllFree.lean#L349)

```lean
theorem envelope_criterion (x : Fin n → ℝ) (hn : 0 < n) :
    (∃ p ∈ domain, IsMaxOn (objective x) domain p) ↔
      BddAbove (objective x '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x) p = 0 ∧ ∀ B, boundaryValue x hn B → B ≤ objective x p
```

`UnivariateML.SS3AllFree.strict_mass_witness`

Held mask `all free`, criterion. Under strict subcritical mass, a finite witness above supplied bounds for the normal, shape-two and both half profiles proves attainment. Establishing those bounds for a particular sample is a separate mathematical obligation. [Lean declaration](../../lean/UnivariateML/Family/SS3AllFree.lean#L370)

```lean
theorem strict_mass_witness (x : Fin n → ℝ) (hn : 0 < n)
    (he : ∀ y, 0 < TDist.exponent x y 2) {p : ℝ × ℝ × ℝ × ℝ} (hp : p ∈ domain)
    {N D H : ℝ} (hw : max N (max D H) < objective x p)
    (hN : ∀ c s w, 0 < s → w ∈ Ioo 0 1 → normalValue x w c (1/s) ≤ N)
    (hD : ∀ c s w, 0 < s → w ∈ Ioo 0 1 → objective x (c,s,2,w) ≤ D)
    (hH : ∀ s > 0, ∀ b : Option ℝ, (∀ q, b = some q → 2 ≤ q) → ∀ left,
      halfHeight x hn s b left ≤ H) :
    ∃ z ∈ domain, IsMaxOn (objective x) domain z
```

`UnivariateML.SS3AllFree.two_level_divergence`

Held mask `all free`, failure. On support of size at most two, divergence occurs exactly when the smaller of the two level counts is below one third of the sample. A zero count covers the constant-sample branch. [Lean declaration](../../lean/UnivariateML/Family/SS3AllFree.lean#L390)

```lean
theorem two_level_divergence (x : Fin n → ℝ) (hn : 0 < n) {a b : ℝ} (hab : a ≠ b)
    (hs : ∀ i, x i = a ∨ x i = b) :
    (¬ BddAbove (objective x '' domain)) ↔
      3 * min (TDist.multiplicity x a) (TDist.multiplicity x b) < n
```

### SS3Collapse

`UnivariateML.SS3Collapse.factorization`

Held mask `all free`, criterion and failure. Exact joint product factorization about any possible concentration point, including all ties and zero left or right counts. The shape can vary, since the identity is pointwise in all parameters. [Lean declaration](../../lean/UnivariateML/Family/SS3Collapse.lean#L70)

```lean
theorem factorization (x : Fin n → ℝ) (y q w c u : ℝ)
    (hu : 0 < u) (hw : w ∈ Ioo (0 : ℝ) 1) :
    value x q w (c,u) = exp (-TDist.exponent x y q * log u) * remnant x y q w c u
```

`UnivariateML.SS3Collapse.tailFactor_limit`

Held mask `all free`, criterion and failure. Off the concentration point the normalized tail factors converge jointly, including when the limiting observation-side fraction vanishes. [Lean declaration](../../lean/UnivariateML/Family/SS3Collapse.lean#L99)

```lean
theorem tailFactor_limit {ι : Type*} {l : Filter ι} {r u w q : ι → ℝ} {d a b : ℝ}
    (hd : d ≠ 0) (hb : -1 < b) (hr : Tendsto r l (𝓝 d)) (hu : Tendsto u l atTop)
    (hw : Tendsto w l (𝓝 a)) (hq : Tendsto q l (𝓝 b)) :
    Tendsto (fun t ↦ tailFactor (r t) (u t) (w t) (q t)) l
      (𝓝 ((side a d ^ 2 / d^2)^((b+1)/2)))
```

`UnivariateML.SS3Collapse.halfMoment_continuousAt`

Held mask `all free`, criterion and failure. The denominator-width half mean is continuous at every shape above one. [Lean declaration](../../lean/UnivariateML/Family/SS3Collapse.lean#L175)

```lean
theorem halfMoment_continuousAt {q : ℝ} (hq : 1 < q) : ContinuousAt halfMoment q
```

`UnivariateML.SS3Collapse.heldMean_remnant_limit_moving`

Held mask `mean`, criterion and failure. The normalized held-mean product has a joint finite limit at every limiting skew and finite shape above one, including the shape-two endpoint. The tied factor uses the broad side. [Lean declaration](../../lean/UnivariateML/Family/SS3Collapse.lean#L190)

```lean
theorem heldMean_remnant_limit_moving {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {b a : ℝ} (hb : 1 < b) {u w q : ι → ℝ} (hu : Tendsto u l atTop)
    (hw : Tendsto w l (𝓝 a)) (hq : Tendsto q l (𝓝 b)) :
    Tendsto (fun t ↦ remnant x μ (q t) (w t) (heldMeanJoin μ (q t) (u t) (w t)) (u t)) l
      (𝓝 (heldMeanHeight x μ b a))
```

`UnivariateML.SS3Collapse.heldMean_remnant_limit`

Held mask `mean+nu`, criterion and failure. The fixed-shape specialization retains all limiting skew values. [Lean declaration](../../lean/UnivariateML/Family/SS3Collapse.lean#L230)

```lean
theorem heldMean_remnant_limit {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {q a : ℝ} (hq : 2 < q) {u w : ι → ℝ} (hu : Tendsto u l atTop)
    (hw : Tendsto w l (𝓝 a)) :
    Tendsto (fun t ↦ remnant x μ q (w t) (heldMeanJoin μ q (u t) (w t)) (u t)) l
      (𝓝 (heldMeanHeight x μ q a))
```

`UnivariateML.SS3Collapse.freeMean_remnant_upper`

Held mask `all free`, criterion and failure. Dropping the tied penalties gives the sharp normalized upper envelope for a free join. The majorant converges at every finite limiting shape, including shape two and all skew endpoints, and equality holds on the exact-join path. [Lean declaration](../../lean/UnivariateML/Family/SS3Collapse.lean#L248)

```lean
theorem freeMean_remnant_upper {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (y : ℝ)
    {c u w q : ι → ℝ} {a b : ℝ} (hb : 0 < b)
    (hc : Tendsto c l (𝓝 y)) (hu : Tendsto u l atTop) (hw : Tendsto w l (𝓝 a))
    (hq : Tendsto q l (𝓝 b)) :
    ∃ g : ι → ℝ, Tendsto g l (𝓝 (freeMeanHeight x y b a)) ∧
      ∀ᶠ t in l, remnant x y (q t) (w t) (c t) (u t) ≤ g t ∧
        (c t = y → remnant x y (q t) (w t) (c t) (u t) = g t)
```

### SS3FreeWidthCollapse

`UnivariateML.SS3FreeWidthCollapse.freeMean_collapse`

Held mask `all free`, criterion and failure. With join free, finite limiting shape and a shrinking width give zero at positive exponent. At the critical shape-two atom the sharp upper bound is attained along an exact join and a shape gap whose product with log inverse width tends to zero. [Lean declaration](../../lean/UnivariateML/Family/SS3FreeWidthCollapse.lean#L70)

```lean
theorem freeMean_collapse {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (y : ℝ)
    {q c u w : ι → ℝ} {b a : ℝ} (hb : 2 ≤ b)
    (hq : Tendsto q l (𝓝 b)) (hc : Tendsto c l (𝓝 y))
    (hu : Tendsto u l atTop) (hw : Tendsto w l (𝓝 a))
    (hq' : ∀ᶠ t in l, 2 < q t) (hw' : ∀ᶠ t in l, w t ∈ Ioo 0 1) :
    (0 < TDist.exponent x y b → Tendsto (fun t ↦ value x (q t) (w t) (c t,u t)) l (𝓝 0)) ∧
    (b = 2 → TDist.exponent x y 2 = 0 →
      (∀ B > freeMeanHeight x y 2 a, ∀ᶠ t in l, value x (q t) (w t) (c t,u t) < B) ∧
      (Tendsto (fun t ↦ (q t-2)*log (u t)) l (𝓝 0) →
        Tendsto (fun t ↦ value x (q t) (w t) (y,u t)) l (𝓝 (freeMeanHeight x y 2 a))))
```

`UnivariateML.SS3FreeWidthCollapse.heldMean_collapse`

Held mask `mean`, criterion and failure. With mean held, every finite-shape collapse follows the same exponent, with the full moving-join tie factor at the critical floor. [Lean declaration](../../lean/UnivariateML/Family/SS3FreeWidthCollapse.lean#L111)

```lean
theorem heldMean_collapse {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {q u w : ι → ℝ} {b a : ℝ} (hb : 2 ≤ b)
    (hq : Tendsto q l (𝓝 b)) (hu : Tendsto u l atTop) (hw : Tendsto w l (𝓝 a))
    (hq' : ∀ᶠ t in l, 2 < q t) (hw' : ∀ᶠ t in l, w t ∈ Ioo 0 1) :
    let f (t : ι) := value x (q t) (w t) (heldMeanJoin μ (q t) (u t) (w t),u t)
    (0 < TDist.exponent x μ b → Tendsto f l (𝓝 0)) ∧
    (b = 2 → TDist.exponent x μ 2 = 0 →
      (∀ B > heldMeanHeight x μ 2 a, ∀ᶠ t in l, f t < B) ∧
      (Tendsto (fun t ↦ (q t-2)*log (u t)) l (𝓝 0) →
        Tendsto f l (𝓝 (heldMeanHeight x μ 2 a))))
```

`UnivariateML.SS3FreeWidthCollapse.exponent_pos_above`

Held mask `all free`, criterion and failure. Once the shape-two exponent is nonnegative, it is strictly positive at every larger shape for a nonempty sample. [Lean declaration](../../lean/UnivariateML/Family/SS3FreeWidthCollapse.lean#L152)

```lean
theorem exponent_pos_above (x : Fin n → ℝ) (hn : 0 < n) (y : ℝ) {b : ℝ} (hb : 2 < b)
    (he : 0 ≤ TDist.exponent x y 2) : 0 < TDist.exponent x y b
```

`UnivariateML.SS3FreeWidthCollapse.critical_shape_path`

Held mask `all free`, criterion and failure. The path `q=2+1/u` approaches the floor while removing the extra shape-rate penalty from the critical collapse height. [Lean declaration](../../lean/UnivariateML/Family/SS3FreeWidthCollapse.lean#L170)

```lean
theorem critical_shape_path :
    Tendsto (fun u : ℝ ↦ 2+1/u) atTop (𝓝[>] 2) ∧
      Tendsto (fun u : ℝ ↦ (2+1/u-2)*log u) atTop (𝓝 0)
```

### SS3HeldMean

`UnivariateML.SS3HeldMean.half_envelope`

Held mask `mean`, criterion and failure. At any finite positive width, the held-mean half profile has full contact height for finite shape, at shape two, and at the normal end. Adjusting width keeps all tied contacts on the broad side. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMean.lean#L71)

```lean
theorem half_envelope {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {s q w : ι → ℝ} {a : ℝ} {b : Option ℝ} (ha : 0 < a)
    (hs : Tendsto s l (𝓝 a)) (hq : ∀ᶠ t in l, 2 < q t) (hb : shapeLimit q l b)
    (left : Bool) (hw : Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0))) :
    (∀ B > halfFace x μ a b left, ∀ᶠ t in l, objective x μ (s t,q t,w t) < B) ∧
    ∃ S : ι → ℝ, Tendsto S l (𝓝 a) ∧
      Tendsto (fun t ↦ objective x μ (S t,q t,w t)) l (𝓝 (halfFace x μ a b left))
```

`UnivariateML.SS3HeldMean.exhausts`

Held mask `mean`, criterion and failure. Every feasible sequence has an interior convergent subsequence or a subsequence bounded by one of the admitted boundary heights. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMean.lean#L256)

```lean
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ) (he : 0 ≤ TDist.exponent x μ 2) :
    SS3Sequence.Exhausts domain (objective x μ) (boundaryValue x μ)
```

`UnivariateML.SS3HeldMean.failure`

Held mask `mean`, failure. At held mean, the normal and shape-two profiles, the two full-contact half profiles, and point collapse exhaust the envelope. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMean.lean#L456)

```lean
theorem failure (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ) :
    let D := domain
    let f := objective x μ
    let F := {B | boundaryValue x μ B}
    ((¬ BddAbove (f '' D)) ↔ TDist.exponent x μ 2 < 0) ∧
    ((0 ≤ TDist.exponent x μ 2) →
      IsLUB F (sSup F) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) ↔ IsLUB (f '' D) (sSup F) ∧ ∀ p ∈ D, f p < sSup F))
```

`UnivariateML.SS3HeldMean.criterion`

Held mask `mean`, criterion. A finite held-mean score zero reaching the entire bounded envelope is equivalent to attainment, including exact face ties. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMean.lean#L477)

```lean
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ) :
    (∃ p ∈ domain, IsMaxOn (objective x μ) domain p) ↔
      BddAbove (objective x μ '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x μ) p = 0 ∧ ∀ B, boundaryValue x μ B → B ≤ objective x μ p
```

### SS3HeldMeanShape

`UnivariateML.SS3HeldMeanShape.half_envelope`

Held mask `mean+nu`, criterion and failure. A finite-width held-mean half face has the full supported height. Changing the inverse width proportionally to the skew displacement keeps the join fixed, including at any number of contacts. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMeanShape.lean#L48)

```lean
theorem half_envelope (x : Fin n → ℝ) (μ q s : ℝ) (hq : 2 < q) (hs : 0 < s) (left : Bool) :
    (∀ {ι : Type} {l : Filter ι} {u w : ι → ℝ}, Tendsto u l (𝓝 s) →
      Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0)) →
      ∀ B > halfProfile x μ q s left, ∀ᶠ t in l, objective x μ q (u t,w t) < B) ∧
    ∃ u w : ℝ → ℝ, (∀ᶠ t in 𝓝[Ioo (0 : ℝ) (1/4)] 0, (u t,w t) ∈ domain) ∧
      Tendsto (fun t ↦ objective x μ q (u t,w t)) (𝓝[Ioo (0 : ℝ) (1/4)] 0)
        (𝓝 (halfProfile x μ q s left))
```

`UnivariateML.SS3HeldMeanShape.collapse_cases`

Held mask `mean+nu`, criterion and failure. Joint collapse at held mean and shape has the signed exponent and the exact critical product, even when the skew moves to a half endpoint. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMeanShape.lean#L122)

```lean
theorem collapse_cases (x : Fin n → ℝ) (μ q : ℝ) (hq : 2 < q) :
    let E := TDist.exponent x μ q
    (E < 0 → Tendsto (fun u ↦ objective x μ q (u,1/2)) atTop atTop) ∧
    ∀ {ι : Type} {l : Filter ι} {u w : ι → ℝ} {a : ℝ},
      Tendsto u l atTop → (∀ᶠ t in l, w t ∈ Ioo 0 1) → Tendsto w l (𝓝 a) →
      (0 < E → Tendsto (fun t ↦ objective x μ q (u t,w t)) l (𝓝 0)) ∧
      (E = 0 → Tendsto (fun t ↦ objective x μ q (u t,w t)) l (𝓝 (heldMeanHeight x μ q a)))
```

`UnivariateML.SS3HeldMeanShape.subseq_or_boundary`

Held mask `mean+nu`, criterion and failure. The joint width and skew subsequence decomposition exposes all admitted held-mean boundary heights. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMeanShape.lean#L233)

```lean
theorem subseq_or_boundary (x : Fin n → ℝ) (μ q : ℝ) (hq : 2 < q) (hn : 0 < n)
    (he : 0 ≤ TDist.exponent x μ q) {p : ℕ → ℝ × ℝ} (hp : ∀ j, p j ∈ domain) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ z ∈ domain, Tendsto (p ∘ φ) atTop (𝓝 z)) ∨
        ∃ B, boundaryValue x μ q B ∧
          ∀ A > B, ∀ᶠ j in atTop, objective x μ q (p (φ j)) < A)
```

`UnivariateML.SS3HeldMeanShape.superlevel_compact`

Held mask `mean+nu`, criterion and failure. Superlevels strictly above every admitted held-mean boundary height are compact. Both width and skew may move along the sequence. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMeanShape.lean#L293)

```lean
theorem superlevel_compact (x : Fin n → ℝ) (μ q : ℝ) (hq : 2 < q) (hn : 0 < n) {M : ℝ}
    (he : 0 ≤ TDist.exponent x μ q) (hM : ∀ B, boundaryValue x μ q B → B < M) :
    IsCompact {p ∈ domain | M ≤ objective x μ q p}
```

`UnivariateML.SS3HeldMeanShape.failure`

Held mask `mean+nu`, failure. Under held mean and shape the only potentially positive excluded profiles are the two full-contact halves and collapse at the held mean. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMeanShape.lean#L306)

```lean
theorem failure (x : Fin n → ℝ) (μ q : ℝ) (hq : 2 < q) (hn : 0 < n) :
    ((¬ BddAbove (objective x μ q '' domain)) ↔ TDist.exponent x μ q < 0) ∧
    (∀ {ι : Type} {l : Filter ι} {u w : ι → ℝ},
      (∀ᶠ t in l, (u t,w t) ∈ domain) → Tendsto u l (𝓝 0) →
        Tendsto (fun t ↦ objective x μ q (u t,w t)) l (𝓝 0)) ∧
    (∀ {ι : Type} {l : Filter ι} {u w : ι → ℝ} {s : ℝ} (left : Bool), 0 < s →
      Tendsto u l (𝓝 s) → Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0)) →
        ∀ B > halfProfile x μ q s left, ∀ᶠ t in l, objective x μ q (u t,w t) < B) ∧
    (∀ B, boundaryValue x μ q B → ∀ M, (∀ p ∈ domain, objective x μ q p ≤ M) → B ≤ M) ∧
    (∀ {ι : Type} {l : Filter ι} {u w : ι → ℝ} {a : ℝ},
      Tendsto u l atTop → (∀ᶠ t in l, w t ∈ Ioo 0 1) → Tendsto w l (𝓝 a) →
      (0 < TDist.exponent x μ q → Tendsto (fun t ↦ objective x μ q (u t,w t)) l (𝓝 0)) ∧
      (TDist.exponent x μ q = 0 →
        Tendsto (fun t ↦ objective x μ q (u t,w t)) l (𝓝 (heldMeanHeight x μ q a))))
```

`UnivariateML.SS3HeldMeanShape.criterion`

Held mask `mean+nu`, criterion. A finite score zero tying or exceeding all the held-mean half and collapse heights characterizes attainment. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMeanShape.lean#L349)

```lean
theorem criterion (x : Fin n → ℝ) (μ q : ℝ) (hq : 2 < q) (hn : 0 < n) :
    (∃ p ∈ domain, IsMaxOn (objective x μ q) domain p) ↔
      BddAbove (objective x μ q '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x μ q) p = 0 ∧
        ∀ B, boundaryValue x μ q B → B ≤ objective x μ q p
```

### SS3HeldMeanSkew

`UnivariateML.SS3HeldMeanSkew.positive_faces`

Held mask `mean+xi`, criterion and failure. With mean and skew fixed, the positive-width endpoints retain the moving join dictated by the held mean. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMeanSkew.lean#L100)

```lean
theorem positive_faces {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {w a : ℝ} (hw : w ∈ Ioo 0 1) (ha : 0 < a) {s q : ι → ℝ} (hs : Tendsto s l (𝓝 a)) :
    (Tendsto q l (𝓝 2) → Tendsto (fun t ↦ objective x μ w (s t,q t)) l
      (𝓝 (objective x μ w (a,2)))) ∧
    (Tendsto q l atTop → Tendsto (fun t ↦ objective x μ w (s t,q t)) l
      (𝓝 (normalValue x w (μ-normalHalfMoment*(1-2*w)*a) (1/a))))
```

`UnivariateML.SS3HeldMeanSkew.exhausts`

Held mask `mean+xi`, criterion and failure. Every feasible sequence has an interior convergent subsequence or a subsequence bounded by one of the admitted boundary heights. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMeanSkew.lean#L153)

```lean
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ) {w : ℝ}
    (hw : w ∈ Ioo 0 1) (he : 0 ≤ TDist.exponent x μ 2) :
    SS3Sequence.Exhausts domain (objective x μ w) (boundaryValue x μ w)
```

`UnivariateML.SS3HeldMeanSkew.failure`

Held mask `mean+xi`, failure. With mean and skew held, the divergence test uses only the held mean. The bounded failure alternatives are the matched normal and shape-two profiles and sharp collapse at that mean. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMeanSkew.lean#L253)

```lean
theorem failure (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ) {w : ℝ} (hw : w ∈ Ioo 0 1) :
    let D := domain
    let f := objective x μ w
    let F := {B | boundaryValue x μ w B}
    ((¬ BddAbove (f '' D)) ↔ TDist.exponent x μ 2 < 0) ∧
    ((0 ≤ TDist.exponent x μ 2) →
      IsLUB F (sSup F) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) ↔ IsLUB (f '' D) (sSup F) ∧ ∀ p ∈ D, f p < sSup F))
```

`UnivariateML.SS3HeldMeanSkew.criterion`

Held mask `mean+xi`, criterion. Joint shape and width attain a maximum exactly when the envelope is bounded and a finite score zero reaches every admitted face. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMeanSkew.lean#L274)

```lean
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ) {w : ℝ} (hw : w ∈ Ioo 0 1) :
    (∃ p ∈ domain, IsMaxOn (objective x μ w) domain p) ↔
      BddAbove (objective x μ w '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x μ w) p = 0 ∧ ∀ B, boundaryValue x μ w B → B ≤ objective x μ w p
```

### SS3HeldMoments

`UnivariateML.SS3HeldMoments.momentRatio_strictMono`

Held mask `mean+sd`, criterion and failure. The ratio of squared half mean to variance is strictly increasing in shape. The public Student normalizer score bound gives strictness without differentiating the skewed likelihood. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMoments.lean#L88)

```lean
theorem momentRatio_strictMono : StrictMonoOn momentRatio (Ioi 2)
```

`UnivariateML.SS3HeldMoments.momentRatio_lt_normal`

Held mask `mean+sd`, criterion and failure. At every finite shape the moment ratio is strictly below its normal limit. The inequality is uniform in the skew fraction. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMoments.lean#L111)

```lean
theorem momentRatio_lt_normal {q : ℝ} (hq : 2 < q) : momentRatio q < normalHalfMoment^2
```

`UnivariateML.SS3HeldMoments.right_join_ge_normal`

Held mask `mean+sd`, criterion and failure. In the right-half collar the finite-shape join is at least the normal join at the same skew. This gives the lower comparison needed to bound the thin-side contact ratio at the normal corner. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMoments.lean#L147)

```lean
theorem right_join_ge_normal (μ : ℝ) {q σ w : ℝ} (hq : 2 < q) (hσ : 0 < σ)
    (hw : w ∈ Icc (0 : ℝ) (1/2)) :
    μ-normalHalfMoment*(1-2*w)/normalInverseWidth σ w ≤ SS3HeldMomentsShape.join μ q σ w
```

`UnivariateML.SS3HeldMoments.right_half_join_strictAnti`

Held mask `mean+sd`, criterion and failure. The right half join at held mean and standard deviation moves strictly outward as finite shape increases. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMoments.lean#L167)

```lean
theorem right_half_join_strictAnti (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) :
    StrictAntiOn (fun q ↦ SS3HeldMomentsShape.join μ q σ 0) (Ioi 2)
```

`UnivariateML.SS3HeldMoments.normal_face`

Held mask `mean+sd`, criterion and failure. With both moments held, the Gaussian face is a joint limit at all interior skew fractions. The width and location preserve their holds. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMoments.lean#L276)

```lean
theorem normal_face {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ)
    {q w : ι → ℝ} {a : ℝ} (ha : a ∈ Ioo 0 1) (hq : Tendsto q l atTop) (hw : Tendsto w l (𝓝 a)) :
    Tendsto (fun t ↦ objective x μ (q t) σ (w t)) l
      (𝓝 (normalValue x a (normalJoin μ σ a) (normalInverseWidth σ a)))
```

`UnivariateML.SS3HeldMoments.right_normal_half_upper`

Held mask `mean+sd`, criterion and failure. The Gaussian half-corner has the forced contact penalty, uniformly over the relative rates of the shape and skew limits. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMoments.lean#L333)

```lean
theorem right_normal_half_upper {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ σ : ℝ)
    (hσ : 0 < σ) {q w : ι → ℝ} (hq : Tendsto q l atTop) (hw : Tendsto w l (𝓝[Ioo 0 1] 0)) :
    ∀ B > rightNormalHalf x μ σ, ∀ᶠ t in l, objective x μ (q t) σ (w t) < B
```

`UnivariateML.SS3HeldMoments.right_finite_half_upper`

Held mask `mean+sd`, criterion and failure. At finite limiting shape, full contact height bounds the joint held-moment half face. Unsupported data give zero. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMoments.lean#L481)

```lean
theorem right_finite_half_upper {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ σ : ℝ)
    (hσ : 0 < σ) {q w : ι → ℝ} {b : ℝ} (hb : 2 < b) (hq : Tendsto q l (𝓝 b))
    (hw : Tendsto w l (𝓝[Ioo 0 1] 0)) :
    ∀ B > rightFiniteHalf x μ b σ, ∀ᶠ t in l, objective x μ (q t) σ (w t) < B
```

`UnivariateML.SS3HeldMoments.half_upper`

Held mask `mean+sd`, criterion and failure. The two held-moment half collars use full contact at finite shape and the penalized height at normal shape. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMoments.lean#L652)

```lean
theorem half_upper {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ)
    {q w : ι → ℝ} {b : Option ℝ} (hb : ∀ v, b = some v → 2 < v)
    (hq : SS3VariableHalf.shapeLimit q l b) (left : Bool)
    (hw : Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0))) :
    ∀ B > halfFace x μ σ b left, ∀ᶠ t in l, objective x μ (q t) σ (w t) < B
```

`UnivariateML.SS3HeldMoments.exhausts`

Held mask `mean+sd`, criterion and failure. Every feasible sequence has an interior convergent subsequence or a subsequence bounded by one of the admitted boundary heights. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMoments.lean#L716)

```lean
theorem exhausts (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ)
    (he : 0 ≤ TDist.exponent x μ 2) :
    SS3Sequence.Exhausts domain (objectiveChart x μ σ) (boundaryValue x μ σ)
```

`UnivariateML.SS3HeldMoments.failure`

Held mask `mean+sd`, failure. With both moments held, the envelope consists of the matched Gaussian, constrained halves with their contact heights, and collapse at shape two. The divergence test uses the multiplicity at the held mean. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMoments.lean#L832)

```lean
theorem failure (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ) :
    let D := domain
    let f := objectiveChart x μ σ
    let F := {B | boundaryValue x μ σ B}
    ((¬ BddAbove (f '' D)) ↔ TDist.exponent x μ 2 < 0) ∧
    ((0 ≤ TDist.exponent x μ 2) →
      IsLUB F (sSup F) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) ↔ IsLUB (f '' D) (sSup F) ∧ ∀ p ∈ D, f p < sSup F))
```

`UnivariateML.SS3HeldMoments.criterion`

Held mask `mean+sd`, criterion. At held mean and standard deviation, a finite shape-and-skew score zero tying or beating every admitted boundary value characterizes attainment. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMoments.lean#L853)

```lean
theorem criterion (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ) :
    (∃ p ∈ domain, IsMaxOn (objectiveChart x μ σ) domain p) ↔
      BddAbove (objectiveChart x μ σ '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objectiveChart x μ σ) p = 0 ∧
        ∀ B, boundaryValue x μ σ B → B ≤ objectiveChart x μ σ p
```

### SS3HeldMomentsShape

`UnivariateML.SS3HeldMomentsShape.varianceFraction_pos`

Held mask `mean+nu+sd`, criterion and failure. The prescribed variance supplies positive finite widths on the entire closed skew interval, including the two half-family endpoints. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMomentsShape.lean#L84)

```lean
theorem varianceFraction_pos {q w : ℝ} (hq : 2 < q) (hw : w ∈ Icc (0 : ℝ) 1) :
    0 < varianceFraction q w
```

`UnivariateML.SS3HeldMomentsShape.reflect`

Held mask `mean+nu+sd`, criterion and failure. Reflecting the sample and held mean and exchanging left and right preserves the held-moment likelihood. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMomentsShape.lean#L265)

```lean
theorem reflect (x : Fin n → ℝ) (μ q σ w : ℝ) :
    objective (fun i ↦ -x i) (-μ) q σ (1-w) = objective x μ q σ w
```

`UnivariateML.SS3HeldMomentsShape.half_traces`

Held mask `mean+nu+sd`, criterion and failure. At both skew endpoints the held-mean path has the forced contact penalty, with the same penalty for each tied observation. Unsupported profiles have value zero, including when the sample is constant. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMomentsShape.lean#L284)

```lean
theorem half_traces (x : Fin n → ℝ) (μ q σ : ℝ) (hq : 2 < q) (hσ : 0 < σ) (left : Bool) :
    Tendsto (objective x μ q σ) (𝓝[Ioo 0 1] (if left then 1 else 0))
      (𝓝 (halfFace x μ q σ left))
```

`UnivariateML.SS3HeldMomentsShape.failure`

Held mask `mean+nu+sd`, failure. With shape and both moments held, all excluded likelihood heights are the two explicit skew traces. The likelihood is bounded and the compact width range excludes collapse for every sample. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMomentsShape.lean#L329)

```lean
theorem failure (x : Fin n → ℝ) (μ q σ : ℝ) (hq : 2 < q) (hσ : 0 < σ) :
    BddAbove (objective x μ q σ '' Ioo 0 1) ∧
      (∀ left : Bool, Tendsto (objective x μ q σ) (𝓝[Ioo 0 1] (if left then 1 else 0))
        (𝓝 (halfFace x μ q σ left))) ∧
      ∃ a b : ℝ, 0 < a ∧ ∀ w ∈ Icc 0 1, a ≤ inverseWidth q σ w ∧ inverseWidth q σ w ≤ b
```

`UnivariateML.SS3HeldMomentsShape.criterion`

Held mask `mean+nu+sd`, criterion. A skew fit attains its maximum exactly when a finite skew score zero reaches both held-moment half heights, including equality ties. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMomentsShape.lean#L347)

```lean
theorem criterion (x : Fin n → ℝ) (μ q σ : ℝ) (hq : 2 < q) (hσ : 0 < σ) :
    (∃ w ∈ Ioo 0 1, IsMaxOn (objective x μ q σ) (Ioo 0 1) w) ↔
      BddAbove (objective x μ q σ '' Ioo 0 1) ∧
        ∃ w ∈ Ioo 0 1, deriv (objective x μ q σ) w = 0 ∧
          max (halfFace x μ q σ false) (halfFace x μ q σ true) ≤ objective x μ q σ w
```

### SS3HeldMomentsSkew

`UnivariateML.SS3HeldMomentsSkew.exhausts`

Held mask `mean+sd+xi`, criterion and failure. Every feasible sequence has an interior convergent subsequence or a subsequence bounded by one of the admitted boundary heights. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMomentsSkew.lean#L118)

```lean
theorem exhausts (x : Fin n → ℝ) (μ σ w : ℝ) (hσ : 0 < σ)
    (hw : w ∈ Ioo 0 1) (he : 0 ≤ TDist.exponent x μ 2) :
    SS3Sequence.Exhausts shapeDomain (fun q ↦ SS3HeldMomentsShape.objective x μ q σ w)
      (fun B ↦ B = lowerFace x μ w ∨ B = normalFace x μ σ w)
```

`UnivariateML.SS3HeldMomentsSkew.failure`

Held mask `mean+sd+xi`, failure. The two excluded shape ends are the matched Gaussian product and the shape-two collapse. Unboundedness is equivalent to negative floor exponent. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMomentsSkew.lean#L152)

```lean
theorem failure (x : Fin n → ℝ) (μ σ w : ℝ) (hσ : 0 < σ) (hw : w ∈ Ioo 0 1) :
    let f (q : ℝ) := SS3HeldMomentsShape.objective x μ q σ w
    let E := TDist.exponent x μ 2
    ((¬ BddAbove (f '' shapeDomain)) ↔ E < 0) ∧
      Tendsto f atTop (𝓝 (normalFace x μ σ w)) ∧
      (E < 0 → Tendsto f (𝓝[>] 2) atTop) ∧
      (0 ≤ E → Tendsto f (𝓝[>] 2) (𝓝 (lowerFace x μ w)))
```

`UnivariateML.SS3HeldMomentsSkew.criterion`

Held mask `mean+sd+xi`, criterion. At held mean, standard deviation and skew, a finite shape score zero tying or beating both explicit traces characterizes attainment. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldMomentsSkew.lean#L173)

```lean
theorem criterion (x : Fin n → ℝ) (μ σ w : ℝ) (hσ : 0 < σ) (hw : w ∈ Ioo 0 1) :
    let f (q : ℝ) := SS3HeldMomentsShape.objective x μ q σ w
    (∃ q ∈ shapeDomain, IsMaxOn f shapeDomain q) ↔
      BddAbove (f '' shapeDomain) ∧ ∃ q ∈ shapeDomain, deriv f q = 0 ∧
        max (lowerFace x μ w) (normalFace x μ σ w) ≤ f q
```

### SS3HeldSd

`UnivariateML.SS3HeldSd.half_envelope`

Held mask `sd`, criterion and failure. With standard deviation held, both finite-shape half profiles and the normal half corners use the compatible width and supporting extreme. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSd.lean#L108)

```lean
theorem half_envelope {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n) {σ : ℝ}
    (hσ : 0 < σ) {q c w : ι → ℝ} {y : ℝ} {b : Option ℝ}
    (hb : ∀ v, b = some v → 2 < v) (hql : shapeLimit q l b)
    (hq : ∀ᶠ t in l, 2 < q t) (hc : Tendsto c l (𝓝 y)) (left : Bool)
    (hw : Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0))) :
    let B := halfHeight x hn (halfWidth σ b left) b left
    (∀ M > B, ∀ᶠ t in l, objective x σ (c t,q t,w t) < M) ∧
    ∃ e : ℝ, (∃ i, x i = e) ∧ Tendsto (fun t ↦ objective x σ (e,q t,w t)) l (𝓝 B)
```

`UnivariateML.SS3HeldSd.exhausts`

Held mask `sd`, criterion and failure. Every feasible sequence has an interior convergent subsequence or a subsequence bounded by one of the admitted boundary heights. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSd.lean#L159)

```lean
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) {σ : ℝ} (hσ : 0 < σ)
    (he : ∀ y, 0 ≤ TDist.exponent x y 2) :
    SS3Sequence.Exhausts domain (objective x σ) (boundaryValue x hn σ)
```

`UnivariateML.SS3HeldSd.failure`

Held mask `sd`, failure. The joint held-sd envelope consists of the matched Gaussian, the two half profiles with their normal corners, and lower-shape atom collapse. Negative floor exponent is exactly unboundedness. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSd.lean#L308)

```lean
theorem failure (x : Fin n → ℝ) (hn : 0 < n) {σ : ℝ} (hσ : 0 < σ) :
    let D := domain
    let f := objective x σ
    let F := {B | boundaryValue x hn σ B}
    ((¬ BddAbove (f '' D)) ↔ ∃ y, TDist.exponent x y 2 < 0) ∧
    ((∀ y, 0 ≤ TDist.exponent x y 2) →
      IsLUB F (sSup F) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) ↔ IsLUB (f '' D) (sSup F) ∧ ∀ p ∈ D, f p < sSup F))
```

`UnivariateML.SS3HeldSd.criterion`

Held mask `sd`, criterion. The held-sd fit attains exactly when a finite score zero matches or exceeds all admitted heights and the total envelope is bounded. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSd.lean#L330)

```lean
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) {σ : ℝ} (hσ : 0 < σ) :
    (∃ p ∈ domain, IsMaxOn (objective x σ) domain p) ↔
      BddAbove (objective x σ '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x σ) p = 0 ∧ ∀ B, boundaryValue x hn σ B → B ≤ objective x σ p
```

### SS3HeldSdSkew

`UnivariateML.SS3HeldSdSkew.normal_trace`

Held mask `sd+xi`, criterion and failure. At held sd and skew, any finite join has the corresponding Gaussian trace as shape tends to infinity. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSdSkew.lean#L52)

```lean
theorem normal_trace {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) {σ w y : ℝ}
    (hσ : 0 < σ) (hw : w ∈ Ioo (0 : ℝ) 1) {c q : ι → ℝ}
    (hc : Tendsto c l (𝓝 y)) (hq : Tendsto q l atTop) :
    Tendsto (fun t ↦ objective x σ w (c t,q t)) l
      (𝓝 (normalValue x w y (normalInverseWidth σ w)))
```

`UnivariateML.SS3HeldSdSkew.lower_trace`

Held mask `sd+xi`, criterion and failure. At held sd, the shape-two collapse has the exact signed exponent and sharp critical likelihood. This assertion permits a moving join. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSdSkew.lean#L74)

```lean
theorem lower_trace {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) {σ w y : ℝ}
    (hσ : 0 < σ) (hw : w ∈ Ioo (0 : ℝ) 1) {c q : ι → ℝ}
    (hc : Tendsto c l (𝓝 y)) (hq : Tendsto q l (𝓝[>] 2)) :
    let E := TDist.exponent x y 2
    (0 < E → Tendsto (fun t ↦ objective x σ w (c t,q t)) l (𝓝 0)) ∧
    (E = 0 → Tendsto (fun t ↦ objective x σ w (y,q t)) l (𝓝 (freeMeanHeight x y 2 w)) ∧
      ∀ B > freeMeanHeight x y 2 w, ∀ᶠ t in l, objective x σ w (c t,q t) < B) ∧
    (E < 0 → Tendsto (fun t ↦ objective x σ w (y,q t)) l atTop)
```

`UnivariateML.SS3HeldSdSkew.exhausts`

Held mask `sd+xi`, criterion and failure. Every feasible sequence has an interior convergent subsequence or a subsequence bounded by one of the admitted boundary heights. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSdSkew.lean#L88)

```lean
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) {σ w : ℝ} (hσ : 0 < σ)
    (hw : w ∈ Ioo (0 : ℝ) 1) (he : ∀ y, 0 ≤ TDist.exponent x y 2) :
    SS3Sequence.Exhausts domain (objective x σ w) (boundaryValue x σ w)
```

`UnivariateML.SS3HeldSdSkew.failure`

Held mask `sd+xi`, failure. The held-sd, held-skew failure alternatives are the positive-width Gaussian profile and lower-shape collapse at atoms. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSdSkew.lean#L146)

```lean
theorem failure (x : Fin n → ℝ) (hn : 0 < n) {σ w : ℝ} (hσ : 0 < σ) (hw : w ∈ Ioo 0 1) :
    ((¬ BddAbove (objective x σ w '' domain)) ↔ ∃ y, TDist.exponent x y 2 < 0) ∧
    (∀ {ι : Type} {l : Filter ι} {c q : ι → ℝ}, (∀ᶠ t in l, 2 < q t) →
      Tendsto c l (cocompact ℝ) → Tendsto (fun t ↦ objective x σ w (c t,q t)) l (𝓝 0)) ∧
    (∀ B, boundaryValue x σ w B → ∀ M, (∀ p ∈ domain, objective x σ w p ≤ M) → B ≤ M) ∧
    (∀ {ι : Type} {l : Filter ι} {c q : ι → ℝ} {y : ℝ},
      Tendsto c l (𝓝 y) →
      (Tendsto q l atTop → Tendsto (fun t ↦ objective x σ w (c t,q t)) l
        (𝓝 (normalValue x w y (normalInverseWidth σ w)))) ∧
      (Tendsto q l (𝓝[>] 2) →
        (0 < TDist.exponent x y 2 → Tendsto (fun t ↦ objective x σ w (c t,q t)) l (𝓝 0)) ∧
        (TDist.exponent x y 2 = 0 →
          Tendsto (fun t ↦ objective x σ w (y,q t)) l (𝓝 (freeMeanHeight x y 2 w)) ∧
          ∀ B > freeMeanHeight x y 2 w, ∀ᶠ t in l, objective x σ w (c t,q t) < B) ∧
        (TDist.exponent x y 2 < 0 → Tendsto (fun t ↦ objective x σ w (y,q t)) l atTop)))
```

`UnivariateML.SS3HeldSdSkew.criterion`

Held mask `sd+xi`, criterion. A finite score zero tying or beating every compatible Gaussian and collapse height gives the exact held-sd, held-skew criterion. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSdSkew.lean#L175)

```lean
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) {σ w : ℝ} (hσ : 0 < σ) (hw : w ∈ Ioo 0 1) :
    (∃ p ∈ domain, IsMaxOn (objective x σ w) domain p) ↔
      BddAbove (objective x σ w '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x σ w) p = 0 ∧ ∀ B, boundaryValue x σ w B → B ≤ objective x σ w p
```

### SS3HeldShape

`UnivariateML.SS3HeldShape.collapse_cases`

Held mask `nu`, criterion and failure. Fixed-shape collapse is zero when the atom exponent is positive, has a sharp joint upper height when critical, and has an exactly factorized diverging vertical path when the exponent is negative. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShape.lean#L52)

```lean
theorem collapse_cases (x : Fin n → ℝ) (y q : ℝ) (hq : 2 < q) :
    let E := TDist.exponent x y q
    (E < 0 → Tendsto (fun u ↦ objective x q (y,u,1/2)) atTop atTop) ∧
    (∀ {ι : Type} {l : Filter ι} {c u w : ι → ℝ} {a : ℝ},
      Tendsto c l (𝓝 y) → Tendsto u l atTop → Tendsto w l (𝓝 a) →
      (∀ᶠ t in l, w t ∈ Ioo 0 1) →
      (0 < E → Tendsto (fun t ↦ objective x q (c t,u t,w t)) l (𝓝 0)) ∧
      (E = 0 →
        Tendsto (fun t ↦ objective x q (y,u t,w t)) l (𝓝 (freeMeanHeight x y q a)) ∧
        ∀ B > freeMeanHeight x y q a, ∀ᶠ t in l, objective x q (c t,u t,w t) < B))
```

`UnivariateML.SS3HeldShape.half_envelope`

Held mask `nu`, criterion and failure. At either positive-width half boundary, the largest supported value uses the corresponding sample extreme. It is attained as an exact-join trace. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShape.lean#L138)

```lean
theorem half_envelope (x : Fin n → ℝ) (hn : 0 < n) {q s : ℝ} (hq : 2 < q) (hs : 0 < s)
    (left : Bool) :
    (∀ {ι : Type} {l : Filter ι} {c u w : ι → ℝ} {a : ℝ}, Tendsto c l (𝓝 a) →
      Tendsto u l (𝓝 s) → Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0)) →
      ∀ B > halfProfile x hn q s left, ∀ᶠ t in l, objective x q (c t,u t,w t) < B) ∧
    ∃ a : ℝ, (∃ i, x i = a) ∧
      Tendsto (fun w ↦ objective x q (a,s,w)) (𝓝[Ioo 0 1] (if left then 1 else 0))
        (𝓝 (halfProfile x hn q s left))
```

`UnivariateML.SS3HeldShape.exhausts`

Held mask `nu`, criterion and failure. Every feasible sequence has an interior convergent subsequence or a subsequence bounded by one of the admitted boundary heights. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShape.lean#L220)

```lean
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) {q : ℝ} (hq : 2 < q)
    (he : ∀ y, 0 ≤ TDist.exponent x y q) :
    SS3Sequence.Exhausts domain (objective x q) (boundaryValue x hn q)
```

`UnivariateML.SS3HeldShape.superlevel_compact`

Held mask `nu`, criterion and failure. Joint superlevels above all fixed-shape boundary heights are compact. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShape.lean#L313)

```lean
theorem superlevel_compact (x : Fin n → ℝ) (hn : 0 < n) {q : ℝ} (hq : 2 < q)
    (he : ∀ y, 0 ≤ TDist.exponent x y q) {M : ℝ}
    (hM : ∀ B, boundaryValue x hn q B → B < M) :
    IsCompact {p ∈ domain | M ≤ objective x q p}
```

`UnivariateML.SS3HeldShape.failure`

Held mask `nu`, failure. Fixed-shape failure is classified by the signed atom exponents, the two supporting half profiles, and the sharp critical collapse values. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShape.lean#L321)

```lean
theorem failure (x : Fin n → ℝ) (hn : 0 < n) {q : ℝ} (hq : 2 < q) :
    ((¬ BddAbove (objective x q '' domain)) ↔ ∃ y, TDist.exponent x y q < 0) ∧
    (∀ B, boundaryValue x hn q B → ∀ M, (∀ p ∈ domain, objective x q p ≤ M) → B ≤ M) ∧
    (∀ {ι : Type} {l : Filter ι} {c u w : ι → ℝ},
      (∀ᶠ t in l, (c t,u t,w t) ∈ domain) →
      (Tendsto u l (𝓝 0) ∨ Tendsto (fun t ↦ |c t|) l atTop) →
      Tendsto (fun t ↦ objective x q (c t,u t,w t)) l (𝓝 0)) ∧
    (∀ {ι : Type} {l : Filter ι} {c u w : ι → ℝ} {a s : ℝ} (left : Bool), 0 < s →
      Tendsto c l (𝓝 a) → Tendsto u l (𝓝 s) →
      Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0)) →
      ∀ B > halfProfile x hn q s left, ∀ᶠ t in l, objective x q (c t,u t,w t) < B) ∧
    (∀ y, (TDist.exponent x y q < 0 → Tendsto (fun u ↦ objective x q (y,u,1/2)) atTop atTop) ∧
      ∀ {ι : Type} {l : Filter ι} {c u w : ι → ℝ} {a : ℝ},
      Tendsto c l (𝓝 y) → Tendsto u l atTop → Tendsto w l (𝓝 a) →
      (∀ᶠ t in l, w t ∈ Ioo 0 1) →
      (0 < TDist.exponent x y q → Tendsto (fun t ↦ objective x q (c t,u t,w t)) l (𝓝 0)) ∧
      (TDist.exponent x y q = 0 →
        Tendsto (fun t ↦ objective x q (y,u t,w t)) l (𝓝 (freeMeanHeight x y q a)) ∧
        ∀ B > freeMeanHeight x y q a, ∀ᶠ t in l, objective x q (c t,u t,w t) < B))
```

`UnivariateML.SS3HeldShape.criterion`

Held mask `nu`, criterion. The full fixed-shape criterion compares stationary products with all admitted half and atom boundary heights and retains equality ties. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShape.lean#L354)

```lean
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) {q : ℝ} (hq : 2 < q) :
    (∃ p ∈ domain, IsMaxOn (objective x q) domain p) ↔
      BddAbove (objective x q '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x q) p = 0 ∧ ∀ B, boundaryValue x hn q B → B ≤ objective x q p
```

`UnivariateML.SS3HeldShape.critical_extreme`

Held mask `nu`, failure. A critical atom at a supporting extreme yields an unattained supremum at the corresponding joint half-collapse. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShape.lean#L372)

```lean
theorem critical_extreme (x : Fin n → ℝ) (hn : 0 < n) {q y : ℝ} (hq : 2 < q)
    (he : TDist.exponent x y q = 0) (left : Bool)
    (hs : if left then ∀ i, x i ≤ y else ∀ i, y ≤ x i) :
    let B := exp (TDist.collapseLogValue x y q + n * log 2)
    IsLUB (objective x q '' domain) B ∧ ∀ p ∈ domain, objective x q p < B
```

### SS3HeldShapeSd

`UnivariateML.SS3HeldShapeSd.value_reflect`

Held mask `nu+sd`, criterion and failure. Reflecting both the sample and join while exchanging the sides preserves the product. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShapeSd.lean#L68)

```lean
theorem value_reflect (x : Fin n → ℝ) (q w c u : ℝ) :
    value (fun i ↦ -x i) q (1-w) (-c,u) = value x q w (c,u)
```

`UnivariateML.SS3HeldShapeSd.right_half_upper`

Held mask `nu+sd`, criterion and failure. The sharp upper height at a finite join on the right-half boundary, with zero for any observation outside support. The bound holds for jointly moving joins and widths, including contacts reached on the thin side. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShapeSd.lean#L83)

```lean
theorem right_half_upper {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) {q c₀ u₀ : ℝ}
    (hq : 2 < q) (hu₀ : 0 < u₀) {c u w : ι → ℝ}
    (hc : Tendsto c l (𝓝 c₀)) (hu : Tendsto u l (𝓝 u₀))
    (hw : Tendsto w l (𝓝[Ioo 0 1] 0)) :
    ∀ B > rightHalf x q c₀ u₀, ∀ᶠ t in l, value x q (w t) (c t,u t) < B
```

`UnivariateML.SS3HeldShapeSd.right_half_trace`

Held mask `nu+sd`, criterion and failure. With a fixed supported join, the right-half path reaches the broad product, including any tied contacts. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShapeSd.lean#L142)

```lean
theorem right_half_trace {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) {q c u₀ : ℝ}
    (hs : ∀ i, c ≤ x i) (hu₀ : 0 < u₀) {u w : ι → ℝ}
    (hu : Tendsto u l (𝓝 u₀)) (hw : Tendsto w l (𝓝[Ioo 0 1] 0)) :
    Tendsto (fun t ↦ value x q (w t) (c,u t)) l (𝓝 (broadValue x q c u₀))
```

`UnivariateML.SS3HeldShapeSd.half_envelope`

Held mask `nu+sd`, criterion and failure. Every finite join at a skew boundary is capped by the supporting extreme's half height. That height is reached along an exact-join path. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShapeSd.lean#L224)

```lean
theorem half_envelope (x : Fin n → ℝ) (hn : 0 < n) {q σ : ℝ} (hq : 2 < q) (hσ : 0 < σ)
    (left : Bool) :
    (∀ {ι : Type} {l : Filter ι} {c w : ι → ℝ} {a : ℝ}, Tendsto c l (𝓝 a) →
      Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0)) →
      ∀ B > halfPeak x hn q σ left, ∀ᶠ t in l, objective x q σ (c t,w t) < B) ∧
    ∃ a : ℝ, (∃ i, x i = a) ∧
      Tendsto (fun w ↦ objective x q σ (a,w)) (𝓝[Ioo 0 1] (if left then 1 else 0))
        (𝓝 (halfPeak x hn q σ left))
```

`UnivariateML.SS3HeldShapeSd.superlevel_compact`

Held mask `nu+sd`, criterion and failure. Superlevels above the two half heights are compact in joint join and skew coordinates. The compactness covers paths that change both. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShapeSd.lean#L298)

```lean
theorem superlevel_compact (x : Fin n → ℝ) (hn : 0 < n) {q σ B : ℝ}
    (hq : 2 < q) (hσ : 0 < σ) (hB : 0 < B)
    (hhalf : ∀ left, halfPeak x hn q σ left < B) :
    IsCompact {p ∈ domain | B ≤ objective x q σ p}
```

`UnivariateML.SS3HeldShapeSd.failure`

Held mask `nu+sd`, failure. The two supporting half profiles exhaust the potentially positive excluded ends. Arbitrary diverging joins lose and width collapse is excluded by the held moments. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShapeSd.lean#L358)

```lean
theorem failure (x : Fin n → ℝ) (hn : 0 < n) {q σ : ℝ} (hq : 2 < q) (hσ : 0 < σ) :
    BddAbove (objective x q σ '' domain) ∧
    (∃ a b : ℝ, 0 < a ∧ ∀ w ∈ Icc 0 1,
      a ≤ inverseWidth q σ w ∧ inverseWidth q σ w ≤ b) ∧
    (∀ {ι : Type} {l : Filter ι} {c w : ι → ℝ}, (∀ᶠ t in l, w t ∈ Ioo 0 1) →
      Tendsto (fun t ↦ |c t|) l atTop →
      Tendsto (fun t ↦ objective x q σ (c t,w t)) l (𝓝 0)) ∧
    (∀ left : Bool,
      (∀ {ι : Type} {l : Filter ι} {c w : ι → ℝ} {a : ℝ}, Tendsto c l (𝓝 a) →
        Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0)) →
        ∀ B > halfPeak x hn q σ left, ∀ᶠ t in l, objective x q σ (c t,w t) < B) ∧
      ∃ a : ℝ, (∃ i, x i = a) ∧
        Tendsto (fun w ↦ objective x q σ (a,w)) (𝓝[Ioo 0 1] (if left then 1 else 0))
          (𝓝 (halfPeak x hn q σ left)))
```

`UnivariateML.SS3HeldShapeSd.criterion`

Held mask `nu+sd`, criterion. At held shape and standard deviation, a finite score zero tying or beating both supporting half heights is equivalent to attainment. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShapeSd.lean#L390)

```lean
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) {q σ : ℝ} (hq : 2 < q) (hσ : 0 < σ) :
    (∃ p ∈ domain, IsMaxOn (objective x q σ) domain p) ↔
      BddAbove (objective x q σ '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x q σ) p = 0 ∧
        ∀ left, halfPeak x hn q σ left ≤ objective x q σ p
```

### SS3HeldShapeSkew

`UnivariateML.SS3HeldShapeSkew.collapse_envelope`

Held mask `nu+xi`, criterion and failure. The upper bound after extracting the exact width exponent has the sharp finite limit at a moving join. At the exact join its value is realized asymptotically. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShapeSkew.lean#L60)

```lean
theorem collapse_envelope {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (y q w : ℝ)
    (hq : 2 < q) (hw : w ∈ Ioo (0 : ℝ) 1) {c u : ι → ℝ}
    (hc : Tendsto c l (𝓝 y)) (hu : Tendsto u l atTop) :
    ∃ g : ι → ℝ, Tendsto g l (𝓝 (collapseLogHeight x y q w 0)) ∧
      ∀ᶠ t in l, logLik x q w (c t, u t) ≤ -TDist.exponent x y q * log (u t) + g t
```

`UnivariateML.SS3HeldShapeSkew.remote_ends`

Held mask `nu`, criterion and failure. Infinite width and joins escaping to either infinity have zero product likelihood, uniformly over simultaneous escapes of the other coordinate. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShapeSkew.lean#L164)

```lean
theorem remote_ends {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n)
    {q : ℝ} (hq : 2 < q) {w c u : ι → ℝ}
    (hw : ∀ᶠ t in l, w t ∈ Ioo (0 : ℝ) 1)
    (hu : ∀ᶠ t in l, 0 < u t)
    (he : Tendsto u l (𝓝 0) ∨ Tendsto (fun t ↦ |c t|) l atTop) :
    Tendsto (fun t ↦ value x q (w t) (c t,u t)) l (𝓝 0)
```

`UnivariateML.SS3HeldShapeSkew.superlevel_compact`

Held mask `nu+xi`, criterion and failure. With no negative exponent, a superlevel strictly above every critical collapse height is compact in the finite location and inverse-width chart. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShapeSkew.lean#L227)

```lean
theorem superlevel_compact (x : Fin n → ℝ) (hn : 0 < n) {q w B : ℝ}
    (hq : 2 < q) (hw : w ∈ Ioo (0 : ℝ) 1) (hB : 0 < B)
    (he : ∀ y, 0 ≤ TDist.exponent x y q)
    (hcrit : ∀ y, TDist.exponent x y q = 0 → exp (collapseLogHeight x y q w 0) < B) :
    IsCompact {p ∈ domain | B ≤ value x q w p}
```

`UnivariateML.SS3HeldShapeSkew.criterion`

Held mask `nu+xi`, criterion. At fixed shape and skew, attainment requires a bounded envelope and a finite score zero at least as high as all critical collapse heights. The derivative is taken in join and inverse denominator width coordinates. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShapeSkew.lean#L378)

```lean
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) {q w : ℝ}
    (hq : 2 < q) (hw : w ∈ Ioo (0 : ℝ) 1) :
    (∃ p ∈ domain, IsMaxOn (value x q w) domain p) ↔
      (∀ y, 0 ≤ TDist.exponent x y q) ∧
      ∃ p ∈ domain, DifferentiableAt ℝ (logLik x q w) p ∧ fderiv ℝ (logLik x q w) p = 0 ∧
        ∀ y, TDist.exponent x y q = 0 → exp (collapseLogHeight x y q w 0) ≤ value x q w p
```

`UnivariateML.SS3HeldShapeSkew.failure`

Held mask `nu+xi`, failure. The only potentially nonzero excluded end is collapse at an atom. A negative exponent is exactly the unbounded case, a positive exponent forces zero, and the critical product height is sharp under a moving join. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldShapeSkew.lean#L405)

```lean
theorem failure (x : Fin n → ℝ) (hn : 0 < n) {q w : ℝ}
    (hq : 2 < q) (hw : w ∈ Ioo (0 : ℝ) 1) :
    ((¬ BddAbove (value x q w '' domain)) ↔ ∃ y, TDist.exponent x y q < 0) ∧
    (∀ {ι : Type} {l : Filter ι} {c u : ι → ℝ}, (∀ᶠ t in l, 0 < u t) →
      (Tendsto u l (𝓝 0) ∨ Tendsto (fun t ↦ |c t|) l atTop) →
      Tendsto (fun t ↦ value x q w (c t,u t)) l (𝓝 0)) ∧
    (∀ y, (TDist.exponent x y q < 0 → Tendsto (fun u ↦ value x q w (y,u)) atTop atTop) ∧
      ∀ {ι : Type} {l : Filter ι} {c u : ι → ℝ}, Tendsto c l (𝓝 y) → Tendsto u l atTop →
      (0 < TDist.exponent x y q → Tendsto (fun t ↦ value x q w (c t,u t)) l (𝓝 0)) ∧
      (TDist.exponent x y q = 0 →
        Tendsto (fun u ↦ value x q w (y,u)) atTop (𝓝 (exp (collapseLogHeight x y q w 0))) ∧
        ∀ B > exp (collapseLogHeight x y q w 0), ∀ᶠ t in l, value x q w (c t,u t) < B))
```

### SS3HeldSkew

`UnivariateML.SS3HeldSkew.positive_width_faces`

Held mask `xi`, criterion and failure. At positive ordinary width the two endpoints are the held-skew Gaussian and shape-two Student profiles. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSkew.lean#L72)

```lean
theorem positive_width_faces {ι : Type*} {l : Filter ι} (x : Fin n → ℝ)
    {w y a : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) (ha : 0 < a) {c s q : ι → ℝ}
    (hc : Tendsto c l (𝓝 y)) (hs : Tendsto s l (𝓝 a)) :
    (Tendsto q l (𝓝 2) → Tendsto (fun t ↦ objective x w (c t,s t,q t)) l
      (𝓝 (objective x w (y,a,2)))) ∧
    (Tendsto q l atTop → Tendsto (fun t ↦ objective x w (c t,s t,q t)) l
      (𝓝 (normalValue x w y (1/a))))
```

`UnivariateML.SS3HeldSkew.collapse_inverse`

Held mask `xi`, criterion and failure. At a finite shape limit, vanishing ordinary width implies diverging inverse denominator width under eventual positive shape. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSkew.lean#L103)

```lean
theorem collapse_inverse {ι : Type*} {l : Filter ι} {s q : ι → ℝ} {b : ℝ}
    (hs : Tendsto s l (𝓝[>] 0)) (hq : Tendsto q l (𝓝 b))
    (hq' : ∀ᶠ t in l, 0 < q t) :
    Tendsto (fun t ↦ denominatorInverse (s t) (q t)) l atTop
```

`UnivariateML.SS3HeldSkew.exhausts`

Held mask `xi`, criterion and failure. Every feasible sequence has an interior convergent subsequence or a subsequence bounded by one of the admitted boundary heights. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSkew.lean#L181)

```lean
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) {w : ℝ}
    (hw : w ∈ Ioo 0 1) (he : ∀ y, 0 ≤ TDist.exponent x y 2) :
    SS3Sequence.Exhausts domain (objective x w) (boundaryValue x w)
```

`UnivariateML.SS3HeldSkew.failure`

Held mask `xi`, failure. At held skew, divergence is equivalent to a supercritical atom. Otherwise bounded nonattainment is strict loss to the supremum of the held-skew normal, shape-two and critical-collapse profiles. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSkew.lean#L289)

```lean
theorem failure (x : Fin n → ℝ) (hn : 0 < n) {w : ℝ} (hw : w ∈ Ioo 0 1) :
    let D := domain
    let f := objective x w
    let F := {B | boundaryValue x w B}
    ((¬ BddAbove (f '' D)) ↔ ∃ y, TDist.exponent x y 2 < 0) ∧
    ((∀ y, 0 ≤ TDist.exponent x y 2) →
      IsLUB F (sSup F) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) ↔ IsLUB (f '' D) (sSup F) ∧ ∀ p ∈ D, f p < sSup F))
```

`UnivariateML.SS3HeldSkew.criterion`

Held mask `xi`, criterion. A finite held-skew estimate exists exactly when a finite score zero reaches all three excluded profiles and the envelope is bounded. [Lean declaration](../../lean/UnivariateML/Family/SS3HeldSkew.lean#L311)

```lean
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) {w : ℝ} (hw : w ∈ Ioo 0 1) :
    (∃ p ∈ domain, IsMaxOn (objective x w) domain p) ↔
      BddAbove (objective x w '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x w) p = 0 ∧ ∀ B, boundaryValue x w B → B ≤ objective x w p
```

### SS3LowerShape

`UnivariateML.SS3LowerShape.width_rate`

Held mask `sd`, criterion and failure. As shape approaches two, held standard deviation forces width to shrink at square-root rate. This holds jointly with the skew limit, including either half corner. The shape gap times the log width vanishes. [Lean declaration](../../lean/UnivariateML/Family/SS3LowerShape.lean#L44)

```lean
theorem width_rate {ι : Type*} {l : Filter ι} {q w : ι → ℝ} {σ a : ℝ}
    (hσ : 0 < σ) (ha : a ∈ Icc (0 : ℝ) 1) (hq : Tendsto q l (𝓝[>] 2))
    (hw : Tendsto w l (𝓝 a)) (hmem : ∀ᶠ t in l, w t ∈ Icc (0 : ℝ) 1) :
    Tendsto (fun t ↦ inverseWidth (q t) σ (w t)) l atTop ∧
      Tendsto (fun t ↦ (q t-2)*log (inverseWidth (q t) σ (w t))) l (𝓝 0)
```

`UnivariateML.SS3LowerShape.heldMean_lower_shape`

Held mask `mean+sd`, criterion and failure. For held mean and standard deviation the shape-two endpoint has the three multiplicity branches. At criticality the broad-side tie factor and off-atom weights give the full joint product, including half corners. [Lean declaration](../../lean/UnivariateML/Family/SS3LowerShape.lean#L108)

```lean
theorem heldMean_lower_shape {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {q w : ι → ℝ} {σ a : ℝ} (hσ : 0 < σ) (ha : a ∈ Icc (0 : ℝ) 1)
    (hq : Tendsto q l (𝓝[>] 2)) (hw : Tendsto w l (𝓝 a))
    (hmem : ∀ᶠ t in l, w t ∈ Ioo (0 : ℝ) 1) :
    let E := TDist.exponent x μ 2
    let f (t : ι) := SS3HeldMomentsShape.objective x μ (q t) σ (w t)
    (0 < E → Tendsto f l (𝓝 0)) ∧
    (E = 0 → Tendsto f l (𝓝 (heldMeanHeight x μ 2 a))) ∧
    (E < 0 → a ∈ Ioo 0 1 → Tendsto f l atTop)
```

`UnivariateML.SS3LowerShape.freeMean_lower_shape`

Held mask `sd`, criterion and failure. With standard deviation held and join free, lower-shape collapse has a sharp upper value at every atom and limiting skew. The exact join realizes the critical value and diverges when the exponent is negative and the limiting skew is interior. [Lean declaration](../../lean/UnivariateML/Family/SS3LowerShape.lean#L171)

```lean
theorem freeMean_lower_shape {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (y : ℝ)
    {q w c : ι → ℝ} {σ a : ℝ} (hσ : 0 < σ) (ha : a ∈ Icc (0 : ℝ) 1)
    (hq : Tendsto q l (𝓝[>] 2)) (hw : Tendsto w l (𝓝 a))
    (hmem : ∀ᶠ t in l, w t ∈ Ioo (0 : ℝ) 1) (hc : Tendsto c l (𝓝 y)) :
    let E := TDist.exponent x y 2
    let f (b : ι → ℝ) (t : ι) := value x (q t) (w t) (b t,inverseWidth (q t) σ (w t))
    (0 < E → Tendsto (f c) l (𝓝 0)) ∧
    (E = 0 → Tendsto (f (fun _ ↦ y)) l (𝓝 (freeMeanHeight x y 2 a)) ∧
      ∀ B > freeMeanHeight x y 2 a, ∀ᶠ t in l, f c t < B) ∧
    (E < 0 → a ∈ Ioo 0 1 → Tendsto (f (fun _ ↦ y)) l atTop)
```

### SS3Normal

`UnivariateML.SS3Normal.halfMoment_limit`

Held mask `mean`, criterion and failure. The denominator-unit half mean, converted to ordinary units, converges to the Gaussian half mean. [Lean declaration](../../lean/UnivariateML/Family/SS3Normal.lean#L52)

```lean
theorem halfMoment_limit :
    Tendsto (fun q : ℝ ↦ sqrt q * halfMoment q) atTop (𝓝 normalHalfMoment)
```

`UnivariateML.SS3Normal.normalizer_limit`

Held mask `all free`, criterion and failure. The Student log normalizer converges to the centered unit Gaussian log normalizer. [Lean declaration](../../lean/UnivariateML/Family/SS3Normal.lean#L81)

```lean
theorem normalizer_limit :
    Tendsto TDist.logNormalizer atTop (𝓝 (-(log (2*π)/2)))
```

`UnivariateML.SS3Normal.kernel_limit`

Held mask `all free`, criterion and failure. For a convergent nonnegative squared residual, the Student penalty tends to half the limiting squared residual as shape diverges. [Lean declaration](../../lean/UnivariateML/Family/SS3Normal.lean#L90)

```lean
theorem kernel_limit {ι : Type*} {l : Filter ι} {R q : ι → ℝ} {r : ℝ}
    (hR : Tendsto R l (𝓝 r)) (hq : Tendsto q l atTop) (hR₀ : ∀ᶠ t in l, 0 ≤ R t) :
    Tendsto (fun t ↦ (q t+1)/2 * log (1+ R t/q t)) l (𝓝 (r/2))
```

`UnivariateML.SS3Normal.moving_normal_face`

Held mask `all free`, criterion and failure. The positive-width normal profile with interior limiting skew is the joint limit. Observations at the limiting join may cross it. [Lean declaration](../../lean/UnivariateML/Family/SS3Normal.lean#L128)

```lean
theorem moving_normal_face {ι : Type*} {l : Filter ι} (x : Fin n → ℝ)
    {q c A w : ι → ℝ} {c₀ A₀ w₀ : ℝ} (hA₀ : 0 < A₀) (hw₀ : w₀ ∈ Ioo (0 : ℝ) 1)
    (hq : Tendsto q l atTop) (hc : Tendsto c l (𝓝 c₀))
    (hA : Tendsto A l (𝓝 A₀)) (hw : Tendsto w l (𝓝 w₀)) :
    Tendsto (fun t ↦ value x (q t) (w t) (c t,A t/sqrt (q t))) l
      (𝓝 (normalValue x w₀ c₀ A₀))
```

`UnivariateML.SS3Normal.normalVariance_pos`

Held mask `sd`, criterion and failure. The Gaussian variance factor stays positive on the closed skew interval. [Lean declaration](../../lean/UnivariateML/Family/SS3Normal.lean#L188)

```lean
theorem normalVariance_pos {w : ℝ} (hw : w ∈ Icc (0 : ℝ) 1) :
    0 < normalVariance w
```

`UnivariateML.SS3Normal.heldSd_width_limit`

Held mask `sd`, criterion and failure. If standard deviation is held, the ordinary inverse width converges to the matched normal width even when the skew tends to an endpoint. [Lean declaration](../../lean/UnivariateML/Family/SS3Normal.lean#L230)

```lean
theorem heldSd_width_limit {ι : Type*} {l : Filter ι} {q w : ι → ℝ} {w₀ σ : ℝ}
    (hq : Tendsto q l atTop) (hw : Tendsto w l (𝓝 w₀)) :
    Tendsto (fun t ↦ sqrt (q t) * SS3HeldMomentsShape.inverseWidth (q t) σ (w t)) l
      (𝓝 (normalInverseWidth σ w₀))
```

`UnivariateML.SS3Normal.heldMomentsSkew_normal_face`

Held mask `mean+sd+xi`, criterion and failure. When mean, standard deviation and interior skew are held, the normal limit preserves the two moments and the skew. [Lean declaration](../../lean/UnivariateML/Family/SS3Normal.lean#L242)

```lean
theorem heldMomentsSkew_normal_face (x : Fin n → ℝ) (μ σ w : ℝ) (hσ : 0 < σ)
    (hw : w ∈ Ioo 0 1) :
    Tendsto (fun q ↦ SS3HeldMomentsShape.objective x μ q σ w) atTop
      (𝓝 (normalValue x w (μ-normalHalfMoment*(1-2*w)/normalInverseWidth σ w)
        (normalInverseWidth σ w)))
```

`UnivariateML.SS3Normal.symmetric_upper`

Held mask `all free`, criterion and failure. Enlarging both observation-side widths to total width bounds the two-piece product by the symmetric Student product times `2^n`. [Lean declaration](../../lean/UnivariateML/Family/SS3Normal.lean#L272)

```lean
theorem symmetric_upper (x : Fin n → ℝ) {q w c u : ℝ}
    (hq : 0 < q) (hw : w ∈ Ioo (0 : ℝ) 1) (hu : 0 < u) :
    value x q w (c,u) ≤ exp (n*log 2) * TDist.likelihood x c q (1/(sqrt q*u))
```

`UnivariateML.SS3Normal.remote_ends`

Held mask `all free`, criterion and failure. The ordinary-width remote bounds of symmetric Student apply jointly to fitted skew Student through the total-width upper bound. [Lean declaration](../../lean/UnivariateML/Family/SS3Normal.lean#L311)

```lean
theorem remote_ends {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n)
    {q w c u : ι → ℝ} (hq : ∀ᶠ t in l, 2 < q t)
    (hw : ∀ᶠ t in l, w t ∈ Ioo 0 1) (hu : ∀ᶠ t in l, 0 < u t)
    (he : Tendsto (fun t ↦ 1/(sqrt (q t)*u t)) l atTop ∨ Tendsto c l (cocompact ℝ)) :
    Tendsto (fun t ↦ value x (q t) (w t) (c t,u t)) l (𝓝 0)
```

`UnivariateML.SS3Normal.zero_width_normal_corner`

Held mask `all free`, criterion and failure. At the Gaussian shape end, a shrinking ordinary width loses as soon as one limiting residual is nonzero. [Lean declaration](../../lean/UnivariateML/Family/SS3Normal.lean#L327)

```lean
theorem zero_width_normal_corner {ι : Type*} {l : Filter ι} (x : Fin n → ℝ)
    {q w c u : ι → ℝ} {y : ℝ} (hq : Tendsto q l atTop) (hc : Tendsto c l (𝓝 y))
    (ha : Tendsto (fun t ↦ 1/(sqrt (q t)*u t)) l (𝓝[>] 0))
    (hw : ∀ᶠ t in l, w t ∈ Ioo 0 1) (hu : ∀ᶠ t in l, 0 < u t) (hx : ∃ i, x i ≠ y) :
    Tendsto (fun t ↦ value x (q t) (w t) (c t,u t)) l (𝓝 0)
```

### SS3VariableHalf

`UnivariateML.SS3VariableHalf.density_product`

Held mask `all free`, criterion and failure. Each observation's density is its side fraction times twice the symmetric Student density at its own side width. The total width normalizer is the same on both sides. [Lean declaration](../../lean/UnivariateML/Family/SS3VariableHalf.lean#L52)

```lean
theorem density_product (x : Fin n → ℝ) {c s q w : ℝ}
    (hs : 0 < s) (hq : 0 < q) (hw : w ∈ Ioo (0 : ℝ) 1) :
    objective x w (c,s,q) =
      ∏ i, let v := side w ((x i-c)*denominatorInverse s q)
           2*v*TDist.density c q (s*v) (x i)
```

`UnivariateML.SS3VariableHalf.broad_profiles`

Held mask `all free`, criterion and failure. The broad half profiles at positive width converge jointly to their finite-shape or normal counterparts. [Lean declaration](../../lean/UnivariateML/Family/SS3VariableHalf.lean#L131)

```lean
theorem broad_profiles {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) {c s q : ι → ℝ}
    {y a : ℝ} (ha : 0 < a) (hc : Tendsto c l (𝓝 y)) (hs : Tendsto s l (𝓝 a)) :
    (∀ b > 0, Tendsto q l (𝓝 b) →
      Tendsto (fun t ↦ broad x (c t) (s t) (q t)) l (𝓝 (broad x y a b))) ∧
    (Tendsto q l atTop → Tendsto (fun t ↦ broad x (c t) (s t) (q t)) l
      (𝓝 (broadNormal x y a)))
```

`UnivariateML.SS3VariableHalf.right_half_envelope`

Held mask `all free`, criterion and failure. For a positive limiting ordinary width, the full-height broad profile bounds moving joins at the right endpoint. An exact supporting join attains that value, and any strictly unsupported datum kills the product. [Lean declaration](../../lean/UnivariateML/Family/SS3VariableHalf.lean#L169)

```lean
theorem right_half_envelope {ι : Type*} {l : Filter ι}
    (x : Fin n → ℝ) {c s q w : ι → ℝ} {y a B : ℝ}
    (ha : 0 < a) (hc : Tendsto c l (𝓝 y)) (hs : Tendsto s l (𝓝 a))
    (hq : ∀ᶠ t in l, 2 < q t) (hw : Tendsto w l (𝓝[Ioo 0 1] 0))
    (hB : Tendsto (fun t ↦ broad x (c t) (s t*(1-w t)) (q t)) l (𝓝 B)) :
    (∀ M > B, ∀ᶠ t in l, objective x (w t) (c t,s t,q t) < M) ∧
    ((∀ᶠ t in l, ∀ i, c t ≤ x i) → Tendsto (fun t ↦ objective x (w t) (c t,s t,q t)) l (𝓝 B)) ∧
    ((∃ i, x i < y) → Tendsto (fun t ↦ objective x (w t) (c t,s t,q t)) l (𝓝 0))
```

`UnivariateML.SS3VariableHalf.broadAt_nonneg`

Held mask `all free`, criterion and failure. The broad finite-shape or Gaussian profile has a nonnegative product. [Lean declaration](../../lean/UnivariateML/Family/SS3VariableHalf.lean#L255)

```lean
theorem broadAt_nonneg (x : Fin n → ℝ) (c s : ℝ) (b : Option ℝ) :
    0 ≤ broadAt x c s b
```

`UnivariateML.SS3VariableHalf.broadAt_limit`

Held mask `all free`, criterion and failure. The finite or Gaussian broad product is the joint limit at a positive total width. [Lean declaration](../../lean/UnivariateML/Family/SS3VariableHalf.lean#L290)

```lean
theorem broadAt_limit {ι : Type*} {l : Filter ι} (x : Fin n → ℝ)
    {c s q : ι → ℝ} {y a : ℝ} {b : Option ℝ} (ha : 0 < a) (hc : Tendsto c l (𝓝 y))
    (hs : Tendsto s l (𝓝 a)) (hq : shapeLimit q l b) :
    Tendsto (fun t ↦ broad x (c t) (s t) (q t)) l (𝓝 (broadAt x y a b))
```

`UnivariateML.SS3VariableHalf.reflect_filter`

Held mask `all free`, criterion and failure. Reflection exchanges approaches from inside the two skew endpoints. [Lean declaration](../../lean/UnivariateML/Family/SS3VariableHalf.lean#L300)

```lean
theorem reflect_filter {ι : Type*} {l : Filter ι} {w : ι → ℝ}
    (hw : Tendsto w l (𝓝[Ioo 0 1] 1)) : Tendsto (fun t ↦ 1-w t) l (𝓝[Ioo 0 1] 0)
```

`UnivariateML.SS3VariableHalf.extreme_half_envelope`

Held mask `all free`, criterion and failure. At fixed limiting total width, the supporting sample extremes give the sharp boundary height, jointly for finite shape and the normal end. [Lean declaration](../../lean/UnivariateML/Family/SS3VariableHalf.lean#L309)

```lean
theorem extreme_half_envelope {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n)
    {c s q w : ι → ℝ} {y a : ℝ} {b : Option ℝ}
    (ha : 0 < a) (hc : Tendsto c l (𝓝 y)) (hs : Tendsto s l (𝓝 a))
    (hq : ∀ᶠ t in l, 2 < q t) (hb : shapeLimit q l b) (left : Bool)
    (hw : Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0))) :
    (∀ M > halfHeight x hn a b left, ∀ᶠ t in l, objective x (w t) (c t,s t,q t) < M) ∧
    ∃ e : ℝ, (∃ i, x i = e) ∧ Tendsto (fun t ↦ objective x (w t) (e,s t,q t)) l
      (𝓝 (halfHeight x hn a b left))
```

### SS3VariableShape

`UnivariateML.SS3VariableShape.halfMoment_differentiableAt`

Held mask `all free`, criterion and failure. The half-mean factor is differentiable throughout the Student moment chart. [Lean declaration](../../lean/UnivariateML/Family/SS3VariableShape.lean#L33)

```lean
theorem halfMoment_differentiableAt {q : ℝ} (hq : 1 < q) :
    DifferentiableAt ℝ halfMoment q
```

`UnivariateML.SS3VariableShape.value_differentiableAt`

Held mask `all free`, criterion and failure. The finite product is differentiable along a differentiable chart in shape, location, inverse denominator width and interior skew, including when observations equal the join. [Lean declaration](../../lean/UnivariateML/Family/SS3VariableShape.lean#L58)

```lean
theorem value_differentiableAt {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    (x : Fin n → ℝ) {q c u w : E → ℝ} {p : E}
    (hq : DifferentiableAt ℝ q p) (hc : DifferentiableAt ℝ c p)
    (hu : DifferentiableAt ℝ u p) (hw : DifferentiableAt ℝ w p)
    (hqp : 0 < q p) (hup : 0 < u p) (hwp : w p ∈ Ioo 0 1) :
    DifferentiableAt ℝ (fun t ↦ value x (q t) (w t) (c t,u t)) p
```

`UnivariateML.SS3VariableShape.inverseWidth_differentiableAt`

Held mask `sd`, criterion and failure. Standard deviation fixes a differentiable inverse width at every interior shape and skew. [Lean declaration](../../lean/UnivariateML/Family/SS3VariableShape.lean#L81)

```lean
theorem inverseWidth_differentiableAt {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {q w : E → ℝ} {p : E} {σ : ℝ} (hq : DifferentiableAt ℝ q p)
    (hw : DifferentiableAt ℝ w p) (hqp : 2 < q p) (hwp : w p ∈ Icc 0 1) :
    DifferentiableAt ℝ (fun t ↦ inverseWidth (q t) σ (w t)) p
```

`UnivariateML.SS3VariableShape.finite_shape_face`

Held mask `all free`, criterion and failure. The shape-two face and every other finite positive-width profile are joint limits when the limiting skew is interior. [Lean declaration](../../lean/UnivariateML/Family/SS3VariableShape.lean#L101)

```lean
theorem finite_shape_face {ι : Type*} {l : Filter ι} (x : Fin n → ℝ)
    {q c u w : ι → ℝ} {b y a z : ℝ} (hb : 0 < b) (ha : 0 < a) (hz : z ∈ Ioo 0 1)
    (hq : Tendsto q l (𝓝 b)) (hc : Tendsto c l (𝓝 y))
    (hu : Tendsto u l (𝓝 a)) (hw : Tendsto w l (𝓝 z)) :
    Tendsto (fun t ↦ value x (q t) (w t) (c t,u t)) l (𝓝 (value x b z (y,a)))
```

## Generic declarations

### SS3Interval

`UnivariateML.SS3Interval.criterion`

Finite endpoint traces give boundedness and the weak boundary comparison for attaining a continuous objective on the open unit interval. [Lean declaration](../../lean/UnivariateML/Generic/SS3Interval.lean#L19)

```lean
theorem criterion {f : ℝ → ℝ} {a b : ℝ}
    (hc : ContinuousOn f (Ioo 0 1))
    (ha : Tendsto f (𝓝[Ioo 0 1] 0) (𝓝 a))
    (hb : Tendsto f (𝓝[Ioo 0 1] 1) (𝓝 b)) :
    BddAbove (f '' Ioo 0 1) ∧
    ((∃ p ∈ Ioo 0 1, IsMaxOn f (Ioo 0 1) p) ↔
      ∃ p ∈ Ioo 0 1, a ≤ f p ∧ b ≤ f p)
```

### SS3Sequence

`UnivariateML.SS3Sequence.bddAbove`

Finite face heights and continuity of the objective exclude divergence. [Lean declaration](../../lean/UnivariateML/Generic/SS3Sequence.lean#L28)

```lean
theorem bddAbove {D : Set X} {f : X → ℝ} {face : ℝ → Prop}
    (hc : ContinuousOn f D) (hex : Exhausts D f face) : BddAbove (f '' D)
```

`UnivariateML.SS3Sequence.superlevel_compact`

Above all face heights a closed superlevel is compact in the uncompactified chart. [Lean declaration](../../lean/UnivariateML/Generic/SS3Sequence.lean#L50)

```lean
theorem superlevel_compact {D : Set X} {f : X → ℝ} {face : ℝ → Prop}
    (hc : ContinuousOn f D) (hex : Exhausts D f face) {a : ℝ}
    (ha : ∀ b, face b → b < a) : IsCompact {x ∈ D | a ≤ f x}
```

`UnivariateML.SS3Sequence.max_of_witness`

A feasible point tying every face suffices. If a higher feasible point exists, its superlevel is compact and gives a maximum. [Lean declaration](../../lean/UnivariateML/Generic/SS3Sequence.lean#L64)

```lean
theorem max_of_witness {D : Set X} {f : X → ℝ} {face : ℝ → Prop}
    (hc : ContinuousOn f D) (hex : Exhausts D f face) {x : X} (hx : x ∈ D)
    (hw : ∀ b, face b → b ≤ f x) : ∃ z ∈ D, IsMaxOn f D z
```

`UnivariateML.SS3Sequence.nonattainment_iff`

With reachable boundary heights, bounded nonattainment is exactly strict loss of every feasible point to the boundary supremum. [Lean declaration](../../lean/UnivariateML/Generic/SS3Sequence.lean#L80)

```lean
theorem nonattainment_iff {D : Set X} {f : X → ℝ} {face : ℝ → Prop}
    (hc : ContinuousOn f D) (hex : Exhausts D f face) (hface : (Set.ofPred face).Nonempty)
    (hreach : ∀ b, face b → ∀ M, (∀ x ∈ D, f x ≤ M) → b ≤ M) :
    let B := sSup (Set.ofPred face)
    IsLUB (Set.ofPred face) B ∧
      ((¬ ∃ x ∈ D, IsMaxOn f D x) ↔ IsLUB (f '' D) B ∧ ∀ x ∈ D, f x < B)
```

### SS3Sides

`UnivariateML.SS3Sides.differentiableAt_positive_square`

The square of the positive part is differentiable at the join as well as on both open sides. [Lean declaration](../../lean/UnivariateML/Generic/SS3Sides.lean#L19)

```lean
theorem differentiableAt_positive_square (z : ℝ) :
    DifferentiableAt ℝ (fun r : ℝ ↦ (max r 0)^2) z
```

`UnivariateML.SS3Sides.differentiableAt_loss`

The two squared residuals agree to first order at a contact, even when the positive side widths vary with the parameters. [Lean declaration](../../lean/UnivariateML/Generic/SS3Sides.lean#L48)

```lean
theorem differentiableAt_loss {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {r v : E → ℝ} {p : E} (hr : DifferentiableAt ℝ r p) (hv : DifferentiableAt ℝ v p)
    (h0 : v p ≠ 0) (h1 : 1-v p ≠ 0) :
    DifferentiableAt ℝ (fun t ↦ Real.log (1 + (r t / (if r t < 0 then v t else 1-v t))^2)) p
```

