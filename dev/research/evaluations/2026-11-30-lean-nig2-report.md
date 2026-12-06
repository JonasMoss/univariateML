# NIG all-free escapes and attainment in Lean

TASK-601.5 · 2026-11-30 · Base `f3f4b018`

The second pass formalizes the all-free failure and criterion claims. On nonconstant data, every competitive escaping sequence has a subsequence in a regular face or an atom-contact chart. The sequence has a finite positive likelihood limit on the regular and critical branches. A supercritical branch may have an infinite limit and carries its normalized likelihood or competing-rate test. On every nonempty sample, the strict mass tests decide unboundedness. In the bounded case, existence is equivalent to a feasible point reaching the supremum of the listed face likelihoods and sharp contact envelopes.

## Scope and source correspondence

**Atlas correspondence.** The NIG all-free row enumerates four named regular limits. The Lean side constructor includes the Lévy endpoint at zero rate. The failure theorem covers the half-mass and one-third contacts and strict-mass collapses as separate branches, including tied observations. The source escape proof assumes a nonconstant sample. The mass-test theorem also handles the nonempty constant branch. [Atlas row](../existence-atlas/atlas.csv) · [Escape proof](2026-11-30-nig-math-data/escape-proof.md)

**One-third scope.** The source's corrected claim about bounded rate and the contact offsets applies inside the concentrating large-shape chart, where `δ → 0`, `αδ² → 0` and the location converges to the atom. The Lean selection proof derives these conditions before applying the offset exclusions. At finite positive `αδ` the offset in `δ` units may be any finite real number. When `αδ → ∞` the offset in `h` units must be finite and strictly positive in the chosen orientation. [Corrected one-third statement](2026-11-30-nig-math-data/escape-proof.md#the-one-third-contact-value) · [First-pass report](2026-11-30-lean-nig-report.md)

**Proof choices.** The mixture proof substitutes inverse powers of the mixing variance and evaluates the resulting positive integrals by sublevel widths and Tonelli. The height bound uses power two in place of the source's three-halves, which suffices for every subsequent exponential comparison. The half-mass score uses the identity `K₀/K₁ = 1 - slope/scaled` and monotonicity of the two first-pass integrals. The center bound uses the rationalized exponent and the determinant of the two radius vectors. Equation (2) appears as a normalized convergence, which remains valid for an unbounded offset. Equation (3) appears as a two-sided eventual comparison and its positive-lower-bound equivalence. The topological criterion uses sequential compactness in the parameter space and identifies the operational reachable supremum with the explicit face supremum. [Math report](2026-11-30-nig-math-report.md)

## Status and effort

Times are approximate active work, including drafting and Lean debugging. The rows round overlapping integration work separately.

| Target | Checked result | Effort |
| --- | --- | --- |
| 1 | Unit mass for the inverse Gaussian mixing law and equality with the NIG Laplace-integral density. | About 8 minutes |
| 2 | Bounded-shape collapse, the competing-rate test, all one-third offset and orientation exclusions, and the maximized half-mass coefficient. | About 20 minutes |
| 3 | Extraction of a positive normal curvature and finite center, and elimination of the large-shape and small-scale noncompetitive sectors. | About 13 minutes |
| 4 | Exhaustive subsequences on nonconstant samples, including critical and supercritical ties. | About 14 minutes |
| 5 | Necessity and sufficiency of the strict mass tests, compact strict superlevels, reachability of the face envelopes, and the exact attainment rule. | About 14 minutes |

The five targets are covered within the written proof's scope. The delivered statements concern pointwise regular density limits, pointwise vanishing away from concentrating atoms, and joint likelihoods. Uniqueness, hold masks other than all free, density convergence in stronger metrics, weak closure, and item 7 remain outside this report.

## Verification

The final `lake build` completed successfully with **9362 jobs** and all eight new modules temporarily imported by the library root. Lean emitted lint warnings, including whitespace, line length, and flexible-tactic suggestions. The new modules contain no proof placeholders or added axioms. The temporary imports were removed and `git diff --exit-code dev/lean/UnivariateML.lean` passed. Checks ran from `dev/lean/` through the requested CPU wrapper with `LEAN_NUM_THREADS=1`.

## Lean statements

The statements below are copied from the checked modules. Names are qualified by their module namespace. The comparison theorem uses `bestBoundary` for the supremum of finite reachable escaping likelihoods with zero included. The separate `FaceValue` predicate enumerates regular-face products and the critical atom envelopes. The first-pass positivity and path lemmas used by the proofs remain in their original modules.

### 1. Mixture identity

#### `UnivariateML.NIG2Mixture.mixingLaw_probability`

The inverse Gaussian variance measure has mass one. [NIG2Mixture.lean](../../lean/UnivariateML/Family/NIG2Mixture.lean#L358)

```lean
theorem mixingLaw_probability {δ γ : ℝ} (hd : 0 < δ) (hg : 0 < γ) :
    IsProbabilityMeasure (mixingLaw δ γ)
```

#### `UnivariateML.NIG2Mixture.gaussianMixture_eq_density`

The tilted Gaussian mixture with the inverse Gaussian variance has exactly the Laplace-integral density of the first-pass NIG modules. [NIG2Mixture.lean](../../lean/UnivariateML/Family/NIG2Mixture.lean#L372)

```lean
theorem gaussianMixture_eq_density {α β δ : ℝ} (hd : 0 < δ) (hβ : |β| < α) (y : ℝ) :
    NIGNormal.gaussianMixture (mixingLaw δ (√(α^2-β^2))) β y = density α β δ y
```

### 2. Concentrating traces and contact envelopes

#### `UnivariateML.NIG2Contact.pathWeight_comparable`

Along a large-shape collapse, the exact joint likelihood is eventually between two positive constant multiples of the path weight in equation (3). [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L124)

```lean
theorem pathWeight_comparable {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z : ℝ}
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    ∃ c C : ℝ, 0 < c ∧ 0 < C ∧ ∀ᶠ k in l,
      c*pathWeight x z (α k) (β k) (δ k) (μ k) ≤ likelihood x (α k) (β k) (δ k) (μ k) ∧
      likelihood x (α k) (β k) (δ k) (μ k) ≤ C*pathWeight x z (α k) (β k) (δ k) (μ k)
```

#### `UnivariateML.NIG2Contact.competitive_iff_pathWeight`

The competitive-path test in equation (3) in eventual lower-bound form. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L182)

```lean
theorem competitive_iff_pathWeight {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z : ℝ}
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    (∃ ε > (0:ℝ), ∀ᶠ k in l, ε ≤ likelihood x (α k) (β k) (δ k) (μ k)) ↔
      ∃ ε > (0:ℝ), ∀ᶠ k in l, ε ≤ pathWeight x z (α k) (β k) (δ k) (μ k)
```

#### `UnivariateML.NIG2Contact.bounded_shape_subcritical_vanishes`

Below half mass, bounded-shape small-scale traces tend to zero, including when the limiting location is absent from the data. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L201)

```lean
theorem bounded_shape_subcritical_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {a b z : ℝ}
    (hm : 2*NIGCollapse.multiplicity x z < n) (ha : 0 ≤ a)
    (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 b))
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Contact.half_contact_limit_le`

Every limit at the half-mass contact is bounded by the zero-offset value at the limiting shape and tilt. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L260)

```lean
theorem half_contact_limit_le {ι : Type*} {l : Filter ι} [NeBot l] {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {a b z L : ℝ}
    (hm : n = 2*NIGCollapse.multiplicity x z) (ha : 0 ≤ a)
    (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 b))
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k)
    (hL : Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 L)) :
    L ≤ (1/π)^(NIGCollapse.multiplicity x z)*
      ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), remoteHalf a b (x i-z)
```

#### `UnivariateML.NIG2Contact.half_remote_best_tilt`

At fixed limiting shape, the maximizing tilt for the half-contact remote product is the signed boundary determined by the sum of remote residuals. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L277)

```lean
theorem half_remote_best_tilt {n : ℕ} (x : Fin n → ℝ) (z : ℝ) {a b : ℝ}
    (ha : 0 ≤ a) (hb : |b| ≤ a) :
    let J := univ.filter (fun i ↦ x i ≠ z)
    let S := ∑ i ∈ J, (x i-z)
    let b₀ := if 0 ≤ S then a else -a
    |b₀| ≤ a ∧
      (∏ i ∈ J, remoteHalf a b (x i-z)) ≤ ∏ i ∈ J, remoteHalf a b₀ (x i-z)
```

#### `UnivariateML.NIG2Contact.large_shape_no_atom_vanishes`

When there is no atom at the limiting location, the large-shape, vanishing-`h` collapse gives zero joint likelihood. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L444)

```lean
theorem large_shape_no_atom_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) (hn : 0 < n) {α β δ μ : ι → ℝ} {z : ℝ}
    (hm : ∀ i, x i ≠ z) (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0))
    (hμ : Tendsto μ l (𝓝 z)) (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Contact.small_a_subcritical_vanishes`

At or below one third mass, the `a → 0` sector has vanishing likelihood provided there is a remote observation. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L497)

```lean
theorem small_a_subcritical_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z : ℝ}
    (hm : 3*NIGCollapse.multiplicity x z ≤ n)
    (hn : NIGCollapse.multiplicity x z < n)
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0))
    (hμ : Tendsto μ l (𝓝 z)) (ha : Tendsto (fun k ↦ α k*δ k) l (𝓝 0))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Contact.finite_a_escaping_offset_vanishes`

A finite positive limiting `a` cannot sustain a contact when the absolute offset in scale units diverges. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L568)

```lean
theorem finite_a_escaping_offset_vanishes {ι : Type*} {l : Filter ι}
    {α β δ y : ι → ℝ} {a₀ : ℝ}
    (ha : Tendsto (fun k ↦ α k*δ k) l (𝓝 a₀))
    (hu : Tendsto (fun k ↦ |y k/δ k|) l atTop)
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ α k*(δ k)^2*density (α k) (β k) (δ k) (y k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Contact.large_a_zero_offset_vanishes`

At bounded `t`, a zero offset in `h` units has zero normalized contact when `a` diverges. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L614)

```lean
theorem large_a_zero_offset_vanishes {ι : Type*} {l : Filter ι}
    {α δ t y : ι → ℝ} {T : ℝ}
    (ha : Tendsto (fun k ↦ α k*δ k) l atTop)
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (ht : Tendsto t l (𝓝 T))
    (hw : Tendsto (fun k ↦ y k/(α k*(δ k)^2)) l (𝓝 0))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |α k-t k| < α k) :
    Tendsto (fun k ↦ α k*(δ k)^2*density (α k) (α k-t k) (δ k) (y k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Contact.large_a_negative_offset_vanishes`

At bounded `t`, a finite negative offset in `h` units is on the wrong side and has zero normalized contact when `a` diverges. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L647)

```lean
theorem large_a_negative_offset_vanishes {ι : Type*} {l : Filter ι}
    {α δ t y : ι → ℝ} {T w : ℝ} (hw₀ : w < 0)
    (ha : Tendsto (fun k ↦ α k*δ k) l atTop)
    (hα : Tendsto α l atTop)
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (ht : Tendsto t l (𝓝 T))
    (hw : Tendsto (fun k ↦ y k/(α k*(δ k)^2)) l (𝓝 w))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |α k-t k| < α k) :
    Tendsto (fun k ↦ α k*(δ k)^2*density (α k) (α k-t k) (δ k) (y k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Contact.bounded_rate_subcritical_vanishes`

In the large-shape small-scale collapse with bounded rate, a mass strictly below one third gives zero likelihood. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L830)

```lean
theorem bounded_rate_subcritical_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z T : ℝ}
    (hm : 3*NIGCollapse.multiplicity x z < n)
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0))
    (hμ : Tendsto μ l (𝓝 z)) (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (ht : ∀ᶠ k in l, α k-|β k| ≤ T)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Contact.exploding_rate_subcritical_vanishes`

In the large-shape small-scale chart, an exploding rate forces zero likelihood at and below one third mass. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L880)

```lean
theorem exploding_rate_subcritical_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z : ℝ} {i : Fin n}
    (hi : x i ≠ z) (hm : 3*NIGCollapse.multiplicity x z ≤ n)
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0))
    (hμ : Tendsto μ l (𝓝 z)) (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (ht : Tendsto (fun k ↦ α k-|β k|) l atTop)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Contact.wrong_side_subcritical_vanishes`

A remote observation on the wrong side forces zero likelihood when the contact has at most half the sample mass, even for a very fast scale collapse. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L954)

```lean
theorem wrong_side_subcritical_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z : ℝ} {i : Fin n}
    (hi : x i ≠ z) (hm : 2*NIGCollapse.multiplicity x z ≤ n)
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0))
    (hμ : Tendsto μ l (𝓝 z))
    (hside : ∀ᶠ k in l, β k*(x i-μ k) ≤ 0)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Contact.large_a_escaping_offset_vanishes`

An offset diverging in absolute value in the `h` chart has zero normalized contact. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L1049)

```lean
theorem large_a_escaping_offset_vanishes {ι : Type*} {l : Filter ι}
    {α β δ y : ι → ℝ}
    (hw : Tendsto (fun k ↦ |y k/(α k*(δ k)^2)|) l atTop)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ α k*(δ k)^2*density (α k) (β k) (δ k) (y k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Contact.bounded_shape_collapse_normalized`

The normalized bounded-shape collapse likelihood in equation (2), valid at any atom multiplicity and without bounding the scaled offset. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L1304)

```lean
theorem bounded_shape_collapse_normalized {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {a b z : ℝ} (ha : 0 ≤ a)
    (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 b))
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    let m := NIGCollapse.multiplicity x z
    Tendsto (fun k ↦ (δ k)^m*(1+((z-μ k)/δ k)^2)^m*
      likelihood x (α k) (β k) (δ k) (μ k)/(δ k)^(n-m)) l
      (𝓝 ((1/π)^m*∏ i ∈ univ.filter (fun i ↦ x i ≠ z), remoteHalf a b (x i-z)))
```

#### `UnivariateML.NIG2Contact.concentrating_density_vanishes_away`

In either concentrating chart every point away from the limiting atom has vanishing density. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L1355)

```lean
theorem concentrating_density_vanishes_away {ι : Type*} {l : Filter ι}
    {α β δ μ : ι → ℝ} {x z : ℝ} (hx : x ≠ z)
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k)
    (hchart : (∃ a ≥ 0, ∃ b : ℝ, Tendsto α l (𝓝 a) ∧ Tendsto β l (𝓝 b)) ∨
      (Tendsto α l atTop ∧ Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))) :
    Tendsto (fun k ↦ density (α k) (β k) (δ k) (x-μ k)) l (𝓝 0)
```

#### `UnivariateML.NIG2HalfProfile.ratio_eq_K0_div_K1`

The ratio in the half-contact score is the Bessel ratio at positive shape. [NIG2HalfProfile.lean](../../lean/UnivariateML/Generic/NIG2HalfProfile.lean#L29)

```lean
theorem ratio_eq_K0_div_K1 {z : ℝ} (hz : 0 < z) : ratio z = K0 z/K1 z
```

#### `UnivariateML.NIG2HalfProfile.ratio_strict`

The Bessel ratio rises strictly from zero on the nonnegative half-line. [NIG2HalfProfile.lean](../../lean/UnivariateML/Generic/NIG2HalfProfile.lean#L51)

```lean
theorem ratio_strict : StrictMonoOn ratio (Ici 0)
```

#### `UnivariateML.NIG2HalfProfile.ratio_tendsto_one`

The ratio converges to one at infinite shape. [NIG2HalfProfile.lean](../../lean/UnivariateML/Generic/NIG2HalfProfile.lean#L62)

```lean
theorem ratio_tendsto_one : Tendsto ratio atTop (𝓝 1)
```

#### `UnivariateML.NIG2HalfProfile.logProfile_hasDerivAt`

The log derivative is the score from the written half-contact proof. [NIG2HalfProfile.lean](../../lean/UnivariateML/Generic/NIG2HalfProfile.lean#L102)

```lean
theorem logProfile_hasDerivAt {I : Type*} (J : Finset I) (d : I → ℝ) (S : ℝ)
    (hd : ∀ i ∈ J, 0 < d i) {a : ℝ} (ha : 0 < a) :
    HasDerivAt (logProfile J d S) (score J d S a) a
```

#### `UnivariateML.NIG2HalfProfile.endpoint_is_strict_max`

When the signed remote sum is zero, the half-contact scalar shape maximum is uniquely at the Cauchy endpoint. [NIG2HalfProfile.lean](../../lean/UnivariateML/Generic/NIG2HalfProfile.lean#L145)

```lean
theorem endpoint_is_strict_max {I : Type*} {J : Finset I} (hJ : J.Nonempty)
    (d : I → ℝ) (hd : ∀ i ∈ J, 0 < d i) {a : ℝ} (ha : 0 < a) :
    logProfile J d 0 a < logProfile J d 0 0
```

#### `UnivariateML.NIG2HalfProfile.root_is_strict_max`

On an interior half-mass atom with nonzero signed remote sum, the unique positive score root strictly maximizes the scalar shape profile. [NIG2HalfProfile.lean](../../lean/UnivariateML/Generic/NIG2HalfProfile.lean#L159)

```lean
theorem root_is_strict_max {I : Type*} {J : Finset I} (hJ : J.Nonempty)
    (d : I → ℝ) (hd : ∀ i ∈ J, 0 < d i) {S : ℝ}
    (hS : 0 < S) (hgap : S < ∑ i ∈ J, d i) :
    ∃ a > 0, score J d S a = 0 ∧
      (∀ b > 0, score J d S b = 0 → b = a) ∧
      ∀ b ≥ 0, b ≠ a → logProfile J d S b < logProfile J d S a
```

#### `UnivariateML.NIG2HalfProfile.remote_product_eq_profile`

The sign-optimized remote product equals its Cauchy value multiplied by the exponential of the scalar log profile. [NIG2HalfProfile.lean](../../lean/UnivariateML/Generic/NIG2HalfProfile.lean#L203)

```lean
theorem remote_product_eq_profile {I : Type*} (J : Finset I) (y : I → ℝ)
    {a : ℝ} (ha : 0 ≤ a) :
    let S := ∑ i ∈ J, y i
    let b := if 0 ≤ S then a else -a
    (∏ i ∈ J, scaled (a*|y i|)/(π*|y i|^2)*exp (-(a*|y i|-b*y i))) =
      (∏ i ∈ J, 1/(π*|y i|^2))*exp (logProfile J (fun i ↦ |y i|) |S| a)
```

#### `UnivariateML.NIG2HalfProfile.signed_sum_lt_distance_sum`

Remote observations on both sides of the atom give the strict gap needed for the score to have a negative limit. [NIG2HalfProfile.lean](../../lean/UnivariateML/Generic/NIG2HalfProfile.lean#L239)

```lean
theorem signed_sum_lt_distance_sum {I : Type*} {J : Finset I}
    (y : I → ℝ) (hneg : ∃ i ∈ J, y i < 0) (hpos : ∃ i ∈ J, 0 < y i) :
    |∑ i ∈ J, y i| < ∑ i ∈ J, |y i|
```

#### `UnivariateML.NIG2Boundary.half_envelope_max`

The all-free interior half-mass coefficient attains its envelope at the Cauchy endpoint when the signed sum vanishes, or at the unique positive score root and its maximizing tilt otherwise. [NIG2Boundary.lean](../../lean/UnivariateML/Family/NIG2Boundary.lean#L322)

```lean
theorem half_envelope_max {n : ℕ} (x : Fin n → ℝ) (z : ℝ)
    (hleft : ∃ i, x i < z) (hright : ∃ i, z < x i) :
    let J := univ.filter (fun i ↦ x i ≠ z)
    let y i := x i-z
    let S := ∑ i ∈ J, y i
    let d i := |y i|
    ∃ a ≥ 0,
      (if S = 0 then a = 0 else 0 < a ∧
        NIG2HalfProfile.score J d |S| a = 0 ∧
          ∀ b > 0, NIG2HalfProfile.score J d |S| b = 0 → b = a) ∧
      ∀ A B : ℝ, 0 ≤ A → |B| ≤ A →
        halfValue x z A B ≤ halfValue x z a (if 0 ≤ S then a else -a)
```

### 3. Nondegenerate traces and side-chart exclusions

#### `UnivariateML.NIG2Regular.vanishing_curvature_vanishes`

Vanishing curvature in the escaping-radius chart forces zero likelihood. [NIG2Regular.lean](../../lean/UnivariateML/Family/NIG2Regular.lean#L192)

```lean
theorem vanishing_curvature_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) (hn : 0 < n) {α β δ μ : ι → ℝ}
    (hQ : Tendsto (fun k ↦ q (δ k) (μ k)) l atTop)
    (hκ : Tendsto (fun k ↦ α k*(δ k)^2/(q (δ k) (μ k))^3) l (𝓝 0))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Regular.exploding_curvature_vanishes`

Exploding curvature in the escaping-radius chart forces zero likelihood on every nonconstant sample. [NIG2Regular.lean](../../lean/UnivariateML/Family/NIG2Regular.lean#L217)

```lean
theorem exploding_curvature_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) {α β δ μ : ι → ℝ}
    (hQ : Tendsto (fun k ↦ q (δ k) (μ k)) l atTop)
    (hκ : Tendsto (fun k ↦ α k*(δ k)^2/(q (δ k) (μ k))^3) l atTop)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Regular.competitive_center_bounded`

Positive limiting curvature and a positive lower likelihood bound force the NIG center to stay in a bounded interval when the radius diverges. [NIG2Regular.lean](../../lean/UnivariateML/Family/NIG2Regular.lean#L347)

```lean
theorem competitive_center_bounded {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) (i : Fin n) {α β δ μ : ι → ℝ} {κ₀ ε : ℝ}
    (he : 0 < ε) (hk₀ : 0 < κ₀)
    (hQ : Tendsto (fun k ↦ q (δ k) (μ k)) l atTop)
    (hκ : Tendsto (fun k ↦ α k*(δ k)^2/(q (δ k) (μ k))^3) l (𝓝 κ₀))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k)
    (hL : ∀ᶠ k in l, ε ≤ likelihood x (α k) (β k) (δ k) (μ k)) :
    ∃ M > 0, ∀ᶠ k in l, |μ k+δ k*β k/√((α k)^2-(β k)^2)| ≤ M
```

#### `UnivariateML.NIG2Regular.competitive_escaping_radius_normal`

Every competitive, diverging-radius sequence on nonconstant data has a subsequence converging pointwise to a normal density with finite center and strictly positive curvature. [NIG2Regular.lean](../../lean/UnivariateML/Family/NIG2Regular.lean#L422)

```lean
theorem competitive_escaping_radius_normal {n : ℕ}
    (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) {α β δ μ : ℕ → ℝ} {ε : ℝ}
    (he : 0 < ε)
    (hQ : Tendsto (fun k ↦ q (δ k) (μ k)) atTop atTop)
    (hp : ∀ᶠ k in atTop, 0 < δ k ∧ |β k| < α k)
    (hL : ∀ᶠ k in atTop, ε ≤ likelihood x (α k) (β k) (δ k) (μ k)) :
    ∃ κ > 0, ∃ c : ℝ, ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ∀ u : ℝ, Tendsto (fun k ↦ density (α (φ k)) (β (φ k)) (δ (φ k)) (u-μ (φ k)))
        atTop (𝓝 (√(κ/(2*π))*exp (-(κ*(u-c)^2/2))))
```

#### `UnivariateML.NIG2Regular.bounded_radius_exploding_shape_vanishes`

At bounded radius and scale bounded away from zero, exploding shape forces zero joint likelihood on every nonconstant sample. [NIG2Regular.lean](../../lean/UnivariateML/Family/NIG2Regular.lean#L481)

```lean
theorem bounded_radius_exploding_shape_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) {α β δ μ : ι → ℝ}
    {d M : ℝ} (hd : 0 < d) (hM : 0 < M)
    (hQ : ∀ᶠ k in l, q (δ k) (μ k) ≤ M)
    (hδ : ∀ᶠ k in l, d ≤ δ k)
    (hα : Tendsto α l atTop)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Contact.exponent_side_bounds`

The two lower bounds on the penalty in the small-scale chart. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L326)

```lean
theorem exponent_side_bounds {α β δ : ℝ} (hd : 0 < δ) (hb : |β| < α) (y : ℝ) :
    let h := α*δ^2
    let t := α-|β|
    t*|y|-√(2*h*t) ≤ exponent α β δ y ∧
      h/(2*q δ y)-√(2*h*t) ≤ exponent α β δ y
```

#### `UnivariateML.NIG2Contact.density_uniform_height`

A polynomial form of the uniform height bound. Its power two suffices for exclusions by an exponential penalty. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L365)

```lean
theorem density_uniform_height {α β δ : ℝ} (hd : 0 < δ) (hb : |β| < α) (y : ℝ) :
    density α β δ y ≤
      (128*max (π⁻¹) (√(2*π))⁻¹)*(1+√(2*(α*δ^2)*(α-|β|)))^2/(α*δ^2)
```

#### `UnivariateML.NIG2Contact.exploding_h_bounded_ratio_vanishes`

At bounded scale and location, exploding `h` with bounded `t/h` forces zero joint likelihood by the curvature bound. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L1177)

```lean
theorem exploding_h_bounded_ratio_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) {α β δ μ : ι → ℝ} {M T : ℝ}
    (hM : 0 < M) (hT : 0 ≤ T)
    (hbounded : ∀ᶠ k in l, δ k ≤ M ∧ |μ k| ≤ M)
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l atTop)
    (ht : ∀ᶠ k in l, (α k-|β k|)/(α k*(δ k)^2) ≤ T)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0)
```

#### `UnivariateML.NIG2Contact.exploding_rate_ratio_vanishes`

If `h` stays bounded below and `t/h` diverges, the observation away from the location forces zero joint likelihood. [NIG2Contact.lean](../../lean/UnivariateML/Family/NIG2Contact.lean#L1231)

```lean
theorem exploding_rate_ratio_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) {α β δ μ : ι → ℝ} {h₀ : ℝ}
    (hh₀ : 0 < h₀) (hh : ∀ᶠ k in l, h₀ ≤ α k*(δ k)^2)
    (ht : Tendsto (fun k ↦ (α k-|β k|)/(α k*(δ k)^2)) l atTop)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0)
```

### 4. Exhaustive escaping subsequences

#### `UnivariateML.NIG2Escape.all_competitive_escape_subsequence`

Exhaustive competitive escaping subsequences on nonconstant samples. Supercritical collapses carry the exact rescaled likelihood or path test, and have a possibly infinite joint likelihood limit. [NIG2Escape.lean](../../lean/UnivariateML/Family/NIG2Escape.lean#L803)

```lean
theorem all_competitive_escape_subsequence {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) {u : ℕ → Param} {ε : ℝ} (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k)) (hescape : escaping u) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ L > 0, Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) ∧ Trace x (u ∘ φ) L) ∨
        ∃ L : EReal, (ε : EReal) ≤ L ∧
          Tendsto (fun k ↦ (joint x (u (φ k)) : EReal)) atTop (𝓝 L) ∧ ExcessTrace x (u ∘ φ))
```

#### `UnivariateML.NIG2Escape.competitive_escape_subsequence`

When neither strict mass test fires, every competitive escaping subsequence can be refined to a finite trace. [NIG2Escape.lean](../../lean/UnivariateML/Family/NIG2Escape.lean#L821)

```lean
theorem competitive_escape_subsequence {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) (hsafe : massSafe x) {u : ℕ → Param} {ε : ℝ} (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k)) (hescape : escaping u) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ L > 0,
      Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) ∧ Trace x (u ∘ φ) L
```

The `Trace` payload records pointwise normal, closed-cone and side limits. A half-contact includes a finite offset and the resulting joint likelihood, and a one-third contact includes a bounded rate, the selected offset chart and the sharp upper bound. The `ExcessTrace` payload identifies a strict mass excess and retains the corresponding normalization or path test. [Trace definitions](../../lean/UnivariateML/Family/NIG2Escape.lean)

### 5. Mass tests, compactness, and attainment

#### `UnivariateML.NIG2Escape.massSafe_iff_extreme_and_interior`

The mass-safe condition uses one third at extremes and one half at interior atoms. [NIG2Escape.lean](../../lean/UnivariateML/Family/NIG2Escape.lean#L47)

```lean
theorem massSafe_iff_extreme_and_interior {n : ℕ} (x : Fin n → ℝ) :
    massSafe x ↔
      (∀ z, extreme x z → 3*NIGCollapse.multiplicity x z ≤ n) ∧
        ∀ z, ¬ extreme x z → 2*NIGCollapse.multiplicity x z ≤ n
```

#### `UnivariateML.NIG2SequentialCompactness.bddAbove_of_finiteCompetitiveEscapes`

A continuous likelihood with finite competitive escapes is bounded above on its feasible set. [NIG2SequentialCompactness.lean](../../lean/UnivariateML/Generic/NIG2SequentialCompactness.lean#L52)

```lean
theorem bddAbove_of_finiteCompetitiveEscapes {L : Θ → ℝ} {D : Set Θ}
    (hL : ContinuousOn L D) (hescape : finiteCompetitiveEscapes L D) :
    BddAbove (L '' D)
```

#### `UnivariateML.NIG2SequentialCompactness.boundary_le_sup`

The best reachable boundary likelihood is at most the feasible supremum. [NIG2SequentialCompactness.lean](../../lean/UnivariateML/Generic/NIG2SequentialCompactness.lean#L79)

```lean
theorem boundary_le_sup {L : Θ → ℝ} {D : Set Θ} (hB : BddAbove (L '' D))
    (h₀ : 0 ≤ sSup (L '' D)) :
    sSup (boundaryValues L D) ≤ sSup (L '' D)
```

#### `UnivariateML.NIG2SequentialCompactness.boundary_bddAbove`

A bounded feasible likelihood has a bounded set of finite boundary values. [NIG2SequentialCompactness.lean](../../lean/UnivariateML/Generic/NIG2SequentialCompactness.lean#L90)

```lean
theorem boundary_bddAbove {L : Θ → ℝ} {D : Set Θ} (hB : BddAbove (L '' D)) :
    BddAbove (boundaryValues L D)
```

#### `UnivariateML.NIG2SequentialCompactness.strict_superlevel_compact`

Every strict superlevel above the reachable boundary supremum is compact when competitive escaping likelihoods have finite subsequences. [NIG2SequentialCompactness.lean](../../lean/UnivariateML/Generic/NIG2SequentialCompactness.lean#L103)

```lean
theorem strict_superlevel_compact [PseudoMetrizableSpace Θ] {L : Θ → ℝ} {D : Set Θ}
    (hL : ContinuousOn L D) (hescape : finiteCompetitiveEscapes L D)
    {c : ℝ} (hc : sSup (boundaryValues L D) < c) :
    IsCompact {p ∈ D | c ≤ L p}
```

#### `UnivariateML.NIG2Criterion.joint_continuousOn`

The joint density is continuous everywhere in the open parameter cone. [NIG2Criterion.lean](../../lean/UnivariateML/Family/NIG2Criterion.lean#L49)

```lean
theorem joint_continuousOn {n : ℕ} (x : Fin n → ℝ) : ContinuousOn (joint x) feasible
```

#### `UnivariateML.NIG2Criterion.bounded_iff_massSafe`

The two strict mass tests are necessary and sufficient for unboundedness on nonconstant data. [NIG2Criterion.lean](../../lean/UnivariateML/Family/NIG2Criterion.lean#L102)

```lean
theorem bounded_iff_massSafe {n : ℕ} (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) :
    BddAbove (joint x '' feasible) ↔ massSafe x
```

#### `UnivariateML.NIG2Criterion.nonempty_bounded_iff_massSafe`

The strict mass tests cover all nonempty samples, including the constant case in which every observation belongs to one atom. [NIG2Criterion.lean](../../lean/UnivariateML/Family/NIG2Criterion.lean#L113)

```lean
theorem nonempty_bounded_iff_massSafe {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    BddAbove (joint x '' feasible) ↔ massSafe x
```

#### `UnivariateML.NIG2Criterion.strict_superlevel_compact`

Every strict superlevel above the best reachable boundary value is compact when the two strict mass tests both fail. [NIG2Criterion.lean](../../lean/UnivariateML/Family/NIG2Criterion.lean#L131)

```lean
theorem strict_superlevel_compact {n : ℕ} (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j)
    (hm : massSafe x) {c : ℝ} (hc : bestBoundary x < c) :
    IsCompact {p ∈ feasible | c ≤ joint x p}
```

#### `UnivariateML.NIG2Criterion.attainment_iff`

The joint maximum exists precisely when neither strict mass test fires and a finite feasible parameter reaches the best boundary value. [NIG2Criterion.lean](../../lean/UnivariateML/Family/NIG2Criterion.lean#L139)

```lean
theorem attainment_iff {n : ℕ} (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) :
    (∃ p ∈ feasible, IsMaxOn (joint x) feasible p) ↔
      massSafe x ∧ ∃ p ∈ feasible, bestBoundary x ≤ joint x p
```

#### `UnivariateML.NIG2Boundary.face_reachable`

The normal, closed-cone regular, side and contact envelope values listed by the escape theorem are reachable by admissible sequences. [NIG2Boundary.lean](../../lean/UnivariateML/Family/NIG2Boundary.lean#L254)

```lean
theorem face_reachable {n : ℕ} (x : Fin n → ℝ) {v : ℝ} (hv : FaceValue x v) :
    v ∈ boundaryValues (joint x) feasible
```

#### `UnivariateML.NIG2Boundary.bestBoundary_eq_face_sup`

The best reachable boundary value is the supremum of the explicit normal, Cauchy, skew-Cauchy, inverse Gaussian, Lévy and critical contact values. [NIG2Boundary.lean](../../lean/UnivariateML/Family/NIG2Boundary.lean#L280)

```lean
theorem bestBoundary_eq_face_sup {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) (hm : massSafe x) :
    bestBoundary x = sSup {v | FaceValue x v}
```

#### `UnivariateML.NIG2Boundary.attainment_iff_face_sup`

The attainment criterion expressed directly in terms of the explicit boundary envelopes. [NIG2Boundary.lean](../../lean/UnivariateML/Family/NIG2Boundary.lean#L308)

```lean
theorem attainment_iff_face_sup {n : ℕ} (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) :
    (∃ p ∈ feasible, IsMaxOn (joint x) feasible p) ↔
      massSafe x ∧ ∃ p ∈ feasible, sSup {v | FaceValue x v} ≤ joint x p
```
