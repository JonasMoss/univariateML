# All-free NIG attainment, escapes, and uniqueness in Lean

TASK-601.8 · 2026-12-01 · Base `b35be9ea`

The three main all-free claims in `proofs.csv` have public Lean statements. The attainment iff covers every nonempty sample. The failure theorem joins the strict mass rule, detailed competitive traces, reachability, and strict improvement of the losing faces. Any two feasible global maximizers coincide almost everywhere on each positive-count stratum with at least nine levels. The explicit 2,002-point distinct symmetric sample has two different reflected global maximizers.

## Scope and proof choices

| Atlas row | Main Lean declaration |
| --- | --- |
| `nig,,criterion` | `NIG3Criterion.attainment_iff_reduced_face_sup` |
| `nig,,failure` | `NIG3Failure.failure_classification` |
| `nig,,uniqueness` | `NIG3Uniqueness.all_free_uniqueness`, with `ae_joint_unique` for jointly absolutely continuous sampling |

- **Criterion.** The right-hand side compares a feasible joint likelihood with the supremum over normal values, both orientations of positive-rate threshold IG, and the eligible half- and third-contact envelopes. Zero is included as a convention. The full reachable boundary supremum can include the omitted values. To prove the reduced comparison is sufficient, a maximizing sequence above the witness either has a feasible subsequential limit or has a competitive trace. Retained traces are bounded by the witness, and a losing trace admits a strict improvement, which contradicts convergence to the feasible supremum. Mass safety excludes the constant case on the right, and any finite maximum implies boundedness on the left.
- **Failure.** The strict-mass iff is over all nonempty samples. The classification is over nonconstant competitive escaping sequences. The normal constructor exposes the divergent radius, curvature, and finite center. The positive-scale constructor exposes the limiting shape, tilt, scale, and location. It covers Cauchy at zero shape and skew-Cauchy otherwise. The side constructor exposes divergent shape, vanishing scale, finite threshold, positive limiting `αδ²`, limiting rate, and eventual orientation. Rate zero gives Lévy. The third-contact constructor includes the exact products in both offset charts with the eventual tilt sign. The excess trace carries the previous normalized limit or path-weight test and can have a finite or infinite competitive subsequential limit. Reachability includes the sharp contact envelopes and inherits the inserted zero convention. The regular-limit scope is pointwise density and joint likelihood.
- **Counterexample.** The proof uses the source's sample and feasible parameter `(10, 999/100, 1/100, -1)`. The centered Gaussian mixture gives the fixed-point bound. Each inner pair's likelihood at the witness exceeds `1/10` and its outer pair exceeds `(1/3)^240`. The resulting witness exceeds `(3/40)^1001`. The fixed-point and normal likelihoods are at most `(1/15)^1001`. For each IG orientation, completing the square in the rate, profiling the remaining scale bound, and applying weighted AM–GM to the outer pair give the upper bound `(3/40)^1001`. The comparisons use exact rational inequalities and proved bounds for the Bessel prefactor, exponential and π. The strict mass inequalities discard all critical contacts. Attainment and reflection then give the pair of maximizers.
- **Almost-everywhere uniqueness.** The scaled Bessel integral extends holomorphically to the right half-plane by differentiation under a dominated integral. For parameter identification, equality of spatial scores makes the log densities differ by a constant. The leading log-density expansions at both tails identify shape and tilt from their slopes and location from the difference of the constant terms. A strictly decreasing scale comparison at the common location then identifies scale. This replaces the written differentiated second-order score expansion. The analytic-incidence lemma supplies the `E₀` argument with eight pair coordinates. For the `E₁` role the proof uses the compact-envelope Rademacher argument in `UniqueAE`, as also indicated by the written report. It excludes unequal sample scores for ties among global winners almost everywhere. The broader Sard/Fubini null-set statement for all equal-value stationary pairs remains unformalized. The resulting uniqueness theorem compares every pair of global maximizers and also transfers from Lebesgue measure to a jointly absolutely continuous sample law.

I found no discrepancy in the three claim statements. The proof choices above change the route to the global uniqueness and quantitative bounds. The atlas, dossiers, hold masks, and earlier Lean modules are outside this patch. The proof of the enriched escape trace reuses public asymptotic and contact results and repeats parts of the second-pass subsequence selection because the regular chart witnesses were private.

## Effort and verification

Approximate active effort by target, with overlapping integration work counted in both relevant rows.

| Target | Effort |
| --- | --- |
| Reduced all-sample criterion | About 4 minutes |
| Joined failure statement and detailed traces | About 8 minutes |
| Reflection, exact comparisons, and explicit counterexample | About 12 minutes |
| Analyticity, score identification, and almost-everywhere uniqueness | About 11 minutes |

The final `lake build` completed successfully with **9382 jobs** with every new module temporarily imported. Individual module checks and the build used the requested CPU wrapper and `LEAN_NUM_THREADS=1` from `dev/lean/`. The build emitted lint warnings, including whitespace, line length, and flexible-tactic suggestions. The temporary imports were removed and `git diff --exit-code dev/lean/UnivariateML.lean` passed. The new declarations contain no proof placeholders or added axioms. The timed reflection and rational-comparison module check took 20.38 seconds and peaked at 2,013,452 kB RSS. No numerical search runs in the Lean kernel.

## Lean statements

The names below are qualified by their declaration namespaces. The source links give the proof and surrounding definitions.

### Criterion

#### `UnivariateML.NIG3Criterion.attainment_iff_reduced_face_sup`

Attainment holds exactly when the sample is mass safe and a feasible likelihood reaches the retained-face supremum. [Lean source](../../lean/UnivariateML/Family/NIG3Criterion.lean#L126)

~~~lean
theorem attainment_iff_reduced_face_sup {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    (∃ p ∈ feasible, IsMaxOn (joint x) feasible p) ↔
      massSafe x ∧ ∃ p ∈ feasible, sSup {v | RetainedFace x v} ≤ joint x p
~~~

#### `UnivariateML.NIG3Criterion.bounded_shape_excluded`

Every Cauchy or skew-Cauchy boundary tuple has a strictly higher finite feasible likelihood. [Lean source](../../lean/UnivariateML/Family/NIG3Criterion.lean#L36)

~~~lean
theorem bounded_shape_excluded {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {a b d z : ℝ} (ha : 0 ≤ a) (hb : |b| = a) (hd : 0 < d) :
    ∃ p ∈ feasible, likelihood x a b d z < joint x p
~~~

#### `UnivariateML.NIG3Criterion.levy_excluded`

Each oriented Lévy value has a strictly higher finite feasible likelihood. [Lean source](../../lean/UnivariateML/Family/NIG3Criterion.lean#L60)

~~~lean
theorem levy_excluded {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {s h z : ℝ} (hs : s = 1 ∨ s = -1) (hh : 0 < h) :
    ∃ p ∈ feasible, (∏ i, NIGFaces.igDensity h 0 (s*(x i-z))) < joint x p
~~~

### Detailed failure and reachability

#### `UnivariateML.NIG3Failure.failure_classification`

A single statement gives the mass iff, competitive subsequences, face reachability and strict improvement. [Lean source](../../lean/UnivariateML/Family/NIG3Failure.lean#L856)

~~~lean
theorem failure_classification {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    (¬ BddAbove (joint x '' feasible) ↔
      (∃ z, ∀ i, x i = z) ∨
      (∃ z, extreme x z ∧ n < 3*multiplicity x z) ∨
      (∃ z, ¬ extreme x z ∧ n < 2*multiplicity x z)) ∧
    (∀ i j : Fin n, x i < x j →
      ∀ (u : ℕ → Param) (ε : ℝ), 0 < ε →
        (∀ᶠ k in atTop, u k ∈ feasible) →
        (∀ᶠ k in atTop, ε ≤ joint x (u k)) → escaping u →
        ∃ φ : ℕ → ℕ, StrictMono φ ∧
          ((∃ L > 0, Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) ∧ DetailedTrace x (u ∘ φ) L) ∨
            ∃ L : EReal, (ε : EReal) ≤ L ∧
              Tendsto (fun k ↦ (joint x (u (φ k)) : EReal)) atTop (𝓝 L) ∧
              ExcessTrace x (u ∘ φ))) ∧
    (∀ v, FaceValue x v → v ∈ boundaryValues (joint x) feasible) ∧
    (∀ a b d z : ℝ, 0 ≤ a → |b| = a → 0 < d →
      ∃ p ∈ feasible, likelihood x a b d z < joint x p) ∧
    (∀ s h z : ℝ, (s = 1 ∨ s = -1) → 0 < h →
      ∃ p ∈ feasible, (∏ i, NIGFaces.igDensity h 0 (s*(x i-z))) < joint x p)
~~~

#### `UnivariateML.NIG3Failure.detailed_competitive_escape_subsequence`

Selects a finite detailed trace or an excess trace with an extended-real likelihood limit. [Lean source](../../lean/UnivariateML/Family/NIG3Failure.lean#L835)

~~~lean
theorem detailed_competitive_escape_subsequence {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) {u : ℕ → Param} {ε : ℝ} (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k)) (hescape : escaping u) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ L > 0, Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) ∧ DetailedTrace x (u ∘ φ) L) ∨
        ∃ L : EReal, (ε : EReal) ≤ L ∧
          Tendsto (fun k ↦ (joint x (u (φ k)) : EReal)) atTop (𝓝 L) ∧ ExcessTrace x (u ∘ φ))
~~~

### Oriented third contact

#### `UnivariateML.NIG3Criterion.third_contact_tilt_sign`

Positive competition and an occupied remote observation force the tilt eventually to have the occupied orientation. [Lean source](../../lean/UnivariateML/Family/NIG3Criterion.lean#L178)

~~~lean
theorem third_contact_tilt_sign {n : ℕ} (x : Fin n → ℝ) {u : ℕ → Param}
    {z s ε : ℝ} (hs : s = 1 ∨ s = -1) (hside : ∀ i, 0 ≤ s*(x i-z))
    (hi : ∃ i, x i ≠ z) (hm : n = 3*multiplicity x z) (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
    (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
    (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z)) :
    ∀ᶠ k in atTop, 0 ≤ s*(u k).2.1
~~~

#### `UnivariateML.NIG3Criterion.third_contact_exact_product`

In either oriented critical chart the joint likelihood converges to the exact contact factor times the remote factors. [Lean source](../../lean/UnivariateML/Family/NIG3Criterion.lean#L210)

~~~lean
theorem third_contact_exact_product {n : ℕ} (x : Fin n → ℝ) {u : ℕ → Param}
    {z s T : ℝ} (hs : s = 1 ∨ s = -1) (hside : ∀ i, 0 ≤ s*(x i-z))
    (hm : n = 3*multiplicity x z)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible) (hsg : ∀ᶠ k in atTop, 0 ≤ s*(u k).2.1)
    (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
    (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
    (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z))
    (hh : Tendsto (fun k ↦ (u k).1*(u k).2.2.1^2) atTop (𝓝 0))
    (ht : Tendsto (fun k ↦ (u k).1-|(u k).2.1|) atTop (𝓝 T)) :
    let R := ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote T (s*(x i-z))
    (∀ a > 0, ∀ v : ℝ,
      Tendsto (fun k ↦ (u k).1*(u k).2.2.1) atTop (𝓝 a) →
      Tendsto (fun k ↦ s*(z-(u k).2.2.2)/(u k).2.2.1) atTop (𝓝 v) →
      Tendsto (joint x ∘ u) atTop (𝓝 ((NIGContactPeak.finitePeak a v)^
        (multiplicity x z)*R))) ∧
    (∀ w > 0,
      Tendsto (fun k ↦ (u k).1*(u k).2.2.1) atTop atTop →
      Tendsto (fun k ↦ s*(z-(u k).2.2.2)/((u k).1*(u k).2.2.1^2)) atTop (𝓝 w) →
      Tendsto (joint x ∘ u) atTop (𝓝 ((√(1/(2*π*w^3))*exp (-(1/(2*w))))^
        (multiplicity x z)*R)))
~~~

### Reflection and numerical comparisons

#### `UnivariateML.NIG3Reflection.reflect_mem_feasible`

Reflection preserves feasibility in both directions. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L28)

~~~lean
theorem reflect_mem_feasible (p : Param) : reflect p ∈ feasible ↔ p ∈ feasible
~~~

#### `UnivariateML.NIG3Reflection.joint_reflect`

A sample permutation implementing negation leaves the reflected joint likelihood unchanged. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L32)

~~~lean
theorem joint_reflect {n : ℕ} (x : Fin n → ℝ) (e : Equiv.Perm (Fin n))
    (hs : ∀ i, x (e i) = -x i) (p : Param) : joint x (reflect p) = joint x p
~~~

#### `UnivariateML.NIG3Reflection.reflected_maximizers`

A feasible global maximizer that moves under reflection has a distinct reflected global maximizer. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L44)

~~~lean
theorem reflected_maximizers {n : ℕ} (x : Fin n → ℝ) (e : Equiv.Perm (Fin n))
    (hs : ∀ i, x (e i) = -x i) {p : Param} (hp : p ∈ feasible)
    (hmax : IsMaxOn (joint x) feasible p) (hm : reflect p ≠ p) :
    ∃ q ∈ feasible, q ≠ p ∧ IsMaxOn (joint x) feasible q
~~~

#### `UnivariateML.NIG3Reflection.fixed_density_le`

At centered untilted parameters, each nonzero observation has at most the best centered Gaussian density across all variances. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L55)

~~~lean
theorem fixed_density_le {a d y : ℝ} (ha : 0 < a) (hd : 0 < d) (hy : y ≠ 0) :
    density a 0 d y ≤ 1/(|y| *√(2*π*exp 1))
~~~

#### `UnivariateML.NIG3Reflection.fixed_likelihood_le`

The product of the pointwise bounds controls every reflection-fixed feasible parameter. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L94)

~~~lean
theorem fixed_likelihood_le {n : ℕ} (x : Fin n → ℝ) (hx : ∀ i, x i ≠ 0)
    {p : Param} (hp : p ∈ feasible) (hf : reflect p = p) :
    joint x p ≤ ∏ i, 1/(|x i| *√(2*π*exp 1))
~~~

#### `UnivariateML.NIG3Reflection.symmetricSample_injective`

The indexed example consists of distinct observations. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L150)

~~~lean
theorem symmetricSample_injective : Function.Injective symmetricSample
~~~

#### `UnivariateML.NIG3Reflection.swapSigns_neg`

Swapping the two members of a pair negates the observation. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L173)

~~~lean
theorem swapSigns_neg (i : Fin 2002) : symmetricSample (swapSigns i) = -symmetricSample i
~~~

#### `UnivariateML.NIG3Reflection.sample_ne_zero`

No observation in the example is zero. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L178)

~~~lean
theorem sample_ne_zero (i : Fin 2002) : symmetricSample i ≠ 0
~~~

#### `UnivariateML.NIG3Reflection.symmetricSample_strict_mass`

All atoms in the example satisfy both strict noncollapse inequalities. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L186)

~~~lean
theorem symmetricSample_strict_mass (z : ℝ) :
    3*multiplicity symmetricSample z < 2002 ∧ 2*multiplicity symmetricSample z < 2002
~~~

#### `UnivariateML.NIG3Reflection.symmetricWitness_feasible`

The stated witness lies in the open NIG cone. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L199)

~~~lean
theorem symmetricWitness_feasible : symmetricWitness ∈ feasible
~~~

#### `UnivariateML.NIG3Reflection.symmetricWitness_inner_pair`

An inner pair contributes a likelihood factor greater than one tenth at the witness. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L284)

~~~lean
theorem symmetricWitness_inner_pair {r : ℝ} (hr : 1 ≤ r) (hR : r ≤ 1001/1000) :
    (1/10:ℝ) < density 10 (999/100) (1/100) (-r+1) *
      density 10 (999/100) (1/100) (r+1)
~~~

#### `UnivariateML.NIG3Reflection.symmetricWitness_beats_fixed`

The witness exceeds the reflection-fixed bound. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L390)

~~~lean
theorem symmetricWitness_beats_fixed :
    (∏ i, 1/(|symmetricSample i| *√(2*π*exp 1))) < joint symmetricSample symmetricWitness
~~~

#### `UnivariateML.NIG3Reflection.symmetricWitness_beats_normal`

The witness exceeds every normal boundary value. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L408)

~~~lean
theorem symmetricWitness_beats_normal {κ c : ℝ} (hκ : 0 < κ) :
    (∏ i, √(κ/(2*π))*exp (-(κ*(symmetricSample i-c)^2/2))) <
      joint symmetricSample symmetricWitness
~~~

#### `UnivariateML.NIG3Reflection.symmetricWitness_beats_threshold_ig`

The witness exceeds both orientations of the threshold-IG value, including rate zero. [Lean source](../../lean/UnivariateML/Family/NIG3Reflection.lean#L647)

~~~lean
theorem symmetricWitness_beats_threshold_ig {s h t z : ℝ} (hs : s = 1 ∨ s = -1)
    (hh : 0 < h) (ht : 0 ≤ t) :
    (∏ i, NIGFaces.igDensity h t (s*(symmetricSample i-z))) <
      joint symmetricSample symmetricWitness
~~~

### Explicit global nonuniqueness

#### `UnivariateML.NIG3Counterexample.symmetricSample_reflected_global_maximizers`

The written distinct sample has a feasible global maximizer whose reflection differs and also globally maximizes the likelihood. [Lean source](../../lean/UnivariateML/Family/NIG3Counterexample.lean#L21)

~~~lean
theorem symmetricSample_reflected_global_maximizers :
    Function.Injective symmetricSample ∧
    ∃ p ∈ feasible, IsMaxOn (joint symmetricSample) feasible p ∧
      reflect p ≠ p ∧ reflect p ∈ feasible ∧ IsMaxOn (joint symmetricSample) feasible (reflect p)
~~~

### Analyticity of the scaled Bessel integral

#### `UnivariateML.NIG3BesselAnalytic.scaled_analyticAt`

The scaled Bessel integral is real analytic at every positive argument. [Lean source](../../lean/UnivariateML/Generic/NIG3BesselAnalytic.lean#L130)

~~~lean
theorem scaled_analyticAt {z : ℝ} (hz : 0 < z) : AnalyticAt ℝ NIGBessel.scaled z
~~~

### Parameter identification

#### `UnivariateML.NIG3Identification.eq_of_constant_log_density_difference`

Feasible log densities with a constant difference have equal parameter tuples. [Lean source](../../lean/UnivariateML/Family/NIG3Identification.lean#L148)

~~~lean
theorem eq_of_constant_log_density_difference {p p' : Param} (hp : p ∈ feasible)
    (hp' : p' ∈ feasible) {C : ℝ}
    (h : ∀ x, log (density p.1 p.2.1 p.2.2.1 (x-p.2.2.2)) -
      log (density p'.1 p'.2.1 p'.2.2.1 (x-p'.2.2.2)) = C) : p = p'
~~~

### Fixed-count reduction

#### `UnivariateML.NIG3UniqueAE.ae_weighted_unique_of_analytic_identification`

Analyticity and score separation imply fixed-count uniqueness outside a null set. The final module discharges both hypotheses. [Lean source](../../lean/UnivariateML/Family/NIG3UniqueAE.lean#L80)

~~~lean
theorem ae_weighted_unique_of_analytic_identification {k : ℕ} (hk : 9 ≤ k)
    (w : Fin k → ℕ) (hw : ∀ i, 0 < w i)
    (ha : AnalyticOnNhd ℝ logKernel chart)
    (hi : ∀ a b : Fin 4 → ℝ, coords a ∈ feasible → coords b ∈ feasible → a ≠ b →
      ∃ t, AE5Weighted.score logKernel a t ≠ AE5Weighted.score logKernel b t) :
    ∀ᵐ x : Fin k → ℝ ∂volume, ∀ p q : Param,
      p ∈ feasible → IsMaxOn (weightedJoint w x) feasible p →
      q ∈ feasible → IsMaxOn (weightedJoint w x) feasible q → p = q
~~~

### All-free uniqueness claim

#### `UnivariateML.NIG3Uniqueness.logKernel_analytic`

The four-coordinate scalar log kernel is jointly analytic on its open domain. [Lean source](../../lean/UnivariateML/Family/NIG3Uniqueness.lean#L35)

~~~lean
theorem logKernel_analytic : AnalyticOnNhd ℝ logKernel chart
~~~

#### `UnivariateML.NIG3Uniqueness.sample_score_identifies`

Distinct feasible parameter points differ in their spatial score at some observation. [Lean source](../../lean/UnivariateML/Family/NIG3Uniqueness.lean#L74)

~~~lean
theorem sample_score_identifies {a b : Fin 4 → ℝ} (ha : coords a ∈ feasible)
    (hb : coords b ∈ feasible) (hne : a ≠ b) :
    ∃ t, AE5Weighted.score logKernel a t ≠ AE5Weighted.score logKernel b t
~~~

#### `UnivariateML.NIG3Uniqueness.ae_weighted_unique`

Every attained fit on a fixed positive-count level chart is unique almost everywhere when the level dimension is at least nine. [Lean source](../../lean/UnivariateML/Family/NIG3Uniqueness.lean#L100)

~~~lean
theorem ae_weighted_unique {k : ℕ} (hk : 9 ≤ k) (w : Fin k → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin k → ℝ ∂volume, ∀ p q : Param,
      p ∈ feasible → IsMaxOn (weightedJoint w x) feasible p →
      q ∈ feasible → IsMaxOn (weightedJoint w x) feasible q → p = q
~~~

#### `UnivariateML.NIG3Uniqueness.ae_joint_unique`

The same conclusion holds under a jointly absolutely continuous law for the raw observations. [Lean source](../../lean/UnivariateML/Family/NIG3Uniqueness.lean#L109)

~~~lean
theorem ae_joint_unique {n : ℕ} (hn : 9 ≤ n) {ν : Measure (Fin n → ℝ)} (hν : ν ≪ volume) :
    ∀ᵐ x : Fin n → ℝ ∂ν, ∀ p q : Param,
      p ∈ feasible → IsMaxOn (joint x) feasible p →
      q ∈ feasible → IsMaxOn (joint x) feasible q → p = q
~~~

#### `UnivariateML.NIG3Uniqueness.all_free_uniqueness`

The fixed-count almost-everywhere theorem and the distinct reflected counterexample hold together. [Lean source](../../lean/UnivariateML/Family/NIG3Uniqueness.lean#L122)

~~~lean
theorem all_free_uniqueness :
    (∀ (k : ℕ), 9 ≤ k → ∀ (w : Fin k → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin k → ℝ ∂volume, ∀ p q : Param,
        p ∈ feasible → IsMaxOn (weightedJoint w x) feasible p →
        q ∈ feasible → IsMaxOn (weightedJoint w x) feasible q → p = q) ∧
    (Function.Injective symmetricSample ∧
      ∃ p ∈ feasible, IsMaxOn (joint symmetricSample) feasible p ∧
        reflect p ≠ p ∧ reflect p ∈ feasible ∧ IsMaxOn (joint symmetricSample) feasible (reflect p))
~~~
