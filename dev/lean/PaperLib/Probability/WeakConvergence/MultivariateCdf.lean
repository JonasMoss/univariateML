module

public import Mathlib.Analysis.InnerProductSpace.PiL2
public import Mathlib.Analysis.Normed.Lp.MeasurableSpace
public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
public import TauCeti.Probability.Cdf

import Mathlib.Topology.Algebra.Module.Cardinality

/-!
# Multivariate Cumulative Distribution Functions and the Helly–Bray Theorem

This module develops joint cumulative distribution functions on `EuclideanSpace ℝ (Fin d)` and
establishes the multivariate Helly–Bray characterization of weak convergence and convergence in
distribution:

1. **Orthants and joint cumulative distribution functions**: the closed lower orthant
   `ProbabilityTheory.lowerOrthant`, strict lower orthant `ProbabilityTheory.strictLowerOrthant`,
   strict upper orthant `ProbabilityTheory.upperOrthant`, and joint cumulative distribution function
   `ProbabilityTheory.multivariateCdf`; their topological interior, closure, frontier, and Borel
   measurability properties; bounds, monotonicity, pushforward evaluation, zero-dimensional
   evaluation, and compatibility in dimension one with `ProbabilityTheory.cdf`.
2. **Continuity points, boundary nullness, and density**: coordinate-attainment characterization of
   `frontier (lowerOrthant x)` and its inclusion in the union of axis-parallel coordinate
   hyperplanes, the exact null-boundary characterization
   `ContinuousAt (multivariateCdf μ) x ↔ μ (frontier (lowerOrthant x)) = 0`, sufficient
   coordinate-hyperplane nullness `∀ i, μ {y | y i = x i} = 0`, and topological density of
   continuity points and dense coordinate product grids in `EuclideanSpace ℝ (Fin d)` for every
   finite Borel measure.
3. **Orthant inclusion–exclusion and multivariate Helly–Bray theorem**: half-open coordinate boxes
   `ProbabilityTheory.orthantBox` and corner vertices `ProbabilityTheory.orthantCorner` (with grid
   closure `ProbabilityTheory.orthantCorner_mem_of_forall_mem`), the exact `2 ^ d`-term alternating
   inclusion–exclusion identity expressing `μ.real (orthantBox a b)` via `multivariateCdf μ`, weak
   convergence from pointwise convergence on products of dense coordinate sets, and the multivariate
   Helly–Bray equivalences for `MeasureTheory.ProbabilityMeasure` and
   `MeasureTheory.TendstoInDistribution`.
4. **Upper-orthant non-complementarity and boundary sharpness in dimension `2 ≤ d`**: disjointness
   of `lowerOrthant x` and `upperOrthant x` (`1 ≤ d`), nonemptiness of the mixed-sign complement
   `(lowerOrthant x ∪ upperOrthant x)ᶜ` (`2 ≤ d`), explicit `d`-dimensional Dirac counterexamples to
   upper-orthant complementarity, single-point convergence transfer, and null-boundary transfer at
   continuity points of `multivariateCdf`, and an atomless planar random vector supported on an open
   vertical segment whose strict upper orthant has boundary of probability `1`.

## Main declarations

* `ProbabilityTheory.lowerOrthant`, `ProbabilityTheory.strictLowerOrthant`,
  `ProbabilityTheory.upperOrthant`, `ProbabilityTheory.multivariateCdf`: Euclidean orthants and
  joint cumulative distribution function on `EuclideanSpace ℝ (Fin d)`.
* `ProbabilityTheory.interior_lowerOrthant`, `ProbabilityTheory.frontier_lowerOrthant`,
  `ProbabilityTheory.frontier_lowerOrthant_eq_setOf_exists_eq`,
  `ProbabilityTheory.frontier_lowerOrthant_subset_iUnion_coord_eq`,
  `ProbabilityTheory.closure_upperOrthant`, `ProbabilityTheory.frontier_upperOrthant`: exact
  topological interior, closure, boundary, and coordinate-hyperplane formulas for orthants.
* `ProbabilityTheory.multivariateCdf_map_fin_one_eq_cdf`: compatibility of `multivariateCdf` on
  `EuclideanSpace ℝ (Fin 1)` with `ProbabilityTheory.cdf` on `ℝ`.
* `ProbabilityTheory.measure_frontier_lowerOrthant_eq_zero_of_continuousAt_multivariateCdf`,
  `ProbabilityTheory.continuousAt_multivariateCdf_of_measure_frontier_lowerOrthant_eq_zero`,
  `ProbabilityTheory.continuousAt_multivariateCdf_iff_measure_frontier_lowerOrthant_eq_zero`,
  `ProbabilityTheory.measure_frontier_lowerOrthant_eq_zero_of_forall_coord_null`,
  `ProbabilityTheory.continuousAt_multivariateCdf_of_forall_coord_null`,
  `ProbabilityTheory.dense_setOf_forall_coord_null`,
  `ProbabilityTheory.dense_continuousAt_multivariateCdf`: null-boundary equivalence for continuity,
  coordinate-hyperplane continuity criterion, and density of continuity points.
* `ProbabilityTheory.orthantBox`, `ProbabilityTheory.orthantCorner`,
  `ProbabilityTheory.orthantCorner_mem_of_forall_mem`,
  `ProbabilityTheory.indicator_orthantBox_eq_sum_indicator_lowerOrthant`,
  `ProbabilityTheory.measureReal_orthantBox_eq_sum_multivariateCdf`: half-open boxes, corner
  vertices, grid vertex-selection closure, and `2 ^ d`-term orthant inclusion–exclusion.
* `MeasureTheory.ProbabilityMeasure.tendsto_of_tendsto_multivariateCdf_of_forall_dense`,
  `MeasureTheory.ProbabilityMeasure.tendsto_iff_forall_continuousAt_tendsto_multivariateCdf`,
  `MeasureTheory.tendstoInDistribution_iff_forall_continuousAt_tendsto_multivariateCdf`,
  `MeasureTheory.tendstoInDistribution_iff_forall_continuousAt_tendsto_measureReal_le`:
  dense-product criterion and multivariate Helly–Bray theorem.
* `ProbabilityTheory.disjoint_lowerOrthant_upperOrthant`,
  `ProbabilityTheory.compl_lowerOrthant_union_upperOrthant`,
  `ProbabilityTheory.nonempty_compl_lowerOrthant_union_upperOrthant`,
  `ProbabilityTheory.upperOrthant_noncomplement_dirac_discrepancy`,
  `ProbabilityTheory.upperOrthant_positive_frontier_weak_limit_discrepancy`,
  `ProbabilityTheory.exists_atomless_continuousAt_multivariateCdf_frontier_upperOrthant_eq_one`:
  `d`-dimensional upper-orthant non-complementarity, Dirac weak-limit boundary counterexamples, and
  planar atomless sharpness witness.
-/

public section

open Filter Function MeasureTheory ProbabilityTheory Set
open scoped ENNReal NNReal Topology

namespace ProbabilityTheory

/-! ### Orthants and Joint Cumulative Distribution Function -/

section OrthantsAndMultivariateCdf

/-- The closed lower orthant `{y | ∀ i, y i ≤ x i}` in `EuclideanSpace ℝ (Fin d)`. -/
def lowerOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) : Set (EuclideanSpace ℝ (Fin d)) :=
  {y | ∀ i, y i ≤ x i}

/-- Definitional unfolding of `ProbabilityTheory.lowerOrthant`. -/
theorem lowerOrthant_def {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    lowerOrthant x = {y | ∀ i, y i ≤ x i} :=
  (rfl)

@[simp, grind =]
theorem mem_lowerOrthant_iff {d : ℕ} {x y : EuclideanSpace ℝ (Fin d)} :
    y ∈ lowerOrthant x ↔ ∀ i, y i ≤ x i := Iff.rfl

/-- Every vector `x` belongs to its own closed lower orthant `lowerOrthant x`. -/
theorem self_mem_lowerOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) : x ∈ lowerOrthant x :=
  fun _ ↦ le_rfl

/-- Coordinatewise order `∀ i, x i ≤ y i` implies inclusion of closed lower orthants. -/
theorem lowerOrthant_mono {d : ℕ} {x y : EuclideanSpace ℝ (Fin d)} (hxy : ∀ i, x i ≤ y i) :
    lowerOrthant x ⊆ lowerOrthant y := fun _ hz i ↦ (hz i).trans (hxy i)

/-- In dimension zero, every closed lower orthant is the full space. -/
@[simp, grind =]
theorem lowerOrthant_fin_zero (x : EuclideanSpace ℝ (Fin 0)) : lowerOrthant x = Set.univ :=
  Set.eq_univ_of_forall fun _ i ↦ Fin.elim0 i

/-- Every closed lower orthant in `EuclideanSpace ℝ (Fin d)` is topologically closed. -/
theorem isClosed_lowerOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    IsClosed (lowerOrthant x) := by
  have heq : lowerOrthant x = ⋂ i : Fin d, (fun y : EuclideanSpace ℝ (Fin d) ↦ y i) ⁻¹' Iic (x i) :=
    Set.ext fun _ ↦ by simp
  rw [heq]
  exact isClosed_iInter fun i ↦ isClosed_Iic.preimage (PiLp.continuous_apply 2 _ i)

/-- Every closed lower orthant in `EuclideanSpace ℝ (Fin d)` is Borel measurable. -/
@[measurability]
theorem measurableSet_lowerOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    MeasurableSet (lowerOrthant x) := (isClosed_lowerOrthant x).measurableSet

/-- The open strict lower orthant `{y | ∀ i, y i < x i}` in `EuclideanSpace ℝ (Fin d)`. -/
def strictLowerOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) : Set (EuclideanSpace ℝ (Fin d)) :=
  {y | ∀ i, y i < x i}

/-- Definitional unfolding of `ProbabilityTheory.strictLowerOrthant`. -/
theorem strictLowerOrthant_def {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    strictLowerOrthant x = {y | ∀ i, y i < x i} := (rfl)

@[simp, grind =]
theorem mem_strictLowerOrthant_iff {d : ℕ} {x y : EuclideanSpace ℝ (Fin d)} :
    y ∈ strictLowerOrthant x ↔ ∀ i, y i < x i := Iff.rfl

/-- The strict lower orthant at `x` is contained in the closed lower orthant at `x`. -/
theorem strictLowerOrthant_subset_lowerOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    strictLowerOrthant x ⊆ lowerOrthant x := fun _ hy i ↦ (hy i).le

/-- Every strict lower orthant in `EuclideanSpace ℝ (Fin d)` is topologically open. -/
theorem isOpen_strictLowerOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    IsOpen (strictLowerOrthant x) := by
  have heq :
      strictLowerOrthant x = ⋂ i : Fin d, (fun y : EuclideanSpace ℝ (Fin d) ↦ y i) ⁻¹' Iio (x i) :=
    Set.ext fun _ ↦ by simp
  rw [heq]
  exact isOpen_iInter_of_finite fun i ↦ isOpen_Iio.preimage (PiLp.continuous_apply 2 _ i)

/-- Every strict lower orthant in `EuclideanSpace ℝ (Fin d)` is Borel measurable. -/
@[measurability]
theorem measurableSet_strictLowerOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    MeasurableSet (strictLowerOrthant x) :=
  (isOpen_strictLowerOrthant x).measurableSet

/-- The topological interior of `lowerOrthant x` equals `strictLowerOrthant x`. -/
theorem interior_lowerOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    interior (lowerOrthant x) = strictLowerOrthant x := by
  refine Subset.antisymm (fun y hy i ↦ ?_)
    (interior_maximal (strictLowerOrthant_subset_lowerOrthant x) (isOpen_strictLowerOrthant x))
  let u : EuclideanSpace ℝ (Fin d) := WithLp.toLp 2 fun _ ↦ (1 : ℝ)
  let γ : ℝ → EuclideanSpace ℝ (Fin d) := fun t ↦ y + t • u
  have hγ : Continuous γ := by fun_prop
  have hopen : IsOpen (γ ⁻¹' interior (lowerOrthant x)) := isOpen_interior.preimage hγ
  have h0 : (0 : ℝ) ∈ γ ⁻¹' interior (lowerOrthant x) := by simpa [γ] using hy
  obtain ⟨ε, hε, hball⟩ := Metric.isOpen_iff.mp hopen 0 h0
  have hmem : γ (ε / 2) ∈ lowerOrthant x := by
    refine interior_subset (hball ?_)
    rw [Metric.mem_ball, Real.dist_eq, sub_zero, abs_of_pos (half_pos hε)]
    exact half_lt_self hε
  have hi : y i + ε / 2 ≤ x i := by simpa [γ, u] using hmem i
  linarith

/-- The topological boundary of `lowerOrthant x` is `lowerOrthant x \ strictLowerOrthant x`. -/
theorem frontier_lowerOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    frontier (lowerOrthant x) = lowerOrthant x \ strictLowerOrthant x := by
  rw [frontier, (isClosed_lowerOrthant x).closure_eq, interior_lowerOrthant]

/-- The topological boundary of `lowerOrthant x` consists of those `y ∈ lowerOrthant x` that
attain equality `y i = x i` on at least one coordinate `i : Fin d`. -/
theorem frontier_lowerOrthant_eq_setOf_exists_eq {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    frontier (lowerOrthant x) = {y ∈ lowerOrthant x | ∃ i : Fin d, y i = x i} := by
  rw [frontier_lowerOrthant]
  ext y
  refine ⟨fun ⟨hy, hnot⟩ ↦ ⟨hy, ?_⟩, fun ⟨hy, i, hi⟩ ↦ ⟨hy, fun hlt ↦ (hlt i).ne hi⟩⟩
  rw [mem_strictLowerOrthant_iff] at hnot
  push Not at hnot
  obtain ⟨i, hi⟩ := hnot
  exact ⟨i, le_antisymm (hy i) hi⟩

/-- The topological boundary of `lowerOrthant x` is contained in the union of the `d`
axis-parallel coordinate hyperplanes `{y | y i = x i}` through `x`. -/
theorem frontier_lowerOrthant_subset_iUnion_coord_eq {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    frontier (lowerOrthant x) ⊆ ⋃ i : Fin d, {y | y i = x i} := by
  rw [frontier_lowerOrthant_eq_setOf_exists_eq]
  rintro y ⟨-, i, hi⟩
  exact mem_iUnion.mpr ⟨i, hi⟩

/-- The open strict upper orthant `{y | ∀ i, x i < y i}` in `EuclideanSpace ℝ (Fin d)`. -/
def upperOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) : Set (EuclideanSpace ℝ (Fin d)) :=
  {y | ∀ i, x i < y i}

/-- Definitional unfolding of `ProbabilityTheory.upperOrthant`. -/
theorem upperOrthant_def {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    upperOrthant x = {y | ∀ i, x i < y i} := (rfl)

@[simp, grind =]
theorem mem_upperOrthant_iff {d : ℕ} {x y : EuclideanSpace ℝ (Fin d)} :
    y ∈ upperOrthant x ↔ ∀ i, x i < y i := Iff.rfl

/-- Every strict upper orthant in `EuclideanSpace ℝ (Fin d)` is topologically open. -/
theorem isOpen_upperOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) : IsOpen (upperOrthant x) := by
  have heq :
      upperOrthant x = ⋂ i : Fin d, (fun y : EuclideanSpace ℝ (Fin d) ↦ y i) ⁻¹' Ioi (x i) :=
    Set.ext fun _ ↦ by simp
  rw [heq]
  exact isOpen_iInter_of_finite fun i ↦ isOpen_Ioi.preimage (PiLp.continuous_apply 2 _ i)

/-- Every strict upper orthant in `EuclideanSpace ℝ (Fin d)` is Borel measurable. -/
@[measurability]
theorem measurableSet_upperOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    MeasurableSet (upperOrthant x) := (isOpen_upperOrthant x).measurableSet

private lemma tendsto_toLp_of_forall {d : ℕ} {α : Type*} {l : Filter α} {f : α → Fin d → ℝ}
    {x : EuclideanSpace ℝ (Fin d)} (hf : ∀ i, Tendsto (fun a ↦ f a i) l (𝓝 (x i))) :
    Tendsto (fun a ↦ WithLp.toLp 2 (f a)) l (𝓝 x) :=
  ((PiLp.continuous_toLp 2 fun _ : Fin d ↦ ℝ).tendsto x.ofLp).comp (tendsto_pi_nhds.mpr hf)

private lemma tendsto_add_inv_succ (c : ℝ) :
    Tendsto (fun n : ℕ ↦ c + 1 / ((n : ℝ) + 1)) atTop (𝓝 c) := by
  simpa only [add_zero] using
    (tendsto_const_nhds (x := c)).add tendsto_one_div_add_atTop_nhds_zero_nat

private lemma tendsto_sub_inv_succ (c : ℝ) :
    Tendsto (fun n : ℕ ↦ c - 1 / ((n : ℝ) + 1)) atTop (𝓝 c) := by
  simpa only [sub_zero] using
    (tendsto_const_nhds (x := c)).sub tendsto_one_div_add_atTop_nhds_zero_nat

/-- The topological closure of `upperOrthant x` is the closed upper orthant
`{y | ∀ i, x i ≤ y i}`. -/
theorem closure_upperOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    closure (upperOrthant x) = {y | ∀ i, x i ≤ y i} := by
  have hclosed : IsClosed {y : EuclideanSpace ℝ (Fin d) | ∀ i, x i ≤ y i} := by
    have heq : {y : EuclideanSpace ℝ (Fin d) | ∀ i, x i ≤ y i} =
        ⋂ i : Fin d, (fun y : EuclideanSpace ℝ (Fin d) ↦ y i) ⁻¹' Ici (x i) :=
      Set.ext fun _ ↦ by simp
    rw [heq]
    exact isClosed_iInter fun i ↦ isClosed_Ici.preimage (PiLp.continuous_apply 2 _ i)
  refine Subset.antisymm (closure_minimal (fun _ hy i ↦ (hy i).le) hclosed) fun y hy ↦ ?_
  refine mem_closure_iff_seq_limit.mpr ⟨fun n : ℕ ↦ WithLp.toLp 2 fun i ↦ y i + 1 / ((n : ℝ) + 1),
    fun n i ↦ ?_, tendsto_toLp_of_forall fun i ↦ tendsto_add_inv_succ (y i)⟩
  have hpos : (0 : ℝ) < 1 / ((n : ℝ) + 1) := by positivity
  linarith [hy i]

/-- The topological boundary of `upperOrthant x` is `{y | ∀ i, x i ≤ y i} \ upperOrthant x`. -/
theorem frontier_upperOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    frontier (upperOrthant x) = {y | ∀ i, x i ≤ y i} \ upperOrthant x := by
  rw [frontier, closure_upperOrthant, (isOpen_upperOrthant x).interior_eq]

/-- The joint (multivariate) cumulative distribution function `x ↦ μ.real (lowerOrthant x)` of a
Borel measure `μ` on `EuclideanSpace ℝ (Fin d)`. -/
noncomputable def multivariateCdf {d : ℕ} (μ : Measure (EuclideanSpace ℝ (Fin d)))
    (x : EuclideanSpace ℝ (Fin d)) : ℝ :=
  μ.real (lowerOrthant x)

/-- Definitional unfolding of `ProbabilityTheory.multivariateCdf`. -/
theorem multivariateCdf_def {d : ℕ} (μ : Measure (EuclideanSpace ℝ (Fin d)))
    (x : EuclideanSpace ℝ (Fin d)) :
    multivariateCdf μ x = μ.real (lowerOrthant x) :=
  (rfl)

@[simp, grind =]
theorem multivariateCdf_zero {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    multivariateCdf (0 : Measure (EuclideanSpace ℝ (Fin d))) x = 0 := by
  simp [multivariateCdf_def]

/-- The multivariate cumulative distribution function of any measure is nonnegative everywhere. -/
theorem multivariateCdf_nonneg {d : ℕ} (μ : Measure (EuclideanSpace ℝ (Fin d)))
    (x : EuclideanSpace ℝ (Fin d)) :
    0 ≤ multivariateCdf μ x :=
  measureReal_nonneg

/-- For a probability measure `μ`, `multivariateCdf μ x ≤ 1` at every point `x`. -/
theorem multivariateCdf_le_one {d : ℕ} (μ : Measure (EuclideanSpace ℝ (Fin d)))
    [IsProbabilityMeasure μ] (x : EuclideanSpace ℝ (Fin d)) :
    multivariateCdf μ x ≤ 1 :=
  (measureReal_mono (Set.subset_univ _)).trans_eq probReal_univ

/-- For a probability measure `μ`, `multivariateCdf μ` takes values in `[0, 1]`. -/
theorem multivariateCdf_mem_Icc {d : ℕ} (μ : Measure (EuclideanSpace ℝ (Fin d)))
    [IsProbabilityMeasure μ] (x : EuclideanSpace ℝ (Fin d)) :
    multivariateCdf μ x ∈ Icc (0 : ℝ) 1 :=
  ⟨multivariateCdf_nonneg μ x, multivariateCdf_le_one μ x⟩

/-- For a finite measure `μ`, `multivariateCdf μ` is coordinatewise monotone nondecreasing. -/
theorem multivariateCdf_mono {d : ℕ} (μ : Measure (EuclideanSpace ℝ (Fin d))) [IsFiniteMeasure μ]
    {x y : EuclideanSpace ℝ (Fin d)} (hxy : ∀ i, x i ≤ y i) :
    multivariateCdf μ x ≤ multivariateCdf μ y :=
  measureReal_mono (lowerOrthant_mono hxy)

/-- Pushforward formula for `multivariateCdf` along an almost-everywhere measurable random vector
`X : Ω → EuclideanSpace ℝ (Fin d)`. -/
theorem multivariateCdf_map {d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {X : Ω → EuclideanSpace ℝ (Fin d)} (hX : AEMeasurable X P) (x : EuclideanSpace ℝ (Fin d)) :
    multivariateCdf (P.map X) x = P.real {ω | ∀ i, X ω i ≤ x i} := by
  rw [multivariateCdf_def, map_measureReal_apply_of_aemeasurable hX (measurableSet_lowerOrthant x)]
  rfl

/-- In dimension zero, `multivariateCdf μ x` equals the total real mass `μ.real Set.univ`. -/
theorem multivariateCdf_fin_zero (μ : Measure (EuclideanSpace ℝ (Fin 0)))
    (x : EuclideanSpace ℝ (Fin 0)) :
    multivariateCdf μ x = μ.real Set.univ := by
  rw [multivariateCdf_def, lowerOrthant_fin_zero]

/-- One-dimensional compatibility bridge: pushing a probability measure `ν` on `ℝ` forward to
`EuclideanSpace ℝ (Fin 1)` along `t ↦ (EuclideanSpace.equiv (Fin 1) ℝ).symm (fun _ ↦ t)` identifies
`multivariateCdf` with `ProbabilityTheory.cdf ν`. -/
theorem multivariateCdf_map_fin_one_eq_cdf (ν : Measure ℝ) [IsProbabilityMeasure ν] (t₀ : ℝ) :
    multivariateCdf (ν.map fun t ↦ (EuclideanSpace.equiv (Fin 1) ℝ).symm fun _ ↦ t)
      ((EuclideanSpace.equiv (Fin 1) ℝ).symm fun _ ↦ t₀) = cdf ν t₀ := by
  have hmeas : AEMeasurable (fun t : ℝ ↦ (EuclideanSpace.equiv (Fin 1) ℝ).symm fun _ ↦ t) ν :=
    (Continuous.measurable (by fun_prop)).aemeasurable
  rw [multivariateCdf_map hmeas, cdf_eq_real]
  congr 1
  ext t
  simp only [PiLp.coe_symm_continuousLinearEquiv, PiLp.toLp_apply, mem_ofPred, mem_Iic]
  exact ⟨fun h ↦ h 0, fun h _ ↦ h⟩

end OrthantsAndMultivariateCdf

/-! ### Continuity Points, Boundary Nullness, and Density -/

section ContinuityAndDensity

private lemma tendsto_sum_finset {α β : Type*} {l : Filter β} {s : Finset α} {f : α → β → ℝ}
    {g : α → ℝ} (hf : ∀ a ∈ s, Tendsto (f a) l (𝓝 (g a))) :
    Tendsto (fun b ↦ ∑ a ∈ s, f a b) l (𝓝 (∑ a ∈ s, g a)) := by
  classical
  induction s using Finset.induction_on with
  | empty => simp [tendsto_const_nhds]
  | insert a s ha ih =>
    simp_rw [Finset.sum_insert ha]
    exact (hf a (Finset.mem_insert_self a s)).add
      (ih fun a' ha' ↦ hf a' (Finset.mem_insert_of_mem ha'))

private lemma tendsto_multivariateCdf_sub_inv_succ {d : ℕ}
    (μ : Measure (EuclideanSpace ℝ (Fin d))) [IsFiniteMeasure μ]
    (x : EuclideanSpace ℝ (Fin d)) :
    Tendsto
      (fun m : ℕ ↦ multivariateCdf μ (WithLp.toLp 2 fun i ↦ x i - 1 / ((m : ℝ) + 1)))
      atTop (𝓝 (μ.real (strictLowerOrthant x))) := by
  let xSeq : ℕ → EuclideanSpace ℝ (Fin d) :=
    fun m ↦ WithLp.toLp 2 fun i ↦ x i - 1 / ((m : ℝ) + 1)
  have hmono : Monotone fun m ↦ lowerOrthant (xSeq m) := fun m n hmn ↦ by
    refine lowerOrthant_mono fun i ↦ sub_le_sub_left ?_ (x i)
    exact one_div_le_one_div_of_le (by positivity) (by exact_mod_cast Nat.add_le_add_right hmn 1)
  have hiUnion : (⋃ m : ℕ, lowerOrthant (xSeq m)) = strictLowerOrthant x := by
    ext y
    simp only [mem_iUnion, mem_lowerOrthant_iff, mem_strictLowerOrthant_iff, xSeq]
    refine ⟨fun ⟨m, hm⟩ i ↦ ?_, fun hy ↦ ?_⟩
    · have hpos : (0 : ℝ) < 1 / ((m : ℝ) + 1) := by positivity
      linarith [hm i]
    · have hex : ∀ i : Fin d, ∃ m : ℕ, 1 / ((m : ℝ) + 1) < x i - y i :=
        fun i ↦ exists_nat_one_div_lt (sub_pos.mpr (hy i))
      choose m_fn hm_fn using hex
      refine ⟨Finset.univ.sup m_fn, fun i ↦ ?_⟩
      have hle : 1 / (((Finset.univ.sup m_fn : ℕ) : ℝ) + 1) ≤ 1 / ((m_fn i : ℝ) + 1) :=
        one_div_le_one_div_of_le (by positivity)
          (by exact_mod_cast Nat.add_le_add_right (Finset.le_sup (Finset.mem_univ i)) 1)
      linarith [hm_fn i]
  have h1 := tendsto_measure_iUnion_atTop (μ := μ) hmono
  rw [hiUnion] at h1
  simpa only [multivariateCdf_def, Measure.real, Function.comp_def] using
    (ENNReal.tendsto_toReal (measure_ne_top μ (strictLowerOrthant x))).comp h1

private lemma tendsto_multivariateCdf_add_inv_succ {d : ℕ}
    (μ : Measure (EuclideanSpace ℝ (Fin d))) [IsFiniteMeasure μ]
    (x : EuclideanSpace ℝ (Fin d)) :
    Tendsto
      (fun m : ℕ ↦ multivariateCdf μ (WithLp.toLp 2 fun i ↦ x i + 1 / ((m : ℝ) + 1)))
      atTop (𝓝 (multivariateCdf μ x)) := by
  let xPlus : ℕ → EuclideanSpace ℝ (Fin d) :=
    fun m ↦ WithLp.toLp 2 fun i ↦ x i + 1 / ((m : ℝ) + 1)
  have hmeas : ∀ m, NullMeasurableSet (lowerOrthant (xPlus m)) μ :=
    fun m ↦ (measurableSet_lowerOrthant (xPlus m)).nullMeasurableSet
  have hanti : Antitone fun m ↦ lowerOrthant (xPlus m) := fun m n hmn ↦ by
    refine lowerOrthant_mono fun i ↦ add_le_add_right ?_ (x i)
    exact one_div_le_one_div_of_le (by positivity) (by exact_mod_cast Nat.add_le_add_right hmn 1)
  have hiInter : (⋂ m : ℕ, lowerOrthant (xPlus m)) = lowerOrthant x := by
    ext y
    simp only [mem_iInter, mem_lowerOrthant_iff, xPlus]
    refine ⟨fun hy i ↦ ge_of_tendsto (tendsto_add_inv_succ (x i))
      (Eventually.of_forall fun m ↦ hy m i), fun hy m i ↦ ?_⟩
    have hpos : (0 : ℝ) < 1 / ((m : ℝ) + 1) := by positivity
    linarith [hy i]
  have h1 := tendsto_measure_iInter_atTop hmeas hanti ⟨0, measure_ne_top μ _⟩
  rw [hiInter] at h1
  simpa only [multivariateCdf_def, Measure.real, Function.comp_def] using
    (ENNReal.tendsto_toReal (measure_ne_top μ (lowerOrthant x))).comp h1

/-- At every continuity point `x` of `multivariateCdf μ` for a finite Borel measure `μ` on
`EuclideanSpace ℝ (Fin d)`, the lower orthant `lowerOrthant x` has `μ`-null boundary. -/
theorem measure_frontier_lowerOrthant_eq_zero_of_continuousAt_multivariateCdf {d : ℕ}
    (μ : Measure (EuclideanSpace ℝ (Fin d))) [IsFiniteMeasure μ]
    {x : EuclideanSpace ℝ (Fin d)} (hx : ContinuousAt (multivariateCdf μ) x) :
    μ (frontier (lowerOrthant x)) = 0 := by
  have hxSeq_tendsto :
      Tendsto (fun m : ℕ ↦ WithLp.toLp 2 fun i ↦ x i - 1 / ((m : ℝ) + 1)) atTop (𝓝 x) :=
    tendsto_toLp_of_forall fun i ↦ tendsto_sub_inv_succ (x i)
  have heq : μ.real (strictLowerOrthant x) = multivariateCdf μ x :=
    tendsto_nhds_unique (tendsto_multivariateCdf_sub_inv_succ μ x)
      (hx.tendsto.comp hxSeq_tendsto)
  rw [frontier_lowerOrthant, ← measureReal_eq_zero_iff,
    measureReal_sdiff (strictLowerOrthant_subset_lowerOrthant x)
      (measurableSet_strictLowerOrthant x),
    heq, multivariateCdf_def, sub_self]

/-- For a finite Borel measure `μ` on `EuclideanSpace ℝ (Fin d)`, if `lowerOrthant x` has `μ`-null
topological boundary, then `multivariateCdf μ` is continuous at `x`. -/
theorem continuousAt_multivariateCdf_of_measure_frontier_lowerOrthant_eq_zero {d : ℕ}
    {μ : Measure (EuclideanSpace ℝ (Fin d))} [IsFiniteMeasure μ]
    {x : EuclideanSpace ℝ (Fin d)} (h : μ (frontier (lowerOrthant x)) = 0) :
    ContinuousAt (multivariateCdf μ) x := by
  let xMinus : ℕ → EuclideanSpace ℝ (Fin d) :=
    fun m ↦ WithLp.toLp 2 fun i ↦ x i - 1 / ((m : ℝ) + 1)
  let xPlus : ℕ → EuclideanSpace ℝ (Fin d) :=
    fun m ↦ WithLp.toLp 2 fun i ↦ x i + 1 / ((m : ℝ) + 1)
  have hstrict_eq : μ.real (strictLowerOrthant x) = multivariateCdf μ x := by
    have hdiff : μ.real (lowerOrthant x \ strictLowerOrthant x) = 0 := by
      rwa [← frontier_lowerOrthant, measureReal_eq_zero_iff]
    rw [measureReal_sdiff (strictLowerOrthant_subset_lowerOrthant x)
      (measurableSet_strictLowerOrthant x)] at hdiff
    linarith [multivariateCdf_def μ x]
  have hMinus : Tendsto (fun m ↦ multivariateCdf μ (xMinus m)) atTop (𝓝 (multivariateCdf μ x)) :=
    hstrict_eq ▸ tendsto_multivariateCdf_sub_inv_succ μ x
  have hgap : Tendsto (fun m ↦ multivariateCdf μ (xPlus m) - multivariateCdf μ (xMinus m))
      atTop (𝓝 0) := by
    simpa only [xPlus, sub_self] using (tendsto_multivariateCdf_add_inv_succ μ x).sub hMinus
  rw [Metric.continuousAt_iff']
  intro ε hε
  obtain ⟨m, hm⟩ := (hgap.eventually (gt_mem_nhds hε)).exists
  let U : Set (EuclideanSpace ℝ (Fin d)) :=
    ⋂ i : Fin d, (fun y : EuclideanSpace ℝ (Fin d) ↦ y i) ⁻¹'
      Ioo (x i - 1 / ((m : ℝ) + 1)) (x i + 1 / ((m : ℝ) + 1))
  have hU_open : IsOpen U :=
    isOpen_iInter_of_finite fun i ↦ isOpen_Ioo.preimage (PiLp.continuous_apply 2 _ i)
  have hxU : x ∈ U := mem_iInter.mpr fun i ↦ by
    have hpos : (0 : ℝ) < 1 / ((m : ℝ) + 1) := by positivity
    exact ⟨by linarith, by linarith⟩
  have hx_lo : multivariateCdf μ (xMinus m) ≤ multivariateCdf μ x :=
    multivariateCdf_mono μ fun i ↦ by
      simp only [xMinus]
      have hpos : (0 : ℝ) < 1 / ((m : ℝ) + 1) := by positivity
      linarith
  have hx_hi : multivariateCdf μ x ≤ multivariateCdf μ (xPlus m) :=
    multivariateCdf_mono μ fun i ↦ by
      simp only [xPlus]
      have hpos : (0 : ℝ) < 1 / ((m : ℝ) + 1) := by positivity
      linarith
  filter_upwards [hU_open.mem_nhds hxU] with y hyU
  have hy_lo : multivariateCdf μ (xMinus m) ≤ multivariateCdf μ y :=
    multivariateCdf_mono μ fun i ↦ (mem_iInter.mp hyU i).1.le
  have hy_hi : multivariateCdf μ y ≤ multivariateCdf μ (xPlus m) :=
    multivariateCdf_mono μ fun i ↦ (mem_iInter.mp hyU i).2.le
  rw [Real.dist_eq, abs_lt]
  exact ⟨by linarith, by linarith⟩

/-- For any finite Borel measure `μ` on `EuclideanSpace ℝ (Fin d)`, `multivariateCdf μ` is
continuous at `x` if and only if `lowerOrthant x` has `μ`-null topological boundary. -/
theorem continuousAt_multivariateCdf_iff_measure_frontier_lowerOrthant_eq_zero {d : ℕ}
    {μ : Measure (EuclideanSpace ℝ (Fin d))} [IsFiniteMeasure μ]
    {x : EuclideanSpace ℝ (Fin d)} :
    ContinuousAt (multivariateCdf μ) x ↔ μ (frontier (lowerOrthant x)) = 0 :=
  ⟨measure_frontier_lowerOrthant_eq_zero_of_continuousAt_multivariateCdf μ,
    continuousAt_multivariateCdf_of_measure_frontier_lowerOrthant_eq_zero⟩

/-- If every axis-parallel coordinate hyperplane `{y | y i = x i}` through `x` is `μ`-null, then
the lower orthant `lowerOrthant x` has `μ`-null topological boundary. -/
theorem measure_frontier_lowerOrthant_eq_zero_of_forall_coord_null {d : ℕ}
    {μ : Measure (EuclideanSpace ℝ (Fin d))} {x : EuclideanSpace ℝ (Fin d)}
    (h : ∀ i : Fin d, μ {y | y i = x i} = 0) :
    μ (frontier (lowerOrthant x)) = 0 :=
  measure_mono_null (frontier_lowerOrthant_subset_iUnion_coord_eq x) (measure_iUnion_null h)

/-- If every axis-parallel coordinate hyperplane through `x` has `μ`-measure zero for a finite
measure `μ`, then `multivariateCdf μ` is continuous at `x`. -/
theorem continuousAt_multivariateCdf_of_forall_coord_null {d : ℕ}
    (μ : Measure (EuclideanSpace ℝ (Fin d))) [IsFiniteMeasure μ]
    {x : EuclideanSpace ℝ (Fin d)} (hx : ∀ i : Fin d, μ {y | y i = x i} = 0) :
    ContinuousAt (multivariateCdf μ) x :=
  continuousAt_multivariateCdf_of_measure_frontier_lowerOrthant_eq_zero
    (measure_frontier_lowerOrthant_eq_zero_of_forall_coord_null hx)

/-- For any finite Borel measure `μ` on `EuclideanSpace ℝ (Fin d)` and coordinate `i : Fin d`, the
set of levels `t : ℝ` whose coordinate hyperplane `{y | y i = t}` is `μ`-null is dense in `ℝ`. -/
theorem dense_setOf_coord_null {d : ℕ} (μ : Measure (EuclideanSpace ℝ (Fin d)))
    [IsFiniteMeasure μ] (i : Fin d) :
    Dense {t : ℝ | μ {y | y i = t} = 0} := by
  have hcount : {t : ℝ | 0 < μ {y | y i = t}}.Countable := by
    refine Measure.countable_meas_pos_of_disjoint_iUnion
      (fun t ↦ (measurableSet_singleton t).preimage (PiLp.continuous_apply 2 _ i).measurable) ?_
    intro t₁ t₂ ht
    exact Set.disjoint_left.mpr fun y hy₁ hy₂ ↦ ht (hy₁.symm.trans hy₂)
  have hcompl : ({t : ℝ | 0 < μ {y | y i = t}})ᶜ = {t : ℝ | μ {y | y i = t} = 0} := by
    ext t
    simp [pos_iff_ne_zero]
  rw [← hcompl]
  exact hcount.dense_compl ℝ

/-- If `D i` is dense in `ℝ` for every coordinate `i : Fin d`, then `{x | ∀ i, x i ∈ D i}` is dense
in `EuclideanSpace ℝ (Fin d)`. -/
theorem dense_setOf_forall_mem {d : ℕ} {D : Fin d → Set ℝ} (hD : ∀ i, Dense (D i)) :
    Dense {x : EuclideanSpace ℝ (Fin d) | ∀ i, x i ∈ D i} := by
  have hpi : Dense (Set.univ.pi D) := dense_pi Set.univ fun i _ ↦ hD i
  have himg : (EuclideanSpace.equiv (Fin d) ℝ).symm '' Set.univ.pi D =
      {x : EuclideanSpace ℝ (Fin d) | ∀ i, x i ∈ D i} := by
    ext x
    simp only [mem_image, mem_univ_pi, mem_ofPred]
    exact ⟨fun ⟨f, hf, hfx⟩ i ↦ hfx ▸ hf i, fun hx ↦ ⟨x.ofLp, hx, rfl⟩⟩
  rw [← himg]
  exact (EuclideanSpace.equiv (Fin d) ℝ).symm.surjective.denseRange.dense_image
    (EuclideanSpace.equiv (Fin d) ℝ).symm.continuous hpi

/-- For any finite Borel measure `μ` on `EuclideanSpace ℝ (Fin d)`, the set of points `x` whose
axis-parallel coordinate hyperplanes are all `μ`-null is dense in `EuclideanSpace ℝ (Fin d)`. -/
theorem dense_setOf_forall_coord_null {d : ℕ} (μ : Measure (EuclideanSpace ℝ (Fin d)))
    [IsFiniteMeasure μ] :
    Dense {x : EuclideanSpace ℝ (Fin d) | ∀ i : Fin d, μ {y | y i = x i} = 0} :=
  dense_setOf_forall_mem (dense_setOf_coord_null μ)

/-- For any finite Borel measure `μ` on `EuclideanSpace ℝ (Fin d)`, the set of continuity points of
`multivariateCdf μ` is dense in `EuclideanSpace ℝ (Fin d)`. -/
theorem dense_continuousAt_multivariateCdf {d : ℕ} (μ : Measure (EuclideanSpace ℝ (Fin d)))
    [IsFiniteMeasure μ] :
    Dense {x : EuclideanSpace ℝ (Fin d) | ContinuousAt (multivariateCdf μ) x} :=
  (dense_setOf_forall_coord_null μ).mono fun _ hx ↦
    continuousAt_multivariateCdf_of_forall_coord_null μ hx

end ContinuityAndDensity

/-! ### Orthant Inclusion–Exclusion -/

section OrthantInclusionExclusion

/-- The half-open coordinate box `{y | ∀ i, a i < y i ∧ y i ≤ b i}` in
`EuclideanSpace ℝ (Fin d)`. -/
def orthantBox {d : ℕ} (a b : EuclideanSpace ℝ (Fin d)) : Set (EuclideanSpace ℝ (Fin d)) :=
  {y | ∀ i, a i < y i ∧ y i ≤ b i}

/-- Definitional unfolding of `ProbabilityTheory.orthantBox`. -/
theorem orthantBox_def {d : ℕ} (a b : EuclideanSpace ℝ (Fin d)) :
    orthantBox a b = {y | ∀ i, a i < y i ∧ y i ≤ b i} :=
  (rfl)

@[simp, grind =]
theorem mem_orthantBox_iff {d : ℕ} {a b y : EuclideanSpace ℝ (Fin d)} :
    y ∈ orthantBox a b ↔ ∀ i, a i < y i ∧ y i ≤ b i :=
  Iff.rfl

/-- Every half-open coordinate box in `EuclideanSpace ℝ (Fin d)` is Borel measurable. -/
@[measurability]
theorem measurableSet_orthantBox {d : ℕ} (a b : EuclideanSpace ℝ (Fin d)) :
    MeasurableSet (orthantBox a b) := by
  have heq : orthantBox a b =
      ⋂ i : Fin d, (fun y : EuclideanSpace ℝ (Fin d) ↦ y i) ⁻¹' Ioc (a i) (b i) :=
    Set.ext fun _ ↦ by simp
  rw [heq]
  exact MeasurableSet.iInter fun i ↦
    measurableSet_Ioc.preimage (PiLp.continuous_apply 2 _ i).measurable

/-- Whenever `a i ≤ b i` fails at some coordinate `i`, `orthantBox a b` is empty. -/
theorem orthantBox_eq_empty_of_not_forall_le {d : ℕ} {a b : EuclideanSpace ℝ (Fin d)}
    (hab : ¬ ∀ i, a i ≤ b i) :
    orthantBox a b = ∅ := by
  push Not at hab
  obtain ⟨i, hi⟩ := hab
  exact Set.eq_empty_of_forall_notMem fun y hy ↦ hi.not_ge ((hy i).1.le.trans (hy i).2)

/-- The intersection of two half-open coordinate boxes is the half-open coordinate box between the
coordinatewise maximum of their lower corners and minimum of their upper corners. -/
theorem orthantBox_inter_orthantBox {d : ℕ} (a₁ b₁ a₂ b₂ : EuclideanSpace ℝ (Fin d)) :
    orthantBox a₁ b₁ ∩ orthantBox a₂ b₂ =
      orthantBox (WithLp.toLp 2 fun i ↦ max (a₁ i) (a₂ i))
        (WithLp.toLp 2 fun i ↦ min (b₁ i) (b₂ i)) := by
  ext y
  simp only [mem_inter_iff, mem_orthantBox_iff, max_lt_iff, le_min_iff]
  exact ⟨fun ⟨h1, h2⟩ i ↦ ⟨⟨(h1 i).1, (h2 i).1⟩, ⟨(h1 i).2, (h2 i).2⟩⟩,
    fun h ↦ ⟨fun i ↦ ⟨(h i).1.1, (h i).2.1⟩, fun i ↦ ⟨(h i).1.2, (h i).2.2⟩⟩⟩

/-- The `J`-corner vertex between `a` and `b` in `EuclideanSpace ℝ (Fin d)`, taking coordinate
`a i` for `i ∈ J` and `b i` for `i ∉ J`. -/
def orthantCorner {d : ℕ} (a b : EuclideanSpace ℝ (Fin d)) (J : Finset (Fin d)) :
    EuclideanSpace ℝ (Fin d) :=
  WithLp.toLp 2 fun i ↦ if i ∈ J then a i else b i

/-- Definitional unfolding of `ProbabilityTheory.orthantCorner`. -/
theorem orthantCorner_def {d : ℕ} (a b : EuclideanSpace ℝ (Fin d)) (J : Finset (Fin d)) :
    orthantCorner a b J = WithLp.toLp 2 fun i ↦ if i ∈ J then a i else b i := (rfl)

@[simp, grind =]
theorem orthantCorner_apply {d : ℕ} (a b : EuclideanSpace ℝ (Fin d)) (J : Finset (Fin d))
    (i : Fin d) : orthantCorner a b J i = if i ∈ J then a i else b i := (rfl)

@[simp, grind =]
theorem orthantCorner_empty {d : ℕ} (a b : EuclideanSpace ℝ (Fin d)) :
    orthantCorner a b ∅ = b := by ext i; simp

@[simp, grind =]
theorem orthantCorner_univ {d : ℕ} (a b : EuclideanSpace ℝ (Fin d)) :
    orthantCorner a b Finset.univ = a := by ext i; simp

/-- Coordinate product grids `{x | ∀ i, x i ∈ D i}` are closed under arbitrary vertex selection
`orthantCorner a b J`. -/
theorem orthantCorner_mem_of_forall_mem {d : ℕ} {D : Fin d → Set ℝ}
    {a b : EuclideanSpace ℝ (Fin d)} (ha : ∀ i, a i ∈ D i) (hb : ∀ i, b i ∈ D i)
    (J : Finset (Fin d)) (i : Fin d) :
    orthantCorner a b J i ∈ D i := by
  rw [orthantCorner_apply]
  split_ifs
  · exact ha i
  · exact hb i

private lemma indicator_lowerOrthant_eq_prod {d : ℕ} (z y : EuclideanSpace ℝ (Fin d)) :
    (lowerOrthant z).indicator (1 : EuclideanSpace ℝ (Fin d) → ℝ) y =
      ∏ i : Fin d, (Iic (z i)).indicator (1 : ℝ → ℝ) (y i) := by
  by_cases hy : y ∈ lowerOrthant z
  · rw [indicator_of_mem hy, Pi.one_apply]
    exact (Finset.prod_eq_one fun i _ ↦ indicator_of_mem (hy i) (1 : ℝ → ℝ)).symm
  · rw [indicator_of_notMem hy]
    simp only [mem_lowerOrthant_iff] at hy
    push Not at hy
    obtain ⟨i₀, hi₀⟩ := hy
    exact (Finset.prod_eq_zero (Finset.mem_univ i₀)
      (indicator_of_notMem (not_le.mpr hi₀) (1 : ℝ → ℝ))).symm

/-- Pointwise inclusion–exclusion identity expressing the indicator of `orthantBox a b` (for
`∀ i, a i ≤ b i`) as a signed sum of indicators of `lowerOrthant (orthantCorner a b J)`. -/
theorem indicator_orthantBox_eq_sum_indicator_lowerOrthant {d : ℕ}
    {a b : EuclideanSpace ℝ (Fin d)} (hab : ∀ i, a i ≤ b i) (y : EuclideanSpace ℝ (Fin d)) :
    (orthantBox a b).indicator (1 : EuclideanSpace ℝ (Fin d) → ℝ) y =
      ∑ J : Finset (Fin d),
        (-1 : ℝ) ^ J.card *
          (lowerOrthant (orthantCorner a b J)).indicator (1 : EuclideanSpace ℝ (Fin d) → ℝ) y := by
  let f : Fin d → ℝ := fun i ↦ (Iic (b i)).indicator (1 : ℝ → ℝ) (y i)
  let g : Fin d → ℝ := fun i ↦ (Iic (a i)).indicator (1 : ℝ → ℝ) (y i)
  have hfg (i : Fin d) : f i - g i = (Ioc (a i) (b i)).indicator (1 : ℝ → ℝ) (y i) := by
    by_cases hya : y i ≤ a i
    · have hyb : y i ≤ b i := hya.trans (hab i)
      have hnot : y i ∉ Ioc (a i) (b i) := fun h ↦ h.1.not_ge hya
      simp [f, g, hya, hyb, hnot]
    · push Not at hya
      by_cases hyb : y i ≤ b i
      · have hmem : y i ∈ Ioc (a i) (b i) := ⟨hya, hyb⟩
        have hnota : y i ∉ Iic (a i) := not_le.mpr hya
        simp [f, g, hyb, hmem, hnota]
      · have hnot : y i ∉ Ioc (a i) (b i) := fun h ↦ hyb h.2
        have hnota : y i ∉ Iic (a i) := not_le.mpr hya
        simp [f, g, hyb, hnot, hnota]
  have hlhs : (orthantBox a b).indicator (1 : EuclideanSpace ℝ (Fin d) → ℝ) y =
      ∏ i : Fin d, (f i - g i) := by
    simp_rw [hfg]
    by_cases hy : y ∈ orthantBox a b
    · rw [indicator_of_mem hy, Pi.one_apply]
      exact (Finset.prod_eq_one fun i _ ↦ indicator_of_mem (hy i) (1 : ℝ → ℝ)).symm
    · rw [indicator_of_notMem hy]
      simp only [mem_orthantBox_iff] at hy
      push Not at hy
      obtain ⟨i₀, hi₀⟩ := hy
      have hnot : y i₀ ∉ Ioc (a i₀) (b i₀) := fun h ↦ (hi₀ h.1).not_ge h.2
      exact (Finset.prod_eq_zero (Finset.mem_univ i₀)
        (indicator_of_notMem hnot (1 : ℝ → ℝ))).symm
  rw [hlhs, Finset.prod_sub, Finset.powerset_univ]
  refine Finset.sum_congr rfl fun J _ ↦ ?_
  rw [mul_assoc, indicator_lowerOrthant_eq_prod]
  congr 1
  have hsplit : (∏ i : Fin d, (Iic (orthantCorner a b J i)).indicator (1 : ℝ → ℝ) (y i)) =
      (∏ i ∈ Finset.univ \ J, f i) * ∏ i ∈ J, g i := by
    have hdisj : Disjoint J (Finset.univ \ J) :=
      Finset.disjoint_left.mpr fun _ h1 h2 ↦ (Finset.mem_sdiff.mp h2).2 h1
    conv_lhs => rw [← Finset.union_sdiff_of_subset (Finset.subset_univ J), Finset.prod_union hdisj]
    rw [mul_comm]
    congr 1
    · exact Finset.prod_congr rfl fun i hi ↦ by simp [(Finset.mem_sdiff.mp hi).2, f]
    · exact Finset.prod_congr rfl fun i hi ↦ by simp [hi, g]
  exact hsplit.symm

private lemma integrable_and_integral_sum_finset {α Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    (s : Finset α) {f : α → Ω → ℝ} (hf : ∀ a ∈ s, Integrable (f a) μ) :
    Integrable (fun ω ↦ ∑ a ∈ s, f a ω) μ ∧
      ∫ ω, (∑ a ∈ s, f a ω) ∂μ = ∑ a ∈ s, ∫ ω, f a ω ∂μ := by
  classical
  induction s using Finset.induction_on with
  | empty => simp
  | insert a s ha ih =>
    obtain ⟨hint_s, hint_eq⟩ := ih fun a' ha' ↦ hf a' (Finset.mem_insert_of_mem ha')
    have hint_a := hf a (Finset.mem_insert_self a s)
    simp_rw [Finset.sum_insert ha]
    exact ⟨hint_a.add hint_s, by rw [integral_add hint_a hint_s, hint_eq]⟩

/-- **Orthant inclusion–exclusion formula.** For any finite Borel measure `μ` on
`EuclideanSpace ℝ (Fin d)` and `a, b` with `∀ i, a i ≤ b i`, the real mass of `orthantBox a b` is
given by the alternating sum of `multivariateCdf μ` over the `2 ^ d` corners
`orthantCorner a b J`. -/
theorem measureReal_orthantBox_eq_sum_multivariateCdf {d : ℕ}
    (μ : Measure (EuclideanSpace ℝ (Fin d))) [IsFiniteMeasure μ]
    {a b : EuclideanSpace ℝ (Fin d)} (hab : ∀ i, a i ≤ b i) :
    μ.real (orthantBox a b) =
      ∑ J : Finset (Fin d), (-1 : ℝ) ^ J.card * multivariateCdf μ (orthantCorner a b J) := by
  rw [← integral_indicator_one (measurableSet_orthantBox a b)]
  simp_rw [indicator_orthantBox_eq_sum_indicator_lowerOrthant hab]
  refine (integrable_and_integral_sum_finset (f := fun J y ↦ (-1 : ℝ) ^ J.card *
      (lowerOrthant (orthantCorner a b J)).indicator (1 : EuclideanSpace ℝ (Fin d) → ℝ) y)
    Finset.univ fun J _ ↦ ((integrable_const (1 : ℝ)).indicator
      (measurableSet_lowerOrthant (orthantCorner a b J))).const_mul _).2.trans ?_
  refine Finset.sum_congr rfl fun J _ ↦ ?_
  rw [integral_const_mul, integral_indicator_one (measurableSet_lowerOrthant _),
    multivariateCdf_def]

end OrthantInclusionExclusion

end ProbabilityTheory

/-! ### Multivariate Helly–Bray Theorem -/

namespace MeasureTheory.ProbabilityMeasure

section MultivariateHellyBray

variable {d : ℕ} {ι : Type*} {l : Filter ι}
  {μs : ι → ProbabilityMeasure (EuclideanSpace ℝ (Fin d))}
  {μ : ProbabilityMeasure (EuclideanSpace ℝ (Fin d))}

/-- Weak convergence of probability measures on `EuclideanSpace ℝ (Fin d)` implies convergence of
their multivariate cumulative distribution functions at every continuity point of the limiting
multivariate cumulative distribution function. -/
theorem tendsto_multivariateCdf_of_tendsto_of_continuousAt (h : Tendsto μs l (𝓝 μ))
    {x : EuclideanSpace ℝ (Fin d)}
    (hx : ContinuousAt (multivariateCdf (μ : Measure (EuclideanSpace ℝ (Fin d)))) x) :
    Tendsto (fun k ↦ multivariateCdf (μs k : Measure (EuclideanSpace ℝ (Fin d))) x) l
      (𝓝 (multivariateCdf (μ : Measure (EuclideanSpace ℝ (Fin d))) x)) := by
  have hnull : (μ : Measure (EuclideanSpace ℝ (Fin d))) (frontier (lowerOrthant x)) = 0 :=
    measure_frontier_lowerOrthant_eq_zero_of_continuousAt_multivariateCdf _ hx
  have hmeas := tendsto_measure_of_null_frontier_of_tendsto' h hnull
  simpa only [multivariateCdf_def, Measure.real, Function.comp_def] using
    (ENNReal.tendsto_toReal
      (measure_ne_top (μ : Measure (EuclideanSpace ℝ (Fin d))) (lowerOrthant x))).comp hmeas

/-- Pointwise convergence of multivariate cumulative distribution functions on a product
`{x | ∀ i, x i ∈ D i}` of dense subsets `D i ⊆ ℝ` implies weak convergence of probability measures
on `EuclideanSpace ℝ (Fin d)` along any countably generated filter. -/
theorem tendsto_of_tendsto_multivariateCdf_of_forall_dense [l.IsCountablyGenerated]
    {D : Fin d → Set ℝ} (hD : ∀ i, Dense (D i))
    (h : ∀ x : EuclideanSpace ℝ (Fin d), (∀ i, x i ∈ D i) →
      Tendsto (fun k ↦ multivariateCdf (μs k : Measure (EuclideanSpace ℝ (Fin d))) x) l
        (𝓝 (multivariateCdf (μ : Measure (EuclideanSpace ℝ (Fin d))) x))) :
    Tendsto μs l (𝓝 μ) := by
  let S : Set (Set (EuclideanSpace ℝ (Fin d))) :=
    {s | ∃ a b : EuclideanSpace ℝ (Fin d), (∀ i, a i ∈ D i) ∧ (∀ i, b i ∈ D i) ∧ s = orthantBox a b}
  have hpi : IsPiSystem S := by
    rintro _ ⟨a₁, b₁, ha₁, hb₁, rfl⟩ _ ⟨a₂, b₂, ha₂, hb₂, rfl⟩ -
    refine ⟨WithLp.toLp 2 fun i ↦ max (a₁ i) (a₂ i), WithLp.toLp 2 fun i ↦ min (b₁ i) (b₂ i),
      fun i ↦ by rcases max_choice (a₁ i) (a₂ i) with hmax | hmax <;> simp [hmax, ha₁ i, ha₂ i],
      fun i ↦ by rcases min_choice (b₁ i) (b₂ i) with hmin | hmin <;> simp [hmin, hb₁ i, hb₂ i],
      orthantBox_inter_orthantBox a₁ b₁ a₂ b₂⟩
  refine hpi.tendsto_probabilityMeasure_of_tendsto_of_mem ?_ ?_ ?_
  · rintro _ ⟨a, b, -, -, rfl⟩
    exact measurableSet_orthantBox a b
  · intro u hu x hx
    obtain ⟨r, hr, hball⟩ := Metric.isOpen_iff.mp hu x hx
    let δ : ℝ := r / ((d : ℝ) + 1)
    have hδ : 0 < δ := by positivity
    have hex_a : ∀ i : Fin d, ∃ t ∈ D i, x i - δ < t ∧ t < x i := fun i ↦ by
      obtain ⟨t, ⟨ht1, ht2⟩, htD⟩ :=
        (hD i).inter_open_nonempty (Ioo (x i - δ) (x i)) isOpen_Ioo (nonempty_Ioo.mpr (by linarith))
      exact ⟨t, htD, ht1, ht2⟩
    have hex_b : ∀ i : Fin d, ∃ t ∈ D i, x i < t ∧ t < x i + δ := fun i ↦ by
      obtain ⟨t, ⟨ht1, ht2⟩, htD⟩ :=
        (hD i).inter_open_nonempty (Ioo (x i) (x i + δ)) isOpen_Ioo (nonempty_Ioo.mpr (by linarith))
      exact ⟨t, htD, ht1, ht2⟩
    choose a_fn haD ha_lo ha_hi using hex_a
    choose b_fn hbD hb_lo hb_hi using hex_b
    let a : EuclideanSpace ℝ (Fin d) := WithLp.toLp 2 a_fn
    let b : EuclideanSpace ℝ (Fin d) := WithLp.toLp 2 b_fn
    refine ⟨orthantBox a b, ⟨a, b, haD, hbD, rfl⟩, ?_, fun y hy ↦ hball ?_⟩
    · let U : Set (EuclideanSpace ℝ (Fin d)) :=
        ⋂ i : Fin d, (fun z : EuclideanSpace ℝ (Fin d) ↦ z i) ⁻¹' Ioo (a i) (b i)
      have hU_open : IsOpen U :=
        isOpen_iInter_of_finite fun i ↦ isOpen_Ioo.preimage (PiLp.continuous_apply 2 _ i)
      have hxU : x ∈ U := mem_iInter.mpr fun i ↦ ⟨ha_hi i, hb_lo i⟩
      exact Filter.mem_of_superset (hU_open.mem_nhds hxU) fun z hz i ↦
        ⟨(mem_iInter.mp hz i).1, (mem_iInter.mp hz i).2.le⟩
    · rw [Metric.mem_ball]
      have hcoord (i : Fin d) : dist (y i) (x i) ^ 2 ≤ δ ^ 2 := by
        rw [Real.dist_eq, sq_abs]
        have hyi := hy i
        simp only [a, b] at hyi
        exact sq_le_sq.mpr <|
          (abs_le.mpr ⟨by linarith [ha_lo i, hyi.1], by linarith [hb_hi i, hyi.2]⟩).trans_eq
            (abs_of_pos hδ).symm
      have hsum : dist y x ^ 2 ≤ (d : ℝ) * δ ^ 2 := by
        rw [EuclideanSpace.dist_sq_eq]
        simpa using Finset.sum_le_sum fun i (_ : i ∈ Finset.univ) ↦ hcoord i
      have hstrict : (d : ℝ) * δ ^ 2 < r ^ 2 := by
        have hd1 : (0 : ℝ) < (d : ℝ) + 1 := by positivity
        have hlt : (d : ℝ) < ((d : ℝ) + 1) ^ 2 := by
          have hd0 : (0 : ℝ) ≤ d := Nat.cast_nonneg d
          nlinarith
        dsimp only [δ]
        rw [div_pow, mul_div_left_comm]
        exact mul_lt_of_lt_one_right (sq_pos_of_pos hr) ((div_lt_one (sq_pos_of_pos hd1)).mpr hlt)
      exact (sq_lt_sq₀ dist_nonneg hr.le).mp (hsum.trans_lt hstrict)
  · rintro _ ⟨a, b, ha, hb, rfl⟩
    by_cases hab : ∀ i, a i ≤ b i
    · rw [← NNReal.tendsto_coe]
      have hcoe (ρ : ProbabilityMeasure (EuclideanSpace ℝ (Fin d))) :
          (ρ (orthantBox a b) : ℝ) =
            ∑ J : Finset (Fin d),
              (-1 : ℝ) ^ J.card *
                multivariateCdf (ρ : Measure (EuclideanSpace ℝ (Fin d))) (orthantCorner a b J) := by
        rw [← ProbabilityMeasure.measureReal_eq_coe_coeFn,
          measureReal_orthantBox_eq_sum_multivariateCdf _ hab]
      simp_rw [hcoe]
      refine tendsto_sum_finset fun J _ ↦ Tendsto.const_mul _ (h _ fun i ↦ ?_)
      simp only [orthantCorner_apply]
      split_ifs
      · exact ha i
      · exact hb i
    · simp only [orthantBox_eq_empty_of_not_forall_le hab, coeFn_empty]
      exact tendsto_const_nhds

/-- **Multivariate Helly–Bray theorem.** Along a countably generated filter, probability measures on
`EuclideanSpace ℝ (Fin d)` converge weakly if and only if their multivariate cumulative distribution
functions converge pointwise at every continuity point of the limiting multivariate cumulative
distribution function. -/
theorem tendsto_iff_forall_continuousAt_tendsto_multivariateCdf [l.IsCountablyGenerated] :
    Tendsto μs l (𝓝 μ) ↔
      ∀ x : EuclideanSpace ℝ (Fin d),
        ContinuousAt (multivariateCdf (μ : Measure (EuclideanSpace ℝ (Fin d)))) x →
          Tendsto (fun k ↦ multivariateCdf (μs k : Measure (EuclideanSpace ℝ (Fin d))) x) l
            (𝓝 (multivariateCdf (μ : Measure (EuclideanSpace ℝ (Fin d))) x)) where
  mp h _ hx := tendsto_multivariateCdf_of_tendsto_of_continuousAt h hx
  mpr h :=
    tendsto_of_tendsto_multivariateCdf_of_forall_dense
      (dense_setOf_coord_null (μ : Measure (EuclideanSpace ℝ (Fin d)))) fun x hx ↦
        h x (continuousAt_multivariateCdf_of_forall_coord_null _ hx)

end MultivariateHellyBray

end MeasureTheory.ProbabilityMeasure

namespace MeasureTheory

section TendstoInDistributionMultivariateCdf

variable {d : ℕ} {ι Ω' : Type*} {Ω : ι → Type*} {m : ∀ k, MeasurableSpace (Ω k)}
  {μ : (k : ι) → Measure (Ω k)} [∀ k, IsProbabilityMeasure (μ k)]
  {m' : MeasurableSpace Ω'} {μ' : Measure Ω'} [IsProbabilityMeasure μ']
  {X : (k : ι) → Ω k → EuclideanSpace ℝ (Fin d)}
  {Z : Ω' → EuclideanSpace ℝ (Fin d)} {l : Filter ι}

/-- Convergence in distribution of `EuclideanSpace ℝ (Fin d)`-valued random vectors implies
convergence of their multivariate cumulative distribution functions at every continuity point of the
limiting multivariate cumulative distribution function. -/
protected theorem TendstoInDistribution.tendsto_multivariateCdf_of_continuousAt
    (h : TendstoInDistribution X l Z μ μ') {x : EuclideanSpace ℝ (Fin d)}
    (hx : ContinuousAt (multivariateCdf (μ'.map Z)) x) :
    Tendsto (fun k ↦ multivariateCdf ((μ k).map (X k)) x) l
      (𝓝 (multivariateCdf (μ'.map Z) x)) :=
  ProbabilityMeasure.tendsto_multivariateCdf_of_tendsto_of_continuousAt h.tendsto hx

/-- Pointwise convergence of multivariate cumulative distribution functions of
`EuclideanSpace ℝ (Fin d)`-valued random vectors on a product `{x | ∀ i, x i ∈ D i}` of dense
subsets `D i ⊆ ℝ` implies convergence in distribution along any countably generated filter. -/
protected theorem TendstoInDistribution.of_tendsto_multivariateCdf_of_forall_dense
    [l.IsCountablyGenerated] (hX : ∀ k, AEMeasurable (X k) (μ k)) (hZ : AEMeasurable Z μ')
    {D : Fin d → Set ℝ} (hD : ∀ i, Dense (D i))
    (h : ∀ x : EuclideanSpace ℝ (Fin d), (∀ i, x i ∈ D i) →
      Tendsto (fun k ↦ multivariateCdf ((μ k).map (X k)) x) l
        (𝓝 (multivariateCdf (μ'.map Z) x))) :
    TendstoInDistribution X l Z μ μ' where
  forall_aemeasurable := hX
  aemeasurable_limit := hZ
  tendsto := ProbabilityMeasure.tendsto_of_tendsto_multivariateCdf_of_forall_dense hD h

/-- **Multivariate Helly–Bray theorem for random vectors.** Along a countably generated filter,
`EuclideanSpace ℝ (Fin d)`-valued random vectors converge in distribution if and only if their
multivariate cumulative distribution functions converge at every continuity point of the limiting
multivariate cumulative distribution function. -/
theorem tendstoInDistribution_iff_forall_continuousAt_tendsto_multivariateCdf
    [l.IsCountablyGenerated] (hX : ∀ k, AEMeasurable (X k) (μ k)) (hZ : AEMeasurable Z μ') :
    TendstoInDistribution X l Z μ μ' ↔
      ∀ x : EuclideanSpace ℝ (Fin d),
        ContinuousAt (multivariateCdf (μ'.map Z)) x →
          Tendsto (fun k ↦ multivariateCdf ((μ k).map (X k)) x) l
            (𝓝 (multivariateCdf (μ'.map Z) x)) where
  mp h _ hx := h.tendsto_multivariateCdf_of_continuousAt hx
  mpr h :=
    TendstoInDistribution.of_tendsto_multivariateCdf_of_forall_dense hX hZ
      (dense_setOf_coord_null (μ'.map Z)) fun x hx ↦
        h x (continuousAt_multivariateCdf_of_forall_coord_null (μ'.map Z) hx)

/-- Unpacked event-probability form of the multivariate Helly–Bray theorem: along a countably
generated filter, `EuclideanSpace ℝ (Fin d)`-valued random vectors converge in distribution if and
only if `(μ k).real {ω | ∀ i, X k ω i ≤ x i} → μ'.real {ω' | ∀ i, Z ω' i ≤ x i}` at every
continuity point `x` of `multivariateCdf (μ'.map Z)`. -/
theorem tendstoInDistribution_iff_forall_continuousAt_tendsto_measureReal_le
    [l.IsCountablyGenerated] (hX : ∀ k, AEMeasurable (X k) (μ k)) (hZ : AEMeasurable Z μ') :
    TendstoInDistribution X l Z μ μ' ↔
      ∀ x : EuclideanSpace ℝ (Fin d),
        ContinuousAt (multivariateCdf (μ'.map Z)) x →
          Tendsto (fun k ↦ (μ k).real {ω | ∀ i, X k ω i ≤ x i}) l
            (𝓝 (μ'.real {ω' | ∀ i, Z ω' i ≤ x i})) := by
  rw [tendstoInDistribution_iff_forall_continuousAt_tendsto_multivariateCdf hX hZ]
  simp_rw [fun x ↦ multivariateCdf_map hZ x, fun k x ↦ multivariateCdf_map (hX k) x]

end TendstoInDistributionMultivariateCdf

end MeasureTheory

/-! ### Upper-Orthant Non-Complementarity & Boundary Sharpness Counterexamples -/

namespace ProbabilityTheory

private lemma dirac_apply_eq_zero_of_notMem {α : Type*} [MeasurableSpace α] {x : α} {s : Set α}
    (hs : MeasurableSet s) (hx : x ∉ s) :
    Measure.dirac x s = 0 := by
  rw [Measure.dirac_apply' x hs, indicator_of_notMem hx]

private lemma dirac_apply_eq_one_of_mem {α : Type*} [MeasurableSpace α] {x : α} {s : Set α}
    (hs : MeasurableSet s) (hx : x ∈ s) :
    Measure.dirac x s = 1 := by
  rw [Measure.dirac_apply' x hs, indicator_of_mem hx, Pi.one_apply]

/-- In every positive dimension `1 ≤ d`, the closed lower orthant `lowerOrthant x` and the strict
upper orthant `upperOrthant x` are disjoint. -/
theorem disjoint_lowerOrthant_upperOrthant {d : ℕ} (hd : 1 ≤ d)
    (x : EuclideanSpace ℝ (Fin d)) :
    Disjoint (lowerOrthant x) (upperOrthant x) :=
  Set.disjoint_left.mpr fun _ hlow hupp ↦ (hlow ⟨0, by omega⟩).not_gt (hupp ⟨0, by omega⟩)

/-- The complement of `lowerOrthant x ∪ upperOrthant x` in `EuclideanSpace ℝ (Fin d)` consists of
those vectors `y` having at least one coordinate strictly above `x` and at least one coordinate at
or below `x`. -/
theorem compl_lowerOrthant_union_upperOrthant {d : ℕ} (x : EuclideanSpace ℝ (Fin d)) :
    (lowerOrthant x ∪ upperOrthant x)ᶜ = {y | (∃ i, x i < y i) ∧ (∃ j, y j ≤ x j)} := by
  ext y
  simp only [mem_compl_iff, mem_union, mem_lowerOrthant_iff, mem_upperOrthant_iff, not_or,
    not_forall, not_le, not_lt, mem_ofPred]

/-- In every dimension `2 ≤ d`, the mixed-sign complement `(lowerOrthant x ∪ upperOrthant x)ᶜ` is
nonempty for every `x : EuclideanSpace ℝ (Fin d)`. -/
theorem nonempty_compl_lowerOrthant_union_upperOrthant {d : ℕ} (hd : 2 ≤ d)
    (x : EuclideanSpace ℝ (Fin d)) :
    ((lowerOrthant x ∪ upperOrthant x)ᶜ).Nonempty := by
  rw [compl_lowerOrthant_union_upperOrthant]
  refine ⟨WithLp.toLp 2 fun k : Fin d ↦ if k.1 = 0 then x k + 1 else x k,
    ⟨⟨0, by omega⟩, by simp⟩, ⟨⟨1, by omega⟩, by simp⟩⟩

/-- **Failure of upper-orthant complementarity and single-point convergence transfer (`2 ≤ d`).**
For `p` with `p 0 = 1` and `p k = -1` (`k ≠ 0`), `q` with `q k = -1`, `μ_n = Measure.dirac p`, and
`μ = Measure.dirac q` on `EuclideanSpace ℝ (Fin d)` (`2 ≤ d`), the origin `0` is a continuity point
of `multivariateCdf μ` with `μ (frontier (upperOrthant 0)) = 0`, every `μ_n` satisfies
`multivariateCdf (μ_n n) 0 + (μ_n n).real (upperOrthant 0) = 0`, and
`(μ_n n).real (upperOrthant 0) → μ.real (upperOrthant 0)` even though `multivariateCdf (μ_n n) 0`
fails to converge to `multivariateCdf μ 0`. -/
theorem upperOrthant_noncomplement_dirac_discrepancy {d : ℕ} (hd : 2 ≤ d) :
    let p : EuclideanSpace ℝ (Fin d) := WithLp.toLp 2 fun i ↦ if i.1 = 0 then 1 else -1
    let q : EuclideanSpace ℝ (Fin d) := WithLp.toLp 2 fun _ ↦ -1
    let μ_n : ℕ → Measure (EuclideanSpace ℝ (Fin d)) := fun _ ↦ Measure.dirac p
    let μ : Measure (EuclideanSpace ℝ (Fin d)) := Measure.dirac q
    ContinuousAt (multivariateCdf μ) 0 ∧
      μ (frontier (upperOrthant 0)) = 0 ∧
      (∀ n, multivariateCdf (μ_n n) 0 + (μ_n n).real (upperOrthant 0) = 0) ∧
      Tendsto (fun n ↦ (μ_n n).real (upperOrthant 0)) atTop (𝓝 (μ.real (upperOrthant 0))) ∧
      ¬ Tendsto (fun n ↦ multivariateCdf (μ_n n) 0) atTop (𝓝 (multivariateCdf μ 0)) := by
  intro p q μ_n μ
  let i₀ : Fin d := ⟨0, by omega⟩
  let i₁ : Fin d := ⟨1, by omega⟩
  have hp_not_low : p ∉ lowerOrthant 0 := fun h ↦ by
    have h0 : p i₀ ≤ 0 := by simpa using h i₀
    norm_num [p, i₀] at h0
  have hp_not_upp : p ∉ upperOrthant 0 := fun h ↦ by
    have h1 : 0 < p i₁ := by simpa using h i₁
    norm_num [p, i₁] at h1
  have hq_low : q ∈ lowerOrthant 0 := fun i ↦ by simp [q]
  have hq_not_upp : q ∉ upperOrthant 0 := fun h ↦ by
    have h0 : 0 < q i₀ := by simpa using h i₀
    norm_num [q, i₀] at h0
  have hp_cdf : multivariateCdf (Measure.dirac p) 0 = 0 := by
    simp [multivariateCdf_def, Measure.real,
      dirac_apply_eq_zero_of_notMem (measurableSet_lowerOrthant 0) hp_not_low]
  have hp_upp : (Measure.dirac p).real (upperOrthant 0) = 0 := by
    simp [Measure.real, dirac_apply_eq_zero_of_notMem (measurableSet_upperOrthant 0) hp_not_upp]
  have hq_cdf : multivariateCdf μ 0 = 1 := by
    simp [μ, multivariateCdf_def, Measure.real,
      dirac_apply_eq_one_of_mem (measurableSet_lowerOrthant 0) hq_low]
  have hq_upp : μ.real (upperOrthant 0) = 0 := by
    simp [μ, Measure.real, dirac_apply_eq_zero_of_notMem (measurableSet_upperOrthant 0) hq_not_upp]
  refine ⟨?_, ?_, fun _ ↦ by simp [μ_n, hp_cdf, hp_upp], ?_, ?_⟩
  · refine continuousAt_multivariateCdf_of_forall_coord_null μ fun i ↦ ?_
    refine dirac_apply_eq_zero_of_notMem
      ((measurableSet_singleton _).preimage (PiLp.continuous_apply 2 _ i).measurable) ?_
    simp [q]
  · refine dirac_apply_eq_zero_of_notMem isClosed_frontier.measurableSet fun hfr ↦ ?_
    rw [frontier_upperOrthant] at hfr
    have h0 : 0 ≤ q i₀ := by simpa using hfr.1 i₀
    norm_num [q, i₀] at h0
  · simp [μ_n, hp_upp, hq_upp]
  · simp only [μ_n, hp_cdf, hq_cdf]
    exact fun h ↦ zero_ne_one (tendsto_nhds_unique tendsto_const_nhds h)

/-- **Positive upper-orthant boundary mass and weak-limit failure at a continuity point (`2 ≤ d`).**
For `z` with `z 0 = 0` and `z k = 1` (`k ≠ 0`), `z_n n` with `z_n n 0 = ((n : ℝ) + 1)⁻¹` and
`z_n n k = 1` (`k ≠ 0`), `μs n = (Measure.dirac (z_n n)).toProbabilityMeasure`, and
`μ = (Measure.dirac z).toProbabilityMeasure` on `EuclideanSpace ℝ (Fin d)` (`2 ≤ d`), `μs` converges
weakly to `μ`, the origin `0` is a continuity point of `multivariateCdf μ` with `μ {0} = 0` and
`μ (frontier (lowerOrthant 0)) = 0`, yet `μ (frontier (upperOrthant 0)) = 1` and
`(μs n : Measure _).real (upperOrthant 0) = 1` fails to converge to
`(μ : Measure _).real (upperOrthant 0) = 0`. -/
theorem upperOrthant_positive_frontier_weak_limit_discrepancy {d : ℕ} (hd : 2 ≤ d) :
    let z : EuclideanSpace ℝ (Fin d) := WithLp.toLp 2 fun i ↦ if i.1 = 0 then 0 else 1
    let z_n : ℕ → EuclideanSpace ℝ (Fin d) :=
      fun n ↦ WithLp.toLp 2 fun i ↦ if i.1 = 0 then ((n : ℝ) + 1)⁻¹ else 1
    let μs : ℕ → ProbabilityMeasure (EuclideanSpace ℝ (Fin d)) :=
      fun n ↦ (Measure.dirac (z_n n)).toProbabilityMeasure
    let μ : ProbabilityMeasure (EuclideanSpace ℝ (Fin d)) :=
      (Measure.dirac z).toProbabilityMeasure
    Tendsto μs atTop (𝓝 μ) ∧
      ContinuousAt (multivariateCdf (μ : Measure (EuclideanSpace ℝ (Fin d)))) 0 ∧
      (μ : Measure (EuclideanSpace ℝ (Fin d))) {0} = 0 ∧
      (μ : Measure (EuclideanSpace ℝ (Fin d))) (frontier (lowerOrthant 0)) = 0 ∧
      (μ : Measure (EuclideanSpace ℝ (Fin d))) (frontier (upperOrthant 0)) = 1 ∧
      (∀ n, (μs n : Measure (EuclideanSpace ℝ (Fin d))).real (upperOrthant 0) = 1) ∧
      (μ : Measure (EuclideanSpace ℝ (Fin d))).real (upperOrthant 0) = 0 ∧
      ¬ Tendsto
          (fun n ↦ (μs n : Measure (EuclideanSpace ℝ (Fin d))).real (upperOrthant 0))
          atTop
          (𝓝 ((μ : Measure (EuclideanSpace ℝ (Fin d))).real (upperOrthant 0))) := by
  intro z z_n μs μ
  let i₀ : Fin d := ⟨0, by omega⟩
  let i₁ : Fin d := ⟨1, by omega⟩
  have hz_tendsto : Tendsto z_n atTop (𝓝 z) := by
    refine tendsto_toLp_of_forall fun i ↦ ?_
    by_cases hi : i.1 = 0
    · have hfn : (fun n : ℕ ↦ (if i.1 = 0 then ((n : ℝ) + 1)⁻¹ else 1)) =
          fun n : ℕ ↦ 1 / ((n : ℝ) + 1) := by ext n; simp [hi, one_div]
      have hval : z i = 0 := by simp [z, hi]
      rw [hfn, hval]
      exact tendsto_one_div_add_atTop_nhds_zero_nat
    · have hfn : (fun n : ℕ ↦ (if i.1 = 0 then ((n : ℝ) + 1)⁻¹ else 1)) = fun _ ↦ (1 : ℝ) := by
        ext n; simp [hi]
      have hval : z i = 1 := by simp [z, hi]
      rw [hfn, hval]
      exact tendsto_const_nhds
  have hz_not_fr_low : z ∉ frontier (lowerOrthant 0) := fun hfr ↦ by
    rw [frontier_lowerOrthant] at hfr
    have h1 : z i₁ ≤ 0 := by simpa using hfr.1 i₁
    norm_num [z, i₁] at h1
  have hfr_low_zero :
      (μ : Measure (EuclideanSpace ℝ (Fin d))) (frontier (lowerOrthant 0)) = 0 :=
    dirac_apply_eq_zero_of_notMem isClosed_frontier.measurableSet hz_not_fr_low
  have hz_not_upp : z ∉ upperOrthant 0 := fun h ↦ by
    have h0 : 0 < z i₀ := by simpa using h i₀
    norm_num [z, i₀] at h0
  have hz_fr_upp : z ∈ frontier (upperOrthant 0) := by
    rw [frontier_upperOrthant]
    refine ⟨fun i ↦ ?_, hz_not_upp⟩
    by_cases hi : i.1 = 0 <;> simp [z, hi]
  have hzn_upp (n : ℕ) : z_n n ∈ upperOrthant 0 := fun i ↦ by
    by_cases hi : i.1 = 0
    · simp only [PiLp.zero_apply, z_n, hi, ↓reduceIte]
      positivity
    · simp [z_n, hi]
  have hμs_upp (n : ℕ) :
      (μs n : Measure (EuclideanSpace ℝ (Fin d))).real (upperOrthant 0) = 1 := by
    simp [μs, Measure.real, dirac_apply_eq_one_of_mem (measurableSet_upperOrthant 0) (hzn_upp n)]
  have hμ_upp : (μ : Measure (EuclideanSpace ℝ (Fin d))).real (upperOrthant 0) = 0 := by
    simp [μ, Measure.real, dirac_apply_eq_zero_of_notMem (measurableSet_upperOrthant 0) hz_not_upp]
  refine ⟨?_,
    continuousAt_multivariateCdf_of_measure_frontier_lowerOrthant_eq_zero hfr_low_zero,
    ?_, hfr_low_zero,
    dirac_apply_eq_one_of_mem isClosed_frontier.measurableSet hz_fr_upp,
    hμs_upp, hμ_upp, ?_⟩
  · rw [ProbabilityMeasure.tendsto_iff_forall_lintegral_tendsto]
    intro f
    have hf_meas : Measurable fun x ↦ (f x : ℝ≥0∞) :=
      (ENNReal.continuous_coe.comp f.continuous).measurable
    simp_rw [μs, μ, Measure.coe_toProbabilityMeasure, lintegral_dirac' _ hf_meas]
    exact ((ENNReal.continuous_coe.comp f.continuous).tendsto z).comp hz_tendsto
  · refine dirac_apply_eq_zero_of_notMem (measurableSet_singleton 0) fun hz0 ↦ ?_
    have h1 : z i₁ = 0 := by simpa using congrArg (fun v : EuclideanSpace ℝ (Fin d) ↦ v i₁) hz0
    norm_num [z, i₁] at h1
  · simp only [hμs_upp, hμ_upp]
    exact fun h ↦ one_ne_zero (tendsto_nhds_unique tendsto_const_nhds h)

/-- **Planar upper-orthant boundary sharpness witness.** There exist a probability space `(Ω, P)`, a
measurable atomless planar random vector `X : Ω → EuclideanSpace ℝ (Fin 2)` (`∀ z, P {X = z} = 0`),
and a continuity point `x` of `multivariateCdf (P.map X)` such that
`P {ω | X ω ∈ frontier (lowerOrthant x)} = 0`, yet `P {ω | X ω ∈ frontier (upperOrthant x)} = 1`
and `P.real {ω | X ω ∈ lowerOrthant x} ≠ 1 - P.real {ω | X ω ∈ upperOrthant x}`. -/
theorem exists_atomless_continuousAt_multivariateCdf_frontier_upperOrthant_eq_one :
    ∃ (Ω : Type) (_ : MeasurableSpace Ω) (P : Measure Ω) (_ : IsProbabilityMeasure P)
      (X : Ω → EuclideanSpace ℝ (Fin 2)) (x : EuclideanSpace ℝ (Fin 2)),
      Measurable X ∧
      (∀ z, P {ω | X ω = z} = 0) ∧
      ContinuousAt (multivariateCdf (P.map X)) x ∧
      P {ω | X ω ∈ frontier (lowerOrthant x)} = 0 ∧
      P {ω | X ω ∈ frontier (upperOrthant x)} = 1 ∧
      P.real {ω | X ω ∈ lowerOrthant x} ≠ 1 - P.real {ω | X ω ∈ upperOrthant x} := by
  let P : Measure ℝ := volume.restrict (Ioo (0 : ℝ) 1)
  have hP : IsProbabilityMeasure P := ⟨by
    rw [Measure.restrict_apply_univ, Real.volume_Ioo, sub_zero, ENNReal.ofReal_one]⟩
  let X : ℝ → EuclideanSpace ℝ (Fin 2) :=
    fun ω ↦ (EuclideanSpace.equiv (Fin 2) ℝ).symm ![0, 1 + ω]
  have hX_cont : Continuous X :=
    (EuclideanSpace.equiv (Fin 2) ℝ).symm.continuous.comp <|
      continuous_pi fun i ↦ by fin_cases i <;> dsimp <;> fun_prop
  have hX_meas : Measurable X := hX_cont.measurable
  have hX0 (ω : ℝ) : X ω 0 = 0 := rfl
  have hX1 (ω : ℝ) : X ω 1 = 1 + ω := rfl
  refine ⟨ℝ, inferInstance, P, hP, X, 0, hX_meas, ?_, ?_, ?_, ?_, ?_⟩
  · intro z
    have hsub : {ω : ℝ | X ω = z} ⊆ {z 1 - 1} := fun ω hω ↦ by
      have h1 : 1 + ω = z 1 := by
        simpa [hX1] using congrArg (fun v : EuclideanSpace ℝ (Fin 2) ↦ v 1) hω
      exact mem_singleton_iff.mpr (by linarith)
    exact measure_mono_null hsub <| nonpos_iff_eq_zero.mp <|
      (Measure.restrict_apply_le (Ioo (0 : ℝ) 1) {z 1 - 1}).trans_eq (measure_singleton _)
  · have hzero_on : ∀ y : EuclideanSpace ℝ (Fin 2), y 1 < 1 → multivariateCdf (P.map X) y = 0 := by
      intro y hy1
      rw [multivariateCdf_map hX_meas.aemeasurable, measureReal_def,
        Measure.restrict_apply' measurableSet_Ioo]
      have hempty : {ω : ℝ | ∀ i, X ω i ≤ y i} ∩ Ioo (0 : ℝ) 1 = ∅ :=
        Set.eq_empty_of_forall_notMem fun ω ⟨hω_le, hω_Ioo⟩ ↦ by linarith [hω_le 1, hX1 ω, hω_Ioo.1]
      rw [hempty]
      simp
    have hopen : IsOpen ((fun y : EuclideanSpace ℝ (Fin 2) ↦ y 1) ⁻¹' Iio (1 : ℝ)) :=
      isOpen_Iio.preimage (PiLp.continuous_apply 2 _ 1)
    have hmem : (0 : EuclideanSpace ℝ (Fin 2)) ∈
        (fun y : EuclideanSpace ℝ (Fin 2) ↦ y 1) ⁻¹' Iio (1 : ℝ) := by simp
    refine (continuousAt_const (y := (0 : ℝ))).congr ?_
    filter_upwards [hopen.mem_nhds hmem] with y hy using (hzero_on y hy).symm
  · rw [Measure.restrict_apply' measurableSet_Ioo]
    have hempty : {ω : ℝ | X ω ∈ frontier (lowerOrthant 0)} ∩ Ioo (0 : ℝ) 1 = ∅ :=
      Set.eq_empty_of_forall_notMem fun ω ⟨hω_fr, hω_Ioo⟩ ↦ by
        rw [frontier_lowerOrthant] at hω_fr
        have hle : X ω 1 ≤ 0 := by simpa using hω_fr.1 1
        linarith [hX1 ω, hω_Ioo.1]
    rw [hempty, measure_empty]
  · rw [Measure.restrict_apply' measurableSet_Ioo]
    have hinter : {ω : ℝ | X ω ∈ frontier (upperOrthant 0)} ∩ Ioo (0 : ℝ) 1 = Ioo (0 : ℝ) 1 := by
      refine Set.inter_eq_right.mpr fun ω hω ↦ ?_
      rw [mem_ofPred, frontier_upperOrthant, Set.mem_sdiff, mem_ofPred, mem_upperOrthant_iff]
      refine ⟨fun i ↦ ?_, fun hup ↦ (lt_irrefl (0 : ℝ)) (by simpa [hX0] using hup 0)⟩
      fin_cases i
      · simp [hX0]
      · simp only [Fin.mk_one, PiLp.zero_apply, hX1]
        linarith [hω.1]
    rw [hinter, Real.volume_Ioo, sub_zero, ENNReal.ofReal_one]
  · have hlow : P.real {ω : ℝ | X ω ∈ lowerOrthant 0} = 0 := by
      rw [measureReal_def, Measure.restrict_apply' measurableSet_Ioo]
      have hempty : {ω : ℝ | X ω ∈ lowerOrthant 0} ∩ Ioo (0 : ℝ) 1 = ∅ :=
        Set.eq_empty_of_forall_notMem fun ω ⟨hω_le, hω_Ioo⟩ ↦ by
          have hle : X ω 1 ≤ 0 := by simpa using hω_le 1
          linarith [hX1 ω, hω_Ioo.1]
      rw [hempty]
      simp
    have hupp : P.real {ω : ℝ | X ω ∈ upperOrthant 0} = 0 := by
      have hempty : {ω : ℝ | X ω ∈ upperOrthant 0} = ∅ :=
        Set.eq_empty_of_forall_notMem fun ω hω ↦
          (lt_irrefl (0 : ℝ)) (by simpa [hX0] using hω 0)
      rw [hempty, measureReal_empty]
    rw [hlow, hupp, sub_zero]
    exact zero_ne_one

end ProbabilityTheory
