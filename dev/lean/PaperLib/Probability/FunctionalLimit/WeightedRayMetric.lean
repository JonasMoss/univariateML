module

public import PaperLib.Probability.FunctionalLimit.ConvergenceModes
public import Mathlib.MeasureTheory.Constructions.BorelSpace.ContinuousMap

import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

/-!
# Exponentially Weighted Uniform Metric on Half-Line Continuous Paths

This module develops the exponentially weighted uniform metric on the space `C(ℝ≥0, E)` of
continuous paths on the nonnegative real half-line $[0, \infty)$ taking values in a pseudometric
(or metric) space `E`:

1. **Truncated compact-interval uniform distance (`ContinuousMap.supDistOnIic`)**: for
   `x, y : C(ℝ≥0, E)` and `T : ℝ`, `ContinuousMap.supDistOnIic x y T` is the supremum of
   `dist (x s) (y s)` over the compact interval `Set.Iic T.toNNReal`, satisfying nonnegativity,
   attainment on `Set.Iic T.toNNReal`, monotonicity in `T`, symmetry, and the triangle inequality.
2. **Exponentially weighted uniform metric (`ContinuousMap.weightedRayDist`)**: integrating the
   truncated quantity `min 1 (supDistOnIic x y t)` against `Real.exp (-t)` on `(0, ∞)` yields a
   bounded `[0, 1]`-valued metric on `C(ℝ≥0, E)` (for `[MetricSpace E]`), together with explicit
   two-sided quantitative comparison bounds against `supDistOnIic x y T`.
3. **Metric wrapper and compact-open compatibility (`ContinuousMap.WeightedRay`)**: equips the
   type synonym `ContinuousMap.WeightedRay E` with `PseudoMetricSpace` / `MetricSpace` and Borel
   `MeasurableSpace`, proves that `weightedRayDist` metrizes uniform convergence on compact subsets
   of `ℝ≥0`, and constructs the canonical homeomorphism `WeightedRay E ≃ₜ C(ℝ≥0, E)` (and Borel
   measurable equivalence `WeightedRay E ≃ᵐ C(ℝ≥0, E)`).
4. **Probabilistic convergence bridge**: proves that uniform convergence in probability on every
   compact horizon `[0, T]` implies `MeasureTheory.TendstoInMeasure` in `WeightedRay E`, and
   deduces via `MeasureTheory.tendstoInMeasure_iff_tendstoInDistribution_of_ae_const` both
   `MeasureTheory.TendstoInDistribution` and convergence of expectations for bounded continuous
   functionals, illustrated with `[Nontrivial]` positive and negative witnesses on `C(ℝ≥0, ℝ)`.

## Main declarations

* `ContinuousMap.supDistOnIic`, `ContinuousMap.supDistOnIic_def`,
  `ContinuousMap.supDistOnIic_nonneg`, `ContinuousMap.supDistOnIic_self`,
  `ContinuousMap.supDistOnIic_symm`, `ContinuousMap.dist_le_supDistOnIic`,
  `ContinuousMap.exists_mem_Iic_dist_eq_supDistOnIic`, `ContinuousMap.supDistOnIic_le_iff`,
  `ContinuousMap.supDistOnIic_mono`, `ContinuousMap.supDistOnIic_triangle`.
* `ContinuousMap.weightedRayDist`, `ContinuousMap.weightedRayDist_def`,
  `ContinuousMap.weightedRayDist_nonneg`, `ContinuousMap.weightedRayDist_self`,
  `ContinuousMap.weightedRayDist_symm`, `ContinuousMap.weightedRayDist_triangle`,
  `ContinuousMap.weightedRayDist_le_one`, `ContinuousMap.weightedRayDist_eq_zero_iff`.
* `ContinuousMap.weightedRayDist_le_min_one_supDistOnIic_add_exp`,
  `ContinuousMap.exp_mul_le_weightedRayDist_of_le_supDistOnIic`.
* `ContinuousMap.WeightedRay`, `ContinuousMap.WeightedRay.ofContinuousMap`,
  `ContinuousMap.WeightedRay.toContinuousMap`,
  `ContinuousMap.WeightedRay.instPseudoMetricSpace`, `ContinuousMap.WeightedRay.instMetricSpace`,
  `ContinuousMap.weightedRayDist_tendsto_zero_iff_compact_uniform`,
  `ContinuousMap.WeightedRay.toContinuousMapHomeomorph`,
  `ContinuousMap.WeightedRay.toContinuousMapMeasurableEquiv`.
* `MeasureTheory.tendstoInMeasure_weightedRay_of_forall_compact_uniform`,
  `MeasureTheory.tendstoInDistribution_weightedRay_of_forall_compact_uniform`,
  `MeasureTheory.tendsto_integral_weightedRay_of_forall_compact_uniform`,
  `MeasureTheory.tendsto_integral_bounded_continuous_weightedRay_of_forall_compact_uniform`,
  `MeasureTheory.tendsto_integral_continuousMap_of_forall_compact_uniform`,
  `MeasureTheory.tendstoInDistribution_continuousMap_of_forall_compact_uniform`.
* `ContinuousMap.exists_nontrivial_weightedRayDist_tendsto_zero_sup_one_witness`,
  `ContinuousMap.exists_nontrivial_weightedRayDist_not_tendsto_zero_witness`,
  `MeasureTheory.exists_nontrivial_tendstoInDistribution_weightedRay_witness`.
-/

public section

open Filter MeasureTheory Metric Set TopologicalSpace
open scoped BoundedContinuousFunction ENNReal NNReal Topology

namespace ContinuousMap

/-! ### Truncated compact-interval uniform distance on `C(ℝ≥0, E)` -/

section SupDistOnIic

variable {E : Type*} [PseudoMetricSpace E]

/-- Supremum distance between two half-line continuous paths `x, y : C(ℝ≥0, E)` on the compact
initial segment `Set.Iic T.toNNReal`. -/
noncomputable def supDistOnIic (x y : C(ℝ≥0, E)) (T : ℝ) : ℝ :=
  sSup ((fun s : ℝ≥0 ↦ dist (x s) (y s)) '' Set.Iic T.toNNReal)

/-- Definitional expansion of `ContinuousMap.supDistOnIic`. -/
theorem supDistOnIic_def (x y : C(ℝ≥0, E)) (T : ℝ) :
    supDistOnIic x y T = sSup ((fun s : ℝ≥0 ↦ dist (x s) (y s)) '' Set.Iic T.toNNReal) := by
  rfl

private lemma isCompact_Iic_nnreal (b : ℝ≥0) : IsCompact (Set.Iic b) := by
  have hEq : Set.Iic b = Set.Icc 0 b := by ext s; simp
  rw [hEq]
  exact isCompact_Icc

private lemma isCompact_image_dist_Iic (x y : C(ℝ≥0, E)) (T : ℝ) :
    IsCompact ((fun s : ℝ≥0 ↦ dist (x s) (y s)) '' Set.Iic T.toNNReal) :=
  (isCompact_Iic_nnreal T.toNNReal).image ((map_continuous x).dist (map_continuous y))

private lemma image_dist_Iic_nonempty (x y : C(ℝ≥0, E)) (T : ℝ) :
    ((fun s : ℝ≥0 ↦ dist (x s) (y s)) '' Set.Iic T.toNNReal).Nonempty :=
  ⟨dist (x 0) (y 0), 0, Set.mem_Iic.mpr bot_le, rfl⟩

/-- The truncated path distance `ContinuousMap.supDistOnIic x y T` is always nonnegative. -/
theorem supDistOnIic_nonneg (x y : C(ℝ≥0, E)) (T : ℝ) : 0 ≤ supDistOnIic x y T :=
  Real.sSup_nonneg <| by rintro _ ⟨_, -, rfl⟩; exact dist_nonneg

/-- The truncated path distance from a path to itself vanishes identically. -/
@[simp, grind =]
theorem supDistOnIic_self (x : C(ℝ≥0, E)) (T : ℝ) : supDistOnIic x x T = 0 :=
  le_antisymm
    (Real.sSup_le (by rintro _ ⟨s, -, rfl⟩; simp) le_rfl)
    (supDistOnIic_nonneg x x T)

/-- Symmetry of `ContinuousMap.supDistOnIic`. -/
theorem supDistOnIic_symm (x y : C(ℝ≥0, E)) (T : ℝ) :
    supDistOnIic x y T = supDistOnIic y x T := by
  simp only [supDistOnIic_def, dist_comm]

/-- Pointwise distances on `Set.Iic T.toNNReal` are bounded by `supDistOnIic x y T`. -/
theorem dist_le_supDistOnIic {x y : C(ℝ≥0, E)} {T : ℝ} {s : ℝ≥0} (hs : s ≤ T.toNNReal) :
    dist (x s) (y s) ≤ supDistOnIic x y T :=
  le_csSup (isCompact_image_dist_Iic x y T).bddAbove ⟨s, hs, rfl⟩

/-- Pointwise distances for `(s : ℝ) ≤ T` are bounded by `supDistOnIic x y T`. -/
theorem dist_le_supDistOnIic_of_le {x y : C(ℝ≥0, E)} {T : ℝ} {s : ℝ≥0} (hs : (s : ℝ) ≤ T) :
    dist (x s) (y s) ≤ supDistOnIic x y T :=
  dist_le_supDistOnIic ((Real.le_toNNReal_iff_coe_le (s.coe_nonneg.trans hs)).mpr hs)

/-- On the compact nonempty interval `Set.Iic T.toNNReal`, `supDistOnIic x y T` is attained. -/
theorem exists_mem_Iic_dist_eq_supDistOnIic (x y : C(ℝ≥0, E)) (T : ℝ) :
    ∃ s ∈ Set.Iic T.toNNReal, dist (x s) (y s) = supDistOnIic x y T :=
  (isCompact_image_dist_Iic x y T).sSup_mem (image_dist_Iic_nonempty x y T)

/-- Upper-bound characterization of `ContinuousMap.supDistOnIic`. -/
theorem supDistOnIic_le_iff {x y : C(ℝ≥0, E)} {T C : ℝ} :
    supDistOnIic x y T ≤ C ↔ ∀ s ≤ T.toNNReal, dist (x s) (y s) ≤ C :=
  ⟨fun h _ hs ↦ (dist_le_supDistOnIic hs).trans h,
    fun h ↦ csSup_le (image_dist_Iic_nonempty x y T) <| by
      rintro _ ⟨s, hs, rfl⟩; exact h s hs⟩

/-- `T ↦ supDistOnIic x y T` is monotone nondecreasing. -/
theorem supDistOnIic_mono (x y : C(ℝ≥0, E)) : Monotone (supDistOnIic x y) := by
  intro T₁ T₂ hT
  rw [supDistOnIic_le_iff]
  intro s hs
  exact dist_le_supDistOnIic (hs.trans (Real.toNNReal_mono hT))

/-- Triangle inequality for `ContinuousMap.supDistOnIic`. -/
theorem supDistOnIic_triangle (x y z : C(ℝ≥0, E)) (T : ℝ) :
    supDistOnIic x z T ≤ supDistOnIic x y T + supDistOnIic y z T := by
  rw [supDistOnIic_le_iff]
  intro s hs
  exact (dist_triangle (x s) (y s) (z s)).trans
    (add_le_add (dist_le_supDistOnIic hs) (dist_le_supDistOnIic hs))

/-- For `T ≤ 0`, `supDistOnIic x y T` equals the time-`0` distance `dist (x 0) (y 0)`. -/
@[simp, grind =]
theorem supDistOnIic_of_nonpos (x y : C(ℝ≥0, E)) {T : ℝ} (hT : T ≤ 0) :
    supDistOnIic x y T = dist (x 0) (y 0) := by
  refine le_antisymm ?_ (dist_le_supDistOnIic bot_le)
  rw [supDistOnIic_le_iff]
  intro s hs
  rw [Real.toNNReal_of_nonpos hT, nonpos_iff_eq_zero] at hs
  rw [hs]

end SupDistOnIic

/-! ### Exponentially weighted uniform metric on `C(ℝ≥0, E)` -/

section WeightedRayDist

variable {E : Type*} [PseudoMetricSpace E]

/-- Exponentially weighted uniform distance on `C(ℝ≥0, E)`, obtained by integrating the truncated
supremum distance `min 1 (supDistOnIic x y t)` against `Real.exp (-t)` over `(0, ∞)`. -/
noncomputable def weightedRayDist (x y : C(ℝ≥0, E)) : ℝ :=
  ∫ t in Set.Ioi (0 : ℝ), Real.exp (-t) * min 1 (supDistOnIic x y t)

/-- Definitional expansion of `ContinuousMap.weightedRayDist`. -/
theorem weightedRayDist_def (x y : C(ℝ≥0, E)) :
    weightedRayDist x y =
      ∫ t in Set.Ioi (0 : ℝ), Real.exp (-t) * min 1 (supDistOnIic x y t) := by
  rfl

private lemma measurable_min_one_supDistOnIic (x y : C(ℝ≥0, E)) :
    Measurable fun t : ℝ ↦ min 1 (supDistOnIic x y t) := by
  have hmono : Monotone fun t : ℝ ↦ min 1 (supDistOnIic x y t) :=
    fun _ _ hab ↦ min_le_min_left 1 (supDistOnIic_mono x y hab)
  exact hmono.measurable

private lemma integrableOn_weightedRayIntegrand (x y : C(ℝ≥0, E)) :
    IntegrableOn (fun t : ℝ ↦ Real.exp (-t) * min 1 (supDistOnIic x y t)) (Set.Ioi 0) := by
  refine Integrable.mono' (integrableOn_exp_neg_Ioi 0) ?_ ?_
  · exact ((Real.continuous_exp.comp continuous_neg).measurable.mul
      (measurable_min_one_supDistOnIic x y)).aestronglyMeasurable
  · refine Eventually.of_forall fun t ↦ ?_
    have h0 : 0 ≤ min 1 (supDistOnIic x y t) := le_min zero_le_one (supDistOnIic_nonneg x y t)
    have h1 : min 1 (supDistOnIic x y t) ≤ 1 := min_le_left _ _
    rw [Real.norm_eq_abs, abs_mul, abs_of_nonneg (Real.exp_pos _).le, abs_of_nonneg h0]
    exact mul_le_of_le_one_right (Real.exp_pos _).le h1

/-- `ContinuousMap.weightedRayDist` is always nonnegative. -/
theorem weightedRayDist_nonneg (x y : C(ℝ≥0, E)) : 0 ≤ weightedRayDist x y := by
  rw [weightedRayDist_def]
  refine setIntegral_nonneg measurableSet_Ioi fun t _ ↦ ?_
  exact mul_nonneg (Real.exp_pos _).le (le_min zero_le_one (supDistOnIic_nonneg x y t))

/-- The weighted-ray distance from a continuous path to itself is zero. -/
@[simp, grind =]
theorem weightedRayDist_self (x : C(ℝ≥0, E)) : weightedRayDist x x = 0 := by
  simp [weightedRayDist_def]

/-- Symmetry of `ContinuousMap.weightedRayDist`. -/
theorem weightedRayDist_symm (x y : C(ℝ≥0, E)) :
    weightedRayDist x y = weightedRayDist y x := by
  simp only [weightedRayDist_def, supDistOnIic_symm]

private lemma min_one_add_le {a b : ℝ} (ha : 0 ≤ a) (hb : 0 ≤ b) :
    min 1 (a + b) ≤ min 1 a + min 1 b := by
  rcases le_total a 1 with ha1 | ha1 <;> rcases le_total b 1 with hb1 | hb1
  · simp [min_eq_right ha1, min_eq_right hb1]
  · calc
      min 1 (a + b) ≤ 1 := min_le_left _ _
      _ = 0 + 1 := (zero_add 1).symm
      _ ≤ min 1 a + min 1 b := add_le_add (le_min zero_le_one ha) (le_min le_rfl hb1)
  · calc
      min 1 (a + b) ≤ 1 := min_le_left _ _
      _ = 1 + 0 := (add_zero 1).symm
      _ ≤ min 1 a + min 1 b := add_le_add (le_min le_rfl ha1) (le_min zero_le_one hb)
  · calc
      min 1 (a + b) ≤ 1 := min_le_left _ _
      _ ≤ 1 + 1 := by norm_num
      _ = min 1 a + min 1 b := by simp [min_eq_left ha1, min_eq_left hb1]

/-- Triangle inequality for `ContinuousMap.weightedRayDist`. -/
theorem weightedRayDist_triangle (x y z : C(ℝ≥0, E)) :
    weightedRayDist x z ≤ weightedRayDist x y + weightedRayDist y z := by
  simp only [weightedRayDist_def]
  rw [← integral_add (integrableOn_weightedRayIntegrand x y)
    (integrableOn_weightedRayIntegrand y z)]
  refine setIntegral_mono_on (integrableOn_weightedRayIntegrand x z)
    ((integrableOn_weightedRayIntegrand x y).add (integrableOn_weightedRayIntegrand y z))
    measurableSet_Ioi fun t _ ↦ ?_
  have hmin : min 1 (supDistOnIic x z t) ≤
      min 1 (supDistOnIic x y t) + min 1 (supDistOnIic y z t) :=
    (min_le_min_left 1 (supDistOnIic_triangle x y z t)).trans
      (min_one_add_le (supDistOnIic_nonneg x y t) (supDistOnIic_nonneg y z t))
  calc
    Real.exp (-t) * min 1 (supDistOnIic x z t)
        ≤ Real.exp (-t) * (min 1 (supDistOnIic x y t) + min 1 (supDistOnIic y z t)) :=
      mul_le_mul_of_nonneg_left hmin (Real.exp_pos _).le
    _ = Real.exp (-t) * min 1 (supDistOnIic x y t) +
        Real.exp (-t) * min 1 (supDistOnIic y z t) := by ring

/-- `ContinuousMap.weightedRayDist` is bounded above by `1`. -/
theorem weightedRayDist_le_one (x y : C(ℝ≥0, E)) : weightedRayDist x y ≤ 1 := by
  calc
    weightedRayDist x y
        ≤ ∫ t in Set.Ioi (0 : ℝ), Real.exp (-t) := by
      rw [weightedRayDist_def]
      refine setIntegral_mono_on (integrableOn_weightedRayIntegrand x y)
        (integrableOn_exp_neg_Ioi 0) measurableSet_Ioi fun t _ ↦ ?_
      exact mul_le_of_le_one_right (Real.exp_pos _).le (min_le_left _ _)
    _ = 1 := integral_exp_neg_Ioi_zero

/-- **Upper comparison bound**: for any horizon `T ≥ 0`, `weightedRayDist x y` is controlled by
`min 1 (supDistOnIic x y T) + Real.exp (-T)`. -/
theorem weightedRayDist_le_min_one_supDistOnIic_add_exp (x y : C(ℝ≥0, E)) {T : ℝ}
    (hT : 0 ≤ T) :
    weightedRayDist x y ≤ min 1 (supDistOnIic x y T) + Real.exp (-T) := by
  let f : ℝ → ℝ := fun t ↦ Real.exp (-t) * min 1 (supDistOnIic x y t)
  have hf_int : IntegrableOn f (Set.Ioi 0) := integrableOn_weightedRayIntegrand x y
  have hsplit : Set.Ioi (0 : ℝ) = Set.Ioc 0 T ∪ Set.Ioi T := (Set.Ioc_union_Ioi_eq_Ioi hT).symm
  have h_union : weightedRayDist x y = (∫ t in Set.Ioc 0 T, f t) + ∫ t in Set.Ioi T, f t := by
    rw [weightedRayDist_def, hsplit]
    exact setIntegral_union Ioc_disjoint_Ioi_same measurableSet_Ioi
      (hf_int.mono_set Set.Ioc_subset_Ioi_self)
      (hf_int.mono_set (Set.Ioi_subset_Ioi hT))
  have h_left : ∫ t in Set.Ioc 0 T, f t ≤ min 1 (supDistOnIic x y T) := by
    have h_m : 0 ≤ min 1 (supDistOnIic x y T) := le_min zero_le_one (supDistOnIic_nonneg x y T)
    calc
      ∫ t in Set.Ioc 0 T, f t
          ≤ ∫ t in Set.Ioc 0 T, min 1 (supDistOnIic x y T) * Real.exp (-t) := by
        refine setIntegral_mono_on (hf_int.mono_set Set.Ioc_subset_Ioi_self)
          (((integrableOn_exp_neg_Ioi 0).mono_set Set.Ioc_subset_Ioi_self).const_mul _)
          measurableSet_Ioc fun t ht ↦ ?_
        rw [mul_comm (min 1 _)]
        exact mul_le_mul_of_nonneg_left
          (min_le_min_left 1 (supDistOnIic_mono x y ht.2)) (Real.exp_pos _).le
      _ = min 1 (supDistOnIic x y T) * ∫ t in Set.Ioc 0 T, Real.exp (-t) :=
        integral_const_mul _ _
      _ ≤ min 1 (supDistOnIic x y T) * ∫ t in Set.Ioi 0, Real.exp (-t) := by
        refine mul_le_mul_of_nonneg_left ?_ h_m
        exact setIntegral_mono_set (integrableOn_exp_neg_Ioi 0)
          (Eventually.of_forall fun t ↦ (Real.exp_pos _).le)
          Set.Ioc_subset_Ioi_self.eventuallySubset
      _ = min 1 (supDistOnIic x y T) := by rw [integral_exp_neg_Ioi_zero, mul_one]
  have h_right : ∫ t in Set.Ioi T, f t ≤ Real.exp (-T) := by
    calc
      ∫ t in Set.Ioi T, f t ≤ ∫ t in Set.Ioi T, Real.exp (-t) := by
        refine setIntegral_mono_on (hf_int.mono_set (Set.Ioi_subset_Ioi hT))
          (integrableOn_exp_neg_Ioi T) measurableSet_Ioi fun t _ ↦ ?_
        exact mul_le_of_le_one_right (Real.exp_pos _).le (min_le_left _ _)
      _ = Real.exp (-T) := integral_exp_neg_Ioi T
  rw [h_union]
  exact add_le_add h_left h_right

/-- **Lower comparison bound**: for `0 < T` and `δ ∈ (0, 1]`, exceeding `δ` on `[0, T]` forces an
explicit exponential lower bound on `weightedRayDist x y`. -/
theorem exp_mul_le_weightedRayDist_of_le_supDistOnIic {x y : C(ℝ≥0, E)} {T δ : ℝ}
    (hT : 0 < T) (hδ0 : 0 < δ) (hδ1 : δ ≤ 1) (hsup : δ ≤ supDistOnIic x y T) :
    Real.exp (-(T + 1)) * (1 - Real.exp (-1)) * δ ≤ weightedRayDist x y := by
  let f : ℝ → ℝ := fun t ↦ Real.exp (-t) * min 1 (supDistOnIic x y t)
  have hf_int : IntegrableOn f (Set.Ioi 0) := integrableOn_weightedRayIntegrand x y
  have hIoc_sub : Set.Ioc T (T + 1) ⊆ Set.Ioi 0 := fun t ht ↦ hT.trans ht.1
  have h_set_mono : ∫ t in Set.Ioc T (T + 1), f t ≤ weightedRayDist x y := by
    rw [weightedRayDist_def]
    refine setIntegral_mono_set hf_int (Eventually.of_forall fun t ↦ ?_) hIoc_sub.eventuallySubset
    exact mul_nonneg (Real.exp_pos _).le (le_min zero_le_one (supDistOnIic_nonneg x y t))
  have h_exp_int : ∫ t in Set.Ioc T (T + 1), Real.exp (-t) =
      Real.exp (-T) * (1 - Real.exp (-1)) := by
    have hsplit : Set.Ioi T = Set.Ioc T (T + 1) ∪ Set.Ioi (T + 1) :=
      (Set.Ioc_union_Ioi_eq_Ioi (by linarith)).symm
    have h_eq : ∫ t in Set.Ioi T, Real.exp (-t) =
        (∫ t in Set.Ioc T (T + 1), Real.exp (-t)) + ∫ t in Set.Ioi (T + 1), Real.exp (-t) := by
      rw [hsplit]
      exact setIntegral_union Ioc_disjoint_Ioi_same measurableSet_Ioi
        ((integrableOn_exp_neg_Ioi T).mono_set Set.Ioc_subset_Ioi_self)
        (integrableOn_exp_neg_Ioi (T + 1))
    rw [integral_exp_neg_Ioi T, integral_exp_neg_Ioi (T + 1)] at h_eq
    have hsub : ∫ t in Set.Ioc T (T + 1), Real.exp (-t) =
        Real.exp (-T) - Real.exp (-(T + 1)) := by linarith
    rw [hsub, show -(T + 1) = -T + -1 by ring, Real.exp_add]
    ring
  have h_lower_Ioc : Real.exp (-T) * (1 - Real.exp (-1)) * δ ≤
      ∫ t in Set.Ioc T (T + 1), f t := by
    calc
      Real.exp (-T) * (1 - Real.exp (-1)) * δ
          = (∫ t in Set.Ioc T (T + 1), Real.exp (-t)) * δ := by rw [h_exp_int]
      _ = ∫ t in Set.Ioc T (T + 1), Real.exp (-t) * δ := (integral_mul_const _ _).symm
      _ ≤ ∫ t in Set.Ioc T (T + 1), f t := by
        refine setIntegral_mono_on
          (((integrableOn_exp_neg_Ioi T).mono_set Set.Ioc_subset_Ioi_self).mul_const _)
          (hf_int.mono_set hIoc_sub) measurableSet_Ioc fun t ht ↦ ?_
        have hmin : δ ≤ min 1 (supDistOnIic x y t) :=
          le_min hδ1 (hsup.trans (supDistOnIic_mono x y ht.1.le))
        exact mul_le_mul_of_nonneg_left hmin (Real.exp_pos _).le
  have h_exp_le : Real.exp (-(T + 1)) * (1 - Real.exp (-1)) * δ ≤
      Real.exp (-T) * (1 - Real.exp (-1)) * δ := by
    have h1m : 0 ≤ 1 - Real.exp (-1) := sub_nonneg.mpr (Real.exp_le_one_iff.mpr (by norm_num))
    have hexp : Real.exp (-(T + 1)) ≤ Real.exp (-T) := Real.exp_le_exp.mpr (by linarith)
    exact mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_right hexp h1m) hδ0.le
  exact h_exp_le.trans (h_lower_Ioc.trans h_set_mono)

end WeightedRayDist

/-- For a metric target space `E`, `weightedRayDist x y = 0` iff `x = y`. -/
@[simp, grind =]
theorem weightedRayDist_eq_zero_iff {E : Type*} [MetricSpace E] {x y : C(ℝ≥0, E)} :
    weightedRayDist x y = 0 ↔ x = y := by
  refine ⟨fun h0 ↦ ContinuousMap.ext fun s ↦ ?_, fun hxy ↦ hxy ▸ weightedRayDist_self x⟩
  by_contra hne
  have hpos : 0 < dist (x s) (y s) := dist_pos.mpr hne
  let δ : ℝ := min 1 (dist (x s) (y s))
  have hδ0 : 0 < δ := lt_min zero_lt_one hpos
  have hδ1 : δ ≤ 1 := min_le_left _ _
  let T : ℝ := (s : ℝ) + 1
  have hT : 0 < T := by positivity
  have hs_le : (s : ℝ) ≤ T := by dsimp only [T]; linarith
  have hsup : δ ≤ supDistOnIic x y T :=
    (min_le_right _ _).trans (dist_le_supDistOnIic_of_le hs_le)
  have hlow := exp_mul_le_weightedRayDist_of_le_supDistOnIic hT hδ0 hδ1 hsup
  have h1m : 0 < 1 - Real.exp (-1) := sub_pos.mpr (Real.exp_lt_one_iff.mpr (by norm_num))
  have hpos_low : 0 < Real.exp (-(T + 1)) * (1 - Real.exp (-1)) * δ := by positivity
  linarith

/-! ### Canonical metric wrapper `ContinuousMap.WeightedRay` and compact-open topology -/

/-- Type synonym for `C(ℝ≥0, E)` equipped with the exponentially weighted uniform metric
`ContinuousMap.weightedRayDist`, metrizing uniform convergence on compact subsets of `ℝ≥0`. -/
@[ext]
structure WeightedRay (E : Type*) [TopologicalSpace E] where
  /-- View a half-line continuous path `x : C(ℝ≥0, E)` in the weighted-ray metric space. -/
  ofContinuousMap ::
  /-- Underlying half-line continuous path in `C(ℝ≥0, E)`. -/
  toContinuousMap : C(ℝ≥0, E)

namespace WeightedRay

section Basic

variable {E : Type*} [TopologicalSpace E]

@[simp]
theorem toContinuousMap_ofContinuousMap (x : C(ℝ≥0, E)) :
    (ofContinuousMap x).toContinuousMap = x := by
  rfl

@[simp, grind =]
theorem ofContinuousMap_toContinuousMap (x : WeightedRay E) :
    ofContinuousMap x.toContinuousMap = x := by
  rfl

/-- `WeightedRay.toContinuousMap` is injective. -/
theorem toContinuousMap_injective :
    Function.Injective (toContinuousMap : WeightedRay E → C(ℝ≥0, E)) :=
  fun _ _ h ↦ WeightedRay.ext h

/-- `WeightedRay.ofContinuousMap` is injective. -/
theorem ofContinuousMap_injective :
    Function.Injective (ofContinuousMap : C(ℝ≥0, E) → WeightedRay E) :=
  fun _ _ h ↦ congrArg toContinuousMap h

/-- Canonical equivalence between `WeightedRay E` and `C(ℝ≥0, E)`. -/
def toContinuousMapEquiv : WeightedRay E ≃ C(ℝ≥0, E) where
  toFun := toContinuousMap
  invFun := ofContinuousMap
  left_inv _ := rfl
  right_inv _ := rfl

@[simp, grind =]
theorem toContinuousMapEquiv_apply (x : WeightedRay E) :
    toContinuousMapEquiv x = x.toContinuousMap := by
  rfl

@[simp, grind =]
theorem toContinuousMapEquiv_symm_apply (x : C(ℝ≥0, E)) :
    toContinuousMapEquiv.symm x = ofContinuousMap x := by
  rfl

end Basic

section PseudoMetricInstances

variable {E : Type*} [PseudoMetricSpace E]

/-- Pseudometric space structure on `WeightedRay E` induced by `ContinuousMap.weightedRayDist`. -/
noncomputable instance instPseudoMetricSpace : PseudoMetricSpace (WeightedRay E) where
  dist x y := weightedRayDist x.toContinuousMap y.toContinuousMap
  dist_self x := weightedRayDist_self x.toContinuousMap
  dist_comm x y := weightedRayDist_symm x.toContinuousMap y.toContinuousMap
  dist_triangle x y z :=
    weightedRayDist_triangle x.toContinuousMap y.toContinuousMap z.toContinuousMap

/-- Borel measurable space on `WeightedRay E` induced by its weighted-ray topology. -/
noncomputable instance instMeasurableSpace : MeasurableSpace (WeightedRay E) := borel _

/-- `WeightedRay E` carries its canonical Borel σ-algebra. -/
instance instBorelSpace : BorelSpace (WeightedRay E) := ⟨rfl⟩

/-- Distance on `WeightedRay E` in terms of `ContinuousMap.weightedRayDist`. -/
@[simp, grind =]
theorem dist_eq (x y : WeightedRay E) :
    dist x y = weightedRayDist x.toContinuousMap y.toContinuousMap := by
  rfl

/-- Distance between `ofContinuousMap x` and `ofContinuousMap y` is `weightedRayDist x y`. -/
@[grind =]
theorem dist_ofContinuousMap (x y : C(ℝ≥0, E)) :
    dist (ofContinuousMap x) (ofContinuousMap y) = weightedRayDist x y := by
  rfl

end PseudoMetricInstances

/-- Metric space structure on `WeightedRay E` when `E` is a `MetricSpace`. -/
noncomputable instance instMetricSpace {E : Type*} [MetricSpace E] :
    MetricSpace (WeightedRay E) where
  toPseudoMetricSpace := instPseudoMetricSpace
  eq_of_dist_eq_zero h := WeightedRay.ext <| weightedRayDist_eq_zero_iff.mp h

end WeightedRay

section CompactOpenCompatibility

variable {ι E : Type*} [PseudoMetricSpace E]

/-- Convergence to `0` in `ContinuousMap.weightedRayDist` along an arbitrary filter `l` is
equivalent to uniform convergence on every compact initial segment `[0, T]`. -/
theorem weightedRayDist_tendsto_zero_iff_compact_uniform {l : Filter ι}
    {f : ι → C(ℝ≥0, E)} {g : C(ℝ≥0, E)} :
    Tendsto (fun i ↦ weightedRayDist (f i) g) l (𝓝 0) ↔
      ∀ T : ℝ≥0, ∀ δ > 0, ∀ᶠ i in l, ∀ s ≤ T, dist (f i s) (g s) < δ := by
  constructor
  · intro h T δ hδ
    let T' : ℝ := max (T : ℝ) 1
    let δ' : ℝ := min δ 1
    have hT' : 0 < T' := by positivity
    have hδ'0 : 0 < δ' := lt_min hδ zero_lt_one
    have hδ'1 : δ' ≤ 1 := min_le_right _ _
    let c : ℝ := Real.exp (-(T' + 1)) * (1 - Real.exp (-1)) * δ'
    have h1m : 0 < 1 - Real.exp (-1) := sub_pos.mpr (Real.exp_lt_one_iff.mpr (by norm_num))
    have hc : 0 < c := by positivity
    filter_upwards [h (Iio_mem_nhds hc)] with i hi s hs
    have hi_lt : weightedRayDist (f i) g < c := hi
    have h_not_le : ¬ δ' ≤ supDistOnIic (f i) g T' := fun hle ↦
      not_le_of_gt hi_lt (exp_mul_le_weightedRayDist_of_le_supDistOnIic hT' hδ'0 hδ'1 hle)
    have hsup_lt : supDistOnIic (f i) g T' < δ' := lt_of_not_ge h_not_le
    have hs_le : (s : ℝ) ≤ T' := (NNReal.coe_le_coe.mpr hs).trans (le_max_left _ _)
    exact (dist_le_supDistOnIic_of_le hs_le).trans_lt (hsup_lt.trans_le (min_le_left _ _))
  · intro h
    rw [Metric.tendsto_nhds]
    intro ε hε
    have hexp : Tendsto (fun t : ℝ ↦ Real.exp (-t)) atTop (𝓝 0) :=
      Real.tendsto_exp_atBot.comp tendsto_neg_atTop_atBot
    obtain ⟨T₀, hT₀_exp, hT₀_ge⟩ :=
      ((hexp.eventually (gt_mem_nhds (half_pos hε))).and (Ici_mem_atTop (0 : ℝ))).exists
    let T : ℝ≥0 := T₀.toNNReal
    filter_upwards [h T (ε / 2) (half_pos hε)] with i hi
    have hsup_le : supDistOnIic (f i) g T₀ ≤ ε / 2 := by
      rw [supDistOnIic_le_iff]
      intro s hs
      exact (hi s hs).le
    have hup := weightedRayDist_le_min_one_supDistOnIic_add_exp (f i) g hT₀_ge
    have hmin_le : min 1 (supDistOnIic (f i) g T₀) ≤ ε / 2 := (min_le_right _ _).trans hsup_le
    have hnn : 0 ≤ weightedRayDist (f i) g := weightedRayDist_nonneg (f i) g
    rw [Real.dist_eq, sub_zero, abs_of_nonneg hnn]
    linarith

/-- Filter convergence in `WeightedRay E` coincides with filter convergence in the compact-open
topology on `C(ℝ≥0, E)`. -/
theorem tendsto_weightedRay_iff_tendsto_compactOpen {l : Filter ι}
    {f : ι → C(ℝ≥0, E)} {g : C(ℝ≥0, E)} :
    Tendsto (fun i ↦ WeightedRay.ofContinuousMap (f i)) l
        (𝓝 (WeightedRay.ofContinuousMap g)) ↔
      Tendsto f l (𝓝 g) := by
  rw [tendsto_iff_dist_tendsto_zero]
  simp only [WeightedRay.dist_ofContinuousMap]
  rw [weightedRayDist_tendsto_zero_iff_compact_uniform,
    ContinuousMap.tendsto_iff_forall_isCompact_tendstoUniformlyOn]
  constructor
  · intro h K hK
    rw [Metric.tendstoUniformlyOn_iff]
    intro ε hε
    rcases K.eq_empty_or_nonempty with rfl | _
    · exact Eventually.of_forall fun _ _ hmem ↦ (Set.notMem_empty _ hmem).elim
    · obtain ⟨T, hT⟩ := bddAbove_def.mp hK.bddAbove
      filter_upwards [h T ε hε] with i hi s hs
      rw [dist_comm]
      exact hi s (hT s hs)
  · intro h T δ hδ
    have hunif := Metric.tendstoUniformlyOn_iff.mp (h (Set.Iic T) (isCompact_Iic_nnreal T)) δ hδ
    filter_upwards [hunif] with i hi s hs
    rw [dist_comm]
    exact hi s hs

namespace WeightedRay

/-- `WeightedRay.toContinuousMap` is continuous into the compact-open topology on `C(ℝ≥0, E)`. -/
@[fun_prop]
theorem continuous_toContinuousMap :
    Continuous (toContinuousMap : WeightedRay E → C(ℝ≥0, E)) :=
  continuous_iff_continuousAt.mpr fun x ↦
    tendsto_weightedRay_iff_tendsto_compactOpen.mp (tendsto_id : Tendsto id (𝓝 x) (𝓝 x))

/-- `WeightedRay.ofContinuousMap` is continuous from the compact-open topology on `C(ℝ≥0, E)`. -/
@[fun_prop]
theorem continuous_ofContinuousMap :
    Continuous (ofContinuousMap : C(ℝ≥0, E) → WeightedRay E) :=
  continuous_iff_continuousAt.mpr fun x ↦
    tendsto_weightedRay_iff_tendsto_compactOpen.mpr (tendsto_id : Tendsto id (𝓝 x) (𝓝 x))

/-- `WeightedRay.toContinuousMap` is Borel measurable into `C(ℝ≥0, E)`. -/
@[fun_prop]
theorem measurable_toContinuousMap :
    Measurable (toContinuousMap : WeightedRay E → C(ℝ≥0, E)) :=
  continuous_toContinuousMap.measurable

/-- `WeightedRay.ofContinuousMap` is Borel measurable from `C(ℝ≥0, E)`. -/
@[fun_prop]
theorem measurable_ofContinuousMap :
    Measurable (ofContinuousMap : C(ℝ≥0, E) → WeightedRay E) :=
  continuous_ofContinuousMap.measurable

/-- Canonical homeomorphism between the weighted-ray metric space `WeightedRay E` and `C(ℝ≥0, E)`
endowed with the compact-open topology. -/
def toContinuousMapHomeomorph : WeightedRay E ≃ₜ C(ℝ≥0, E) where
  toEquiv := toContinuousMapEquiv
  continuous_toFun := continuous_toContinuousMap
  continuous_invFun := continuous_ofContinuousMap

@[simp, grind =]
theorem toContinuousMapHomeomorph_apply (x : WeightedRay E) :
    toContinuousMapHomeomorph x = x.toContinuousMap := by
  rfl

@[simp, grind =]
theorem toContinuousMapHomeomorph_symm_apply (x : C(ℝ≥0, E)) :
    toContinuousMapHomeomorph.symm x = ofContinuousMap x := by
  rfl

/-- Canonical Borel measurable equivalence between `WeightedRay E` and `C(ℝ≥0, E)`. -/
noncomputable def toContinuousMapMeasurableEquiv : WeightedRay E ≃ᵐ C(ℝ≥0, E) :=
  toContinuousMapHomeomorph.toMeasurableEquiv

@[simp, grind =]
theorem toContinuousMapMeasurableEquiv_apply (x : WeightedRay E) :
    toContinuousMapMeasurableEquiv x = x.toContinuousMap := by
  rfl

@[simp, grind =]
theorem toContinuousMapMeasurableEquiv_symm_apply (x : C(ℝ≥0, E)) :
    toContinuousMapMeasurableEquiv.symm x = ofContinuousMap x := by
  rfl

end WeightedRay

end CompactOpenCompatibility

end ContinuousMap

/-! ### Bridge to convergence in probability and in distribution -/

namespace MeasureTheory

section ProbabilityBridge

open _root_.ContinuousMap

/-- **Compact-horizon uniform convergence in probability implies `TendstoInMeasure` in the
weighted-ray metric**: if for every `T : ℝ≥0` and `δ > 0` the probability of exceeding `δ`
uniformly on `[0, T]` tends to `0` along `l`, then `WeightedRay.ofContinuousMap ∘ X` converges in
`P`-measure to the constant path `WeightedRay.ofContinuousMap u`. -/
theorem tendstoInMeasure_weightedRay_of_forall_compact_uniform
    {ι Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [PseudoMetricSpace E]
    {l : Filter ι} {X : ι → Ω → C(ℝ≥0, E)} {u : C(ℝ≥0, E)}
    (h : ∀ (T : ℝ≥0) {δ : ℝ}, 0 < δ →
      Tendsto (fun i ↦ P {ω | ∃ s ≤ T, δ ≤ dist (X i ω s) (u s)}) l (𝓝 0)) :
    TendstoInMeasure P (fun i ω ↦ WeightedRay.ofContinuousMap (X i ω)) l
      (Function.const Ω (WeightedRay.ofContinuousMap u)) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  have hexp : Tendsto (fun t : ℝ ↦ Real.exp (-t)) atTop (𝓝 0) :=
    Real.tendsto_exp_atBot.comp tendsto_neg_atTop_atBot
  obtain ⟨T₀, hT₀_exp, hT₀_ge⟩ :=
    ((hexp.eventually (gt_mem_nhds (half_pos hε))).and (Ici_mem_atTop (0 : ℝ))).exists
  let T : ℝ≥0 := T₀.toNNReal
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (h T (half_pos hε)) (fun _ ↦ bot_le) fun i ↦ measure_mono fun ω hω ↦ ?_
  simp only [mem_ofPred_eq, Function.const_apply, WeightedRay.dist_ofContinuousMap] at hω
  have hup := weightedRayDist_le_min_one_supDistOnIic_add_exp (X i ω) u hT₀_ge
  have hlt : ε / 2 < supDistOnIic (X i ω) u T₀ := by
    have hmin : ε / 2 < min 1 (supDistOnIic (X i ω) u T₀) := by linarith
    exact hmin.trans_le (min_le_right _ _)
  obtain ⟨s, hs, hdist⟩ := exists_mem_Iic_dist_eq_supDistOnIic (X i ω) u T₀
  exact ⟨s, hs, (hlt.trans_eq hdist.symm).le⟩

variable {ι Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  [MetricSpace E]

/-- **Weak convergence in `WeightedRay E` from compact-horizon uniform convergence in probability**:
deduced from `tendstoInMeasure_weightedRay_of_forall_compact_uniform` via
`tendstoInMeasure_iff_tendstoInDistribution_of_ae_const` along any countably generated filter
`l`. -/
theorem tendstoInDistribution_weightedRay_of_forall_compact_uniform
    {l : Filter ι} [l.IsCountablyGenerated] {X : ι → Ω → C(ℝ≥0, E)} {u : C(ℝ≥0, E)}
    (hX : ∀ i, AEMeasurable (X i) P)
    (h : ∀ (T : ℝ≥0) {δ : ℝ}, 0 < δ →
      Tendsto (fun i ↦ P {ω | ∃ s ≤ T, δ ≤ dist (X i ω s) (u s)}) l (𝓝 0)) :
    TendstoInDistribution (fun i ω ↦ WeightedRay.ofContinuousMap (X i ω)) l
      (Function.const Ω (WeightedRay.ofContinuousMap u)) (fun _ ↦ P) P := by
  have hX_ray : ∀ i, AEMeasurable (fun ω ↦ WeightedRay.ofContinuousMap (X i ω)) P := fun i ↦
    WeightedRay.measurable_ofContinuousMap.comp_aemeasurable (hX i)
  exact (tendstoInMeasure_iff_tendstoInDistribution_of_ae_const hX_ray
    ⟨WeightedRay.ofContinuousMap u, EventuallyEq.rfl⟩).mp
    (tendstoInMeasure_weightedRay_of_forall_compact_uniform h)

/-- **Bounded-continuous expectation convergence in `WeightedRay E`**: for any bounded continuous
functional `F : WeightedRay E →ᵇ ℝ`, compact-horizon uniform convergence in probability implies
`∫ ω, F (WeightedRay.ofContinuousMap (X i ω)) ∂P → F (WeightedRay.ofContinuousMap u)`. -/
theorem tendsto_integral_weightedRay_of_forall_compact_uniform
    {l : Filter ι} [l.IsCountablyGenerated] {X : ι → Ω → C(ℝ≥0, E)} {u : C(ℝ≥0, E)}
    (hX : ∀ i, AEMeasurable (X i) P)
    (h : ∀ (T : ℝ≥0) {δ : ℝ}, 0 < δ →
      Tendsto (fun i ↦ P {ω | ∃ s ≤ T, δ ≤ dist (X i ω s) (u s)}) l (𝓝 0))
    (F : WeightedRay E →ᵇ ℝ) :
    Tendsto (fun i ↦ ∫ ω, F (WeightedRay.ofContinuousMap (X i ω)) ∂P) l
      (𝓝 (F (WeightedRay.ofContinuousMap u))) := by
  have hdist := tendstoInDistribution_weightedRay_of_forall_compact_uniform hX h
  have hX_ray : ∀ i, AEMeasurable (fun ω ↦ WeightedRay.ofContinuousMap (X i ω)) P := fun i ↦
    WeightedRay.measurable_ofContinuousMap.comp_aemeasurable (hX i)
  have hlim := (tendstoInDistribution_iff_forall_integral_rclike_tendsto ℝ hX_ray
    aemeasurable_const).mp hdist F
  simpa [integral_const] using hlim

/-- Unbundled bounded-continuous expectation convergence for any continuous `F : WeightedRay E → ℝ`
bounded in absolute value. -/
theorem tendsto_integral_bounded_continuous_weightedRay_of_forall_compact_uniform
    {l : Filter ι} [l.IsCountablyGenerated] {X : ι → Ω → C(ℝ≥0, E)} {u : C(ℝ≥0, E)}
    (hX : ∀ i, AEMeasurable (X i) P)
    (h : ∀ (T : ℝ≥0) {δ : ℝ}, 0 < δ →
      Tendsto (fun i ↦ P {ω | ∃ s ≤ T, δ ≤ dist (X i ω s) (u s)}) l (𝓝 0))
    {F : WeightedRay E → ℝ} (hF_cont : Continuous F) (hF_bdd : ∃ C : ℝ, ∀ x, |F x| ≤ C) :
    Tendsto (fun i ↦ ∫ ω, F (WeightedRay.ofContinuousMap (X i ω)) ∂P) l
      (𝓝 (F (WeightedRay.ofContinuousMap u))) := by
  obtain ⟨C, hC⟩ := hF_bdd
  let Fb : WeightedRay E →ᵇ ℝ :=
    BoundedContinuousFunction.ofNormedAddCommGroup F hF_cont C fun x ↦ by
      rw [Real.norm_eq_abs]; exact hC x
  exact tendsto_integral_weightedRay_of_forall_compact_uniform hX h Fb

/-- Bounded-continuous expectation convergence stated directly on `C(ℝ≥0, E)` for any bounded
`F : C(ℝ≥0, E) → ℝ` that is continuous with respect to `ContinuousMap.weightedRayDist` (equivalently
continuous for the compact-open topology). -/
theorem tendsto_integral_continuousMap_of_forall_compact_uniform
    {l : Filter ι} [l.IsCountablyGenerated] {X : ι → Ω → C(ℝ≥0, E)} {u : C(ℝ≥0, E)}
    (hX : ∀ i, AEMeasurable (X i) P)
    (h : ∀ (T : ℝ≥0) {δ : ℝ}, 0 < δ →
      Tendsto (fun i ↦ P {ω | ∃ s ≤ T, δ ≤ dist (X i ω s) (u s)}) l (𝓝 0))
    {F : C(ℝ≥0, E) → ℝ}
    (hF_cont : ∀ x : C(ℝ≥0, E), ∀ ε > 0, ∃ η > 0, ∀ y : C(ℝ≥0, E),
      weightedRayDist y x < η → |F y - F x| < ε)
    (hF_bdd : ∃ C : ℝ, ∀ x, |F x| ≤ C) :
    Tendsto (fun i ↦ ∫ ω, F (X i ω) ∂P) l (𝓝 (F u)) := by
  have hF_ray : Continuous (fun x : WeightedRay E ↦ F x.toContinuousMap) := by
    rw [Metric.continuous_iff]
    intro x ε hε
    obtain ⟨η, hη, hδ⟩ := hF_cont x.toContinuousMap ε hε
    refine ⟨η, hη, fun y hy ↦ ?_⟩
    rw [Real.dist_eq]
    exact hδ y.toContinuousMap hy
  obtain ⟨C, hC⟩ := hF_bdd
  exact tendsto_integral_bounded_continuous_weightedRay_of_forall_compact_uniform hX h
    (F := fun x : WeightedRay E ↦ F x.toContinuousMap) hF_ray ⟨C, fun x ↦ hC x.toContinuousMap⟩

/-- Compact-open `TendstoInDistribution` on `C(ℝ≥0, E)` itself, transported along
`WeightedRay.toContinuousMap`. -/
theorem tendstoInDistribution_continuousMap_of_forall_compact_uniform
    {l : Filter ι} [l.IsCountablyGenerated] {X : ι → Ω → C(ℝ≥0, E)} {u : C(ℝ≥0, E)}
    (hX : ∀ i, AEMeasurable (X i) P)
    (h : ∀ (T : ℝ≥0) {δ : ℝ}, 0 < δ →
      Tendsto (fun i ↦ P {ω | ∃ s ≤ T, δ ≤ dist (X i ω s) (u s)}) l (𝓝 0)) :
    TendstoInDistribution X l (Function.const Ω u) (fun _ ↦ P) P := by
  have hcomp := (tendstoInDistribution_weightedRay_of_forall_compact_uniform hX h).continuous_comp
    WeightedRay.continuous_toContinuousMap
  have hX_eq : (fun i ↦ WeightedRay.toContinuousMap ∘ fun ω ↦ WeightedRay.ofContinuousMap (X i ω)) =
      X := rfl
  have hu_eq : WeightedRay.toContinuousMap ∘
      Function.const Ω (WeightedRay.ofContinuousMap u) = Function.const Ω u := rfl
  rwa [hX_eq, hu_eq] at hcomp

end ProbabilityBridge

end MeasureTheory

/-! ### `[Nontrivial]` positive and negative witnesses on `C(ℝ≥0, ℝ)` -/

namespace ContinuousMap

/-- Positive `[Nontrivial]` witness on `C(ℝ≥0, ℝ)`: the ramp sequence
`x n t = min (t / (n + 1)) 1` satisfies `x n ≠ 0` and `0 < weightedRayDist (x n) 0` for every
`n`, converges to `0` in `weightedRayDist` (and in `WeightedRay ℝ`), while maintaining global
supremum norm `1` for every `n`. -/
theorem exists_nontrivial_weightedRayDist_tendsto_zero_sup_one_witness :
    ∃ (E : Type) (_ : MetricSpace E) (_ : Nontrivial E) (x : ℕ → C(ℝ≥0, E)) (u : C(ℝ≥0, E)),
      (∀ n, x n ≠ u ∧ 0 < weightedRayDist (x n) u) ∧
      Tendsto (fun n ↦ weightedRayDist (x n) u) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ WeightedRay.ofContinuousMap (x n)) atTop
        (𝓝 (WeightedRay.ofContinuousMap u)) ∧
      ∀ n, (∀ s : ℝ≥0, dist (x n s) (u s) ≤ 1) ∧ ∃ s : ℝ≥0, dist (x n s) (u s) = 1 := by
  let x : ℕ → C(ℝ≥0, ℝ) := fun n ↦
    ⟨fun t : ℝ≥0 ↦ min ((t : ℝ) / ((n : ℝ) + 1)) 1, by fun_prop⟩
  let u : C(ℝ≥0, ℝ) := 0
  have hx_dist (n : ℕ) (t : ℝ≥0) : dist (x n t) (u t) = min ((t : ℝ) / ((n : ℝ) + 1)) 1 := by
    have hnn : 0 ≤ min ((t : ℝ) / ((n : ℝ) + 1)) 1 := le_min (by positivity) zero_le_one
    simp [x, u, abs_of_nonneg hnn]
  have hx_sup (n : ℕ) :
      (∀ s : ℝ≥0, dist (x n s) (u s) ≤ 1) ∧ ∃ s : ℝ≥0, dist (x n s) (u s) = 1 := by
    let s₀ : ℝ≥0 := (n : ℝ≥0) + 1
    refine ⟨fun s ↦ ?_, ⟨s₀, ?_⟩⟩
    · rw [hx_dist]; exact min_le_right _ _
    · rw [hx_dist n s₀]
      have hs₀ : (s₀ : ℝ) = (n : ℝ) + 1 := by simp [s₀]
      have hn : (n : ℝ) + 1 ≠ 0 := by positivity
      rw [hs₀, div_self hn, min_self]
  have hx_ne (n : ℕ) : x n ≠ u := by
    intro heq
    obtain ⟨s, hs⟩ := (hx_sup n).2
    have h0 : dist (x n s) (u s) = 0 := by simp [heq]
    linarith
  have hx_pos (n : ℕ) : 0 < weightedRayDist (x n) u :=
    lt_of_le_of_ne (weightedRayDist_nonneg _ _)
      (Ne.symm (mt weightedRayDist_eq_zero_iff.mp (hx_ne n)))
  have hx_tend_unif :
      ∀ T : ℝ≥0, ∀ δ > 0, ∀ᶠ n in atTop, ∀ s ≤ T, dist (x n s) (u s) < δ := by
    intro T δ hδ
    have h_tend : Tendsto (fun n : ℕ ↦ (T : ℝ) / ((n : ℝ) + 1)) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop
        (tendsto_natCast_atTop_atTop.atTop_add tendsto_const_nhds)
    filter_upwards [h_tend (Iio_mem_nhds hδ)] with n hn s hs
    rw [hx_dist]
    have hle : (s : ℝ) / ((n : ℝ) + 1) ≤ (T : ℝ) / ((n : ℝ) + 1) :=
      div_le_div_of_nonneg_right (NNReal.coe_le_coe.mpr hs) (by positivity)
    exact (min_le_left _ _).trans_lt (hle.trans_lt hn)
  have hx_tend : Tendsto (fun n ↦ weightedRayDist (x n) u) atTop (𝓝 0) :=
    weightedRayDist_tendsto_zero_iff_compact_uniform.mpr hx_tend_unif
  have hx_tend_ray :
      Tendsto (fun n ↦ WeightedRay.ofContinuousMap (x n)) atTop
        (𝓝 (WeightedRay.ofContinuousMap u)) := by
    rw [tendsto_iff_dist_tendsto_zero]
    simpa [WeightedRay.dist_ofContinuousMap] using hx_tend
  exact ⟨ℝ, inferInstance, inferInstance, x, u, fun n ↦ ⟨hx_ne n, hx_pos n⟩,
    hx_tend, hx_tend_ray, hx_sup⟩

/-- Negative `[Nontrivial]` witness on `C(ℝ≥0, ℝ)`: the constant path `1` sits at
`weightedRayDist (const ℝ≥0 1) 0 = 1`, so a sequence equal to `1` on odd indices fails to converge
to `0` in `weightedRayDist`. -/
theorem exists_nontrivial_weightedRayDist_not_tendsto_zero_witness :
    ∃ (E : Type) (_ : MetricSpace E) (_ : Nontrivial E) (y : ℕ → C(ℝ≥0, E)) (u : C(ℝ≥0, E)),
      weightedRayDist (const ℝ≥0 (1 : ℝ)) (0 : C(ℝ≥0, ℝ)) = 1 ∧
      ¬ Tendsto (fun n ↦ weightedRayDist (y n) u) atTop (𝓝 0) := by
  let c₁ : C(ℝ≥0, ℝ) := const ℝ≥0 1
  let c₀ : C(ℝ≥0, ℝ) := 0
  have hsup (t : ℝ) : supDistOnIic c₁ c₀ t = 1 := by
    refine le_antisymm ?_ ((by simp [c₁, c₀] : dist (c₁ 0) (c₀ 0) = 1) ▸
      dist_le_supDistOnIic bot_le)
    rw [supDistOnIic_le_iff]
    intro s _
    simp [c₁, c₀]
  have hc₁ : weightedRayDist c₁ c₀ = 1 := by
    rw [weightedRayDist_def]
    simp_rw [hsup, min_self, mul_one]
    exact integral_exp_neg_Ioi_zero
  let y : ℕ → C(ℝ≥0, ℝ) := fun n ↦ if Even n then c₀ else c₁
  refine ⟨ℝ, inferInstance, inferInstance, y, c₀, hc₁, fun hlim ↦ ?_⟩
  have hodd : Tendsto (fun k : ℕ ↦ 2 * k + 1) atTop atTop :=
    StrictMono.tendsto_atTop fun a b hab ↦ by omega
  have hsub := hlim.comp hodd
  have hconst : Tendsto (fun k : ℕ ↦ weightedRayDist (y (2 * k + 1)) c₀) atTop (𝓝 1) := by
    refine tendsto_const_nhds.congr fun k ↦ ?_
    have hne : ¬ Even (2 * k + 1) := Nat.not_even_iff_odd.mpr ⟨k, rfl⟩
    simp [y, hne, hc₁]
  exact one_ne_zero (tendsto_nhds_unique hconst hsub)

end ContinuousMap

namespace MeasureTheory

/-- Active probabilistic witness on `(ℝ, Measure.dirac 0)` for `WeightedRay ℝ`: the deterministic
ramp paths `x n t = min (t / (n + 1)) 1` satisfy uniform convergence in probability on every compact
interval `[0, T]`, hence converge both in probability and in distribution in `WeightedRay ℝ`,
even though every path has global supremum norm `1`. -/
theorem exists_nontrivial_tendstoInDistribution_weightedRay_witness :
    ∃ (X : ℕ → ℝ → C(ℝ≥0, ℝ)) (u : C(ℝ≥0, ℝ)),
      let P : Measure ℝ := Measure.dirac 0
      (∀ n ω, ∃ s : ℝ≥0, dist (X n ω s) (u s) = 1) ∧
      TendstoInMeasure P (fun n ω ↦ ContinuousMap.WeightedRay.ofContinuousMap (X n ω)) atTop
        (Function.const ℝ (ContinuousMap.WeightedRay.ofContinuousMap u)) ∧
      TendstoInDistribution (fun n ω ↦ ContinuousMap.WeightedRay.ofContinuousMap (X n ω)) atTop
        (Function.const ℝ (ContinuousMap.WeightedRay.ofContinuousMap u)) (fun _ ↦ P) P := by
  let x : ℕ → C(ℝ≥0, ℝ) := fun n ↦
    ⟨fun t : ℝ≥0 ↦ min ((t : ℝ) / ((n : ℝ) + 1)) 1, by fun_prop⟩
  let u : C(ℝ≥0, ℝ) := 0
  let X : ℕ → ℝ → C(ℝ≥0, ℝ) := fun n _ ↦ x n
  let P : Measure ℝ := Measure.dirac 0
  have hx_dist (n : ℕ) (t : ℝ≥0) : dist (x n t) (u t) = min ((t : ℝ) / ((n : ℝ) + 1)) 1 := by
    have hnn : 0 ≤ min ((t : ℝ) / ((n : ℝ) + 1)) 1 := le_min (by positivity) zero_le_one
    simp [x, u, abs_of_nonneg hnn]
  have hsup : ∀ n ω, ∃ s : ℝ≥0, dist (X n ω s) (u s) = 1 := fun n _ ↦ by
    let s₀ : ℝ≥0 := (n : ℝ≥0) + 1
    refine ⟨s₀, ?_⟩
    change dist (x n s₀) (u s₀) = 1
    rw [hx_dist n s₀]
    have hs₀ : (s₀ : ℝ) = (n : ℝ) + 1 := by simp [s₀]
    have hn : (n : ℝ) + 1 ≠ 0 := by positivity
    rw [hs₀, div_self hn, min_self]
  have hunif : ∀ (T : ℝ≥0) {δ : ℝ}, 0 < δ →
      Tendsto (fun n ↦ P {ω | ∃ s ≤ T, δ ≤ dist (X n ω s) (u s)}) atTop (𝓝 0) := by
    intro T δ hδ
    have h_tend : Tendsto (fun n : ℕ ↦ (T : ℝ) / ((n : ℝ) + 1)) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop
        (tendsto_natCast_atTop_atTop.atTop_add tendsto_const_nhds)
    obtain ⟨N, hN⟩ := eventually_atTop.mp (h_tend (Iio_mem_nhds hδ))
    refine tendsto_atTop_of_eventually_const (i₀ := N) fun n hn ↦ ?_
    have h_empty : {ω : ℝ | ∃ s ≤ T, δ ≤ dist (X n ω s) (u s)} = ∅ := by
      ext ω
      simp only [Set.mem_ofPred_eq, Set.mem_empty_iff_false, iff_false, not_exists, not_and, not_le]
      intro s hs
      change dist (x n s) (u s) < δ
      rw [hx_dist n s]
      have hle : (s : ℝ) / ((n : ℝ) + 1) ≤ (T : ℝ) / ((n : ℝ) + 1) :=
        div_le_div_of_nonneg_right (NNReal.coe_le_coe.mpr hs) (by positivity)
      exact (min_le_left _ _).trans_lt (hle.trans_lt (hN n hn))
    simp [h_empty]
  exact ⟨X, u, hsup, tendstoInMeasure_weightedRay_of_forall_compact_uniform hunif,
    tendstoInDistribution_weightedRay_of_forall_compact_uniform
      (fun _ ↦ measurable_const.aemeasurable) hunif⟩

end MeasureTheory
