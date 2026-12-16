module

public import Asymptotics.Families.TukeyWideLaw
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-!
# Sample clearance in Tukey quantile coordinates

The uniform rank law bounds the probability of any sample point entering
the two endpoint strips of width `d` by `2nd`. This yields clearance at
every power `n^(-a)` with `a > 1` without a density approximation.

## Deviations

The bound requires only the common marginal law at positive scale and
shape below one.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.TukeyLambdaRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V}

theorem sample_rank_failure_le (hs : 0 < p 1) (hl : p 2 < 1) (s : IIDSample P (law p))
    (n : ℕ) {d : ℝ} (hd : 0 ≤ d) :
    P {w | ¬ ∀ i ∈ Finset.range n, ∃ u ∈ Ioo (0 : ℝ) 1,
      physical p u = s.obs i w ∧ d ≤ min u (1 - u)} ≤ ENNReal.ofReal (n * (2 * d)) := by
  have hp : p ∈ wideDomain := ⟨hs, hl.le⟩
  let R (i : ℕ) := rankCoord p ∘ s.obs i
  have hR (i : ℕ) : HasLaw (R i) (volume.restrict (Ioo (0 : ℝ) 1)) P :=
    HasLaw.comp ⟨(measurable_rankCoord p).aemeasurable, rankCoord_law hp hl⟩ (s.law i)
  let A := Ioo 0 d ∪ Ioo (1 - d) 1
  have hm : MeasurableSet A := measurableSet_Ioo.union measurableSet_Ioo
  have h (i : ℕ) : P (R i ⁻¹' A) ≤ ENNReal.ofReal (2 * d) := by
    rw [← Measure.map_apply_of_aemeasurable (hR i).aemeasurable hm, (hR i).map_eq,
      Measure.restrict_apply hm]
    refine (measure_mono inter_subset_left).trans ((measure_union_le _ _).trans_eq ?_)
    rw [volume_Ioo, volume_Ioo, sub_zero, sub_sub_cancel, ← ENNReal.ofReal_add hd hd, ← two_mul]
  have hall : ∀ᵐ w ∂P, ∀ i, R i w ∈ Ioo (0 : ℝ) 1 ∧ physical p (R i w) = s.obs i w := by
    refine ae_all_iff.mpr fun i ↦ ?_
    apply ae_of_ae_map (s.law i).aemeasurable
      (p := fun x ↦ rankCoord p x ∈ Ioo (0 : ℝ) 1 ∧ physical p (rankCoord p x) = x)
    rw [(s.law i).map_eq]
    apply ae_of_physical hp hl
    intro u hu
    rw [rankCoord_physical hp hl hu]
    exact ⟨hu, rfl⟩
  refine (measure_mono_ae (t := ⋃ i ∈ Finset.range n, R i ⁻¹' A) ?_).trans
    ((measure_biUnion_finset_le _ _).trans ((Finset.sum_le_sum fun i _ ↦ h i).trans_eq ?_))
  · filter_upwards [hall] with w hw
    intro hbad
    by_contra hout
    apply hbad
    intro i hi
    obtain ⟨hu, he⟩ := hw i
    refine ⟨R i w, hu, he, le_min ?_ ?_⟩
    · by_contra! hlt
      exact hout (mem_iUnion₂.mpr ⟨i, hi, Or.inl ⟨hu.1, hlt⟩⟩)
    · by_contra! hlt
      exact hout (mem_iUnion₂.mpr ⟨i, hi, Or.inr ⟨by linarith, hu.2⟩⟩)
  · rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul, ← ENNReal.ofReal_natCast,
      ← ENNReal.ofReal_mul (Nat.cast_nonneg n)]

theorem sample_rank_floor (hs : 0 < p 1) (hl : p 2 < 1) (s : IIDSample P (law p))
    {a : ℝ} (ha : 1 < a) :
    Tendsto (fun n : ℕ ↦ P {w | ¬ ∀ i ∈ Finset.range n, ∃ u ∈ Ioo (0 : ℝ) 1,
      physical p u = s.obs i w ∧ (n : ℝ) ^ (-a) ≤ min u (1 - u)}) atTop (𝓝 0) := by
  have hlim := ENNReal.tendsto_ofReal
    (((tendsto_rpow_neg_atTop (sub_pos.mpr ha)).comp tendsto_natCast_atTop_atTop).const_mul 2)
  rw [mul_zero, ENNReal.ofReal_zero] at hlim
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  refine (sample_rank_failure_le hs hl s n (rpow_nonneg hn'.le (-a))).trans_eq ?_
  simp only [Function.comp_apply, show -(a - 1) = 1 + -a by ring, rpow_add hn', rpow_one]
  rw [mul_left_comm]

end Asymptotics.TukeyLambdaRegular
