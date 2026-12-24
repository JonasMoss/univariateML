module

public import Asymptotics.Families.FKMLFractionalOracle
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Stability of the two fractional FKML endpoint estimates

A feasible report whose two compensated scores vanish in probability
has the same joint limit as the exact roots. Neither independence of
the errors nor a uniform approximation over shifts is needed.

## Deviations
This theorem requires residual control at the reported shifts.
Deriving that control for a full likelihood maximizer is separate.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.Pair

namespace Asymptotics.FKMLFractional

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {t r : ℝ}

def Accurate (s : IIDSample P (gapLaw t r)) (n : ℕ) (w : Ω) (z ε : ℝ) : Prop :=
  feasible (scale 1 (1 / t) n) n (fun i ↦ s.obs i w) z ∧
  |score (gapLaw t r) (1 / t) (scale 1 (1 / t) n) n (fun i ↦ s.obs i w) z| < ε

theorem bracket (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    {s : IIDSample P (gapLaw t r)} {n : ℕ} {w : Ω} {z ε : ℝ}
    (h : Accurate s n w z ε) (u : ℝ) :
    (w ∈ crossing 1 (1 / t) s u ε n → u < z) ∧
    (u < z → w ∈ crossing 1 (1 / t) s u (-ε) n) := by
  let R := scale 1 (1 / t) n
  let d := fun i ↦ s.obs i w
  have mono {x y : ℝ} (hx : feasible R n d x) (hxy : x ≤ y) :
      score (gapLaw t r) (1 / t) R n d y ≤ score (gapLaw t r) (1 / t) R n d x := by
    unfold score
    refine sub_le_sub (mul_le_mul_of_nonneg_left ?_ (sub_pos.mpr (exponent ht).1).le) le_rfl
    exact Finset.sum_le_sum fun i hi ↦ inv_anti₀ (hx i (Finset.mem_range.mp hi))
      (by gcongr)
  have hz := abs_lt.mp h.2
  constructor
  · intro hu
    by_contra! hzu
    rcases hu with hf | hs
    · exact hf fun i hi ↦ (h.1 i hi).trans_le (add_le_add_right hzu _)
    · exact (hs.trans_le (mono h.1 hzu)).not_ge hz.2.le
  · intro huz
    by_cases hu : feasible R n d u
    · exact Or.inr (hz.1.trans_le (mono hu huz.le))
    · exact Or.inl hu

theorem approximate_pair [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (Y : ℕ → Ω → ℝ × ℝ) (hm : ∀ n, AEMeasurable (Y n) P)
    (hY : ∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ P.real {w |
      ¬ (Accurate (leftGaps s t r) n w (Y n w).1 ε ∧
         Accurate (rightGaps s t r) n w (Y n w).2 ε)}) atTop (𝓝 0)) :
    let := poissonLaw_probability (1 / t)
    let := poissonLaw_probability (1 / r)
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / t)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / r)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
    TendstoInDistribution Y atTop id (fun _ ↦ P)
      (((poissonLaw (1 / t)).map (poissonRoot (1 / t))).prod
        ((poissonLaw (1 / r)).map (poissonRoot (1 / r)))) := by
  intro hQ hR hL hK
  apply Threshold.distribution_of_joint_tails hm
  intro u v
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  rw [Measure.real, Measure.prod_prod, ENNReal.toReal_mul, ← Measure.real, ← Measure.real,
    root_tail_eq ((one_lt_div ht0).mpr ht.2) ((div_lt_iff₀ ht0).mpr (by linarith [ht.1])),
    root_tail_eq ((one_lt_div hr0).mpr hr.2) ((div_lt_iff₀ hr0).mpr (by linarith [hr.1]))]
  let B (n : ℕ) := Y n ⁻¹' (Ioi u ×ˢ Ioi v)
  let A (e : ℝ) (n : ℕ) := crossing 1 (1 / t) (leftGaps s t r) u e n ∩
    crossing 1 (1 / r) (rightGaps s t r) v e n
  let bad (e : ℝ) (n : ℕ) := {w | ¬ (Accurate (leftGaps s t r) n w (Y n w).1 e ∧
    Accurate (rightGaps s t r) n w (Y n w).2 e)}
  let F (e : ℝ) := (poissonLaw (1 / t)).real (poissonThresholdCrossing (1 / t) u e) *
    (poissonLaw (1 / r)).real (poissonThresholdCrossing (1 / r) v e)
  have hc {e : ℕ → ℝ} (he : Tendsto e atTop (𝓝 0)) :
      Tendsto (fun k ↦ F (e k)) atTop (𝓝 (F 0)) :=
    (poissonThresholdCrossing_zero_continuous (exponent ht).1 (exponent ht).2 u he).mul
      (poissonThresholdCrossing_zero_continuous (exponent hr).1 (exponent hr).2 v he)
  let e (k : ℕ) := ((k : ℝ) + 1)⁻¹
  have he : Tendsto e atTop (𝓝 0) :=
    (tendsto_atTop_add_const_right _ 1 tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  rw [tendsto_order]
  constructor
  · intro z hz
    obtain ⟨k, hk⟩ := ((hc he).eventually (lt_mem_nhds hz)).exists
    have h := (gap_crossing_pair s ht hr u v (e k) (e k)).sub (hY (e k) (by unfold e; positivity))
    rw [sub_zero] at h
    filter_upwards [h.eventually (lt_mem_nhds hk)] with n hn
    have hs : A (e k) n ⊆ B n ∪ bad (e k) n := by
      intro w hw
      apply or_iff_not_imp_right.mpr
      intro hg
      have hgood := not_not.mp (show ¬ ¬ _ from hg)
      exact ⟨(bracket ht hgood.1 u).1 hw.1, (bracket hr hgood.2 v).1 hw.2⟩
    exact hn.trans_le (sub_le_iff_le_add.mpr
      ((measureReal_mono (μ := P) hs).trans (measureReal_union_le _ _)))
  · intro z hz
    have hneg : Tendsto (fun k ↦ -e k) atTop (𝓝 0) := by simpa using he.neg
    obtain ⟨k, hk⟩ := ((hc hneg).eventually (gt_mem_nhds hz)).exists
    have h := (gap_crossing_pair s ht hr u v (-e k) (-e k)).add (hY (e k) (by unfold e; positivity))
    rw [add_zero] at h
    filter_upwards [h.eventually (gt_mem_nhds hk)] with n hn
    have hs : B n ⊆ A (-e k) n ∪ bad (e k) n := by
      intro w hw
      apply or_iff_not_imp_right.mpr
      intro hg
      have hgood := not_not.mp (show ¬ ¬ _ from hg)
      exact ⟨(bracket ht hgood.1 u).2 hw.1, (bracket hr hgood.2 v).2 hw.2⟩
    exact ((measureReal_mono (μ := P) hs).trans (measureReal_union_le _ _)).trans_lt hn

end Asymptotics.FKMLFractional
