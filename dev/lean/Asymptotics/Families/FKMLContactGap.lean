module

public import Asymptotics.Families.FKMLFractionalPair
public import Asymptotics.Threshold.Extreme
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exponential spacing at a single FKML contact

Issue #142. In units of true scale the contact quantile has slope two.
The bound is uniform over the opposite shape in the fitted square.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLWindows Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {r : ℝ}

theorem gap_bounds (hr : r ∈ Icc (-1:ℝ) 1) {d : ℝ} (hd : d ∈ Ioo (0:ℝ) 1) :
    d/(2+d) ≤ (gapLaw 1 r).real (Iic d) ∧ (gapLaw 1 r).real (Iic d) ≤ d/2 := by
  have hd0 := hd.1
  have ha : d/(2+d) ∈ Ioo (0:ℝ) 1 :=
    ⟨by positivity,(div_lt_one (by positivity)).mpr (by linarith)⟩
  have hb : d/2 ∈ Ioo (0:ℝ) 1 := ⟨by positivity,by linarith [hd.2]⟩
  have hl : gap 1 r (d/(2+d)) ≤ d := by
    rw [gap,rpow_one,one_mul]
    apply (add_le_add le_rfl (opposite_bounds hr.1 hr.2 ha.1.le ha.2).2).trans
    have he : d/(2+d)/(1-d/(2+d)) = d/2 := by
      have h := sub_pos.mpr ha.2
      field_simp
      ring
    rw [he]
    linarith [div_le_div_of_nonneg_left hd0.le (by norm_num : (0:ℝ)<2)
      (show (2:ℝ) ≤ 2+d by linarith)]
  have hu : d ≤ gap 1 r (d/2) := by
    rw [gap,rpow_one,one_mul]
    linarith [(opposite_bounds hr.1 hr.2 hb.1.le hb.2).1]
  exact ⟨(gap_cdf_eq one_pos r ha).symm.le.trans (measureReal_mono (Iic_subset_Iic.mpr hl)),
    (measureReal_mono (μ := gapLaw 1 r) (Iic_subset_Iic.mpr hu)).trans (gap_cdf_eq one_pos r hb).le⟩

theorem gap_tail (hr : r ∈ Icc (-1:ℝ) 1) :
    Tendsto (fun d : ℝ ↦ (gapLaw 1 r).real (Iic d) / d) (𝓝[>] 0) (𝓝 (1/2)) := by
  have h : Tendsto (fun d : ℝ ↦ 1/(2+d)) (𝓝[>] 0) (𝓝 (1/2)) := by
    have ht : Tendsto (fun d : ℝ ↦ d) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    rw [show (1/2:ℝ) = 1/(2+0) by ring]
    exact (tendsto_const_nhds (x := (1:ℝ))).div (ht.const_add 2) (by norm_num)
  have hd : ∀ᶠ d : ℝ in 𝓝[>] 0, d ∈ Ioo (0:ℝ) 1 := Ioo_mem_nhdsGT one_pos
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' h tendsto_const_nhds
  · filter_upwards [hd] with d hd'
    rw [le_div_iff₀ hd'.1,one_div,inv_mul_eq_div]
    exact (gap_bounds hr hd').1
  filter_upwards [hd] with d hd'
  rw [div_le_iff₀ hd'.1,one_div,inv_mul_eq_div]
  exact (gap_bounds hr hd').2

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw)

theorem gap_limit (hr : r ∈ Icc (-1:ℝ) 1) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ) * sampleMin (leftGaps s 1 r) n w)
      atTop id (fun _ ↦ P) (expMeasure (1/2)) := by
  have h : Tendsto (fun d : ℝ ↦ cdf (gapLaw 1 r) (0+d) / d) (𝓝[>] 0) (𝓝 (1/2)) := by
    simpa only [zero_add,cdf_eq_real] using gap_tail hr
  simpa only [sub_zero] using lower_endpoint_limit (leftGaps s 1 r) (by norm_num : 0 < (1/2:ℝ)) h

end Asymptotics.FKMLContact
