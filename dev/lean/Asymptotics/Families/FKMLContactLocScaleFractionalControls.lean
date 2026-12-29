module

public import Asymptotics.Families.FKMLContactLocScaleFractionalSample
import all Asymptotics.Families.FKMLFractionalCentered
import Mathlib.Tactic

set_option linter.style.header false

/-! # Probabilistic controls for the profiled FKML fractional score

Issue #142. The unscaled shift vanishes by consistency, the mean
inverse gap is bounded by integrability, and the minimum has rate n.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo (1/2:ℝ) 1) {Q : ℕ → Ω → Chart}

include ht in
theorem fractional_shift_small (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t locScale Q) :
    Tendsto (fun i ↦ t*sampleMin (leftGaps s 1 t) i.1 i.2 + (1+t)*((Q i.1 i.2).1.2-1))
      (highProbability P) (𝓝 0) := by
  let X := fun n w ↦ t*sampleMin (leftGaps s 1 t) n w + (1+t)*((Q n w).1.2-1)
  have hx (n : ℕ) : AEMeasurable (X n) P :=
    (aemeasurable_const.mul (aemeasurable_sampleMin _ n)).add
      (aemeasurable_const.mul ((hm n).fst.snd.sub aemeasurable_const))
  have hr : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  apply highProbability_tendsto (X:=X)
  apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hx n).aestronglyMeasurable)
  filter_upwards [fit_tendsto s ⟨hr.1,hr.2.le⟩ h,pin_ae hr s (f:=locScale) rfl rfl h]
    with w hw hp
  have hl : Tendsto (fun n ↦ (Q n w).1.1) atTop (𝓝 1) := hw.fst_nhds.fst_nhds
  have hs : Tendsto (fun n ↦ (Q n w).1.2) atTop (𝓝 1) := hw.fst_nhds.snd_nhds
  have he := ((hl.sub hs).const_mul t).add ((hs.sub_const 1).const_mul (1+t))
  rw [sub_self,mul_zero,mul_zero,add_zero] at he
  apply he.congr'
  filter_upwards [hp] with n hn
  simp only [X,hn]

include ht in
theorem fractional_weight :
    ∃ B > (0:ℝ), ∀ᶠ i in highProbability P,
      1+empiricalMean (fromSide s true) (fun p ↦ (gap t 1 p)⁻¹) i.1 i.2 ≤ B := by
  let f := fun p ↦ (gap t 1 p)⁻¹
  have hi : Integrable f unitLaw := inv_integrable ⟨by linarith [ht.1],ht.2⟩ ⟨by norm_num,le_rfl⟩
  refine ⟨2+|∫ p, f p ∂unitLaw|,by positivity,?_⟩
  filter_upwards [(fromSide s true).empiricalMean_highProbability (measurable_gap t 1).inv hi
    one_pos] with i he
  change 1+empiricalMean (fromSide s true) f i.1 i.2 ≤ _
  change |empiricalMean (fromSide s true) f i.1 i.2 - ∫ p, f p ∂unitLaw| < 1 at he
  linarith only [(abs_lt.mp he).2,le_abs_self (∫ p, f p ∂unitLaw)]

variable (hc : t ∈ Ico (1/2:ℝ) 1)
include hc in
theorem fractional_min_small :
    Tendsto (fun i ↦ sampleMin (leftGaps s 1 t) i.1 i.2 * (i.1:ℝ)/(i.1:ℝ)^t)
      (highProbability P) (𝓝 0) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hr : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith [hc.1],hc.2.le⟩
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded (boundedInProbability_of_limit (gap_limit s hr))
  intro R hR
  have hd : Tendsto (fun n : ℕ ↦ R/(n:ℝ)^t) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop ((tendsto_rpow_atTop (by linarith [hc.1] : 0 < t)).comp
      tendsto_natCast_atTop_atTop)
  filter_upwards [highProbability_atTop P (hd.eventually (gt_mem_nhds hε))] with i hi hb
  rw [dist_zero_right,norm_div,Real.norm_of_nonneg (by positivity : 0 ≤ (i.1:ℝ)^t),mul_comm]
  exact (div_le_div_of_nonneg_right hb (by positivity)).trans_lt hi

end Asymptotics.FKMLContact
