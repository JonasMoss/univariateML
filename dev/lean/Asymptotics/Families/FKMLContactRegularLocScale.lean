module

public import Asymptotics.Families.FKMLContactGapTrialBound
public import Asymptotics.Families.FKMLContactGapTrialSupport
public import Asymptotics.Families.FKMLContactLocScaleTrial
public import Asymptotics.Families.FKMLContactLocScaleTransfer
public import Asymptotics.Families.FKMLContactBracket
import Mathlib.Tactic

set_option linter.style.header false

/-! # Location and scale at a contact with regular opposite shape

Issue #142. Compare the stationary fit with fixed scale trials shifted
by zero and by a deterministic upper bound on the minimum spacing.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1:ℝ) (1/2)) {Q : ℕ → Ω → Chart}

include hr in
theorem regular_loc_scale_of_trial
    (ht : ∀ t R : ℝ, 0 ≤ R → TendstoInMeasure P (fun n w ↦
      normalizedScore s (anchoredTrial r t R n) n w - normalizedScore s (anchoredScore r) n w)
        atTop (fun _ ↦ -t*anchoredInfo r))
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s r locScale Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1))) atTop
      (fun z ↦ (z.1,z.2/anchoredInfo r,z.2/anchoredInfo r)) (fun _ ↦ P)
      ((expMeasure (1/2)).prod (gaussianReal 0 (anchoredInfo r).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hr' : r ∈ Ico (-1:ℝ) 1 := ⟨hr.1,by linarith [hr.2]⟩
  refine loc_scale_transfer s hr' (a:=fun n ↦ √(n:ℝ))
    (Z:=fun z : ℝ × ℝ ↦ (z.1,z.2/anchoredInfo r)) hm h ?_ ?_
  · apply (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    change (√(n:ℝ))⁻¹ = _
    have hn' : (0:ℝ) < n := by exact_mod_cast hn
    field_simp
    rw [sq_sqrt hn'.le]
  refine trial_joint (anchoredInfo_pos hr) (anchored_clt s hr)
    (fun n ↦ aemeasurable_const.mul ((hm n).fst.snd.sub aemeasurable_const)) ?_
  intro R hR t δ hδ
  have he (x : ℝ) (hx : 0 ≤ x) : ∀ᶠ i in highProbability P,
      |normalizedScore s (anchoredTrial r t x i.1) i.1 i.2 -
       normalizedScore s (anchoredScore r) i.1 i.2 - -t*anchoredInfo r| < δ := by
    simpa only [Real.dist_eq] using Metric.tendsto_nhds.mp
      (highProbability_tendsto (ht t x hx)) δ hδ
  have hf : ∀ᶠ i in highProbability P, 0 < i.1 ∧
      Q i.1 i.2 ∈ holds r locScale ∧
      IsMaxOn (logTotal s r i.1 i.2) (holds r locScale) (Q i.1 i.2) ∧
      ∀ j < i.1, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hu
    exact ⟨by omega,(hw n hn).1,(hw n hn).2,fun j _ ↦ hu j⟩
  filter_upwards [hf,he R hR.le,he 0 le_rfl,anchored_trial_support s hr t hR.le,
    anchored_trial_support s hr t (le_refl 0),
    highProbability_atTop P ((trial_scale t).eventually (lt_mem_nhds one_pos))]
    with i hi hl hu hsl hsu hσ hE
  obtain ⟨hn,hq,hmax,hp⟩ := hi
  have hn' : (0:ℝ) < i.1 := by exact_mod_cast hn
  have hs := sqrt_pos.mpr hn'
  rw [abs_lt] at hl hu
  constructor
  · intro hS
    have hd := (le_div_iff₀ hn').mpr (by rwa [mul_comm] :
      sampleMin (leftGaps s 1 r) i.1 i.2 * i.1 ≤ R)
    have ha := loc_scale_trial_lower s hr' hn hp hq hmax hσ hd hsl (by linarith)
    rw [mul_comm,← div_lt_iff₀ hs]
    linarith
  · intro hS
    have hd : (0:ℝ)/i.1 ≤ sampleMin (leftGaps s 1 r) i.1 i.2 := by
      rw [zero_div]
      exact loc_scale_min_nonneg s hr' hn
    have ha := loc_scale_trial_upper s hr' hn hp hq hmax hσ hd hsu (by linarith)
    rw [mul_comm,← lt_div_iff₀ hs]
    linarith

include hr in
theorem regular_loc_scale_right_of_trial
    (ht : ∀ t R : ℝ, 0 ≤ R → TendstoInMeasure P (fun n w ↦
      normalizedScore (orientedRight s) (anchoredTrial r t R n) n w -
        normalizedScore (orientedRight s) (anchoredScore r) n w)
        atTop (fun _ ↦ -t*anchoredInfo r))
    (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s r locScale Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(2-(Q n w).1.1-(Q n w).1.2),
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1))) atTop
      (fun z ↦ (z.1,-(z.2/anchoredInfo r),z.2/anchoredInfo r)) (fun _ ↦ P)
      ((expMeasure (1/2)).prod (gaussianReal 0 (anchoredInfo r).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hl := regular_loc_scale_of_trial (orientedRight s) hr ht
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h)
  refine (hl.continuous_comp (show Continuous (fun z : ℝ × ℝ × ℝ ↦ (z.1,-z.2.1,z.2.2))
    by fun_prop)).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [Function.comp_apply,FKMLTransition.reflected,FKMLTransition.reflectChart]
  congr 2
  ring

include hr in
theorem regular_loc_scale_limit
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s r locScale Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1))) atTop
      (fun z ↦ (z.1,z.2/anchoredInfo r,z.2/anchoredInfo r)) (fun _ ↦ P)
      ((expMeasure (1/2)).prod (gaussianReal 0 (anchoredInfo r).toNNReal)) :=
  regular_loc_scale_of_trial s hr (fun t _ hR ↦ anchored_trial_limit s hr t hR) hm h

include hr in
theorem regular_loc_scale_right_limit
    (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s r locScale Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(2-(Q n w).1.1-(Q n w).1.2),
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1))) atTop
      (fun z ↦ (z.1,-(z.2/anchoredInfo r),z.2/anchoredInfo r)) (fun _ ↦ P)
      ((expMeasure (1/2)).prod (gaussianReal 0 (anchoredInfo r).toNNReal)) :=
  regular_loc_scale_right_of_trial s hr (fun t _ hR ↦ anchored_trial_limit (orientedRight s) hr t hR) hm h

end Asymptotics.FKMLContact
