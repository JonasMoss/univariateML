module

public import Asymptotics.Families.FKMLContactClearance
import Mathlib.Tactic

set_option linter.style.header false

/-! # A polynomial improvement to free contact clearance

Issue #142. Reducing the spacing from n⁻¹ to n^(-9/8) costs at most
a factor n^(1/8) in the reciprocal sum. The negative score contribution
therefore remains sublinear.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

private theorem rate_negligible {B C c : ℝ} (hB : 0 < B) (hC : 0 < C) (hc : 0 < c) :
    ∀ᶠ n : ℕ in atTop, 100*(B*logWindow n)*(C*(n:ℝ)^((11:ℝ)/8)) < c*n := by
  have hr := ((isLittleO_log_rpow_rpow_atTop (1/2) (by norm_num : (0:ℝ) < 1/8)
    ).tendsto_div_nhds_zero.comp tendsto_natCast_atTop_atTop).const_mul (100*B*C)
  rw [mul_zero] at hr
  filter_upwards [hr.eventually (gt_mem_nhds hc),eventually_gt_atTop 1] with n h hn
  have hn' : 0 < (n:ℝ) := by positivity
  change 100*B*C*(log (n:ℝ)^((1:ℝ)/2)/(n:ℝ)^((1:ℝ)/8)) < c at h
  apply lt_of_eq_of_lt _ (mul_lt_mul_of_pos_right h hn')
  rw [logWindow,Real.sqrt_div (Real.log_nonneg (by exact_mod_cast hn.le)),
    Real.sqrt_eq_rpow, Real.sqrt_eq_rpow,
    show (11:ℝ)/8 = 1/2-1/8+1 by norm_num, Real.rpow_add hn',Real.rpow_one,
    Real.rpow_sub hn']
  field_simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1:ℝ) 1) {Q : ℕ → Ω → Chart} {f : Free}

private theorem inverse_compare {x m e a : ℝ} (ha : 1 ≤ a) (hx : m ≤ x)
    (hn : 0 < e) {d : ℝ} (hd : e ≤ a*(m-d)) :
    1+(x-d)⁻¹ ≤ a*(1+(x-(m-e))⁻¹) := by
  have h₁ : 0 < x-(m-e) := by linarith
  have h₂ : 0 < x-d := by
    linarith [pos_of_mul_pos_right (hn.trans_le hd)
      (by linarith : 0 ≤ a)]
  rw [mul_add,mul_one]
  refine add_le_add ha ?_
  rw [← div_eq_mul_inv,le_div_iff₀ h₁,inv_mul_eq_div,div_le_iff₀ h₂]
  nlinarith [mul_le_mul_of_nonneg_right ha (sub_nonneg.mpr hx)]

omit [IsProbabilityMeasure P] in
include ht in
private theorem inverse_rate {R : ℝ} (hR : 0 < R) :
    ∃ C > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      let m := sampleMin (leftGaps s 1 t) n w
      (n:ℝ)*m ≤ R → ∀ e : ℝ, (n:ℝ)^(-(9:ℝ)/8) ≤ m-e →
      ∑ j ∈ Finset.range n, (1+(((leftGaps s 1 t).obs j w) - e)⁻¹) ≤
        C * (n:ℝ)^((11:ℝ)/8) := by
  obtain ⟨C,hC,h⟩ := inverse_sum s ht one_pos hR
  refine ⟨C,hC,?_⟩
  filter_upwards [h] with w hw
  filter_upwards [hw,eventually_gt_atTop 0] with n hi hn
  intro m hm e he
  have hn' : 0 < (n:ℝ) := by positivity
  have hi' := hi hm (m-(n:ℝ)⁻¹) (by rw [sub_sub_cancel,mul_inv_cancel₀ hn'.ne'])
  have ha : 1 ≤ (n:ℝ)^((1:ℝ)/8) := one_le_rpow (by exact_mod_cast hn) (by norm_num)
  have hd : (n:ℝ)⁻¹ ≤ (n:ℝ)^((1:ℝ)/8)*(m-e) := by
    apply le_trans _ (mul_le_mul_of_nonneg_left he (by positivity))
    rw [← rpow_add hn',show (1:ℝ)/8 + -9/8 = -1 by norm_num,rpow_neg_one]
  have hmin (j : ℕ) (hj : j ∈ Finset.range n) : m ≤ (leftGaps s 1 t).obs j w := by
    unfold m
    rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne')]
    exact Finset.inf'_le _ hj
  apply (Finset.sum_le_sum (fun j hj ↦ inverse_compare ha (hmin j hj) (inv_pos.mpr hn') hd)).trans
  rw [← Finset.mul_sum]
  apply (mul_le_mul_of_nonneg_left hi' (by positivity)).trans_eq
  rw [mul_left_comm,← rpow_add hn']
  norm_num

include ht in
theorem free_rate (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    (hf : f.fast = true) (hu : f.loc = true ∨ f.scale = true) :
    ∀ᶠ i in highProbability P,
      (sampleMin (leftGaps s 1 t) i.1 i.2 - edge (Q i.1 i.2)) ∈ Icc 0 ((i.1:ℝ)^(-(9:ℝ)/8)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨ht.1,ht.2.le⟩
  apply highProbability_of_bounded (boundedInProbability_of_limit (gap_limit s ht'))
  intro R hR
  obtain ⟨B,hB,hw⟩ := fit_window s ht hm h
  obtain ⟨c,hc,r,hr,hcore⟩ := left_log_sum s ht
  obtain ⟨C,hC,hinv⟩ := inverse_rate s ht hR
  apply highProbability_of_ae_imp (hw.and (conditional_pin s ht hm h hf hu))
  · intro n
    have hm' := aemeasurable_sampleMin (leftGaps s 1 t) n
    have hq := (hm n).fst.fst.sub ((hm n).fst.snd.div (hm n).snd.fst)
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le (hm'.const_mul (n:ℝ)).norm
      (aemeasurable_const (b:=R))).compl.union
      ((hm'.sub hq).nullMeasurable measurableSet_Icc)
  filter_upwards [h,hcore,hinv,sample_interior s,fit_tendsto s ht' h] with w hw' hi hj hp htend
  have hb : Tendsto (fun n ↦ (Q n w).2.2) atTop (𝓝 t) := htend.snd_nhds.snd_nhds
  filter_upwards [eventually_ge_atTop 3,hi,hj,rate_negligible hB hC hc,
    htend.eventually (Metric.ball_mem_nhds _ hr),htend.eventually
    (Metric.ball_mem_nhds _ (by norm_num : (0:ℝ)<1/2)),hb.eventually (gt_mem_nhds ht.2)]
    with n hn hi' hj' hsmall hnear hhalf hb' H hR'
  obtain ⟨hq,hmax⟩ := hw' n hn
  obtain ⟨_,hs,ha⟩ := near_scale hhalf
  by_cases heq : (Q n w).2.1 = 1
  · have hpin := H.2 heq
    change (Q n w).1.1 - (Q n w).1.2 = sampleMin (leftGaps s 1 t) n w at hpin
    change (sampleMin (leftGaps s 1 t) n w - edge (Q n w)) ∈ Icc 0 ((n:ℝ)^(-(9:ℝ)/8))
    simp [edge,heq,hpin]
    positivity
  have hn' : 0 < n := by omega
  obtain ⟨v,hv,hzero⟩ := free_stationary s ht hn' hp hq hmax hf
    ⟨by linarith,lt_of_le_of_ne hq.1.2.1.2 heq⟩ hb'
  have hkey (j : ℕ) (hj : j < n) := left_score_lower hq.1 hs ha (hv j hj).1
  have hd : edge (Q n w) ≤ sampleMin (leftGaps s 1 t) n w := by
    rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn'.ne'),Finset.le_inf'_iff]
    intro j hj
    have hh := Finset.mem_range.mp hj
    rw [← (hv j hh).2]
    exact (sub_pos.mp (hkey j hh).1).le
  refine ⟨sub_nonneg.mpr hd,le_of_not_gt fun hbad ↦ ?_⟩
  have hi'' := hi' _ hq.1 (by rwa [dist_eq_norm] at hnear) v hv
  have hj'' := hj' ((le_abs_self _).trans hR') _ hbad.le
  have ha' : 1-(Q n w).2.1 ≤ B*logWindow n := by
    apply le_trans _ H.1
    simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,trueParam,norm_eq_abs]
    exact le_trans (by rw [abs_sub_comm]; exact le_abs_self _) ((le_max_left _ _).trans
      (le_max_right _ _))
  have hbound := mul_le_mul (mul_le_mul_of_nonneg_left ha' (by norm_num : (0:ℝ) ≤ 100))
    hj'' (by
      apply Finset.sum_nonneg
      intro j hj
      exact add_nonneg zero_le_one
        (inv_nonneg.mpr (sub_nonneg.mpr (by
          rw [← (hv j (Finset.mem_range.mp hj)).2]
          exact (sub_pos.mp (hkey j (Finset.mem_range.mp hj)).1).le))))
    (by unfold logWindow; positivity)
  have hpos := sub_pos.mpr (lt_of_le_of_lt hbound (hsmall.trans_le hi''))
  rw [Finset.mul_sum,← Finset.sum_sub_distrib] at hpos
  refine (lt_irrefl (0:ℝ)) (hpos.trans_le ((Finset.sum_le_sum ?_).trans_eq hzero))
  intro j hj
  rw [← (hv j (Finset.mem_range.mp hj)).2]
  exact (hkey j (Finset.mem_range.mp hj)).2

end Asymptotics.FKMLContact
