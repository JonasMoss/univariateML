module

public import Asymptotics.Families.FKMLContactEndpointWindow
public import Asymptotics.Families.FKMLContactFreeInverse
public import Asymptotics.Families.FKMLContactFreeStationary
public import Asymptotics.Families.FKMLContactLeftSum
public import Asymptotics.Families.FKMLContactGapPin
import Mathlib.Tactic

set_option linter.style.header false

/-! # Clearance at a free FKML contact, issue #142

At positive rescaled clearance the negative part of the contact score
is sublinear. Its positive part has linear size on a common central
interval. Thus an interior stationary shape excludes such clearance.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def edge (q : Chart) := q.1.1-q.1.2/q.2.1

private theorem negligible {B C c : ℝ} (hB : 0 < B) (hC : 0 < C) (hc : 0 < c) :
    ∀ᶠ n : ℕ in atTop, 100*(B*logWindow n)*(C*(n:ℝ)^((5:ℝ)/4)) < c*n := by
  have hr := ((isLittleO_log_rpow_rpow_atTop (1/2) (by norm_num : (0:ℝ) < 1/4)
    ).tendsto_div_nhds_zero.comp tendsto_natCast_atTop_atTop).const_mul (100*B*C)
  rw [mul_zero] at hr
  filter_upwards [hr.eventually (gt_mem_nhds hc),eventually_gt_atTop 1] with n h hn
  have hn' : 0 < (n:ℝ) := by positivity
  change 100*B*C*(log (n:ℝ)^((1:ℝ)/2)/(n:ℝ)^((1:ℝ)/4)) < c at h
  apply lt_of_eq_of_lt _ (mul_lt_mul_of_pos_right h hn')
  rw [logWindow,Real.sqrt_div (Real.log_nonneg (by exact_mod_cast hn.le)),
    Real.sqrt_eq_rpow, Real.sqrt_eq_rpow,
    show (5:ℝ)/4 = 1/2-1/4+1 by norm_num, Real.rpow_add hn',Real.rpow_one,
    Real.rpow_sub hn']
  field_simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1:ℝ) 1) {Q : ℕ → Ω → Chart} {f : Free}

include ht in
theorem free_clearance (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    (hf : f.fast = true) (hu : f.loc = true ∨ f.scale = true) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, (i.1:ℝ) *
      (sampleMin (leftGaps s 1 t) i.1 i.2 - edge (Q i.1 i.2)) ∈ Ico 0 ε := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨ht.1,ht.2.le⟩
  apply highProbability_of_bounded (boundedInProbability_of_limit (gap_limit s ht'))
  intro R hR
  obtain ⟨B,hB,hw⟩ := fit_window s ht hm h
  obtain ⟨c,hc,r,hr,hcore⟩ := left_log_sum s ht
  obtain ⟨C,hC,hinv⟩ := inverse_sum s ht he hR
  apply highProbability_of_ae_imp (hw.and (conditional_pin s ht hm h hf hu))
  · intro n
    have hm' := aemeasurable_sampleMin (leftGaps s 1 t) n
    have hq := (hm n).fst.fst.sub ((hm n).fst.snd.div (hm n).snd.fst)
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le (hm'.const_mul (n:ℝ)).norm
      (aemeasurable_const (b:=R))).compl.union
      (((hm'.sub hq).const_mul (n:ℝ)).nullMeasurable measurableSet_Ico)
  filter_upwards [h,hcore,hinv,sample_interior s,fit_tendsto s ht' h] with w hw' hi hj hp htend
  have hb : Tendsto (fun n ↦ (Q n w).2.2) atTop (𝓝 t) := htend.snd_nhds.snd_nhds
  filter_upwards [eventually_ge_atTop 3,hi,hj,negligible hB hC hc,
    htend.eventually (Metric.ball_mem_nhds _ hr),htend.eventually
    (Metric.ball_mem_nhds _ (by norm_num : (0:ℝ)<1/2)),hb.eventually (gt_mem_nhds ht.2)]
    with n hn hi' hj' hsmall hnear hhalf hb' H hR'
  obtain ⟨hq,hmax⟩ := hw' n hn
  obtain ⟨_,hs,ha⟩ := near_scale hhalf
  by_cases heq : (Q n w).2.1 = 1
  · have hpin := H.2 heq
    change (Q n w).1.1 - (Q n w).1.2 = sampleMin (leftGaps s 1 t) n w at hpin
    change (n:ℝ) * (sampleMin (leftGaps s 1 t) n w - edge (Q n w)) ∈ Ico 0 ε
    simp [edge,heq,hpin,he]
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
  refine ⟨mul_nonneg (Nat.cast_nonneg n) (sub_nonneg.mpr hd),lt_of_not_ge fun hbad ↦ ?_⟩
  have hi'' := hi' _ hq.1 (by rwa [dist_eq_norm] at hnear) v hv
  have hj'' := hj' ((le_abs_self _).trans hR') _ hbad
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

include ht in
theorem free_edge_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    (hf : f.fast = true) (hu : f.loc = true ∨ f.scale = true) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*edge (Q n w))
      atTop id (fun _ ↦ P) (expMeasure (1/2)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  refine limit_of_sub_tendstoInMeasure (gap_limit s ⟨ht.1,ht.2.le⟩)
    (fun n ↦ aemeasurable_const.mul ((hm n).fst.fst.sub
      ((hm n).fst.snd.div (hm n).snd.fst))) ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have he : ∀ᶠ i in highProbability P, ‖(i.1:ℝ)*edge (Q i.1 i.2) -
      (i.1:ℝ)*sampleMin (leftGaps s 1 t) i.1 i.2‖ < ε := by
    filter_upwards [free_clearance s ht hm h hf hu hε] with i hi
    rw [norm_sub_rev,← mul_sub,Real.norm_of_nonneg hi.1]
    exact hi.2
  simpa only [sub_zero,not_lt] using highProbability_iff.mp he

include ht in
theorem free_edge_right_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s t f Q)
    (hf : f.fast = true) (hu : f.loc = true ∨ f.scale = true) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*(2-((Q n w).1.1+(Q n w).1.2/(Q n w).2.2)))
      atTop id (fun _ ↦ P) (expMeasure (1/2)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  refine (free_edge_limit (orientedRight s) ht (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h) hf hu).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [edge,FKMLTransition.reflected,FKMLTransition.reflectChart,sub_add_eq_sub_sub]

end Asymptotics.FKMLContact
