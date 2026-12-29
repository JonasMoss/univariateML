module

public import Asymptotics.Families.FKMLContactGapTrial
public import Asymptotics.Families.FKMLContactRegularScale
public import Asymptotics.Families.FKMLContactRegularLocScaleSlope
import Mathlib.Tactic

set_option linter.style.header false

/-! # Support of clipped scale trials at an FKML contact

Issue #142. The gap divided by the opposite probability power is bounded
by an L² envelope. Its sample maximum divided by √n tends to zero.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {r u v : ℝ} (hr : r ∈ Ico (-1:ℝ) (1/2))

def trialGap (r t R : ℝ) (n : ℕ) (u : ℝ) :=
  max 0 ((gap 1 r u - R/(n:ℝ))/(1+t/√(n:ℝ)))

theorem trial_scale (t : ℝ) : Tendsto (fun n : ℕ ↦ 1+t/√(n:ℝ)) atTop (𝓝 1) := by
  simpa using ((tendsto_const_nhds (x:=t)).div_atTop
    (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).const_add 1


theorem contact_gap_zero (r : ℝ) : gap 1 r 0 = 0 := by simp [contact_gap_eq,tail]

theorem contact_gap_cont (r : ℝ) (hv : v < 1) : ContinuousOn (gap 1 r) (Icc 0 v) := by
  intro p hp
  simp_rw [funext (contact_gap_eq r)]
  have hx := sub_pos.mpr (hp.2.trans_lt hv)
  exact (continuousAt_id.add ((tail_deriv r hx).continuousAt.comp
    (show ContinuousAt (fun x : ℝ ↦ 1-x) p by fun_prop))).continuousWithinAt

theorem contact_gap_image (r : ℝ) (hv : v ∈ Ico (0:ℝ) 1) {x : ℝ}
    (hx : x ∈ Icc 0 (gap 1 r v)) : ∃ z ∈ Icc (0:ℝ) v, gap 1 r z = x := by
  apply intermediate_value_Icc hv.1 (contact_gap_cont r hv.2)
  rwa [contact_gap_zero]

include hr

theorem contact_gap_pos (hu : u ∈ Ioo (0:ℝ) 1) : 0 < gap 1 r u := by
  simpa using (rpow_pos_of_pos hu.1 (1:ℝ)).trans_le
    (power_le_gap one_pos (show r ∈ Icc (-1:ℝ) 1 from ⟨hr.1,by linarith [hr.2]⟩)
      ⟨hu.1.le,hu.2⟩)

private theorem growth (hu : u ∈ Ioo (0:ℝ) 1) :
    (1-u)^r / 2 ≤ gap 1 r ((1+u)/2) - gap 1 r u := by
  let v := (1+u)/2
  have huv : u < v := by unfold v; linarith [hu.2]
  have hv : v < 1 := by unfold v; linarith [hu.2]
  have hm {x : ℝ} (hx : x ∈ Icc u v) : x ∈ Ioo (0:ℝ) 1 :=
    ⟨hu.1.trans_le hx.1,hx.2.trans_lt hv⟩
  obtain ⟨z,hz,he⟩ := exists_hasDerivAt_eq_slope (gap 1 r) (jac 1 r) huv
    (fun p hp ↦ (gap_deriv one_pos (hm hp)).continuousAt.continuousWithinAt)
    (fun p hp ↦ gap_deriv one_pos (hm (Ioo_subset_Icc_self hp)))
  rw [eq_div_iff (sub_pos.mpr huv).ne',jac,sub_self,rpow_zero,one_mul] at he
  have hy := sub_pos.mpr hu.2
  have hz' := sub_pos.mpr (hz.2.trans hv)
  have hd := Real.rpow_le_rpow_of_nonpos hz' (sub_le_sub_left hz.1.le 1)
    (show r-1 ≤ 0 by linarith [hr.2])
  calc
    _ = (1-u)^(r-1)*(v-u) := by rw [rpow_sub_one hy.ne']; unfold v; field_simp; ring
    _ ≤ (1 + (1-z)^(r-1)) * (v-u) :=
      mul_le_mul_of_nonneg_right (by linarith) (sub_nonneg.mpr huv.le)
    _ = _ := he

omit hr in
private def guard (r u : ℝ) := (1-u)^(-r) + tail (-r) (1-u)

private theorem guard_small (t : ℝ) :
    ∀ᶠ i in highProbability P, ∀ j < i.1, |t| * |guard r (s.obs j i.2)| ≤ √(i.1:ℝ)/4 := by
  have hm : Measurable (guard r) := by unfold guard tail; fun_prop
  have hi : MemLp (guard r) 2 unitLaw :=
    ((power_memLp hr.2).add (reflected_tail_memLp hr.2)).comp_measurePreserving
      FKMLRegular.reflection
  refine highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro)) ?_ ?_
  · intro n
    simp only [ofPred_forall]
    exact NullMeasurableSet.iInter fun j ↦ NullMeasurableSet.iInter fun _ ↦
      nullMeasurableSet_le (aemeasurable_const.mul
        (hm.norm.comp_aemeasurable (s.law j).aemeasurable)) aemeasurable_const
  filter_upwards [maximum_small s hm hi (by positivity : (0:ℝ)<1/(4*(|t|+1)))] with w hw
  filter_upwards [hw] with n hn _ j hj
  have h := hn j hj
  rw [div_mul_eq_mul_div,one_mul,lt_div_iff₀ (by positivity)] at h
  change |t| * |guard r (s.obs j w)| ≤ √(n:ℝ)/4
  nlinarith [abs_nonneg (guard r (s.obs j w))]

theorem trial_guard (t : ℝ) {R : ℝ} (hR : 0 ≤ R) :
    ∀ᶠ i in highProbability P, ∀ j < i.1, let u := s.obs j i.2
      u ∈ Ioo (0:ℝ) 1 ∧ trialGap r t R i.1 u ≤ gap 1 r ((1+u)/2) := by
  filter_upwards [guard_small s hr t,highProbability_of_ae (Q:=fun i ↦ ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1) (.of_forall fun _ ↦ sample_interior s),
    highProbability_atTop P ((trial_scale t).eventually (lt_mem_nhds (by norm_num : (1:ℝ)/2<1))),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi ho hs hn j hj
  let u := s.obs j i.2
  have hu : u ∈ Ioo (0:ℝ) 1 := ho j
  have hp := sub_pos.mpr hu.2
  have hq := rpow_pos_of_pos hp r
  have hx := contact_gap_pos hr hu
  have hb : gap 1 r u ≤ |guard r u| * (1-u)^r := by
    apply le_trans _ (mul_le_mul_of_nonneg_right (le_abs_self _) hq.le)
    rw [guard,add_mul,reflected_mul hp,rpow_neg hp.le,inv_mul_cancel₀ hq.ne',contact_gap_eq]
    exact add_le_add_left hu.2.le _
  let a := 1+t/√(i.1:ℝ)
  have ha : 1/2 < a := hs
  have hz : 0 < a := by linarith
  have hd : (1-a)*gap 1 r u ≤ (1-u)^r/4 := by
    have hN : 0 < √(i.1:ℝ) := by positivity
    have h : (1-a)*gap 1 r u ≤ |t|/√(i.1:ℝ)*(|guard r u| *(1-u)^r) := by
      refine mul_le_mul ?_ hb hx.le (by positivity)
      unfold a
      rw [show 1-(1+t/√(i.1:ℝ)) = -t/√(i.1:ℝ) by ring]
      exact div_le_div_of_nonneg_right (neg_le_abs _) hN.le
    apply h.trans
    rw [div_mul_eq_mul_div,le_div_iff₀ (by norm_num : (0:ℝ)<4),div_mul_eq_mul_div,
      div_le_iff₀ hN]
    nlinarith only [mul_le_mul_of_nonneg_right (hi j hj) hq.le]
  have h := growth hr hu
  refine ⟨hu,max_le (by linarith) ((div_le_iff₀ hz).mpr ?_)⟩
  have hR' : 0 ≤ R/(i.1:ℝ) := by positivity
  nlinarith only [hd,hR',mul_le_mul_of_nonneg_left h hz.le,
    mul_le_mul_of_nonneg_right ha.le hq.le]

theorem anchored_trial_support (t : ℝ) {R : ℝ} (hR : 0 ≤ R) :
    ∀ᶠ i in highProbability P, ∀ j < i.1, ∃ v ∈ Ico (0:ℝ) 1, gap 1 r v =
      max 0 ((gap 1 r (s.obs j i.2) - R/(i.1:ℝ))/(1+t/√(i.1:ℝ))) := by
  filter_upwards [trial_guard s hr t hR] with i hi j hj
  obtain ⟨hu,h⟩ := hi j hj
  obtain ⟨v,hv,he⟩ := contact_gap_image r ⟨by linarith [hu.1],by linarith [hu.2]⟩
    ⟨le_max_left _ _,h⟩
  exact ⟨v,⟨hv.1,hv.2.trans_lt (by linarith [hu.2])⟩,he⟩

end Asymptotics.FKMLContact
