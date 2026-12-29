module

public import Asymptotics.Families.FKMLContactLocOppositeRegularScore
public import Asymptotics.Families.FKMLContactRegularScale
import all Asymptotics.Families.FKMLContactLocOppositeRegularScore
import all Asymptotics.Families.FKMLRegularScale
import all Asymptotics.Families.FKMLRegularShape
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular opposite shape score after pinning the scale

Issue #142. On the upper tail the gap itself may have infinite mean.
The derivative of the quantile absorbs this growth in the shifted score.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {t p u m x : ℝ}

private theorem growth_lower (ht : t < 1/2) (hu : u < 1) (hp : p ≤ u) :
    (u-p)*(1+(1-p)^(t-1)) ≤ gap 1 t u - gap 1 t p := by
  rcases hp.eq_or_lt with h|h
  · simp [h]
  have hy := sub_pos.mpr hu
  have hh := sub_lt_sub_left h 1
  obtain ⟨z,hz,he⟩ := exists_hasDerivAt_eq_slope (coord t)
    (fun z ↦ -(1+z^(t-1))) hh
    (fun _ hv ↦ (coord_deriv t (hy.trans_le hv.1)).continuousAt.continuousWithinAt)
    (fun _ hv ↦ coord_deriv t (hy.trans hv.1))
  rw [coord_eq,coord_eq,eq_div_iff (sub_pos.mpr hh).ne'] at he
  have hpow := rpow_le_rpow_of_nonpos (hy.trans hz.1) hz.2.le (show t-1 ≤ 0 by linarith)
  linarith only [he,mul_le_mul_of_nonneg_left hpow (sub_nonneg.mpr h.le)]

private theorem multiplier (hm : m ∈ Icc (0:ℝ) (1/2)) :
    0 ≤ m/(1-m) ∧ m/(1-m) ≤ 2*m := by
  have h := hm.1
  have hd : 0 < 1-m := by linarith [hm.2]
  exact ⟨by positivity,(div_le_iff₀ hd).mpr (by nlinarith [hm.2])⟩

private theorem shifted_identity (hm : m ∈ Icc (0:ℝ) (1/2))
    (he : gap 1 t u = (gap 1 t p - m)/(1-m)) :
    gap 1 t u - gap 1 t p = m/(1-m)*(gap 1 t p - 1) := by
  have hd : 0 < 1-m := by linarith [hm.2]
  rw [he]
  field_simp
  ring

private theorem shift_down (ht : t < 1/2) (hp : p ∈ Ioo (0:ℝ) 1)
    (hm : m ∈ Icc (0:ℝ) (1/2)) (he : gap 1 t u = (gap 1 t p - m)/(1-m)) :
    gap 1 t p - gap 1 t u ≤ 2*m := by
  have hg : 0 ≤ gap 1 t p := by
    rw [contact_gap_eq]
    exact add_nonneg hp.1.le (tail_mvt t ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩ (by linarith)).1
  linarith only [shifted_identity hm he,(multiplier hm).2,mul_nonneg (multiplier hm).1 hg]

private theorem shift_up (ht : t < 1/2) (hp : p ∈ Ioo (0:ℝ) 1)
    (hm : m ∈ Icc (0:ℝ) (1/2)) (he : gap 1 t u = (gap 1 t p - m)/(1-m)) :
    gap 1 t u - gap 1 t p ≤ 2*m*tail t (1-p) := by
  rw [shifted_identity hm he]
  apply (mul_le_mul_of_nonneg_left _ (multiplier hm).1).trans
    (mul_le_mul_of_nonneg_right (multiplier hm).2
      (tail_mvt t ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩ (by linarith)).1)
  rw [contact_gap_eq]
  linarith [hp.2]

theorem scale_shift_distance (ht : t ∈ Ico (-1:ℝ) (1/2)) (hp : p ∈ Ioo (0:ℝ) 1)
    (hu : u ∈ Ico (0:ℝ) 1) (hm : m ∈ Icc (0:ℝ) (1/2))
    (he : gap 1 t u = (gap 1 t p - m)/(1-m)) : |p-u| ≤ 2*m := by
  rcases le_total u p with h|h
  · rw [abs_of_nonneg (sub_nonneg.mpr h)]
    exact (le_mul_of_one_le_right (sub_nonneg.mpr h)
      (le_add_of_nonneg_right (rpow_nonneg (sub_pos.mpr hu.2).le _))).trans
      ((growth_lower ht.2 hp.2 h).trans (shift_down ht.2 hp hm he))
  rw [abs_sub_comm,abs_of_nonneg (sub_nonneg.mpr h)]
  have hx := sub_pos.mpr hp.2
  have htail := (tail_mvt t ⟨hx,sub_lt_self _ hp.1⟩ (by linarith [ht.2])).2
  apply le_of_mul_le_mul_right _ (by positivity : 0 < 1+(1-p)^(t-1))
  refine (growth_lower ht.2 hu.2 h).trans ((shift_up ht.2 hp hm he).trans ?_)
  apply mul_le_mul_of_nonneg_left _ (mul_nonneg (by norm_num) hm.1)
  exact htail.trans ((mul_le_of_le_one_left (by positivity) (by linarith)).trans
    (le_add_of_nonneg_left zero_le_one))

private theorem upper_slope (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ y ∈ Ioo (0:ℝ) 1, ∀ x ∈ Ioo (0:ℝ) 1, y/2 ≤ x → x ≤ y →
        tail t y * |slope t x / x| ≤ |W y| * (1+x^(t-1)) := by
  obtain ⟨c,K,hc,hK,hk⟩ := weighted_bound ht.2
  let d := max c 0
  let M := fun y : ℝ ↦ 1 + 4*(|log y| + |log 2|) + (10*K*2^d)*y^(-d)
  have hd : d < 1/2 := max_lt hc (by norm_num)
  have hM : MemLp M 2 unitLaw :=
    ((memLp_const (1:ℝ)).add ((FKMLJoint.log_memLp.abs.add
      (memLp_const |log 2|)).const_mul (4:ℝ))).add ((power_memLp hd).const_mul (10*K*2^d))
  refine ⟨fun y ↦ 2*M y*tail (-t) y,by unfold M tail; fun_prop,
    (hM.const_mul (2:ℝ)).integrable_mul (reflected_tail_memLp ht.2),?_⟩
  intro y hy x hx hyx hxy
  have hx' := hx.1
  have hy' := hy.1
  have hl : |log x| ≤ |log y| + |log 2| := by
    have h := log_le_log (half_pos hy') hyx
    rw [Real.log_div hy'.ne' (by norm_num)] at h
    rw [abs_of_nonpos (log_nonpos hx'.le hx.2.le)]
    linarith [neg_le_abs (log y),le_abs_self (log 2)]
  have hv : |motion t x| ≤ K*(2^d*y^(-d)) := by
    rw [motion,abs_mul,abs_of_pos (rpow_pos_of_pos hx' _)]
    apply (hk x hx).trans
    apply mul_le_mul_of_nonneg_left _ hK.le
    apply (rpow_le_rpow_of_exponent_ge hx' hx.2.le (neg_le_neg (le_max_left c 0))).trans
    refine (rpow_le_rpow_of_nonpos (half_pos hy') hyx (neg_nonpos.mpr (le_max_right c 0))).trans_eq ?_
    rw [div_rpow hy'.le (by norm_num),rpow_neg (by norm_num : (0:ℝ) ≤ 2),div_inv_eq_mul,mul_comm]
  have hs : |slope t x| ≤ M y := by
    apply (slope_bound ht ⟨hx.1,hx.2.le⟩).trans
    unfold M
    linarith only [hl,hv]
  have hM0 := (abs_nonneg _).trans hs
  have hw : 0 ≤ tail (-t) y := (tail_mvt (-t) hy (by linarith [ht.1])).1
  have hp : y^t ≤ 2*x*(1+x^(t-1)) := by
    calc
      _ = y*y^(t-1) := by rw [rpow_sub_one hy'.ne']; field_simp
      _ ≤ 2*x*(1+x^(t-1)) :=
        mul_le_mul (by linarith) ((rpow_le_rpow_of_nonpos hx' hxy
          (show t-1 ≤ 0 by linarith [ht.2])).trans (le_add_of_nonneg_left zero_le_one))
          (by positivity) (by positivity)
  rw [abs_of_nonneg (by positivity : 0 ≤ 2*M y*tail (-t) y),abs_div,abs_of_pos hx',
    ← mul_div_assoc,div_le_iff₀ hx',← reflected_mul hy' t]
  calc
    _ ≤ tail (-t) y*(2*x*(1+x^(t-1)))*M y := by gcongr
    _ = _ := by ring

theorem scale_regular_score_shift (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ico (0:ℝ) 1, ∀ m ∈ Icc (0:ℝ) (1/2),
      gap 1 t u = (gap 1 t p - m)/(1-m) → u ≤ (1+p)/2 →
      |rightScore 1 t u - rightScore 1 t p| ≤ m*W p := by
  obtain ⟨A,hA,hI,hdown⟩ := regular_score_shift ht
  obtain ⟨B,hB,hJ,hup⟩ := upper_slope ht
  refine ⟨fun p ↦ 2*(|A p| + |B (1-p)|),by fun_prop,
    (hI.abs.add (FKMLDouble.reflected hJ.abs)).const_mul _,?_⟩
  intro p hp u hu m hm he h
  have hm0 := hm.1
  rcases lt_or_ge p u with hpu|hpu
  · have hx := sub_pos.mpr hu.2
    have hy : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
    have hs : Icc (1-u) (1-p) ⊆ Ioc (0:ℝ) 1 :=
      fun _ hz ↦ ⟨hx.trans_le hz.1,hz.2.trans hy.2.le⟩
    obtain ⟨x,hx',he'⟩ := exists_ratio_hasDerivAt_eq_ratio_slope
      (leftScore t 1) (fun z ↦ slope t z / z) (sub_lt_sub_left hpu 1)
      (fun _ hz ↦ (score_deriv t (hs hz)).continuousAt.continuousWithinAt)
      (fun _ hz ↦ score_deriv t (hs (Ioo_subset_Icc_self hz)))
      (coord t) (fun z ↦ -(1+z^(t-1)))
      (fun _ hz ↦ (coord_deriv t (hs hz).1).continuousAt.continuousWithinAt)
      (fun _ hz ↦ coord_deriv t (hs (Ioo_subset_Icc_self hz)).1)
    have hz : x ∈ Ioo (0:ℝ) 1 := ⟨hx.trans hx'.1,hx'.2.trans hy.2⟩
    have hpos := hz.1
    have hj : 0 < 1+x^(t-1) := by positivity
    have hg : 0 ≤ gap 1 t u - gap 1 t p :=
      (mul_nonneg (sub_nonneg.mpr hpu.le) (by have := hy.1; positivity)).trans
        (growth_lower ht.2 hu.2 hpu.le)
    rw [coord_eq,coord_eq] at he'
    have ha := congrArg abs he'
    rw [abs_mul,abs_sub_comm (gap 1 t p),abs_of_nonneg hg,abs_mul,abs_neg,abs_of_pos hj] at ha
    apply le_of_mul_le_mul_right _ hj
    rw [rightScore,rightScore,abs_sub_comm,← ha]
    apply (mul_le_mul_of_nonneg_right (shift_up ht.2 hp hm he) (abs_nonneg _)).trans
    rw [mul_assoc]
    apply (mul_le_mul_of_nonneg_left (hup _ hy _ hz (by linarith [hx'.1]) hx'.2.le)
      (by positivity : 0 ≤ 2*m)).trans
    rw [← mul_assoc,mul_comm (2:ℝ) m,mul_assoc m]
    gcongr
    exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (abs_nonneg (A p))) (by norm_num)
  have hg : 0 ≤ gap 1 t p - gap 1 t u :=
    (mul_nonneg (sub_nonneg.mpr hpu) (by have := sub_pos.mpr hu.2; positivity)).trans
      (growth_lower ht.2 hp.2 hpu)
  apply (hdown p hp u hu hpu).trans
  apply (mul_le_mul_of_nonneg_left (le_abs_self _) hg).trans
  apply (mul_le_mul_of_nonneg_right (shift_down ht.2 hp hm he) (abs_nonneg _)).trans
  rw [mul_comm (2:ℝ) m,mul_assoc]
  gcongr
  exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (abs_nonneg (B (1-p)))) (by norm_num)

end Asymptotics.FKMLContact
