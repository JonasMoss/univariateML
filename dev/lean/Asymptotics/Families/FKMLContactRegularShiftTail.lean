module

public import Asymptotics.Families.FKMLSlowUpper
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular FKML opposite-shape tails after a location shift

Issue #142. The left probability may fall by a factor of two. The
Taylor radius and the residual envelope use the original probability,
so they can be averaged on the original independent sample.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {t c p u : ℝ}

private theorem weight_shift (hc : c ∈ Ioo (0:ℝ) (1/2))
    (hp : p ∈ Ioo (0:ℝ) 1) (hu : u ∈ Ioo (0:ℝ) 1) (hl : p/2 ≤ u) (hr : u ≤ p) :
    |powerWeight c c 100 u| ≤ |powerWeight c c 200 p| := by
  have hx := hu.1
  have hy := sub_pos.mpr hu.2
  have hp' := hp.1
  have hq := sub_pos.mpr hp.2
  have ha := neg_nonpos.mpr hc.1.le
  have h₁ : u ^ (-c) ≤ 2*p^(-c) := by
    apply (rpow_le_rpow_of_nonpos (half_pos hp.1) hl ha).trans
    rw [div_eq_mul_one_div,mul_comm p,mul_rpow (by norm_num : (0:ℝ) ≤ 1/2) hp.1.le]
    apply mul_le_mul_of_nonneg_right _ (by positivity)
    have h := rpow_le_rpow_of_exponent_ge (by norm_num : (0:ℝ)<1/2)
      (by norm_num) (show -1 ≤ -c by linarith [hc.2])
    simpa [Real.rpow_neg_one] using h
  have h₂ := rpow_le_rpow_of_nonpos hq (sub_le_sub_left hr 1) ha
  unfold powerWeight
  rw [abs_of_pos (by positivity),abs_of_pos (by positivity)]
  linarith [rpow_nonneg hq.le (-c)]

theorem rightScore_shift_bound (ht : t < 1/2) :
    ∃ S : ℝ → ℝ, Measurable S ∧ MemLp S 2 unitLaw ∧
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ioo (0:ℝ) 1, u ≤ p → ‖rightScore 1 t u‖ ≤ S p := by
  obtain ⟨c,hc,C,hC,h⟩ := leftScore_contact_bound ht
  refine ⟨fun p ↦ |log (1-p)| + C * (1-p)^(-c),by fun_prop,
    (FKMLJoint.log_memLp.abs.add ((power_memLp hc.2).const_mul C)).comp_measurePreserving
      reflection,?_⟩
  intro p hp u hu hup
  have hx := sub_pos.mpr hu.2
  have hy := sub_pos.mpr hp.2
  have he := sub_le_sub_left hup 1
  apply (h (1-u) ⟨hx,sub_lt_self _ hu.1⟩).trans
  refine add_le_add ?_ (mul_le_mul_of_nonneg_left
    (rpow_le_rpow_of_nonpos hy he (neg_nonpos.mpr hc.1)) hC.le)
  rw [abs_of_nonpos (log_nonpos hx.le (sub_le_self _ hu.1.le)),
    abs_of_nonpos (log_nonpos hy.le (sub_le_self _ hp.1.le))]
  exact neg_le_neg (log_le_log hy he)

theorem shifted_slow_bounds (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∃ w B : ℝ → ℝ, Measurable w ∧ MemLp w 2 unitLaw ∧ Measurable B ∧
      Integrable B unitLaw ∧ (∀ p, 0 ≤ B p) ∧
      ∃ δ > (0:ℝ), ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ioo (0:ℝ) 1,
        p/2 ≤ u → u ≤ p → u ∉ core δ → ∀ x : ℝ,
        (|x| * |w p| < 1 → |residual (trueParam 1 t) (x • slowAxis) u| ≤ x ^ 2 * B p) ∧
        (|x| ≤ 1 → move (trueParam 1 t) (x • slowAxis) ∈ domain →
          0 < density (physical (trueParam 1 t) u) (move (trueParam 1 t) (x • slowAxis)) →
          residual (trueParam 1 t) (x • slowAxis) u ≤ x ^ 2 * B p) := by
  obtain ⟨c,hc,d,hd,δ,hδ,h⟩ := slow_bounds_explicit (q:=trueParam 1 t) one_pos
    (show (1:ℝ) ∈ Ioc (1/2:ℝ) 1 from ⟨by norm_num,le_rfl⟩) ht
  obtain ⟨S,hS,h₂,hb⟩ := rightScore_shift_bound ht.2
  let W := powerWeight c c 200
  let V := powerWeight d d 200
  have hm : Measurable V := by unfold V powerWeight; fun_prop
  have hi := (powerWeight_L2 hd.2 hd.2 200).integrable_sq
  have hw : Measurable W := by unfold W powerWeight; fun_prop
  refine ⟨W,fun p ↦ W p ^ 2 + (12 * V p ^ 2 + S p ^ 2),hw,powerWeight_L2 hc.2 hc.2 200,
    (hw.pow_const 2).add ((measurable_const.mul (hm.pow_const 2)).add (hS.pow_const 2)),
    (powerWeight_L2 hc.2 hc.2 200).integrable_sq.add ((hi.const_mul 12).add h₂.integrable_sq),
    fun p ↦ by positivity,δ,hδ,?_⟩
  intro p hp u hu hl hr hnot x
  have hw' := weight_shift hc hp hu hl hr
  have hv' := weight_shift hd hp hu hl hr
  have H := h u hu hnot x
  have he := mul_le_mul_of_nonneg_left (add_le_add (sq_le_sq.mpr hw')
    (add_le_add (mul_le_mul_of_nonneg_left (sq_le_sq.mpr hv') (by norm_num : (0:ℝ) ≤ 12))
      (pow_le_pow_left₀ (norm_nonneg _) (hb p hp u hu hr) 2))) (sq_nonneg x)
  exact ⟨fun hx ↦ (H.1 ((mul_le_mul_of_nonneg_left hw' (abs_nonneg x)).trans_lt hx)).trans he,
    fun hx hq hf ↦ (H.2 hx hq hf).trans he⟩

end Asymptotics.FKMLContact
