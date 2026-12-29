module

public import Asymptotics.Families.FKMLContactRegularVector
public import Asymptotics.Families.FKMLContactTripleScore
public import Asymptotics.Families.FKMLShiftRight
import all Asymptotics.Families.FKMLContactRegularShiftTail
import all Asymptotics.Families.FKMLRegularUpper
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular FKML right tail after profiling the contact endpoint

Issue #142. Both residual bounds use envelopes at the original observation.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector
open Triple

variable {t : ℝ}

private theorem inner_envelope (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∃ A : ℝ → ℝ, Measurable A ∧ MemLp A 2 unitLaw ∧
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ioo (0:ℝ) 1, u ≤ p → ∀ h : ScoreSpace,
      1/2 ≤ u → |⟪scoreVector 1 t u, h⟫| ≤ A p * ‖h‖ := by
  obtain ⟨S,hS,hi,hb⟩ := score_envelope ht
  obtain ⟨T,hT,hj,hc⟩ := rightScore_shift_bound ht.2
  refine ⟨fun p ↦ (S p + S p + S p + (|log (1/2:ℝ)|+2*(S p + S p))) + T p,by fun_prop,
    (((hi.add hi).add hi).add ((memLp_const _).add ((hi.add hi).const_mul 2))).add hj,?_⟩
  intro p hp u hu hup h hh
  obtain ⟨ha,hs⟩ := hb p hp u ⟨hu.1.le,hu.2⟩ hup
  have hl : |locationScore 1 t u| ≤ S p + S p := by
    have H := (abs_sub (anchoredScore t u) (scaleScore 1 t u)).trans (add_le_add ha hs)
    simpa [anchoredScore] using H
  have aux (i : Fin 4) {x y : ℝ} (hx : |x| ≤ y) : |h i * x| ≤ ‖h‖ * y := by
    rw [abs_mul]
    exact mul_le_mul (PiLp.norm_apply_le h i) hx (abs_nonneg _) (norm_nonneg _)
  have hleft : |leftScore 1 t u| ≤ |log (1/2:ℝ)|+2*(S p + S p) := by
    have hD : |displacement 1 t u| ≤ 1 := by
      simp only [displacement,sub_self,rpow_zero,abs_neg,abs_inv]
      apply inv_le_one_of_one_le₀
      exact (le_add_of_nonneg_right (rpow_nonneg (sub_pos.mpr hu.2).le _)).trans (le_abs_self _)
    have hv : |velocity 1 u| ≤ 2 := by
      have hz := abs_sub_abs_le_abs_sub (velocity 1 u) 1
      rw [abs_one] at hz
      linarith [velocity_bound hu]
    have hx : |log u| ≤ |log (1/2:ℝ)| := by
      rw [abs_of_neg (log_neg hu.1 hu.2),abs_of_neg (log_neg (by norm_num) (by norm_num))]
      exact neg_le_neg (Real.log_le_log (by norm_num) hh)
    simp only [leftScore,sub_self,rpow_zero,one_mul]
    apply (abs_add_le _ _).trans
    rw [abs_mul,abs_mul]
    exact add_le_add ((mul_le_of_le_one_right (abs_nonneg _) hD).trans hx)
      (mul_le_mul hv hl (abs_nonneg _) (by norm_num))
  rw [vector_inner,fullScore,projection,mul_comm _ ‖h‖]
  rw [mul_add,mul_add ‖h‖ (_ + _),mul_add ‖h‖ (S p + S p)]
  exact (abs_add_le _ _).trans (add_le_add
    ((abs_add_le _ _).trans (add_le_add
      ((abs_add_le _ _).trans (add_le_add (aux 0 hl) (aux 1 hs))) (aux 2 hleft)))
        (aux 3 (hc p hp u hu hup)))

theorem shifted_right (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∃ w B : ℝ → ℝ, Measurable w ∧ MemLp w 2 unitLaw ∧ Measurable B ∧
      Integrable B unitLaw ∧ (∀ p, 0 ≤ B p) ∧ ∃ δ > (0:ℝ),
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ioo (0:ℝ) 1, u ≤ p → 1-u < δ →
      ∀ h : ScoreSpace,
        (‖h‖ * |w p| < 1 → |residual (trueParam 1 t) h u| ≤ ‖h‖ ^ 2 * B p) ∧
        (‖h‖ ≤ 1 → move (trueParam 1 t) h ∈ domain →
          0 < density (physical (trueParam 1 t) u) (move (trueParam 1 t) h) →
          residual (trueParam 1 t) h u ≤ ‖h‖ ^ 2 * B p) := by
  obtain ⟨c,hc,hc'⟩ := exists_between (max_lt (by norm_num : (0:ℝ) < 1/2) ht.2)
  obtain ⟨hc0,hct⟩ := max_lt_iff.mp hc
  obtain ⟨d,hd,hd'⟩ := exists_between hc'
  obtain ⟨δ,hδ,htail⟩ := right_local (q:=trueParam 1 t) one_pos
    (show (1:ℝ) ∈ Icc (1/2:ℝ) 1 from ⟨by norm_num,le_rfl⟩) ht hc0 hct
  obtain ⟨z,hz,hlog⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    ((power_log (show 0 < 2 * (d - c) by linarith)).eventually_lt_const zero_lt_one)
  obtain ⟨A,hA,hI,hinner⟩ := inner_envelope ht
  let W := powerWeight c c 200
  let V := powerWeight d d 200
  have hm : Measurable V := by unfold V powerWeight; fun_prop
  have hi := (powerWeight_L2 hd' hd' 200).integrable_sq
  have hw : Measurable W := by unfold W powerWeight; fun_prop
  refine ⟨W,fun p ↦ W p ^ 2 + (12 * V p ^ 2 + |A p| ^ 2),hw,powerWeight_L2 hc' hc' 200,
    (hw.pow_const 2).add ((measurable_const.mul (hm.pow_const 2)).add (hA.norm.pow_const 2)),
    (powerWeight_L2 hc' hc' 200).integrable_sq.add ((hi.const_mul 12).add hI.abs.integrable_sq),
    fun p ↦ by positivity,min (min δ z) (1/2),lt_min (lt_min hδ hz) (by norm_num),?_⟩
  intro p hp u hu hup hn h
  obtain ⟨hh',hp'⟩ := lt_min_iff.mp hn
  have hl : p/2 ≤ u := by linarith [hp.2]
  have hr : u ≤ (1+p)/2 := by linarith [hp.2]
  have hx := hlog (show min u (1 - u) ∈ Ioo 0 z from
    ⟨lt_min hu.1 (sub_pos.mpr hu.2), (min_le_right _ _).trans_lt (lt_min_iff.mp hh').2⟩)
  have hw' := weight_shift ⟨hc0,hc'⟩ hp hu hl hr
  have hv' := weight_shift ⟨hc0.trans hd,hd'⟩ hp hu hl hr
  have ht' := htail u hu (lt_min_iff.mp hh').1 h
  constructor
  · intro he
    apply (ht' ((mul_le_mul_of_nonneg_left hw' (norm_nonneg h)).trans_lt he)).trans
    exact mul_le_mul_of_nonneg_left ((sq_le_sq.mpr hw').trans
      (le_add_of_nonneg_right (by positivity))) (sq_nonneg _)
  intro he hq hf
  have hdom : trueParam 1 t ∈ domain :=
    ⟨one_pos,⟨show (-1:ℝ) ≤ 1 by norm_num,le_rfl⟩,⟨ht.1,show t ≤ 1 by linarith [ht.2]⟩⟩
  apply le_trans _ (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (sq_nonneg _)) (sq_nonneg _))
  have ha := hinner p hp u hu hup h (by linarith)
  have ha0 := abs_nonneg (A p)
  have ha' := ha.trans (mul_le_mul_of_nonneg_right (le_abs_self _) (norm_nonneg _))
  refine combine (norm_nonneg h) (le_add_of_nonneg_right (abs_nonneg _)) ha0
    ((absorb_log hu hc0 (hc0.trans hd) hx.le).trans
      (mul_le_mul_of_nonneg_left (sq_le_sq.mpr hv') (by norm_num)))
    (fun H ↦ (le_abs_self _).trans (ht' H)) ?_
  unfold FKMLRegular.residual
  change logAt _ _ _ - logAt _ _ _ - ⟪scoreVector 1 t u,h⟫ ≤ _
  linarith only [(abs_le.mp ha').1, crude hdom hu he hq hf]

end Asymptotics.FKMLContact.Vector
