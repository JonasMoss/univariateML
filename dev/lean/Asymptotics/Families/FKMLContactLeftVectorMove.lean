module

public import Asymptotics.Families.FKMLContactLeftVectorSlope
public import Asymptotics.Families.FKMLContactShiftFit
import all Asymptotics.Families.FKMLContactLeftVectorSlope
import Mathlib.Tactic

set_option linter.style.header false

/-! # Integrable envelope after cutting off the FKML contact at n⁻², issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector

local notation "κ" => ((3:ℝ)/4)
variable {n t p u m R : ℝ}

private theorem log_move (hn : 1 ≤ n) (hp : p ∈ Ioo (0:ℝ) 1) (hu : n^(-2:ℝ) ≤ u)
    (hup : u ≤ p) (hd : p-u ≤ R) :
    log p-log u ≤ (1+log n)*R^κ*(4*p^(-κ)) := by
  have hn₀ := zero_lt_one.trans_le hn
  have hu₀ := (rpow_pos_of_pos hn₀ _).trans_le hu
  have hp₀ := hp.1
  have hR := (sub_nonneg.mpr hup).trans hd
  have hlog := log_nonneg hn
  rw [show (1+log n)*R^κ*(4*p^(-κ)) = 4*(1+log n)*(R/p)^κ by
    rw [div_rpow hR hp₀.le,rpow_neg hp₀.le]; ring]
  have hq : 0 ≤ R/p := by positivity
  rcases le_total (R/p) (1/2) with h|h
  · have hl := log_le_sub_one_of_pos (div_pos hp₀ hu₀)
    rw [log_div hp₀.ne' hu₀.ne',div_sub_one hu₀.ne'] at hl
    apply hl.trans
    have h₁ : (p-u)/u ≤ 2*(R/p) := by
      rw [← mul_div_assoc,div_le_div_iff₀ hu₀ hp₀]
      have h₂ := (div_le_iff₀ hp₀).mp h
      nlinarith [mul_le_mul_of_nonneg_right hd hp₀.le]
    apply h₁.trans
    exact mul_le_mul (by linarith) (self_le_rpow_of_le_one hq (by linarith) (by norm_num))
      hq (by positivity)
  have hl := log_le_log (rpow_pos_of_pos hn₀ _) hu
  rw [log_rpow hn₀] at hl
  have h₁ : 1/2 ≤ (R/p)^κ :=
    (self_le_rpow_of_le_one (by norm_num : (0:ℝ) ≤ 1/2) (by norm_num)
      (by norm_num : κ ≤ 1)).trans (rpow_le_rpow (by norm_num) h (by norm_num))
  linarith only [log_nonpos hp₀.le hp.2.le,hl,
    mul_le_mul_of_nonneg_left h₁ (show 0 ≤ 1+log n by positivity)]

theorem vector_move (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
    ∀ n ≥ (1:ℝ), ∀ R ∈ Icc (0:ℝ) 1, ∀ m ∈ Icc (0:ℝ) R,
    ∀ p ∈ Ioo (0:ℝ) 1, ∀ u : ℝ, n^(-2:ℝ) ≤ u → u ≤ p → p-u ≤ m →
    gap 1 t u = gap 1 t p-m → ∀ z : V,
      |⟪scores t u,z⟫ - ⟪scores t p,z⟫| ≤ ‖z‖*((1+log n)*R^κ*W p) := by
  obtain ⟨A,hA,hI,ha⟩ := Triple.anchored_shift ht
  obtain ⟨T,hT,hJ,hb⟩ := regular_score_shift ht
  have hi : Integrable (fun p : ℝ ↦ p^(-κ)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff one_pos).mpr (by norm_num)
  refine ⟨fun p ↦ |A p|+(4*p^(-κ)+42*poleWeight t p)+|T p|,by unfold poleWeight; fun_prop,
    (hI.abs.add ((hi.const_mul _).add ((pole_integrable ht).const_mul _))).add hJ.abs,?_⟩
  intro n hn R hR m hm p hp u hu hup hd hg z
  have hn₀ := zero_lt_one.trans_le hn
  have hu₀ := (rpow_pos_of_pos hn₀ _).trans_le hu
  have hu' : u ∈ Ico (0:ℝ) 1 := ⟨hu₀.le,hup.trans_lt hp.2⟩
  have h₁ := ha _ hp _ hu' m ⟨hm.1,hm.2.trans hR.2⟩ hg hup
  have h₂ := hb _ hp _ hu' hup
  rw [hg,sub_sub_cancel] at h₂
  have hln := log_nonneg hn
  have hm₀ := hm.1
  have hR₀ := hR.1
  have hm' := hm.2.trans (self_le_rpow_of_le_one hR₀ hR.2 (by norm_num : κ ≤ 1))
  have hnm := hm'.trans (le_mul_of_one_le_left (rpow_nonneg hR₀ _)
    (le_add_of_nonneg_right hln))
  have hc : |contactScore t u-contactScore t p| ≤
      (1+log n)*R^κ*(4*p^(-κ)+42*poleWeight t p) := by
    apply (contact_move ht hp hu₀ hup hg).trans
    rw [mul_add]
    apply add_le_add (log_move hn hp hu hup (hd.trans hm.2))
    have hl := log_le_log (rpow_pos_of_pos hn₀ _) hu
    rw [log_rpow hn₀] at hl
    have hl' : 4*|log u|+42 ≤ (1+log n)*42 := by
      rw [abs_of_nonpos (log_nonpos hu₀.le hu'.2.le)]
      linarith
    have hw : 0 ≤ poleWeight t p := sq_nonneg _
    exact (mul_le_mul (mul_le_mul_of_nonneg_right hl' hw) hm' hm₀ (by positivity)).trans_eq (by ring)
  have aux (i : Fin 3) {x y : ℝ} (hx : |x| ≤ y) : |x*z i| ≤ ‖z‖*y := by
    rw [mul_comm,abs_mul]
    exact mul_le_mul (PiLp.norm_apply_le z i) hx (abs_nonneg _) (norm_nonneg _)
  have aux' {x y : ℝ} (hx : |x| ≤ m*y) : |x| ≤ (1+log n)*R^κ*|y| :=
    hx.trans (mul_le_mul_of_nonneg_left (le_abs_self _) hm₀ |>.trans
      (mul_le_mul_of_nonneg_right hnm (abs_nonneg _)))
  rw [scores_inner,scores_inner,add_sub_add_comm,add_sub_add_comm,
    ← sub_mul,← sub_mul,← sub_mul]
  apply (abs_add_le _ _).trans
  apply (add_le_add (abs_add_le _ _) le_rfl).trans
  exact (add_le_add (add_le_add (aux 0 (aux' h₁)) (aux 1 hc)) (aux 2 (aux' h₂))).trans_eq (by ring)

end Asymptotics.FKMLContact.Vector
