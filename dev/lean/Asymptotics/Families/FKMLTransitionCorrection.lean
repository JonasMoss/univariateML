module

public import Asymptotics.Families.FKMLTransitionSlope
import Mathlib.Tactic

set_option linter.style.header false

/-! # Integrating the slope bound against the exact endpoint loss, issue #142 -/

@[expose] public section
noncomputable section
open Real Set MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.Face
namespace Asymptotics.FKMLTransition

variable {t r p h k e : ℝ}

private theorem path_bound {F G : ℝ → ℝ} {B : ℝ} (hf : F 0 = 0) (hg : G 0 = 0)
    (hd : ∀ x ∈ Icc (0:ℝ) 1, ∃ a b, HasDerivAt F a x ∧ HasDerivAt G b x ∧ |a| ≤ b+B) :
    |F 1| ≤ G 1+B := by
  choose! a b ha hb hc using hd
  have aux (u : ℝ) (hu : |u| ≤ 1) : u*F 1 ≤ G 1+B := by
    let H := fun x ↦ u*F x-G x
    let D := fun x ↦ u*a x-b x
    have hD (x) (hx : x ∈ Icc (0:ℝ) 1) : HasDerivAt H (D x) x :=
      ((ha x hx).const_mul u).sub (hb x hx)
    obtain ⟨x,hx,h⟩ := exists_hasDerivAt_eq_slope H D zero_lt_one
      (fun x hx ↦ (hD x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ hD x (Ioo_subset_Icc_self hx))
    have hx' := Ioo_subset_Icc_self hx
    have hle : u*a x ≤ b x+B := by
      apply (le_abs_self _).trans
      rw [abs_mul]
      exact (mul_le_of_le_one_left (abs_nonneg _) hu).trans (hc x hx')
    simp only [H,D,hf,hg,mul_zero,sub_zero,div_one] at h
    linarith only [h,hle]
  exact abs_le.mpr ⟨by linarith [aux (-1) (by norm_num)],by simpa using aux 1 (by norm_num)⟩

def penalty (t r p h : ℝ) := h*basePole t r p-centeredGain t r p h

private theorem signed (ht : t ∈ Range) {x : ℝ} (hx : 0 ≤ x)
    (hy : 0 < gap t r p) (hh : 0 < gap t r p + x*h) :
    |change t r p (x*h)| * |h| = (basePole t r p - poleTerm t r p (x*h))*h := by
  have hb := (sub_pos.mpr ((one_lt_div (pos ht)).mpr ht.2)).le
  rw [← abs_mul,change]
  have ha : (poleTerm t r p (x*h)-basePole t r p)*h ≤ 0 := by
    rcases le_total h 0 with h0|h0
    · apply mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr _) h0
      exact mul_le_mul_of_nonneg_left (sub_le_sub
        (inv_anti₀ hh (by linarith [mul_nonpos_of_nonneg_of_nonpos hx h0])) le_rfl) hb
    apply mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr _) h0
    exact mul_le_mul_of_nonneg_left (sub_le_sub
      (inv_anti₀ (by simpa using hy) (by linarith [mul_nonneg hx h0])) le_rfl) hb
  rw [abs_of_nonpos ha]; ring

theorem correction_bound (ht : t ∈ Range) (hr : r ∈ Range) (he : 0 < e) (he' : e ≤ 1) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧ (∀ p, 0 ≤ W p) ∧
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ h k : ℝ, 0 < gap t r p+h → 0 < gap r t (1-p)+k →
      |h|+|k| ≤ e/16 →
      |Gain.correction t r p k h| ≤ e*penalty t r p h + (|h|+|k|)^2*W p := by
  obtain ⟨W,hm,hi,hw,hW⟩ := slope_bound ht hr he he'
  refine ⟨W,hm,hi,hw,?_⟩
  intro p hp h k hh hk hs
  let F := fun x ↦ Gain.correction t r p k (x*h)
  let G := fun x ↦ e*penalty t r p (x*h)
  have hy := (gap_inside (pos ht) (pos hr) hp).1
  suffices |F 1| ≤ G 1 + (|h|+|k|)^2*W p by simpa only [F,G,one_mul] using this
  apply path_bound (by simp [F,Gain.correction,centeredGain]) (by simp [G,penalty,centeredGain])
  intro x hx
  have hh' : 0 < gap t r p+x*h := by
    rcases le_total h 0 with h0|h0
    · linarith [mul_le_mul_of_nonpos_right hx.2 h0]
    exact add_pos_of_pos_of_nonneg hy (mul_nonneg hx.1 h0)
  have hx' : |x*h|+|k| ≤ |h|+|k| := by
    rw [abs_mul,abs_of_nonneg hx.1]
    gcongr
    exact mul_le_of_le_one_left (abs_nonneg _) hx.2
  obtain ⟨a,ha,hb⟩ := hW p hp _ k hh' hk (hx'.trans hs)
  have hd := (hasDerivAt_id' x).mul_const h
  rw [one_mul] at hd
  have hg := (((hasDerivAt_id' (x*h)).mul_const (basePole t r p)).sub
    (centeredGain_deriv hy hh')).const_mul e
  rw [one_mul] at hg
  have hF := ha.comp x hd
  have hG := hg.comp x hd
  refine ⟨_,_,hF,hG,?_⟩
  rw [abs_mul]
  apply (mul_le_mul_of_nonneg_right hb (abs_nonneg _)).trans
  rw [add_mul,mul_assoc,signed ht hx.1 hy hh',← mul_assoc]
  apply add_le_add le_rfl
  rw [sq,mul_right_comm _ (W p)]
  exact mul_le_mul_of_nonneg_right (mul_le_mul hx' (le_add_of_nonneg_right (abs_nonneg _))
    (abs_nonneg _) (by positivity)) (hw _)

end Asymptotics.FKMLTransition
