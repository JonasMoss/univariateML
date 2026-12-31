module

public import Asymptotics.Families.FKMLContactFastGap
import Mathlib.Tactic

set_option linter.style.header false

/-! # Localizing a near maximizer with a derivative bound, issue #142

If the scaled error reaches twice the target radius, the whole first
half of the segment to the target has slope directed toward it.
-/

public section
noncomputable section
open Real Set
namespace Asymptotics.FKMLContact

theorem left_argmax {F : ℝ → ℝ} {x z r δ c cost : ℝ}
    (hr : 0 < r) (hδ : 0 < δ) (hc : 0 < c) (hcost : cost < c*δ)
    (hmax : ∀ y ∈ uIcc x (z/r), F y ≤ F x + cost)
    (hD : ∀ y ∈ uIcc x (z/r), δ ≤ |r*y-z| →
      ∃ D, HasDerivAt F D y ∧ c*r*|r*y-z| ≤ (z-r*y)*D) :
    |r*x-z| < 2*δ := by
  by_contra! h
  let m := (x+z/r)/2
  have hm : m ∈ uIcc x (z/r) := by
    rcases le_total x (z/r) with he|he
    · rw [uIcc_of_le he]; unfold m; constructor <;> linarith
    rw [uIcc_comm,uIcc_of_le he]; unfold m; constructor <;> linarith
  have hs : uIcc x m ⊆ uIcc x (z/r) := uIcc_subset_uIcc left_mem_uIcc hm
  have he : r*m = (r*x+z)/2 := by unfold m; field_simp
  have hh (y : ℝ) (hy : y ∈ uIcc x m) :
      δ ≤ |r*y-z| ∧ (∀ D : ℝ, c*r*|r*y-z| ≤ (z-r*y)*D → c*δ ≤ D*(m-x)) := by
    rcases le_total x m with hl|hl
    · rw [uIcc_of_le hl] at hy
      have hx : r*x ≤ z := by linarith [mul_le_mul_of_nonneg_left hl hr.le]
      rw [abs_of_nonpos (sub_nonpos.mpr hx)] at h
      have hu : δ ≤ z-r*y := by linarith [mul_le_mul_of_nonneg_left hy.2 hr.le]
      rw [abs_of_nonpos (by linarith : r*y-z ≤ 0),neg_sub]
      refine ⟨hu,fun D hD' ↦ ?_⟩
      rw [mul_comm (z-r*y) D] at hD'
      have hd := le_of_mul_le_mul_right hD' (hδ.trans_le hu)
      linarith only [mul_le_mul_of_nonneg_right hd (sub_nonneg.mpr hl),
        mul_le_mul_of_nonneg_left (show δ ≤ r*(m-x) by linarith) hc.le]
    rw [uIcc_comm,uIcc_of_le hl] at hy
    have hx : z ≤ r*x := by linarith [mul_le_mul_of_nonneg_left hl hr.le]
    rw [abs_of_nonneg (sub_nonneg.mpr hx)] at h
    have hu : δ ≤ r*y-z := by linarith [mul_le_mul_of_nonneg_left hy.1 hr.le]
    rw [abs_of_nonneg (hδ.le.trans hu)]
    refine ⟨hu,fun D hD' ↦ ?_⟩
    rw [show (z-r*y)*D = -D*(r*y-z) by ring] at hD'
    have hd := le_of_mul_le_mul_right hD' (hδ.trans_le hu)
    linarith only [mul_le_mul_of_nonneg_right hd (sub_nonneg.mpr hl),
      mul_le_mul_of_nonneg_left (show δ ≤ r*(x-m) by linarith) hc.le]
  have hd (y : ℝ) (hy : y ∈ uIcc x m) := hD y (hs hy) (hh y hy).1
  choose! D hder hb using hd
  obtain ⟨y,hy,hy'⟩ := Fast.segment hder
  linarith only [hy',hcost,hmax m hm,(hh y hy).2 _ (hb y hy)]

end Asymptotics.FKMLContact
