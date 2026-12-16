module

public import Asymptotics.Families.TukeyLambdaBase
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# Inverting a Tukey quantile near a fixed probability

On a probability interval of radius half the distance to the nearer endpoint,
one term in the quantile derivative has a uniform lower bound. This gives an
explicit interval of observations whose probabilities stay in that interval.

## Deviations

The estimate assumes positive scale and shape strictly below one.
-/

public section

open Set Real

namespace Asymptotics.TukeyLambdaRegular

theorem quantile_gap {q : V} (hs : 0 < q 1) (hl : q 2 < 1) {u x : ℝ}
    (hu : u ∈ Ioo (0 : ℝ) 1)
    (hx : |x - physical q u| < q 1 * ((2 * min u (1 - u)) ^ (q 2 - 1)) *
      (min u (1 - u) / 2)) :
    ∃ w ∈ Ioo (0 : ℝ) 1, physical q w = x ∧ |w - u| < min u (1 - u) / 2 := by
  let m := min u (1 - u)
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have hm₁ : m ≤ u := min_le_left _ _
  have hm₂ : m ≤ 1 - u := min_le_right _ _
  let I := Icc (u - m / 2) (u + m / 2)
  have hI : I ⊆ Ioo (0 : ℝ) 1 := fun t ht ↦
    ⟨by linarith only [ht.1, hm, hm₁], by linarith only [ht.2, hm, hm₂]⟩
  have hdiff : DifferentiableOn ℝ (physical q) I :=
    fun _ ht ↦ (physical_deriv (hI ht)).differentiableAt.differentiableWithinAt
  have hd (t : ℝ) (ht : t ∈ interior I) :
      q 1 * ((2 * m) ^ (q 2 - 1)) ≤ deriv (physical q) t := by
    have htI := interior_subset ht
    have ht' := hI htI
    rw [(physical_deriv (p := q) ht').deriv]
    apply mul_le_mul_of_nonneg_left _ hs.le
    rcases min_choice u (1 - u) with h | h
    · have he : m = u := h
      refine le_add_of_le_of_nonneg ?_ (rpow_pos_of_pos (sub_pos.mpr ht'.2) _).le
      exact rpow_le_rpow_of_nonpos ht'.1 (by linarith only [hm, he, htI.2]) (sub_nonpos.mpr hl.le)
    · have he : m = 1 - u := h
      refine le_add_of_nonneg_of_le (rpow_pos_of_pos ht'.1 _).le ?_
      exact rpow_le_rpow_of_nonpos (sub_pos.mpr ht'.2) (by linarith only [hm, he, htI.1])
        (sub_nonpos.mpr hl.le)
  have hgap := (convex_Icc _ _).mul_sub_le_image_sub_of_le_deriv
    hdiff.continuousOn (hdiff.mono interior_subset) hd
  have ha : u - m / 2 ≤ u := by linarith
  have hb : u ≤ u + m / 2 := by linarith
  have hmid : u ∈ I := ⟨ha, hb⟩
  have hleft := hgap _ (left_mem_Icc.mpr (ha.trans hb)) u hmid ha
  have hright := hgap u hmid _ (right_mem_Icc.mpr (ha.trans hb)) hb
  rw [sub_sub_cancel] at hleft
  rw [add_sub_cancel_left] at hright
  have hx' : x ∈ Ioo (physical q (u - m / 2)) (physical q (u + m / 2)) :=
    ⟨by linarith only [hleft, (abs_lt.mp hx).1], by linarith only [hright, (abs_lt.mp hx).2]⟩
  obtain ⟨w, hw, he⟩ := intermediate_value_Ioo (ha.trans hb) hdiff.continuousOn hx'
  exact ⟨w, hI (mem_Icc_of_Ioo hw), he, abs_lt.mpr
    ⟨by linarith only [hw.1], by linarith only [hw.2]⟩⟩

end Asymptotics.TukeyLambdaRegular

end
