module

public import Asymptotics.Families.BroadBasic

set_option linter.style.header false

/-! # Uniform control of broad-side Student translations

The Student derivative is bounded over all observations when the shape
ranges over a compact positive interval. Clipping at zero can only shorten
the displacement, so a constant also dominates the difference quotient.

## Deviations

All positive degrees of freedom are allowed. No moment of the observations
is required.
-/

public section

open Real Set MeasureTheory

namespace Asymptotics.ThinEdge

private theorem stuPhi_deriv {u : ℝ} (hu : 0 < u) (x : ℝ) :
    HasDerivAt (stuPhi u) (stuGrad u x) x := by
  have h := (((hasDerivAt_id' x).pow 2).div_const u).const_add 1
  have hpos : 0 < 1 + x^2 / u := by positivity
  apply ((h.log hpos.ne').const_mul ((u + 1) / 2)).congr_deriv
  norm_num [Pi.pow_apply, stuGrad]
  field_simp

theorem student_smooth : SmoothLoss stuPhi stuGrad := by
  refine ⟨?_, ?_, fun _ hu x _ ↦ stuPhi_deriv hu x⟩
  · rw [show stuPhi = student 1 by funext u x; simp [stuPhi, student]]
    exact student_joint zero_lt_one
  · intro z hz
    have hu : 0 < z.1 := hz.1
    apply ContinuousAt.continuousWithinAt
    unfold Function.uncurry stuGrad
    fun_prop (disch := positivity)

private theorem stuGrad_bound {v u : ℝ} (hv : 0 < v) (hu : u ∈ Icc (v / 2) (2 * v))
    (x : ℝ) : |stuGrad u x| ≤ (2 * v + 1) / (2 * sqrt (v / 2)) := by
  have hu' : 0 < u := lt_of_lt_of_le (by positivity) hu.1
  have ha : 2 * sqrt (v / 2) * |x| ≤ u + x^2 := by
    nlinarith [sq_nonneg (sqrt (v / 2) - |x|), sq_sqrt (show 0 ≤ v / 2 by positivity),
      sq_abs x, hu.1]
  rw [stuGrad, abs_div, abs_mul, abs_of_pos (show 0 < u + 1 by positivity),
    abs_of_pos (show 0 < u + x^2 by positivity), div_le_div_iff₀ (by positivity) (by positivity),
    mul_assoc, mul_comm |x|]
  exact mul_le_mul (add_le_add_left hu.2 1) ha (by positivity) (by positivity)

private theorem stuSecant_bound {v u : ℝ} (hv : 0 < v) (hu : u ∈ Icc (v / 2) (2 * v))
    {x : ℝ} (hx : 0 < x) (d : ℝ) :
    |secant stuPhi stuGrad x d u| ≤ (2 * v + 1) / (2 * sqrt (v / 2)) := by
  unfold secant
  split
  · exact stuGrad_bound hv hu x
  next hd =>
    have hu' : 0 < u := lt_of_lt_of_le (by positivity) hu.1
    have h := (convex_univ : Convex ℝ (univ : Set ℝ)).norm_image_sub_le_of_norm_hasDerivWithin_le
      (f := stuPhi u) (f' := stuGrad u) (C := (2 * v + 1) / (2 * sqrt (v / 2)))
      (fun y _ ↦ (stuPhi_deriv hu' y).hasDerivWithinAt)
      (fun y _ ↦ by simpa only [Real.norm_eq_abs] using stuGrad_bound hv hu y)
      (mem_univ (max (x - d) 0)) (mem_univ x)
    simp only [Real.norm_eq_abs] at h
    have hclip := abs_max_sub_max_le_abs x (x - d) 0
    rw [max_eq_left hx.le, sub_sub_cancel] at hclip
    rw [abs_div, div_le_iff₀ (abs_pos.mpr hd)]
    exact h.trans (mul_le_mul_of_nonneg_left hclip (by positivity))

theorem student_bound {v : ℝ} (hv : 0 < v) :
    ∃ H : ℝ → ℝ, Integrable H (halfLaw (student (studentScale v) v) (studentScale v)) ∧
      ∀ x, ∀ p ∈ box v, |quotient stuPhi stuGrad x p| ≤ H x := by
  let _ := student_probability hv
  let K := (2 * v + 1) / (2 * sqrt (v / 2))
  have hK : 0 ≤ K := by unfold K; positivity
  refine ⟨fun _ ↦ 2 * K, integrable_const _, ?_⟩
  intro x p hp
  have hb : 1 / 2 ≤ p.2.1 := hp.2.1.1
  have hb' : 0 < p.2.1 := by linarith
  rw [quotient]
  split
  next hx =>
    rw [abs_div, abs_of_pos hb', div_le_iff₀ hb']
    exact (stuSecant_bound hv hp.2.2 (div_pos hx hb') _).trans
      (by change K ≤ _; nlinarith [mul_le_mul_of_nonneg_left hb hK])
  · rw [abs_zero]
    positivity

end Asymptotics.ThinEdge
