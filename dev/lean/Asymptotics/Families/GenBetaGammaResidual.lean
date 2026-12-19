module

public import Asymptotics.Families.GenBetaGammaChange

set_option linter.style.header false

/-! # The gamma-face change through quadratic order

The nonlinear term has only two random coefficients through quadratic
order. A global sixth-power bound controls the rest.

## Deviations

The upper shape and rate are positive. The last coordinate is squared power.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaGamma
noncomputable section

open ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
open GenBetaGammaScore (V raw score information)
open GenBetaGammaFaceChart (correction)
variable {q r : ℝ} {h : V}
local notation "μ" => gammaMeasure q r

open GenBetaGammaScore (inner_raw integrable_pow raw_memLp)
open GenBetaGammaFaceChart (correction_quartic correction_quadratic)

def radiusFactor (q : ℝ) := |q - 1| + 1

theorem factor_pos (q : ℝ) : 0 < radiusFactor q := by unfold radiusFactor; positivity

theorem factor_bound (q : ℝ) (hh : ‖h‖ ≤ 1) : |q + h 1 - 1| ≤ radiusFactor q := by
  rw [show q + h 1 - 1 = q - 1 + h 1 by ring]
  exact (abs_add_le _ _).trans (add_le_add le_rfl ((coord _ _).trans hh))

def a₂ (h : V) := h 1 * h 2 / 24
def a₄ (q : ℝ) (h : V) := -(q + h 1 - 1) * (h 2)^2 / 2880

theorem a₂_bound (h : V) : |a₂ h| ≤ ‖h‖^2 := by
  rw [a₂, abs_div, abs_mul, abs_of_pos (show (0:ℝ) < 24 by norm_num)]
  have := mul_le_mul (coord h 1) (coord h 2) (abs_nonneg _) (norm_nonneg _)
  nlinarith [sq_nonneg ‖h‖]

theorem a₄_bound (q : ℝ) (hh : ‖h‖ ≤ 1) : |a₄ q h| ≤ radiusFactor q * ‖h‖^2 := by
  rw [a₄, abs_div, abs_mul, abs_neg, abs_pow, abs_of_pos (show (0:ℝ) < 2880 by norm_num)]
  have := mul_le_mul (factor_bound q hh) (pow_le_pow_left₀ (abs_nonneg _) (coord h 2) 2)
    (by positivity) (factor_pos q).le
  linarith [mul_nonneg (factor_pos q).le (sq_nonneg ‖h‖)]

theorem rem_tail (q y : ℝ) (hu : h ∈ space) (hh : ‖h‖ ≤ 1) :
    |rem q y h - a₂ h * y^2 - a₄ q h * y^4| ≤ radiusFactor q * ‖h‖^3 * y^6 := by
  have hu' : 0 ≤ h 2 := hu
  have ha := correction_quartic (show 0 ≤ √(h 2) * |y| by positivity)
  rw [mul_pow, sq_sqrt hu', sq_abs, mul_pow, show 4 = 2 * 2 by decide, pow_mul, sq_sqrt hu',
    pow_mul |y|, sq_abs, mul_pow, show 6 = 2 * 3 by decide, pow_mul, sq_sqrt hu',
    pow_mul |y|, sq_abs] at ha
  have hc := mul_le_mul (factor_bound q hh) ha (abs_nonneg _) (factor_pos q).le
  rw [← abs_mul] at hc
  have hd : (h 2)^3 ≤ ‖h‖^3 := pow_le_pow_left₀ hu' ((le_abs_self _).trans (coord _ _)) 3
  refine le_trans (b := |(q + h 1 - 1) * _|) ?_ (hc.trans ?_)
  · apply le_of_eq
    congr 1
    unfold rem a₂ a₄
    ring
  convert mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hd (factor_pos q).le)
    (show 0 ≤ y^6 by positivity) using 1
  ring

def major (q y : ℝ) := y^2 + radiusFactor q * y^4

theorem major_int (hq : 0 < q) (hr : 0 < r) :
    Integrable (major q) μ :=
  (integrable_pow hq hr 2).add ((integrable_pow hq hr 4).const_mul _)

theorem rem_bound (q y : ℝ) (hu : h ∈ space) (hh : ‖h‖ ≤ 1) :
    |rem q y h| ≤ ‖h‖ ^ 2 * major q y := by
  have hu' : 0 ≤ h 2 := hu
  have ha := correction_quadratic (show 0 ≤ √(h 2) * |y| by positivity)
  rw [mul_pow, sq_sqrt hu', sq_abs, mul_pow, show 4 = 2 * 2 by decide, pow_mul, sq_sqrt hu',
    pow_mul |y|, sq_abs] at ha
  have hc := mul_le_mul (factor_bound q hh) ha (abs_nonneg _) (factor_pos q).le
  rw [← abs_mul] at hc
  have hd : (h 2)^2 ≤ ‖h‖^2 := pow_le_pow_left₀ hu' ((le_abs_self _).trans (coord _ _)) 2
  rw [show rem q y h = a₂ h * y^2 +
      (q + h 1 - 1) * (correction (√(h 2)*|y|) - h 2 * y^2/24) by unfold rem a₂; ring]
  refine (abs_add_le _ _).trans ?_
  rw [major, mul_add, abs_mul, abs_of_nonneg (sq_nonneg y)]
  refine add_le_add (mul_le_mul_of_nonneg_right (a₂_bound _) (sq_nonneg _)) (hc.trans ?_)
  have := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hd (factor_pos q).le)
    (show 0 ≤ y^4 by positivity)
  linarith [mul_nonneg (mul_nonneg (factor_pos q).le (sq_nonneg ‖h‖)) (show 0 ≤ y^4 by positivity)]

theorem rem_int (hq : 0 < q) (hr : 0 < r) (hu : h ∈ space) (hh : ‖h‖ ≤ 1) :
    Integrable (fun y ↦ rem q y h) μ :=
  ((major_int hq hr).const_mul (‖h‖^2)).mono' (rem_meas _ _).aestronglyMeasurable
    (ae_of_all _ fun y ↦ by rw [Real.norm_eq_abs]; exact rem_bound q y hu hh)

theorem centered_eq (hq : 0 < q) (hr : 0 < r) (hu : h ∈ space) (hh : ‖h‖ ≤ 1) (y : ℝ) :
    centered q r y h = ⟪score q r y, h⟫ + (rem q y h - ∫ x, rem q x h ∂μ) := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  have hi := (raw_memLp hq hr).integrable (by norm_num)
  simp only [centered, change_split, score, inner_sub_left]
  rw [integral_add (hi.inner_const _) (rem_int hq hr hu hh)]
  simp only [real_inner_comm h, integral_inner hi]
  ring

end
end Asymptotics.GenBetaGamma
end
