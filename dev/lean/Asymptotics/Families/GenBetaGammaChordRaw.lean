module

public import Asymptotics.Families.GenBetaGammaResidual
public import Asymptotics.Families.GenBetaSinhChord

set_option linter.style.header false

/-! # One-dimensional quadratic support in squared power

A step along the last coordinate changes only the hyperbolic correction.
Two steps with opposite signs cancel its linear term. The same support
estimate controls the squared increments needed to normalize the density.

## Deviations

The base point has strictly positive squared power. Its backward
neighbor can lie on the gamma face.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Real Set
namespace Asymptotics.GenBetaGamma
noncomputable section

open GenBetaGammaScore (V)
open GenBetaGammaFaceChart (correction)
variable {h : V}
local notation "e₃" => EuclideanSpace.basisFun (Fin 3) ℝ 2

/-- Constants removed by centering cancel exactly in the log likelihood. -/
theorem ell_raw (q r y : ℝ) (h : V)
    (hp : 0 < ∫ x, exp (changeRaw q x h) ∂gammaMeasure q r) :
    ell q r y h = changeRaw q y h - log (∫ x, exp (changeRaw q x h) ∂gammaMeasure q r) := by
  let m := ∫ x, changeRaw q x h ∂gammaMeasure q r
  have he (x : ℝ) : exp (centered q r x h) = exp (-m) * exp (changeRaw q x h) := by
    rw [← exp_add, add_comm, ← sub_eq_add_neg]
    rfl
  unfold ell partition
  simp_rw [he]
  rw [integral_const_mul, log_mul (exp_pos _).ne' hp.ne', log_exp, centered]
  unfold m
  ring

private theorem axis_increment (q y : ℝ) (h : V) (t : ℝ) :
    changeRaw q y (h + t • e₃) - changeRaw q y h =
      (q + h 1 - 1) *
      (correction (√(h 2 + t) * |y|) - correction (√(h 2) * |y|)) := by
  simp [changeRaw, EuclideanSpace.basisFun_apply]
  ring

private theorem chord_cancel {a b g L U V : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hba : b ≤ a) (hL : 0 ≤ L)
    (hu : |U - g * a| ≤ a ^ 2 * L)
    (hv : |V - g * (-b)| ≤ (-b) ^ 2 * L) :
    |b * U + a * V| ≤ b * a ^ 2 * (2 * L) := by
  rw [show b * U + a * V = b * (U - g * a) + a * (V - g * (-b)) by ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul, abs_mul a, abs_of_pos ha, abs_of_pos hb]
  refine (add_le_add (mul_le_mul_of_nonneg_left hu hb.le)
    (mul_le_mul_of_nonneg_left hv ha.le)).trans ?_
  linarith only [mul_le_mul_of_nonneg_right hba (show 0 ≤ b * a * L by positivity)]

theorem raw_axis_bounds (q y : ℝ) (hh : ‖h‖ ≤ 1) {a b : ℝ}
    (ha : 0 < a) (hb : 0 < b) (hba : b ≤ a) (hu : 0 < h 2)
    (hm : h - b • e₃ ∈ space) :
    let U := changeRaw q y (h + a • e₃) - changeRaw q y h
    let V := changeRaw q y (h - b • e₃) - changeRaw q y h
    |b * U + a * V| ≤ b * a ^ 2 * (2 * radiusFactor q * y ^ 4) ∧
    U ^ 2 ≤ a ^ 2 * radiusFactor q ^ 2 * y ^ 4 ∧
    V ^ 2 ≤ b ^ 2 * radiusFactor q ^ 2 * y ^ 4 := by
  obtain ⟨g, hg⟩ := GenBetaGammaFaceChart.correction_support hu y
  have hp : 0 ≤ h 2 + -b := by
    simpa [space, EuclideanSpace.basisFun_apply, sub_eq_add_neg] using hm
  have hR := factor_pos q
  have hk := factor_bound q hh
  obtain ⟨hp₁, hp₂⟩ := hg a (add_pos hu ha).le
  obtain ⟨hm₁, hm₂⟩ := hg (-b) hp
  have hc := chord_cancel ha hb hba (by positivity) hp₁ hm₁
  dsimp only
  rw [sub_eq_add_neg h, ← neg_smul, axis_increment, axis_increment]
  constructor
  · rw [mul_left_comm b, mul_left_comm a, ← mul_add, abs_mul]
    refine (mul_le_mul hk hc (abs_nonneg _) hR.le).trans ?_
    exact le_of_eq (by ring)
  have hsquare (c z : ℝ) (hz : |z| ≤ |c| * y ^ 2) :
      ((q + h 1 - 1) * z) ^ 2 ≤ c ^ 2 * radiusFactor q ^ 2 * y ^ 4 := by
    rw [← sq_abs, abs_mul]
    refine (pow_le_pow_left₀ (by positivity)
      (mul_le_mul hk hz (abs_nonneg _) hR.le) 2).trans ?_
    rw [mul_pow, mul_pow, sq_abs]
    exact le_of_eq (by ring)
  exact ⟨hsquare a _ hp₂, by simpa only [neg_sq] using hsquare (-b) _ hm₂⟩

end
end Asymptotics.GenBetaGamma
end
