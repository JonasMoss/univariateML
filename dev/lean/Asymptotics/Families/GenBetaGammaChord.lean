module

public import Asymptotics.Families.GenBetaGammaChordRaw
public import Asymptotics.Families.GenBetaGammaChordEnvelope
public import Asymptotics.Families.GenBetaGammaLogChord
public import Asymptotics.Face.SelectionChord

set_option linter.style.header false

/-! # Curvature for exact selection at the gamma face

Use a chord along squared power and cancel the common linear term.
The raw log change costs at most a fourth power of the observation
in the quadratic bound. The log normalizer contributes one constant
after integration against the tilted gamma envelope.

## Deviations

The base point has positive squared power and a small norm. The
backward step can reach the face. The bound holds for all observations.
-/

public section
open MeasureTheory ProbabilityTheory Real Set RealInnerProductSpace
namespace Asymptotics.GenBetaGamma

open GenBetaGammaScore (V)
open Face.ExactSelection
variable {q r : ℝ}
local notation "e₃" => EuclideanSpace.basisFun (Fin 3) ℝ 2
local notation "μ" => gammaMeasure q r

private theorem weighted_square {K t x U A B E : ℝ}
    (hu : U ^ 2 ≤ t ^ 2 * K ^ 2 * x ^ 4)
    (ha : x ^ 4 * exp A ≤ E) (hb : x ^ 4 * exp B ≤ E) :
    U ^ 2 * (exp A + exp B) ≤ t ^ 2 * (2 * K ^ 2 * E) := by
  refine (mul_le_mul_of_nonneg_right hu (by positivity)).trans ?_
  have he := add_le_add ha hb
  linarith only [mul_le_mul_of_nonneg_left he (show 0 ≤ t ^ 2 * K ^ 2 by positivity)]

private theorem weighted_chord {K a b x U A E : ℝ}
    (hk : 1 ≤ K) (hb : 0 < b) (hu : |U| ≤ b * a ^ 2 * (2 * K * x ^ 4))
    (ha : x ^ 4 * exp A ≤ E) :
    |U| * exp A ≤ b * a ^ 2 * (2 * K ^ 2 * E) := by
  have hk' : 0 ≤ K := zero_le_one.trans hk
  have hc : K * (x ^ 4 * exp A) ≤ K ^ 2 * E := mul_le_mul
    (by nlinarith only [hk]) ha (by positivity) (sq_nonneg _)
  refine (mul_le_mul_of_nonneg_right hu (exp_pos _).le).trans ?_
  linarith only [mul_le_mul_of_nonneg_left hc (show 0 ≤ b * a ^ 2 by positivity)]

private theorem assemble {a b A B C F G H D L : ℝ}
    (hn : b * (G - F) + a * (H - F) ≤ b * a ^ 2 * L)
    (hr : |b * (B - A) + a * (C - A)| ≤ b * a ^ 2 * D) :
    b * (A - F - (B - G)) + a * (A - F - (C - H)) ≤ b * a ^ 2 * (D + L) := by
  linarith only [hn, (abs_le.mp hr).1]

private theorem poly_chord (hq : 0 < q) (hr : 0 < r) (f g : ℝ) :
    Measurable (fun x : ℝ ↦ f * x ^ 4 + g) ∧
    Integrable (fun x : ℝ ↦ f * x ^ 4 + g) μ := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  exact ⟨by fun_prop, ((GenBetaGammaScore.integrable_pow hq hr 4).const_mul f).add
    (integrable_const g)⟩

theorem axis_chord (hq : 0 < q) (hr : 0 < r) :
    ∃ ρ > (0 : ℝ), ∃ B : ℝ → ℝ, Measurable B ∧ Integrable B μ ∧
      Chord (ell q r) space 0 e₃ e₃ ρ B := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  obtain ⟨ρ, hρ, d, hd, E, hi, he, h⟩ := raw_envelope hq hr
  let K := radiusFactor q
  have hk : 1 ≤ K := le_add_of_nonneg_left (abs_nonneg _)
  let W (x : ℝ) := 2 * K ^ 2 * E x
  have hiW : Integrable W μ := hi.const_mul (2 * K ^ 2)
  have heW (x : ℝ) : 0 ≤ W x := mul_nonneg (by positivity) (he _)
  let L := 3 * (∫ x, W x ∂μ) / d
  have hB := poly_chord hq hr (2 * K) L
  refine ⟨ρ / 2, half_pos hρ.1, _, hB.1, hB.2, ?_⟩
  intro z hz hnorm hu a ha b hb hplus hminus x
  rw [dist_zero_right] at hnorm
  rw [sub_zero, EuclideanSpace.basisFun_inner] at hu
  have hz' : ‖z‖ ≤ ρ := hnorm.le.trans (half_le_self hρ.1.le)
  have hza : ‖z + a • e₃‖ ≤ ρ := by
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul, Real.norm_eq_abs, abs_of_pos ha.1]
    rw [show ‖e₃‖ = 1 by simp, mul_one]
    linarith only [hnorm, ha.2]
  have hzb : ‖z - b • e₃‖ ≤ ρ := by
    refine (norm_sub_le _ _).trans ?_
    rw [norm_smul, Real.norm_eq_abs, abs_of_pos hb.1]
    rw [show ‖e₃‖ = 1 by simp, mul_one]
    linarith only [hnorm, ha.2, hb.2]
  obtain ⟨hA, hF, h₀⟩ := h z hz hz'
  obtain ⟨hB, hG, h₁⟩ := h _ hplus hza
  obtain ⟨hC, hH, h₂⟩ := h _ hminus hzb
  have hs (y : ℝ) := raw_axis_bounds q y (hz'.trans hρ.2) ha.1 hb.1 hb.2 hu hminus
  have hl := log_chord (A := fun y ↦ changeRaw q y z)
    (B := fun y ↦ changeRaw q y (z + a • e₃)) (C := fun y ↦ changeRaw q y (z - b • e₃))
    ha.1 hb.1 hb.2 hd hA hB hC hF (hd.trans_le hG) (hd.trans_le hH) hiW heW
    (fun y ↦ weighted_chord hk hb.1 (hs y).1 (h₀ y))
    (fun y ↦ weighted_square (hs y).2.1 (h₀ y) (h₁ y))
    (fun y ↦ weighted_square (hs y).2.2 (h₀ y) (h₂ y))
  rw [ell_raw q r x z (hd.trans_le hF), ell_raw q r x _ (hd.trans_le hG),
    ell_raw q r x _ (hd.trans_le hH)]
  exact assemble (A := changeRaw q x z) (B := changeRaw q x (z + a • e₃))
    (C := changeRaw q x (z - b • e₃)) (D := 2 * K * x ^ 4) (L := L) hl (hs x).1

end Asymptotics.GenBetaGamma
end
