module

public import Asymptotics.Families.NIGNormalBase
import Mathlib.Tactic

set_option linter.style.header false

/-! # NIG Bessel remainder relative to the fourth coordinate

On the shrinking likelihood window the standardized discriminant is
bounded below by 1 / 4. The log-Bessel error therefore vanishes cubically
in the fourth coordinate alone, even on paths nearly tangent to zero.

## Deviations

The bound uses the positive side of the normal seam.
-/

@[expose] public section
open Real
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGBoundaryNormalSeam
open UnivariateML.NIGCollapse

private theorem discriminant_bound {u : V} {x : ℝ} (hu : 0 < u 3)
    (hk : ‖u‖ * (1 + |x|) ^ 2 ≤ 1 / 4) :
    1 / 2 ≤ sqrt (D (u 2) (u 3) ((x-u 0)/sqrt (1+u 1))) := by
  have hn : ‖u‖ ≤ 1 / 4 :=
    (le_mul_of_one_le_right (norm_nonneg u) (one_le_pow₀ (by simp))).trans hk
  have hc (i : Fin 4) : |u i| ≤ ‖u‖ := PiLp.norm_apply_le u i
  have hv : 1 / 2 ≤ sqrt (1+u 1) := by
    apply Real.le_sqrt_of_sq_le
    linarith [(abs_le.mp (hc 1)).1]
  have hp : 0 < sqrt (1+u 1) := by linarith
  have hx : |x-u 0| ≤ (1+|x|)^2 := by
    refine (abs_sub _ _).trans ?_
    nlinarith [hc 0,abs_nonneg x]
  have hb : |u 2 * ((x-u 0)/sqrt (1+u 1))| ≤ 1 / 2 := by
    rw [← mul_div_assoc,abs_div,abs_mul,abs_of_pos hp]
    apply (div_le_iff₀ hp).mpr
    exact (mul_le_mul (hc 2) hx (abs_nonneg _) (norm_nonneg u)).trans
      (hk.trans (by linarith))
  apply Real.le_sqrt_of_sq_le
  unfold D
  refine le_add_of_le_of_nonneg ?_ (mul_nonneg hu.le (sq_nonneg _))
  exact pow_le_pow_left₀ (by norm_num) (by linarith [(abs_le.mp hb).1]) _

private theorem log_bessel {a b x : ℝ} (hb : 0 < b) (hb1 : b ≤ 1 / 4)
    (hd : 1 / 2 ≤ sqrt (D a b x)) :
    |log (density (alpha a b) (beta a b) (delta a b) (y a b x)) -
      smoothSecond a b x| ≤ (2*b)^3 := by
  have hz : 1 ≤ sqrt (D a b x)/b := (le_div_iff₀ hb).mpr (by linarith)
  have H := NIGBoundaryBesselSecond.log_normalized_second_order hz
  have h1 : 3/(8*(sqrt (D a b x)/b))=3*b/(8*sqrt (D a b x)) := by field_simp
  have h2 : 3/(16*(sqrt (D a b x)/b)^2)=3*b^2/(16*D a b x) := by
    rw [div_pow,sq_sqrt (D_pos hb).le]
    field_simp
  rw [h1,h2,one_div,← inv_pow,inv_div] at H
  rw [log_density_chart hb]
  unfold smoothSecond smoothLog
  refine le_trans ?_ (H.trans (pow_le_pow_left₀ (by positivity) ?_ 3))
  · apply le_of_eq
    congr 1
    ring
  · apply (div_le_iff₀ (by linarith : 0 < sqrt (D a b x))).mpr
    nlinarith

theorem bessel_third (u : V) (x : ℝ) (hu : 0 < u 3) (hk : ‖u‖ * (1 + |x|) ^ 2 ≤ 1 / 4) :
    |actual u x - proxy u x| ≤ (2*u 3)^3 := by
  have hn : ‖u‖ ≤ 1 / 4 :=
    (le_mul_of_one_le_right (norm_nonneg u) (one_le_pow₀ (by simp))).trans hk
  have h3 : u 3 ≤ 1 / 4 := (le_abs_self _).trans ((PiLp.norm_apply_le u 3).trans hn)
  unfold actual proxy
  rw [sub_sub_sub_cancel_right]
  exact log_bessel hu h3 (discriminant_bound hu hk)

theorem bessel :
    ∃ δ > 0, ∃ C > 0, ∀ u : V, ∀ x : ℝ, 0 < u 3 → ‖u‖ * (1 + |x|) ^ 2 ≤ δ →
      |actual u x - proxy u x| ≤ C*(u 3)^2 := by
  refine ⟨1 / 4,by norm_num,2,by norm_num,?_⟩
  intro u x hu hk
  have hn : ‖u‖ ≤ 1 / 4 :=
    (le_mul_of_one_le_right (norm_nonneg u) (one_le_pow₀ (by simp))).trans hk
  have h3 : u 3 ≤ 1 / 4 := (le_abs_self _).trans ((PiLp.norm_apply_le u 3).trans hn)
  refine (bessel_third u x hu hk).trans ?_
  nlinarith only [mul_le_mul_of_nonneg_right h3 (sq_nonneg (u 3))]

end Asymptotics.NIGNormalFit
