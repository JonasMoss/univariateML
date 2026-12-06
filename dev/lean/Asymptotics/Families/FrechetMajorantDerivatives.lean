module

public import Asymptotics.Families.FrechetMajorant
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv

set_option linter.style.header false

public section

open Set Filter Topology

namespace Asymptotics.Frechet

theorem smoothGap_hasDerivAt {h : ℝ} (hh : 0 < h) (y : ℝ) :
    HasDerivAt (smoothGap h) (1-(5/2)*(1-y/h)^(3/2:ℝ)) y := by
  have ha := ((hasDerivAt_id y).div_const h).const_sub 1
  have hb := ha.rpow_const (p:=5/2) (Or.inr (by norm_num))
  have hc := (hasDerivAt_id y).add (hb.const_mul h)
  convert hc using 1
  · rfl
  · simp only [id_eq]
    rw [show (5/2:ℝ)-1=3/2 by norm_num]
    field_simp
    ring

theorem smoothGap_deriv_hasDerivAt {h : ℝ} (hh : 0 < h) (y : ℝ) :
    HasDerivAt (deriv (smoothGap h)) ((15/4)/h*(1-y/h)^(1/2:ℝ)) y := by
  have ha := ((hasDerivAt_id y).div_const h).const_sub 1
  have hb := ha.rpow_const (p:=3/2) (Or.inr (by norm_num))
  have hc := (hb.const_mul (5/2)).const_sub 1
  have he : deriv (smoothGap h) = fun y ↦ 1-(5/2)*(1-y/h)^(3/2:ℝ) :=
    funext fun y ↦ (smoothGap_hasDerivAt hh y).deriv
  rw [he]
  convert hc using 1
  · rfl
  simp only [id_eq]
  rw [show (3/2:ℝ)-1=1/2 by norm_num]
  field_simp
  ring

theorem threeHalf_neg {x : ℝ} (hx : x < 0) : x^(3/2:ℝ)=0 := by
  rw [Real.rpow_def_of_neg hx,show (3/2:ℝ)*Real.pi = -(Real.pi/2)+ (1:ℤ)*(2*Real.pi) by push_cast; ring,
    Real.cos_add_int_mul_two_pi,Real.cos_neg,Real.cos_pi_div_two,mul_zero]

theorem oneHalf_neg {x : ℝ} (hx : x < 0) : x^(1/2:ℝ)=0 := by
  rw [Real.rpow_def_of_neg hx,show (1/2:ℝ)*Real.pi=Real.pi/2 by ring,
    Real.cos_pi_div_two,mul_zero]

theorem smoothGap_deriv_bound {h R y : ℝ} (hh : 0 < h) (hR : 0 ≤ R)
    (hy : -R ≤ y) :
    |deriv (smoothGap h) y| ≤ 1+(5/2)*(1+R/h)^2 := by
  rw [(smoothGap_hasDerivAt hh y).deriv]
  have ht : 1 ≤ 1+R/h := by linarith [div_nonneg hR hh.le]
  have hp : 0 ≤ (1-y/h)^(3/2:ℝ) ∧ (1-y/h)^(3/2:ℝ) ≤ (1+R/h)^2 := by
    by_cases hz : 0 ≤ 1-y/h
    · refine ⟨Real.rpow_nonneg hz _,?_⟩
      calc
        _ ≤ (1+R/h)^(3/2:ℝ) := Real.rpow_le_rpow hz (by have hh' := div_le_div_of_nonneg_right hy hh.le; rw [neg_div] at hh'; linarith) (by norm_num)
        _ ≤ (1+R/h)^(2:ℝ) := Real.rpow_le_rpow_of_exponent_le ht (by norm_num)
        _ = _ := by norm_cast
    · rw [threeHalf_neg (lt_of_not_ge hz)]
      exact ⟨le_rfl,sq_nonneg _⟩
  calc
    _ ≤ |(1:ℝ)|+|(5/2)*(1-y/h)^(3/2:ℝ)| := abs_sub _ _
    _ ≤ _ := by rw [abs_one,abs_of_nonneg (mul_nonneg (by norm_num) hp.1)]; linarith [hp.2]

theorem smoothGap_second_bound {h R y : ℝ} (hh : 0 < h) (hR : 0 ≤ R)
    (hy : -R ≤ y) :
    |deriv (deriv (smoothGap h)) y| ≤ (15/4)/h*(1+R/h) := by
  rw [(smoothGap_deriv_hasDerivAt hh y).deriv]
  have ht : 1 ≤ 1+R/h := by linarith [div_nonneg hR hh.le]
  have hp : 0 ≤ (1-y/h)^(1/2:ℝ) ∧ (1-y/h)^(1/2:ℝ) ≤ 1+R/h := by
    by_cases hz : 0 ≤ 1-y/h
    · refine ⟨Real.rpow_nonneg hz _,?_⟩
      calc
        _ ≤ (1+R/h)^(1/2:ℝ) := Real.rpow_le_rpow hz (by have hh' := div_le_div_of_nonneg_right hy hh.le; rw [neg_div] at hh'; linarith) (by norm_num)
        _ ≤ _ := Real.rpow_le_self_of_one_le ht (by norm_num)
    · rw [oneHalf_neg (lt_of_not_ge hz)]
      exact ⟨le_rfl,by linarith⟩
  rw [abs_of_nonneg (mul_nonneg (by positivity) hp.1)]
  exact mul_le_mul_of_nonneg_left hp.2 (by positivity)

/-- Upper bound on the smooth-gap extension when the competitor gap
is bounded below (it may be negative). -/
theorem smoothGap_upper {h R y : ℝ} (hh : 0<h) (hR : 0≤R) (hy : -R≤y) :
    smoothGap h y≤y+h*(1+R/h)^3 := by
  have ht : 1≤1+R/h := by linarith [div_nonneg hR hh.le]
  have hp : (1-y/h)^(5/2:ℝ)≤(1+R/h)^3 := by
    by_cases hz : 0≤1-y/h
    · calc
        _ ≤ (1+R/h)^(5/2:ℝ) := Real.rpow_le_rpow hz (by
          have H := div_le_div_of_nonneg_right hy hh.le
          rw [neg_div] at H
          linarith) (by norm_num)
        _ ≤ (1+R/h)^(3:ℝ) := Real.rpow_le_rpow_of_exponent_le ht (by norm_num)
        _ = _ := by norm_cast
    · rw [halfPower_neg (lt_of_not_ge hz)]
      positivity
  unfold smoothGap
  linarith [mul_le_mul_of_nonneg_left hp hh.le]

end Asymptotics.Frechet

end
