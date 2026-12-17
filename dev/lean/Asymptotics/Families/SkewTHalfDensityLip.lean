module

public import Asymptotics.Families.HalfStudentSelectionTail
public import Asymptotics.Families.Twopiece3StudentCDFTail
import all Asymptotics.Face.StudentTUnconditional

set_option linter.style.header false

/-! # Shape sensitivity of the skew-Student selection density

The selection kernel spans the Gaussian through the two-degree Student
law. Near the Gaussian endpoint the fast density tail absorbs a polynomial
score bound. On the remaining compact interval the explicit shape score
grows at most logarithmically. The resulting derivative envelope has a
finite first moment throughout the closed interval.

## Deviations

This estimate is for the positive tail starting at one. The inverse shape
parameter belongs to the selection density, whose degrees of freedom are
one greater than those of the surviving likelihood.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory

namespace Asymptotics.SkewTHalfDensityLip
open SkewStudentNormalCDF
open Twopiece3StudentTailRatio (kernel_score_bound kernel_tail_ratio)
open Twopiece3StudentCDFTail (kernel_peak_bound)
open Twopiece3StudentMills (log_kernel_formula)
open HalfStudentSelectionTail (density_tail)

private theorem near_zero :
    ∃ C ≥ (0 : ℝ), ∀ s ∈ Icc (0 : ℝ) (1/16), ∀ z : ℝ, 1 ≤ z →
      |kernelDeriv s z| ≤ C / z ^ (5/2 : ℝ) := by
  obtain ⟨K,hK,hscore⟩ := kernel_score_bound
  obtain ⟨M,hM,hpeak⟩ := kernel_peak_bound
  refine ⟨K*M*16^8, by positivity, ?_⟩
  intro s hs z hz
  have hz' : 0 < z := zero_lt_one.trans_le hz
  have h : kernelExt s z ≤ kernelExt s 0 * 16^8 / (1+z^2)^8 := by
    simpa using kernel_tail_ratio hs (x := 0) (y := z) le_rfl hz'.le
  have h' : kernelExt s z ≤ M * 16^8 / (1+z^2)^8 :=
    h.trans (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_right (hpeak s hs)
      (by norm_num)) (by positivity))
  have hp : z ^ (5/2 : ℝ) ≤ (1+z^2)^5 := by
    have h₁ : z ^ (5/2 : ℝ) ≤ z ^ ((5 : ℕ) : ℝ) :=
      Real.rpow_le_rpow_of_exponent_le hz (by norm_num)
    rw [Real.rpow_natCast] at h₁
    exact h₁.trans (pow_le_pow_left₀ hz'.le (by nlinarith) 5)
  calc
    _ ≤ K * (1+z^2)^3 * kernelExt s z := hscore s ⟨hs.1,hs.2.trans (by norm_num)⟩ z
    _ ≤ K * (1+z^2)^3 * (M * 16^8 / (1+z^2)^8) :=
      mul_le_mul_of_nonneg_left h' (by positivity)
    _ = K*M*16^8 / (1+z^2)^5 := by field_simp
    _ ≤ _ := div_le_div_of_nonneg_left (by positivity) (by positivity) hp

private theorem derivative_formula {s : ℝ} (hs : 0 < s) (z : ℝ) :
    kernelDeriv s z = kernelExt s z * (deriv Binet.tRatioExt s -
      ((-1 / (2*s^2)) * log (1+s*z^2) + ((1+s)/(2*s)) * (z^2/(1+s*z^2)))) := by
  have hratio := (Binet.tRatioExt_hasDeriv (show -1 < s by linarith)).differentiableAt.hasDerivAt
  have hcoeff : HasDerivAt (fun t : ℝ ↦ (1+t)/(2*t)) (-1/(2*s^2)) s := by
    convert ((hasDerivAt_id' s).const_add 1).div ((hasDerivAt_id' s).const_mul 2)
      (by positivity : 2*s ≠ 0) using 1
    field_simp
    ring
  have hlog : HasDerivAt (fun t : ℝ ↦ log (1+t*z^2)) (z^2/(1+s*z^2)) s := by
    simpa using (((hasDerivAt_id' s).mul_const (z^2)).const_add 1).log
      (by positivity : 1+s*z^2 ≠ 0)
  have he := ((hratio.const_add (-(log (2*π)/2))).sub (hcoeff.mul hlog)).exp
  have hd := kernel_deriv (s := s) (x := z) (by linarith)
    (by linarith [mul_nonneg hs.le (sq_nonneg z)])
  rw [← exp_log (show 0 < kernelExt s z from exp_pos _), log_kernel_formula hs]
  apply hd.unique
  refine he.congr_of_eventuallyEq ?_
  filter_upwards [lt_mem_nhds hs] with u hu
  exact (exp_log (show 0 < kernelExt u z from exp_pos _)).symm.trans
    (congrArg exp (log_kernel_formula hu z))

private theorem log_bound {s z : ℝ} (hs : s ∈ Icc (0 : ℝ) (1 / 2)) (hz : 1 ≤ z) :
    log (1+s*z^2) ≤ 5 * z ^ (1/2 : ℝ) := by
  have hz' : 0 < z := zero_lt_one.trans_le hz
  have h₁ : 1+s*z^2 ≤ 2 * z^2 := by
    nlinarith [mul_le_mul_of_nonneg_right hs.2 (sq_nonneg z)]
  have hs' := hs.1
  have h₂ := log_le_log (by positivity) h₁
  rw [log_mul two_ne_zero (by positivity), log_pow] at h₂
  push_cast at h₂
  linarith [log_le_sub_one_of_pos (by norm_num : (0 : ℝ) < 2),
    Real.log_le_rpow_div hz'.le (by norm_num : (0 : ℝ) < 1/2),
    Real.one_le_rpow hz (by norm_num : (0 : ℝ) ≤ 1/2)]

private theorem away_zero :
    ∃ C > (0 : ℝ), ∀ s ∈ Icc (1/16 : ℝ) (1/2), ∀ z : ℝ, 1 ≤ z →
      |kernelDeriv s z| ≤ C / z ^ (5/2 : ℝ) := by
  have hcont : ContinuousOn (deriv Binet.tRatioExt) (Icc (1/16 : ℝ) (1/2)) :=
    fun u hu ↦ (Face.StudentT.ratioDeriv_cont (by linarith [hu.1])).continuousWithinAt
  obtain ⟨M,hM⟩ := (isCompact_Icc.image_of_continuousOn hcont).isBounded.exists_norm_le
  obtain ⟨C,hC,hden⟩ := density_tail
  refine ⟨C * (|M|+896), by positivity, ?_⟩
  intro s hs z hz
  have hz' : 0 < z := zero_lt_one.trans_le hz
  have hs' : 0 < s := by linarith [hs.1]
  have hst : s ∈ Icc (0 : ℝ) (1/2) := ⟨hs'.le, hs.2⟩
  have hz1 := Real.one_le_rpow hz (by norm_num : (0 : ℝ) ≤ 1/2)
  have hratio : |deriv Binet.tRatioExt s| ≤ |M| :=
    (hM _ ⟨s,hs,rfl⟩).trans (le_abs_self M)
  have hcoeff : 1 / (2*s^2) ≤ 128 := by
    rw [div_le_iff₀ (by positivity)]
    nlinarith [hs.1]
  have hterm : |(-1 / (2*s^2)) * log (1+s*z^2)| ≤ 128 * (5 * z ^ (1/2 : ℝ)) := by
    have hl : 0 ≤ log (1+s*z^2) := log_nonneg (le_add_of_nonneg_right (by positivity))
    rw [abs_mul, neg_div, abs_neg, abs_of_pos (by positivity : 0 < 1 / (2*s^2)),
      abs_of_nonneg hl]
    exact mul_le_mul hcoeff (log_bound hst hz) hl (by norm_num)
  have hterm' : |((1+s)/(2*s)) * (z^2/(1+s*z^2))| ≤ 16 * 16 := by
    rw [abs_of_nonneg (by positivity : 0 ≤ ((1+s)/(2*s)) * (z^2/(1+s*z^2)))]
    apply mul_le_mul _ _ (by positivity) (by norm_num)
    · rw [div_le_iff₀ (by positivity)]
      linarith [hs.1]
    · rw [div_le_iff₀ (by positivity)]
      nlinarith [mul_le_mul_of_nonneg_right hs.1 (sq_nonneg z)]
  have hbound : |deriv Binet.tRatioExt s -
      ((-1 / (2*s^2)) * log (1+s*z^2) + ((1+s)/(2*s)) * (z^2/(1+s*z^2)))| ≤
        (|M|+896) * z ^ (1/2 : ℝ) := by
    refine (abs_sub _ _).trans ((add_le_add hratio ((abs_add_le _ _).trans
      (add_le_add hterm hterm'))).trans ?_)
    linarith only [hz1, mul_le_mul_of_nonneg_left hz1 (abs_nonneg M)]
  rw [derivative_formula hs', abs_mul, abs_of_pos (show 0 < kernelExt s z from exp_pos _)]
  refine (mul_le_mul (hden s hst z hz') hbound (abs_nonneg _) (by positivity)).trans_eq ?_
  have hp : z ^ (1/2 : ℝ) * z ^ (5/2 : ℝ) = z^3 := by
    rw [← Real.rpow_add hz', show (1/2 : ℝ)+5/2 = ((3 : ℕ) : ℝ) by norm_num, Real.rpow_natCast]
  rw [div_mul_eq_mul_div, div_eq_div_iff (by positivity) (by positivity)]
  linear_combination C * (|M|+896) * hp

theorem derivative_tail :
    ∃ C > (0 : ℝ), ∀ s ∈ Icc (0 : ℝ) (1/2), ∀ z : ℝ, 1 ≤ z →
      |kernelDeriv s z| ≤ C / z ^ (5/2 : ℝ) := by
  obtain ⟨A,hA,ha⟩ := near_zero
  obtain ⟨B,hB,hb⟩ := away_zero
  refine ⟨A+B, by positivity, ?_⟩
  intro s hs z hz
  have hz' : 0 < z := zero_lt_one.trans_le hz
  rcases le_total s (1/16) with h | h
  · exact (ha s ⟨hs.1,h⟩ z hz).trans
      (div_le_div_of_nonneg_right (le_add_of_nonneg_right hB.le) (by positivity))
  · exact (hb s ⟨h,hs.2⟩ z hz).trans
      (div_le_div_of_nonneg_right (le_add_of_nonneg_left hA) (by positivity))

/-- Uniform inverse-shape sensitivity from the Gaussian to the two-degree
selection law. -/
theorem tail :
    ∃ C > (0 : ℝ), ∀ s ∈ Icc (0 : ℝ) (1/2), ∀ t ∈ Icc (0 : ℝ) (1/2),
      ∀ z : ℝ, 1 ≤ z → |kernelExt s z - kernelExt t z| ≤ C * |s-t| / z ^ (5/2 : ℝ) := by
  obtain ⟨C,hC,h⟩ := derivative_tail
  refine ⟨C,hC,?_⟩
  intro s hs t ht z hz
  rw [← div_mul_eq_mul_div]
  have hd (u : ℝ) (hu : u ∈ Icc (0 : ℝ) (1/2)) :=
    kernel_deriv (s := u) (x := z) (by linarith [hu.1])
      (by linarith [mul_nonneg hu.1 (sq_nonneg z)])
  simpa only [Real.norm_eq_abs] using
    (convex_Icc (0 : ℝ) (1/2)).norm_image_sub_le_of_norm_hasDerivWithin_le
      (f := fun u ↦ kernelExt u z) (f' := fun u ↦ kernelDeriv u z)
      (fun u hu ↦ (hd u hu).hasDerivWithinAt)
      (fun u hu ↦ show ‖kernelDeriv u z‖ ≤ C / z ^ (5/2 : ℝ) by
        rw [Real.norm_eq_abs]
        exact h u hu z hz) ht hs

end Asymptotics.SkewTHalfDensityLip
