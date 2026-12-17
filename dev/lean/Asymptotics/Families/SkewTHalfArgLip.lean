module

public import Asymptotics.Families.SkewTHalfPenalty

set_option linter.style.header false

/-! # Argument perturbations in the skew-Student selection penalty

The Student selection density is uniformly bounded by an inverse cube
on the positive half-line. Integrating between two arguments controls
the change in log CDF by the relative change in argument times an
inverse square. At either endpoint of the bulk inverse-df interval
this yields a summable one-sided estimate for distant marks.

## Deviations

The endpoint estimate varies the argument with the inverse degrees of
freedom while keeping the CDF itself fixed. It applies when the smallest
possible standardized argument is at least one.
-/

@[expose] public section

open Real Set MeasureTheory

namespace Asymptotics.SkewTHalfArgLip

open SkewTHalfPenalty (loss loss_antitone cdf_zero cdf_strictMono)
open SkewStudentCDF (cdfInv cdfInv_pos)
open SkewStudentNormalCDF (kernelExt cdfInv_eq)
open Twopiece3StudentMills (kernel_integrable cdf_integral)

theorem relative : ∃ C > (0 : ℝ), ∀ t ∈ Icc (0 : ℝ) 1, ∀ x y : ℝ,
    0 < x → x ≤ y → loss t x - loss t y ≤ C * (y / x - 1) / x^2 := by
  obtain ⟨C, hC, hb⟩ := HalfStudentSelectionTail.density_tail
  refine ⟨2*C, by positivity, ?_⟩
  intro t ht x y hx hxy
  have hp : 0 < 1 + t := by positivity [ht.1]
  have hs : t / (1 + t) ∈ Icc (0 : ℝ) (1 / 2) :=
    ⟨div_nonneg ht.1 hp.le, (div_le_iff₀ hp).mpr (by linarith [ht.2])⟩
  have hs' : t / (1 + t) ∈ Icc (0 : ℝ) 1 := ⟨hs.1, hs.2.trans (by norm_num)⟩
  have hi := kernel_integrable hs'
  have hcdf : cdfInv t y - cdfInv t x ≤ (y - x) * (C / x^3) := by
    rw [cdfInv_eq ht.1, cdfInv_eq ht.1, cdf_integral hs', cdf_integral hs',
      intervalIntegral.integral_Iic_sub_Iic hi.integrableOn hi.integrableOn]
    have hu : ∀ z ∈ Icc x y, kernelExt (t / (1 + t)) z ≤ C / x^3 := by
      intro z hz
      exact (hb _ hs z (hx.trans_le hz.1)).trans
        (div_le_div_of_nonneg_left hC.le (by positivity) (pow_le_pow_left₀ hx.le hz.1 3))
    have h := intervalIntegral.integral_mono_on hxy hi.intervalIntegrable
      (intervalIntegrable_const (c := C / x^3)) hu
    rwa [intervalIntegral.integral_const, smul_eq_mul] at h
  have hpx := cdfInv_pos ht.1 x
  have hpy := cdfInv_pos ht.1 y
  have hm : 1 / 2 ≤ cdfInv t x := (cdf_zero ht).symm.le.trans ((cdf_strictMono ht).monotone hx.le)
  have hn := sub_nonneg.mpr ((cdf_strictMono ht).monotone hxy)
  calc
    loss t x - loss t y = log (cdfInv t y / cdfInv t x) := by
      rw [loss, loss, log_div hpy.ne' hpx.ne']
      ring
    _ ≤ cdfInv t y / cdfInv t x - 1 := log_le_sub_one_of_pos (div_pos hpy hpx)
    _ = (cdfInv t y - cdfInv t x) / cdfInv t x := by rw [sub_div, div_self hpx.ne']
    _ ≤ 2 * (cdfInv t y - cdfInv t x) := by
      apply (div_le_iff₀ hpx).mpr
      linarith only [mul_le_mul_of_nonneg_left hm hn]
    _ ≤ 2 * ((y - x) * (C / x^3)) := mul_le_mul_of_nonneg_left hcdf two_pos.le
    _ = 2*C * (y / x - 1) / x^2 := by field_simp

private theorem ratio {k : ℝ} (hk : k ∈ Icc (0 : ℝ) 1) (hne : |k - 1| ≤ 1 / 2)
    (w : ℝ) : sqrt (1 + w^2) / sqrt (1 + k*w^2) - 1 ≤ |k - 1| := by
  have hp : 0 < 1 + k*w^2 := by positivity [hk.1]
  have hk' : 1 / 2 ≤ k := by linarith only [neg_le_abs (k - 1), hne]
  have hw : w^2 ≤ 2 * (1 + k*w^2) := by
    linarith only [mul_le_mul_of_nonneg_right hk' (sq_nonneg w)]
  rw [sub_le_iff_le_add, div_le_iff₀ (sqrt_pos.mpr hp)]
  apply (sq_le_sq₀ (sqrt_nonneg _) (by positivity)).mp
  rw [sq_sqrt (by positivity), mul_pow, sq_sqrt hp.le]
  have h₁ := mul_le_mul_of_nonneg_right (neg_le_abs (k - 1)) (sq_nonneg w)
  have h₂ := mul_le_mul_of_nonneg_left hw (abs_nonneg (k - 1))
  have h₃ := mul_nonneg (sq_nonneg |k - 1|) hp.le
  linarith only [h₁, h₂, h₃]

theorem shift : ∃ C > (0 : ℝ), ∀ t ∈ ({0,1} : Set ℝ), ∀ k ∈ Icc (0 : ℝ) 1,
    |k - t| ≤ 1 / 2 → ∀ v w : ℝ, 1 ≤ v / sqrt (1 + w^2) →
      loss t (v / sqrt (1 + t*w^2)) - loss t (v / sqrt (1 + k*w^2)) ≤
        C * |k - t| / (v / sqrt (1 + w^2))^2 := by
  obtain ⟨C, hC, h⟩ := relative
  refine ⟨C, hC, ?_⟩
  intro t ht k hk hne v w hv
  have hp : 0 < v := (sqrt_pos.mpr (by positivity : 0 < 1 + w^2)).trans_le
    (by simpa using (le_div_iff₀ (by positivity : 0 < sqrt (1 + w^2))).mp hv)
  have hs : 0 < 1 + k*w^2 := by positivity [hk.1]
  rcases ht with rfl | ht
  · have hl : v / sqrt (1 + k*w^2) ≤ v / sqrt (1 + 0*w^2) :=
      div_le_div_of_nonneg_left hp.le (by simp) (sqrt_le_sqrt
        (add_le_add le_rfl (mul_le_mul_of_nonneg_right hk.1 (sq_nonneg _))))
    exact (sub_nonpos.mpr (loss_antitone (by norm_num) hl)).trans (by positivity)
  rw [mem_singleton_iff] at ht
  subst t
  rw [one_mul]
  have hl : v / sqrt (1 + w^2) ≤ v / sqrt (1 + k*w^2) :=
    div_le_div_of_nonneg_left hp.le (sqrt_pos.mpr hs) (sqrt_le_sqrt
      (add_le_add le_rfl (mul_le_of_le_one_left (sq_nonneg _) hk.2)))
  apply (h 1 (by norm_num) _ _ (zero_lt_one.trans_le hv) hl).trans
  apply div_le_div_of_nonneg_right _ (sq_nonneg _)
  apply mul_le_mul_of_nonneg_left _ hC.le
  rw [show v / sqrt (1 + k*w^2) / (v / sqrt (1 + w^2)) =
    sqrt (1 + w^2) / sqrt (1 + k*w^2) by field_simp]
  exact ratio hk hne w

end Asymptotics.SkewTHalfArgLip
