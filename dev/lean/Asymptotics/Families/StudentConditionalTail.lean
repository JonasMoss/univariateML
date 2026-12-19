module

public import Asymptotics.Families.Twopiece3NormalStandardLip

import all Asymptotics.Face.StudentTUnconditional

set_option linter.style.header false

/-! # Polynomial envelopes under left-truncated Student laws

Weighting the kernel by a power of 2N + y² preserves monotonicity in
y² when reciprocal degrees of freedom are at most 1/(2N). This gives
a relative tail bound even when the truncation probability is tiny.

## Deviations

The allowed neighborhood shrinks with the moment order.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.StudentConditionalTail
noncomputable section

open SkewStudentNormalCDF Twopiece3StudentMills

theorem weighted_kernel {N : ℕ} (hN : 0 < N) {s : ℝ}
    (hs : s ∈ Icc (0 : ℝ) (1 / (2 * N))) {x y : ℝ} (hxy : x ^ 2 ≤ y ^ 2) :
    kernelExt s y * (2 * N + y ^ 2) ^ N ≤ kernelExt s x * (2 * N + x ^ 2) ^ N := by
  have hn : (0 : ℝ) < N := by exact_mod_cast hN
  have hp := hs.1
  let f (t : ℝ) := -(log (2 * π) / 2) + Binet.tRatioExt s -
    (1 + s) * (t * Binet.logQuot (s * t)) / 2 + N * log (2 * N + t)
  have hd (t : ℝ) (ht : t ∈ Ici (0 : ℝ)) :
      HasDerivAt f (-(1 + s) / (1 + s * t) / 2 + N / (2 * N + t)) t := by
    change 0 ≤ t at ht
    have hu : -1 < s * t := by linarith [mul_nonneg hp ht]
    have hq := (hasDerivAt_id' t).fun_mul
      ((Binet.logQuot_analytic hu).differentiableAt.hasDerivAt.comp t
        ((hasDerivAt_id' t).const_mul s))
    simp only [Function.comp_apply] at hq
    rw [show 1 * Binet.logQuot (s * t) + t * (deriv Binet.logQuot (s * t) * (s * 1)) =
      (1 + s * t)⁻¹ by linarith only [Face.StudentT.logQuot_product_derivative hu]] at hq
    have hl := ((hasDerivAt_id' t).const_add (2 * (N : ℝ))).log (by positivity)
    convert ((((hq.const_mul (1 + s)).div_const 2).const_sub
      (-(log (2 * π) / 2) + Binet.tRatioExt s)).add (hl.const_mul (N : ℝ))) using 1
    ring
  have hm : AntitoneOn f (Ici 0) := by
    refine antitoneOn_of_deriv_nonpos (convex_Ici _)
      (fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt)
      (fun t ht ↦ (hd t (interior_subset ht)).differentiableAt.differentiableWithinAt) ?_
    intro t ht
    have ht' : 0 ≤ t := interior_subset ht
    rw [(hd t ht').deriv]
    have hns := (le_div_iff₀ (by positivity : 0 < 2 * (N : ℝ))).mp hs.2
    field_simp
    nlinarith only [mul_le_mul_of_nonneg_right hns ht', mul_nonneg hn.le hp,
      mul_nonneg hp ht']
  have he (t : ℝ) : log (kernelExt s t * (2 * N + t ^ 2) ^ N) = f (t ^ 2) := by
    rw [log_mul (show kernelExt s t ≠ 0 from (exp_pos _).ne') (by positivity), log_pow,
      kernelExt, log_exp]
    unfold f
    ring
  have hk (t : ℝ) : 0 < kernelExt s t := exp_pos _
  rw [← log_le_log_iff (by positivity [hk y]) (by positivity [hk x]), he, he]
  exact hm (sq_nonneg _) (sq_nonneg _) hxy

def factor (k : ℕ) (z : ℝ) :=
  exp 3 * (1 + |z|) * (2 * ((k + 1 : ℕ) : ℝ) + z ^ 2) ^ (k + 1)

theorem relative_tail (k : ℕ) {s : ℝ} (hs : s ∈ Icc (0 : ℝ) 1)
    (ht : s ≤ 1 / (2 * ((k + 1 : ℕ) : ℝ))) {z y : ℝ} (hy : y ≤ z) :
    kernelExt s y / ordinaryCDFExt s z * (1 + y ^ 2) ^ k ≤
      factor k z * (1 + y ^ 2)⁻¹ := by
  let x := min z 0
  have hxy : x ^ 2 ≤ y ^ 2 := by
    unfold x
    rcases le_total z 0 with h|h
    · rw [min_eq_left h]
      nlinarith
    rw [min_eq_right h]
    nlinarith
  have hxz : |x| ≤ |z| := by
    unfold x
    rcases le_total z 0 with h|h
    · rw [min_eq_left h]
    rw [min_eq_right h, abs_zero]
    exact abs_nonneg _
  have hzz : x ^ 2 ≤ z ^ 2 := by simpa using pow_le_pow_left₀ (abs_nonneg _) hxz 2
  have hF : ordinaryCDFExt s x ≤ ordinaryCDFExt s z := by
    rw [cdf_integral hs, cdf_integral hs]
    exact setIntegral_mono_set (kernel_integrable hs).integrableOn
      (ae_of_all _ fun _ ↦ (exp_pos _).le)
      (ae_of_all _ fun _ hy ↦ hy.trans (min_le_left _ _))
  have hK (t : ℝ) : 0 < kernelExt s t := exp_pos _
  have hm := (div_le_div_of_nonneg_left (hK x).le (mills_linear hs x).1 hF).trans
    ((mills_linear hs x).2.trans (mul_le_mul_of_nonneg_left
      (add_le_add_right hxz 1) (exp_pos _).le))
  have hN : (1 : ℝ) ≤ 2 * ((k + 1 : ℕ) : ℝ) := by push_cast; linarith [Nat.cast_nonneg (α := ℝ) k]
  have hw := (mul_le_mul_of_nonneg_left (pow_le_pow_left₀
      (by positivity : 0 ≤ 1 + y ^ 2) (add_le_add_left hN (y ^ 2)) (k + 1)) (hK y).le).trans
    (weighted_kernel (Nat.succ_pos k) ⟨hs.1, ht⟩ hxy)
  rw [← div_eq_mul_inv, le_div_iff₀ (by positivity), mul_assoc, ← pow_succ]
  unfold factor
  rw [div_mul_eq_mul_div]
  refine (div_le_div_of_nonneg_right hw (mills_linear hs z).1.le).trans ?_
  rw [← div_mul_eq_mul_div]
  exact mul_le_mul hm (pow_le_pow_left₀ (by positivity) (add_le_add_right hzz _) _)
    (by positivity) (by positivity)

end
end Asymptotics.StudentConditionalTail
end
