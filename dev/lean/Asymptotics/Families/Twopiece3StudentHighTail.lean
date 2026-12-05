module
public import Asymptotics.Families.Twopiece3StudentCDFTail
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.Twopiece3StudentHighTail
open SkewStudentNormalCDF Twopiece3StudentMills Twopiece3StudentTailRatio

/-- Arbitrarily high polynomial envelope on a sufficiently small
one-sided shape neighborhood. This is needed for population Taylor
domination under the fitted density, not just under the SN truth. -/
theorem kernel_high_tail {N : ℕ} (hN : 0<N) {s : ℝ}
    (hs : s∈Icc (0:ℝ) (1/(2*(N:ℝ)))) (x : ℝ) :
    kernelExt s x≤kernelExt s 0*(2*(N:ℝ))^N/(1+x^2)^N := by
  have hN' : 0<(N:ℝ) := Nat.cast_pos.mpr hN
  let A := 2*(N:ℝ)
  have hA : 0<A := by dsimp [A]; positivity
  have hA1 : 1≤A := by
    have hh : (1:ℝ)≤N := by exact_mod_cast hN
    dsimp [A]
    linarith
  have hlog : (N:ℝ)*log (1+x^2/A)≤log (kernelExt s 0)-log (kernelExt s x) := by
    rcases hs.1.eq_or_lt with h|h
    · rw [← h,log_kernel_zero,log_kernel_zero]
      have hl := log_le_sub_one_of_pos (show 0<1+x^2/A by positivity)
      have hh := mul_le_mul_of_nonneg_left hl hN'.le
      have he : (N:ℝ)*(x^2/A)=x^2/2 := by dsimp [A]; field_simp [hN'.ne']
      nlinarith only [hh,he]
    · rw [log_kernel_formula h,log_kernel_formula h]
      simp only [zero_pow (by norm_num : (2:ℕ)≠0),mul_zero,add_zero,log_one,mul_zero,sub_zero]
      have hJ := strictConcaveOn_log_Ioi.concaveOn.2
        (show (1:ℝ)∈Ioi 0 by norm_num)
        (show 1+x^2/A∈Ioi (0:ℝ) by change 0<1+x^2/A; positivity)
        (show 0≤1-A*s by
          have ht := (le_div_iff₀ hA).mp hs.2
          linarith [mul_comm A s])
        (show 0≤A*s by positivity)
        (show (1-A*s)+A*s=1 by ring)
      simp only [smul_eq_mul,log_one,mul_zero,zero_add] at hJ
      have he : (1-A*s)*1+(A*s)*(1+x^2/A)=1+s*x^2 := by field_simp [hA.ne']; ring
      rw [he] at hJ
      have hcoef : 0≤(1+s)/(2*s) := by positivity
      have hh := mul_le_mul_of_nonneg_left hJ hcoef
      have he' : ((1+s)/(2*s))*(A*s*log (1+x^2/A))=(N:ℝ)*(1+s)*log (1+x^2/A) := by
        field_simp [h.ne']
        dsimp [A]
        ring
      rw [he'] at hh
      have hl0 : 0≤log (1+x^2/A) := log_nonneg (by linarith [div_nonneg (sq_nonneg x) hA.le])
      nlinarith only [hh,mul_nonneg (mul_nonneg hN'.le h.le) hl0]
  have hsmall : log (1+x^2)-log A≤log (1+x^2/A) := by
    rw [← log_div (by positivity : 1+x^2≠0) hA.ne']
    apply log_le_log (by positivity)
    apply (div_le_iff₀ hA).2
    have he : (1+x^2/A)*A=A+x^2 := by field_simp [hA.ne']
    rw [he]
    linarith
  have hfinal : log (kernelExt s x)≤log (kernelExt s 0)+(N:ℝ)*log A-(N:ℝ)*log (1+x^2) := by
    nlinarith only [hlog,mul_le_mul_of_nonneg_left hsmall hN'.le]
  have hk : 0<kernelExt s 0 := exp_pos _
  apply (log_le_log_iff (exp_pos _) (by positivity [hk])).mp
  change log (kernelExt s x)≤log (kernelExt s 0*A^N/(1+x^2)^N)
  rw [log_div (mul_ne_zero hk.ne' (pow_ne_zero _ hA.ne')) (by positivity),
    log_mul hk.ne' (pow_ne_zero _ hA.ne'),log_pow,log_pow]
  exact hfinal

#print axioms kernel_high_tail
end Asymptotics.Twopiece3StudentHighTail
