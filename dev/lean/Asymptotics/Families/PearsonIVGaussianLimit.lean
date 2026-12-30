module

public import Asymptotics.Families.PearsonIVGaussian
public import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Normalized Gaussian limit for unbounded Pearson IV power

An integrable zero-skew Cauchy envelope dominates the standardized
density relative to its peak. Its integral determines the peak, even
when skew and location both diverge.

## Deviations

The power tends to infinity through arbitrary proper parameters.
A proper limiting Gaussian requires a positive limiting modal width.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Power

variable {ι : Type*} {l : Filter ι} {P : ι → V} {p : V} {w u c : ℝ}
variable {n : ℕ}

theorem domination (hp : p ∈ proper) (hm : 8 ≤ p 2) (u : ℝ) :
    ‖exp (contrast p u)‖ ≤ 17 * kernel 1 0 u := by
  have hw := width_pos hp
  rw [Real.norm_of_nonneg (exp_pos _).le, tilt_eq, Real.rpow_neg_one, mul_zero,
    neg_zero, exp_zero, mul_one, ← div_eq_mul_inv, le_div_iff₀ (by positivity)]
  have he := exp_le_one_iff.mpr (sub_nonpos.mpr (peak hp (mode p + u * width p)))
  change exp (contrast p u) ≤ 1 at he
  rw [mul_add,mul_one]
  refine add_le_add he ?_ |>.trans (by norm_num : (1:ℝ) + 16 ≤ 17)
  rcases le_total |u| 4 with h|h
  · have hh := pow_le_pow_left₀ (abs_nonneg _) h 2
    rw [sq_abs] at hh
    exact (mul_le_of_le_one_left (sq_nonneg u) he).trans (by norm_num at hh; exact hh)
  obtain ⟨e,h₁,h₂⟩ := exists_ray p (mode p + u * width p)
  rw [add_sub_cancel_left,abs_mul,abs_of_pos hw] at h₂
  have hT : 0 < 4 * width p := by positivity
  have hr : (4:ℝ) ≤ sqrt (2 * p 2) := by
    apply le_sqrt_of_sq_le
    linarith
  have hc : 2 * (1/4 + 1 / sqrt (2*p 2))^2 ≤ 1 := by
    have hb := one_div_le_one_div_of_le (by norm_num : (0:ℝ) < 4) hr
    have hh : 0 ≤ 1 / sqrt (2 * p 2) := by positivity
    nlinarith
  have hu : 4 * width p ≤ |u| * width p := by gcongr
  have hl := ray_decay hp h₁ hT two_pos (by norm_num) hc (by linarith)
    (mem_Ici.mpr le_rfl) (mem_Ici.mpr hu) hu
  have hi : 0 < |u| := by linarith
  dsimp only [ray] at hl
  rw [h₂,log_mul hi.ne' hw.ne',log_mul (by norm_num) hw.ne'] at hl
  have hh : contrast p u + log (u^2) ≤ log 16 := by
    rw [log_pow, Nat.cast_ofNat, ← log_abs u,show (16:ℝ) = 4^2 by norm_num,
      log_pow,Nat.cast_ofNat]
    unfold contrast
    linarith [peak hp (mode p + e*(4*width p))]
  have h' := exp_le_exp.mpr hh
  rwa [exp_add,exp_log (sq_pos_of_ne_zero (abs_pos.mp hi)),exp_log (by norm_num)] at h'

theorem integral_contrast (hp : p ∈ proper) :
    (∫ u : ℝ, exp (contrast p u)) = exp (-(H p + log (width p))) := by
  unfold contrast
  simp_rw [exp_sub]
  rw [integral_div, Measure.integral_comp_mul_right (fun x ↦ exp (L (mode p + x) p)),
    integral_add_left_eq_self (fun x ↦ exp (L x p)), integral_exp hp,
    abs_inv,abs_of_pos (width_pos hp),smul_eq_mul,exp_neg,exp_add,exp_log (width_pos hp)]
  ring

theorem height_limit [l.IsCountablyGenerated] (hp : ∀ᶠ i in l, P i ∈ proper)
    (hm : Tendsto (fun i ↦ P i 2) l atTop) :
    Tendsto (fun i ↦ H (P i) + log (width (P i))) l (𝓝 (-log (sqrt (2*π)))) := by
  let f (i : ι) (u : ℝ) := exp (contrast (P i) u)
  have hl : Tendsto (fun i ↦ ∫ u, f i u) l (𝓝 (∫ u : ℝ, exp (-(1/2)*u^2))) := by
    apply tendsto_integral_filter_of_dominated_convergence
      (fun u ↦ 17 * kernel 1 0 u) _ _
      ((kernel_integrable (by norm_num : (1:ℝ)/2 < 1) 0).const_mul 17)
    · refine ae_of_all _ fun u ↦ ?_
      rw [show -(1/2)*u^2 = -u^2/2 by ring]
      exact (shape_limit hp hm (tendsto_const_nhds (x := u))).rexp
    · exact hp.mono fun i hi ↦ (show Continuous (f i) by
        have h := hi.1
        unfold f contrast L logDensity tilt
        fun_prop (disch := first | positivity | intro u; positivity)).aestronglyMeasurable
    exact (hp.and (hm.eventually (eventually_ge_atTop 8))).mono fun _ h ↦
      ae_of_all _ (domination h.1 h.2)
  rw [integral_gaussian,show π / (1/2) = 2 * π by ring] at hl
  apply ((hl.log (by positivity)).neg).congr'
  filter_upwards [hp] with i hi
  dsimp only [f]
  rw [integral_contrast hi,log_exp,neg_neg]

def normal (x : Fin n → ℝ) (c w : ℝ) :=
  ∑ i, (-((x i - c)/w)^2 / 2 - log (sqrt (2*π)) - log w)

def value (x : Fin n → ℝ) (p : V) := ∑ i, L (x i) p

theorem normal_limit [l.IsCountablyGenerated] (hp : ∀ᶠ i in l, P i ∈ proper)
    (hm : Tendsto (fun i ↦ P i 2) l atTop) (hc : Tendsto (fun i ↦ mode (P i)) l (𝓝 c))
    (hw : Tendsto (fun i ↦ width (P i)) l (𝓝 w)) (hw' : 0 < w) (x : Fin n → ℝ) :
    Tendsto (fun i ↦ value x (P i)) l (𝓝 (normal x c w)) := by
  unfold value normal
  apply tendsto_finsetSum
  intro j _
  have hu := (hc.const_sub (x j)).div hw hw'.ne'
  have hl := ((shape_limit hp hm hu).add (height_limit hp hm)).sub (hw.log hw'.ne')
  rw [← sub_eq_add_neg] at hl
  apply hl.congr'
  filter_upwards [hp] with i hi
  simp only [contrast,Pi.div_apply,div_mul_cancel₀ _ (width_pos hi).ne',add_sub_cancel]
  ring

end Power

end
end Asymptotics.PearsonIV.Mixed
end
