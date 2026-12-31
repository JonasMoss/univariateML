module

public import Asymptotics.Families.PearsonIVInverseKernel
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Normalization at the inverse gamma endpoint

The tilted kernel in its moving scale chart is bounded by a constant
multiple of the zero-skew Pearson kernel, uniformly up to the excluded
endpoint. Its normalizer converges by dominated convergence to the
integral of the inverse gamma density kernel with shape 2m−1.

## Deviations

The limiting normalizer is given by its defining positive integral.
No complex gamma asymptotics or special function evaluations are used.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Inverse

variable {m d e : ℝ}

def Z (m d : ℝ) := ∫ y : ℝ, factor m d 1 y

def Z₀ (m : ℝ) := ∫ y : ℝ, endpoint m 1 y

theorem factor_eq (hd : 0 < d) (he : |e| = 1) (m y : ℝ) :
    factor m d 1 y = kernel m (-e / d) (e * y / d) * exp (-2*m*log d - π/2/d) := by
  unfold factor gap kernel tilt
  rw [mul_one, ← exp_add]
  rcases eq_or_eq_neg_of_abs_eq (he.trans abs_one.symm) with rfl | rfl <;> rw [abs_one]
  · rw [one_mul, Collapse.log_quadratic hd]
    congr 1
    ring
  rw [neg_one_mul, neg_div d, neg_sq, arctan_neg, Collapse.log_quadratic hd]
  congr 1
  ring

theorem factor_peak (hm : 1 / 2 < m) (hd : 0 < d) (y : ℝ) :
    factor m d 1 y ≤ factor m d 1 (1 / (2 * m)) := by
  rw [factor_eq hd abs_one, factor_eq hd abs_one]
  apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
  unfold kernel
  rw [exp_le_exp, one_mul, one_mul]
  have hh := Collapse.central_max hm (-1 / d) (-(y/d))
  rw [Collapse.central, Collapse.central, neg_neg, sub_le_sub_iff_right,
    show -(-1 / d / (2*m)) = 1 / (2*m) / d by ring] at hh
  exact hh

private theorem domination (hm : 1 / 2 < m) :
    ∃ f : ℝ → ℝ, Integrable f ∧ ∀ d > 0, ∀ y, ‖factor m d 1 y‖ ≤ f y := by
  let u := 1 / (2*m)
  let C := (1 + u^2) / u^2
  have hm' : 0 < m := by linarith
  have hu : 0 < u := by unfold u; positivity
  have hc : 0 < C := by unfold C; positivity
  refine ⟨fun y ↦ kernel m 0 y * exp (log C * m),
    (kernel_integrable hm 0).mul_const _, fun d hd y ↦ ?_⟩
  rw [Real.norm_of_nonneg (show 0 ≤ factor m d 1 y from (exp_pos _).le)]
  have bound (z : ℝ) (hz : 1 + y^2 ≤ (d^2 + z^2) * C) :
      factor m d 1 z ≤ kernel m 0 y * exp (log C * m) := by
    have hl := log_le_log (by positivity) hz
    rw [log_mul (by positivity) hc.ne'] at hl
    rw [factor, kernel, tilt, mul_one, ← exp_add, exp_le_exp]
    linarith [mul_le_mul_of_nonneg_right hl hm'.le, gap_pos hd 1 z]
  rcases le_total (y^2) (u^2) with h|h
  · refine (factor_peak hm hd y).trans (bound u ?_)
    unfold C
    rw [← mul_div_assoc, le_div_iff₀ (by positivity)]
    nlinarith [mul_le_mul_of_nonneg_right h (sq_nonneg u), sq_nonneg (d*u)]
  apply bound y
  unfold C
  rw [← mul_div_assoc, le_div_iff₀ (by positivity)]
  nlinarith [sq_nonneg (d*u)]

theorem Z_eq (hd : 0 < d) (he : |e| = 1) (m : ℝ) :
    Z m d = d * normalizer m (-e / d) * exp (-2*m*log d - π/2/d) := by
  unfold Z
  simp_rw [factor_eq hd he]
  rw [integral_mul_const, Measure.integral_comp_mul_left
    (fun y : ℝ ↦ kernel m (-e / d) (y / d)) e, abs_inv, he, inv_one, one_smul,
    Measure.integral_comp_div (kernel m (-e / d)), abs_of_pos hd, smul_eq_mul]
  rfl

theorem Z_pos (hm : 1 / 2 < m) (hd : 0 < d) : 0 < Z m d := by
  rw [Z_eq hd abs_one]
  exact mul_pos (mul_pos hd (normalizer_pos hm _)) (exp_pos _)

theorem pointwise (m y : ℝ) :
    Tendsto (fun d ↦ factor m d 1 y) (𝓝[>] 0) (𝓝 (endpoint m 1 y)) :=
  factor_limit tendsto_id tendsto_const_nhds (.of_forall fun _ ↦ one_pos) tendsto_const_nhds
    (fun _ ↦ one_pos) m

theorem Z_limit (hm : 1 / 2 < m) : Tendsto (Z m) (𝓝[>] 0) (𝓝 (Z₀ m)) := by
  obtain ⟨f,hf,h⟩ := domination hm
  refine tendsto_integral_filter_of_dominated_convergence (F := fun d ↦ factor m d 1) f
    ?_ (eventually_mem_nhdsWithin.mono fun d hd ↦ ae_of_all _ (h d hd)) hf
    (ae_of_all _ (pointwise m))
  filter_upwards [self_mem_nhdsWithin] with d hd
  have hd' : 0 < d := hd
  have hc : Continuous (factor m d 1) := by
    unfold factor gap
    fun_prop (disch := intro y; positivity)
  exact hc.aestronglyMeasurable

theorem Z₀_pos (hm : 1 / 2 < m) : 0 < Z₀ m := by
  obtain ⟨f,hf,h⟩ := domination hm
  have hi : Integrable (endpoint m 1) := by
    have hmeas : Measurable (endpoint m 1) := by
      unfold endpoint
      apply Measurable.ite (measurableSet_lt measurable_const measurable_id) <;> fun_prop
    exact hf.mono' hmeas.aestronglyMeasurable (ae_of_all _ fun y ↦
      le_of_tendsto (pointwise m y).norm (eventually_mem_nhdsWithin.mono fun d hd ↦ h d hd y))
  have hn : 0 ≤ endpoint m 1 := by
    intro y
    simp only [Pi.zero_apply, endpoint]
    split <;> positivity
  apply (integral_pos_iff_support_of_nonneg hn hi).mpr
  refine lt_of_lt_of_le
    (show 0 < volume (Ioo (1:ℝ) 2) by rw [Real.volume_Ioo]; norm_num) (measure_mono ?_)
  intro y hy
  apply Function.mem_support.mpr
  rw [endpoint, ite_eq_left (zero_lt_one.trans hy.1)]
  exact (exp_pos _).ne'

end Inverse

end
end Asymptotics.PearsonIV.Mixed
end
