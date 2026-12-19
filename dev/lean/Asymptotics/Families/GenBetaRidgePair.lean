module

public import Asymptotics.Families.GenBetaRidgeTilt

set_option linter.style.header false

/-! # Mixed exponential moments at two ridge powers

The centered upper-shape tilts are bounded above. Their deficits from
the bounds are dominated by the negative raw kernels. The covariance
of the tilts is therefore controlled by a single raw cross moment.

## Deviations

The increments must be nonnegative. The mixed moment estimate assumes
the deterministic centering contribution is at most one half per tilt.
No separation between the two powers is required.
-/

public section
open Real Set MeasureTheory ProbabilityTheory TauCeti.Probability
namespace Asymptotics.GenBetaRidge

variable {a b u v y : ℝ}

private noncomputable def F (a u y : ℝ) := exp (u * (kernel (a * y) + center (1 / a)))
private noncomputable def U (a u : ℝ) := exp (u * center (1 / a))

private theorem sign (ha : 0 < a) (hy : 0 < y) : kernel (a * y) ≤ 0 :=
  log_nonpos (sub_nonneg.mpr (exp_le_one_iff.mpr (neg_nonpos.mpr (mul_pos ha hy).le)))
    (sub_le_self _ (exp_pos _).le)

private theorem upper (ha : 0 < a) (hu : 0 ≤ u) (hy : 0 < y) : F a u y ≤ U a u :=
  exp_le_exp.mpr (mul_le_mul_of_nonneg_left (add_le_of_nonpos_left (sign ha hy)) hu)

private theorem deficit (ha : 0 < a) (hu : 0 ≤ u) (hu' : u * center (1 / a) ≤ 1 / 2)
    (hy : 0 < y) : U a u - F a u y ≤ 2 * (-(u * kernel (a * y))) := by
  have hU : U a u ≤ 2 := by
    have h := log_le_sub_one_of_pos (show (0 : ℝ) < 2⁻¹ by norm_num)
    rw [log_inv] at h
    have hl : u * center (1 / a) ≤ log 2 := by linarith
    exact (exp_le_exp.mpr hl).trans_eq (exp_log (by norm_num))
  have hF : F a u y = U a u * exp (u * kernel (a * y)) := by
    rw [F, U, ← exp_add, mul_add, add_comm]
  rw [hF, ← mul_one_sub]
  refine mul_le_mul hU ?_ (sub_nonneg.mpr ?_) (by norm_num)
  · linarith [add_one_le_exp (u * kernel (a * y))]
  exact exp_le_one_iff.mpr (mul_nonpos_of_nonneg_of_nonpos hu (sign ha hy))

private theorem mean (ha : 0 < a) (hu : 0 ≤ u) :
    Integrable (F a u) (expMeasure 1) ∧ (∫ y, F a u y ∂expMeasure 1) = exp (cost a 0 u) := by
  unfold F
  simpa only [zero_mul, zero_add, compactScore_eq ha] using
    tilt_eq ha (u := 0) (by norm_num) (v := u) (by linarith)

private theorem mean_bounds (ha : 0 < a) (hu : 0 ≤ u) :
    1 ≤ exp (cost a 0 u) ∧ exp (cost a 0 u) ≤ U a u := by
  let := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  obtain ⟨hi, he⟩ := mean ha hu
  rw [← he]
  constructor
  · have hm := (kernel_integrable ha).const_mul u
    have h := integral_mono (hm.add (integrable_const (1 : ℝ))) hi
      (fun y ↦ add_one_le_exp (u * (kernel (a * y) + center (1 / a))))
    rw [integral_add' hm (integrable_const _), integral_const_mul, kernel_centered ha] at h
    simpa using h
  · have h := integral_mono_ae hi (integrable_const (U a u))
      ((ae_pos_expMeasure 1).mono fun _ hy ↦ upper ha hu hy)
    simpa using h

theorem pair_kernel_integrable (ha : 0 < a) (hb : 0 < b) :
    Integrable (fun y ↦ kernel (a * y) * kernel (b * y)) (expMeasure 1) := by
  let := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have hh {d : ℝ} (hd : 0 < d) : MemLp (fun y ↦ kernel (d*y)) 2 (expMeasure 1) := by
    simpa using memLp_of_mem_interior_integrableExpSet (kernel_exp_interior hd) 2
  exact (hh ha).integrable_mul (hh hb)

theorem pair_integrable (ha : 0 < a) (hb : 0 < b) (hu : 0 ≤ u) (hv : 0 ≤ v) :
    Integrable (fun y ↦ exp (u * (kernel (a * y) + center (1 / a))) *
      exp (v * (kernel (b * y) + center (1 / b)))) (expMeasure 1) := by
  let := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  change Integrable (fun y ↦ F a u y * F b v y) (expMeasure 1)
  refine (integrable_const (U a u * U b v)).mono' ((mean ha hu).1.aestronglyMeasurable.mul
    (mean hb hv).1.aestronglyMeasurable) ?_
  filter_upwards [ae_pos_expMeasure 1] with y hy
  rw [Real.norm_eq_abs, abs_of_pos (show 0 < F a u y * F b v y from
    mul_pos (exp_pos _) (exp_pos _))]
  exact mul_le_mul (upper ha hu hy) (upper hb hv hy) (exp_pos _).le (exp_pos _).le

private theorem product_bound (ha : 0 < a) (hb : 0 < b) (hu : 0 ≤ u) (hv : 0 ≤ v)
    (hu' : u * center (1 / a) ≤ 1 / 2) (hv' : v * center (1 / b) ≤ 1 / 2) (hy : 0 < y) :
    F a u y * F b v y ≤ U b v * F a u y + U a u * F b v y - U a u * U b v +
      4 * u * v * (kernel (a * y) * kernel (b * y)) := by
  have h := mul_le_mul (deficit ha hu hu' hy) (deficit hb hv hv' hy)
    (sub_nonneg.mpr (upper hb hv hy))
    ((sub_nonneg.mpr (upper ha hu hy)).trans (deficit ha hu hu' hy))
  linarith only [h]

private theorem exp_margin {A B D : ℝ} (hA : 1 ≤ exp A) (hB : 1 ≤ exp B) (hD : 0 ≤ D) :
    exp A * exp B + D ≤ exp (A + B + D) := by
  have hm := one_le_mul_of_one_le_of_one_le hA hB
  rw [exp_add, exp_add]
  linarith only [mul_le_mul_of_nonneg_right hm hD, mul_le_mul_of_nonneg_left (add_one_le_exp D)
    (zero_le_one.trans hm)]

theorem pair_one (ha : 0 < a) (hb : 0 < b) (hu : 0 ≤ u) (hv : 0 ≤ v)
    (hu' : u * center (1 / a) ≤ 1 / 2) (hv' : v * center (1 / b) ≤ 1 / 2) :
    (∫ y, exp (u * (kernel (a * y) + center (1 / a))) *
      exp (v * (kernel (b * y) + center (1 / b))) ∂expMeasure 1) ≤
      exp (cost a 0 u + cost b 0 v +
        4 * u * v * (∫ y, kernel (a * y) * kernel (b * y) ∂expMeasure 1)) := by
  let := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  obtain ⟨hi, hi'⟩ := mean ha hu
  obtain ⟨hj, hj'⟩ := mean hb hv
  obtain ⟨hA, hU⟩ := mean_bounds ha hu
  obtain ⟨hB, hV⟩ := mean_bounds hb hv
  have hf := hi.const_mul (U b v)
  have hg := hj.const_mul (U a u)
  have h₀ := integrable_const (μ := expMeasure 1) (U a u * U b v)
  have hk := (pair_kernel_integrable ha hb).const_mul (4 * u * v)
  have hm := integral_mono_ae (pair_integrable ha hb hu hv) (((hf.add hg).sub h₀).add hk)
    ((ae_pos_expMeasure 1).mono fun _ hy ↦ product_bound ha hb hu hv hu' hv' hy)
  rw [integral_add' ((hf.add hg).sub h₀) hk, integral_sub' (hf.add hg) h₀,
    integral_add' hf hg, integral_const, integral_const_mul, integral_const_mul,
    integral_const_mul, hi', hj'] at hm
  simp only [probReal_univ, one_smul] at hm
  have hcross : 0 ≤ ∫ y, kernel (a * y) * kernel (b * y) ∂expMeasure 1 :=
    integral_nonneg_of_ae ((ae_pos_expMeasure 1).mono fun _ hy ↦
      mul_nonneg_of_nonpos_of_nonpos (sign ha hy) (sign hb hy))
  refine hm.trans (le_trans ?_ (exp_margin hA hB (by positivity)))
  linarith only [mul_nonneg (sub_nonneg.mpr hU) (sub_nonneg.mpr hV)]

#print axioms pair_integrable
#print axioms pair_one

end Asymptotics.GenBetaRidge
end
