module

public import Asymptotics.Families.GenBetaRidgeTilt
public import Asymptotics.Families.GenBetaRidgeResult
import Mathlib.Probability.Independence.Integration

set_option linter.style.header false

/-! # Exponential moments of the iid shape scan

At fixed power the exponential of the scan is an iid product of
single-observation shape tilts. Its log moment generating function
is exactly the sample size times the one-observation cost.

## Deviations

The identity is used at nonnegative weights and strictly positive
powers. It does not require an asymptotic likelihood expansion.
-/

@[expose] public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def stepSize (n : ℕ) (a w : ℝ) := w / sqrt (n * info / a)

def scanVar (s : IIDSample P (expMeasure 1)) (n : ℕ) (a : ℝ) (ω : Ω) :=
  scan (fun i : Fin n ↦ s.obs i ω) a

theorem scan_exp_prod (s : IIDSample P (expMeasure 1)) (n : ℕ) (a w : ℝ) (ω : Ω) :
    exp (w * scanVar s n a ω) =
      ∏ j : Fin n, exp (stepSize n a w * (kernel (a * s.obs j ω) + center (1/a))) := by
  rw [← exp_sum, ← Finset.mul_sum, scanVar, scan, shapeSum, stepSize]
  simp only [div_eq_mul_inv, mul_assoc, mul_comm, mul_left_comm]

variable [IsProbabilityMeasure P]

theorem iid_product (s : IIDSample P (expMeasure 1)) (n : ℕ) {f : ℝ → ℝ}
    (hf : Measurable f) (hi : Integrable f (expMeasure 1)) :
    Integrable (fun ω ↦ ∏ j : Fin n, f (s.obs j ω)) P ∧
      (∫ ω, (∏ j : Fin n, f (s.obs j ω)) ∂P) = (∫ y, f y ∂expMeasure 1) ^ n := by
  let Y := fun j ↦ f ∘ s.obs j
  have hind : iIndepFun Y P := s.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have hm (j) : AEMeasurable (Y j) P := hf.comp_aemeasurable (s.law j).aemeasurable
  have hprod (k : ℕ) : Integrable (∏ j ∈ Finset.range k, Y j) P ∧
      (∫ ω, (∏ j ∈ Finset.range k, Y j) ω ∂P) = (∫ y, f y ∂expMeasure 1) ^ k := by
    induction k with
    | zero =>
      rw [Finset.range_zero, Finset.prod_empty, pow_zero]
      exact ⟨integrable_const _, by simp⟩
    | succ k ih =>
      have hk := hind.indepFun_prod_range_succ₀ hm k
      have hik : Integrable (Y k) P := (s.law k).integrable_comp hi
      rw [Finset.prod_range_succ, pow_succ]
      refine ⟨hk.integrable_mul ih.1 hik, ?_⟩
      rw [hk.integral_mul_eq_mul_integral ih.1.aestronglyMeasurable hik.aestronglyMeasurable,
        ih.2, (s.law k).integral_comp hi.aestronglyMeasurable]
  have he : (fun ω ↦ ∏ j : Fin n, f (s.obs j ω)) = ∏ j ∈ Finset.range n, Y j := by
    ext ω
    rw [Finset.prod_apply, ← Fin.prod_univ_eq_prod_range]
    rfl
  rw [he]
  exact hprod n

theorem scan_mgf (s : IIDSample P (expMeasure 1)) {n : ℕ} {a w : ℝ}
    (ha : 0 < a) (hw : 0 ≤ w) :
    Integrable (fun ω ↦ exp (w * scanVar s n a ω)) P ∧
      (∫ ω, exp (w * scanVar s n a ω) ∂P) = exp (n * cost a 0 (stepSize n a w)) := by
  have hu : 0 ≤ stepSize n a w := div_nonneg hw (sqrt_nonneg _)
  have h := tilt_eq ha (u := 0) (v := stepSize n a w) (by norm_num) (by positivity)
  simp only [zero_mul, zero_add, compactScore_eq ha] at h
  simp_rw [scan_exp_prod]
  obtain ⟨hi, he⟩ := iid_product s n (by unfold kernel; fun_prop) h.1
  exact ⟨hi, by rw [he, h.2, exp_nat_mul]⟩

end
end Asymptotics.GenBetaRidge
end
