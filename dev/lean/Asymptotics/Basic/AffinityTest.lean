module

public import Asymptotics.Basic.Model
import Mathlib.Probability.Independence.Integration

set_option linter.style.header false

/-!
# Product tests for likelihood comparisons

If the total log likelihood is within a prescribed slack of the truth,
the product of the square root ratios is at least the exponential of
minus half that slack. Independence then gives a power of the one-sample
mean, including when the ratios are replaced by an upper envelope.

## Deviations

The deterministic comparison requires strictly positive reference values
at the observations. The competitor can have zero density. The probability
bound applies to each fixed nonnegative integrable function separately.
-/

public section

open MeasureTheory ProbabilityTheory Real

namespace Asymptotics

variable {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
  {ν : Measure X} {P : Measure Ω} [IsProbabilityMeasure P]

theorem affinity_test_slack (s : IIDSample P ν) {g : X → ℝ}
    (hm : Measurable g) (hi : Integrable g ν) (hn : ∀ x, 0 ≤ g x) (n : ℕ) (a : ℝ) :
    P {w | exp (-a / 2) ≤ ∏ i ∈ Finset.range n, g (s.obs i w)} ≤
      ENNReal.ofReal (exp (a / 2) * (∫ x, g x ∂ν) ^ n) := by
  let Y := fun i ↦ g ∘ s.obs i
  have hind : iIndepFun Y P := s.independent.comp (fun _ ↦ g) (fun _ ↦ hm)
  have hmeas (i) : AEMeasurable (Y i) P := hm.comp_aemeasurable (s.law i).aemeasurable
  have hprod (k : ℕ) : Integrable (∏ i ∈ Finset.range k, Y i) P ∧
      (∫ w, (∏ i ∈ Finset.range k, Y i) w ∂P) = (∫ x, g x ∂ν) ^ k := by
    induction k with
    | zero =>
      rw [Finset.range_zero, Finset.prod_empty, pow_zero]
      exact ⟨integrable_const _, by simp⟩
    | succ k ih =>
      have hk := hind.indepFun_prod_range_succ₀ hmeas k
      have hik : Integrable (Y k) P := (s.law k).integrable_comp hi
      rw [Finset.prod_range_succ, pow_succ]
      refine ⟨hk.integrable_mul ih.1 hik, ?_⟩
      rw [hk.integral_mul_eq_mul_integral ih.1.aestronglyMeasurable hik.aestronglyMeasurable,
        ih.2, (s.law k).integral_comp hi.aestronglyMeasurable]
  have hnon : 0 ≤ᵐ[P] ∏ i ∈ Finset.range n, Y i := by
    refine ae_of_all _ fun w ↦ ?_
    rw [Finset.prod_apply]
    exact Finset.prod_nonneg fun i _ ↦ hn (s.obs i w)
  have h := mul_meas_ge_le_integral_of_nonneg hnon (hprod n).1 (exp (-a / 2))
  rw [(hprod n).2, neg_div, exp_neg, inv_mul_le_iff₀ (exp_pos _)] at h
  have h' := ENNReal.ofReal_le_ofReal h
  rw [measureReal_def, ENNReal.ofReal_toReal (measure_ne_top _ _)] at h'
  simpa only [Finset.prod_apply, Y, Function.comp_apply, neg_div, exp_neg] using h'

/-- The one-nat comparison used to localize near maximizers. -/
theorem affinity_test (s : IIDSample P ν) {g : X → ℝ}
    (hm : Measurable g) (hi : Integrable g ν) (hn : ∀ x, 0 ≤ g x) (n : ℕ) :
    P {w | exp (-(1 : ℝ) / 2) ≤ ∏ i ∈ Finset.range n, g (s.obs i w)} ≤
      ENNReal.ofReal (exp (1 / 2) * (∫ x, g x ∂ν) ^ n) :=
  affinity_test_slack s hm hi hn n 1

theorem affinity_product_slack {ι : Type*} (I : Finset ι) {t f : ι → ℝ} {a : ℝ}
    (ht : ∀ i ∈ I, 0 < t i) (hf : ∀ i ∈ I, 0 ≤ f i)
    (h : (∑ i ∈ I, (log (t i) : EReal)) ≤
      (∑ i ∈ I, if f i = 0 then ⊥ else (log (f i) : EReal)) + (a : EReal)) :
    exp (-a / 2) ≤ ∏ i ∈ I, Real.sqrt (f i / t i) := by
  classical
  have hcoe (u : ι → ℝ) : (∑ i ∈ I, (u i : EReal)) = ((∑ i ∈ I, u i : ℝ) : EReal) :=
    (map_sum Real.toERealAddHom u I).symm
  rw [hcoe] at h
  have hp (i) (hi : i ∈ I) : 0 < f i := by
    refine lt_of_le_of_ne (hf i hi) ?_
    intro he
    rw [← Finset.add_sum_erase _ (fun j ↦ if f j = 0 then ⊥ else (log (f j) : EReal)) hi,
      ite_eq_left he.symm, EReal.bot_add, EReal.bot_add] at h
    exact (EReal.bot_lt_coe _).not_ge h
  have he : (∑ i ∈ I, if f i = 0 then ⊥ else (log (f i) : EReal)) =
      ∑ i ∈ I, (log (f i) : EReal) :=
    Finset.sum_congr rfl fun i hi ↦ ite_eq_right (hp i hi).ne'
  rw [he, hcoe, ← EReal.coe_add, EReal.coe_le_coe_iff] at h
  have hr (i) (hi : i ∈ I) : 0 < Real.sqrt (f i / t i) :=
    Real.sqrt_pos.mpr (div_pos (hp i hi) (ht i hi))
  apply (Real.le_log_iff_exp_le (Finset.prod_pos hr)).mp
  rw [Real.log_prod (fun i hi ↦ (hr i hi).ne')]
  have hl : (∑ i ∈ I, log (Real.sqrt (f i / t i))) =
      ∑ i ∈ I, (log (f i) - log (t i)) / 2 := by
    apply Finset.sum_congr rfl
    intro i hi
    rw [Real.log_sqrt (div_nonneg (hf i hi) (ht i hi).le),
      Real.log_div (hp i hi).ne' (ht i hi).ne']
  rw [hl, ← Finset.sum_div, Finset.sum_sub_distrib]
  linarith

theorem affinity_product_ge_one {ι : Type*} (I : Finset ι) {t f : ι → ℝ}
    (ht : ∀ i ∈ I, 0 < t i) (hf : ∀ i ∈ I, 0 ≤ f i)
    (h : (∑ i ∈ I, (log (t i) : EReal)) ≤
      (∑ i ∈ I, if f i = 0 then ⊥ else (log (f i) : EReal)) + (1 : EReal)) :
    exp (-(1 : ℝ) / 2) ≤ ∏ i ∈ I, Real.sqrt (f i / t i) :=
  affinity_product_slack I (a := 1) ht hf (by simpa only [EReal.coe_one] using h)

end Asymptotics
end
