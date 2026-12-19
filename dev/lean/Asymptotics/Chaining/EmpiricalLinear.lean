module
public import Asymptotics.Chaining.Equicontinuity
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Chaining
variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
noncomputable def centeredSum (sample : IIDSample P ν) (f : X → ℝ) (n : ℕ) (w : Ω) :=
  empiricalProcess sample (fun _ : Unit ↦ f) n () w

theorem centeredSum_empirical {T : Type*} (sample : IIDSample P ν) (f : T → X → ℝ) (n : ℕ) (t : T) (w : Ω) :
    centeredSum sample (f t) n w=empiricalProcess sample f n t w := rfl

theorem centeredSum_add (sample : IIDSample P ν) {f g : X → ℝ}
    (hf : Integrable f ν) (hg : Integrable g ν) (n : ℕ) (w : Ω) :
    centeredSum sample (fun x ↦ f x+g x) n w=
      centeredSum sample f n w+centeredSum sample g n w := by
  unfold centeredSum empiricalProcess normalizedScore
  rw [integral_add hf hg]
  simp only [smul_eq_mul,← mul_add,← Finset.sum_add_distrib]
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  ring

theorem centeredSum_mul (sample : IIDSample P ν) (a : ℝ) (f : X → ℝ) (n : ℕ) (w : Ω) :
    centeredSum sample (fun x ↦ a*f x) n w=a*centeredSum sample f n w := by
  unfold centeredSum empiricalProcess normalizedScore
  rw [integral_const_mul]
  simp only [smul_eq_mul]
  have he (x : X) : a*f x-a*(∫ y,f y ∂ν)=a*(f x-∫ y,f y ∂ν) := by ring
  simp_rw [he,← Finset.mul_sum]
  ring

theorem centeredSum_const (sample : IIDSample P ν) (a : ℝ) (n : ℕ) (w : Ω) :
    centeredSum sample (fun _ ↦ a) n w=0 := by
  simp [centeredSum,empiricalProcess,normalizedScore]

theorem centeredSum_tail (sample : IIDSample P ν) {f : X → ℝ} (hf : Measurable f)
    (hLp : MemLp f 2 ν) (n : ℕ) {a : ℝ} (ha : 0<a) :
    P {w | a≤|centeredSum sample f n w|}≤
      ENNReal.ofReal (∫ x,f x^2 ∂ν)/ENNReal.ofReal a^2 := by
  let g (x : X) := f x-∫ y,f y ∂ν
  have hg : Measurable g := hf.sub_const _
  have hG : MemLp g 2 ν := hLp.sub (memLp_const (∫ y,f y ∂ν))
  have hzero : ∫ x,g x ∂ν=0 := by
    unfold g
    rw [integral_sub (hLp.integrable (by norm_num)) (integrable_const _),integral_const]
    simp
  have hb : (∫ w, (normalizedScore sample g n w)^2 ∂P) ≤ ∫ x, g x^2 ∂ν := by
    simpa only [sumMomentConst_two, NNReal.coe_one, one_mul] using
      iid_normalized_moment_le (p := 2) (by decide) sample hg hG hzero n
  have hbound : (∫ x,g x^2 ∂ν)≤∫ x,f x^2 ∂ν := by
    rw [← variance_of_integral_eq_zero hG.aemeasurable hzero]
    have he : Var[g;ν]=Var[f;ν] := variance_sub_const hf.aestronglyMeasurable _
    rw [he,variance_eq_sub hLp]
    simp only [Pi.pow_apply]
    linarith [sq_nonneg (∫ x,f x ∂ν)]
  have hm : AEMeasurable (centeredSum sample f n) P := by
    unfold centeredSum empiricalProcess normalizedScore
    change AEMeasurable (fun w ↦ (Real.sqrt (n:ℝ))⁻¹ • ∑ i ∈ Finset.range n, (g ∘ sample.obs i) w) P
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hg.comp_aemeasurable (sample.law i).aemeasurable).const_smul ((Real.sqrt (n:ℝ))⁻¹)
  have hsq : Integrable (fun w ↦ centeredSum sample f n w^2) P := by
    have h : MemLp (normalizedScore sample g n) 2 P := by
      unfold normalizedScore
      change MemLp (fun w ↦ (Real.sqrt (n:ℝ))⁻¹ • ∑ i ∈ Finset.range n, (g ∘ sample.obs i) w) 2 P
      exact (memLp_finsetSum (Finset.range n) (fun i _ ↦ (sample.law i).memLp_comp hG)).const_smul ((Real.sqrt (n:ℝ))⁻¹)
    exact h.integrable_sq
  calc
    _ ≤ P {w | ENNReal.ofReal a^2≤ENNReal.ofReal (centeredSum sample f n w^2)} := by
      apply measure_mono
      intro w hw
      change ENNReal.ofReal a^2≤ENNReal.ofReal (centeredSum sample f n w^2)
      rw [← ENNReal.ofReal_pow ha.le]
      apply ENNReal.ofReal_le_ofReal
      have h := pow_le_pow_left₀ ha.le hw 2
      rw [sq_abs] at h
      exact h
    _ ≤ (∫⁻ w,ENNReal.ofReal (centeredSum sample f n w^2) ∂P)/ENNReal.ofReal a^2 :=
      meas_ge_le_lintegral_div (hm.pow_const 2).ennreal_ofReal (by simp [ha]) (by finiteness)
    _ ≤ _ := by
      rw [← ofReal_integral_eq_lintegral_ofReal hsq (ae_of_all _ fun w ↦ sq_nonneg _)]
      exact ENNReal.div_le_div (ENNReal.ofReal_le_ofReal (hb.trans hbound)) le_rfl
end Asymptotics.Chaining
end
