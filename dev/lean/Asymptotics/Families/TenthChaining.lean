module

public import Asymptotics.Chaining.Equicontinuity
public import Asymptotics.Families.TenthMoment
public import Asymptotics.Chaining.FourthMoment
public import Mathlib.Analysis.InnerProductSpace.PiL2
public import Mathlib.MeasureTheory.Integral.Lebesgue.Markov

set_option linter.style.header false

/-! # Tenth moments for a Hölder empirical process

A one-half Hölder bound in L¹⁰ gives a fifth power of the parameter
distance, sufficient for Kolmogorov chaining in dimension four.

## Deviations

The continuity conclusion additionally requires continuous paths
for each individual observation.
-/

public section

open Set Metric MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

section Empirical

variable {Ω X T : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [MetricSpace T]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- The constant is the product of the sum bound and the centering bound. -/
theorem empiricalProcess_kolmogorov_ten (sample : IIDSample P ν) (f : T → X → ℝ)
    (hf : ∀ t, Measurable (f t)) (h10 : ∀ t, MemLp (f t) 10 ν) (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x) ^ 10 ∂ν) ≤ (L : ℝ) ^ 10 * dist s t ^ 5)
    (n : ℕ) : IsAEKolmogorovProcess (empiricalProcess sample f n) P 10 5 (2 ^ 61 * L ^ 10) := by
  let G := empiricalProcess sample f n
  have hm (t : T) : AEMeasurable (G t) P := by
    have h : Measurable (fun x ↦ f t x - ∫ y, f t y ∂ν) := (hf t).sub_const _
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ h.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (Real.sqrt (n : ℝ))⁻¹
  let Y (t : T) := (hm t).mk (G t)
  have hY (t : T) : G t =ᵐ[P] Y t := (hm t).ae_eq_mk
  refine ⟨Y, IsKolmogorovProcess.mk_of_secondCountableTopology
    (fun t ↦ (hm t).measurable_mk) ?_ (by norm_num) (by norm_num), hY⟩
  intro s t
  let u (x : X) := f s x - f t x
  let v (x : X) := u x - ∫ y, u y ∂ν
  have hu : MemLp u 10 ν := (h10 s).sub (h10 t)
  have hv : MemLp v 10 ν := hu.sub (memLp_const _)
  have hvm : Measurable v := ((hf s).sub (hf t)).sub_const _
  have hzero : ∫ x, v x ∂ν = 0 := by
    rw [show v = (fun x ↦ u x - ∫ y, u y ∂ν) from rfl,
      integral_sub (hu.integrable (by norm_num)) (integrable_const _), integral_const]
    simp
  have heq (w : Ω) : G s w - G t w = normalizedScore sample v n w := by
    have hi := integral_sub ((h10 s).integrable (by norm_num)) ((h10 t).integrable (by norm_num))
    simp only [G, empiricalProcess, normalizedScore, smul_eq_mul, ← mul_sub,
      ← Finset.sum_sub_distrib]
    congr 1
    apply Finset.sum_congr rfl
    intro i _
    dsimp [v, u]
    rw [hi]
    ring
  have hnorm : MemLp (normalizedScore sample v n) 10 P := by
    have hsum := (memLp_finsetSum (Finset.range n) (fun i _ ↦
      (show MemLp v 10 (P.map (sample.obs i)) by rw [(sample.law i).map_eq]; exact hv).comp_of_map
        (sample.law i).aemeasurable)).const_smul (Real.sqrt (n : ℝ))⁻¹
    exact hsum
  have hi := integrable_pow_of_ten hnorm 10 (by decide)
  have hlin : (∫⁻ w, edist (G s w) (G t w) ^ (10 : ℝ) ∂P) =
      ENNReal.ofReal (∫ w, (normalizedScore sample v n w) ^ 10 ∂P) := by
    rw [ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun w ↦ by positivity)]
    apply lintegral_congr
    intro w
    rw [edist_dist, dist_eq_norm, heq, ENNReal.rpow_ofNat,
      ← ENNReal.ofReal_pow (norm_nonneg _), Real.norm_eq_abs, ← abs_pow]
    norm_num [abs_of_nonneg (show 0 ≤ normalizedScore sample v n w ^ 10 by positivity)]
  calc
    _ = ∫⁻ w, edist (G s w) (G t w) ^ (10 : ℝ) ∂P := by
      apply lintegral_congr_ae
      filter_upwards [hY s, hY t] with w hs ht
      rw [hs, ht]
    _ = _ := hlin
    _ ≤ ENNReal.ofReal (2 ^ 61 * (L : ℝ) ^ 10 * dist s t ^ 5) := by
      apply ENNReal.ofReal_le_ofReal
      have h₁ := iid_normalized_tenthMoment_le sample hvm hv hzero n
      have h₂ := centered_tenthMoment_le hu
      have h₃ := hLip s t
      change (∫ w, (normalizedScore sample v n w) ^ 10 ∂P) ≤ _
      change (∫ x, v x ^ 10 ∂ν) ≤ _ at h₂
      linarith
    _ = _ := by
      rw [edist_dist, ENNReal.rpow_ofNat, ← ENNReal.ofReal_pow dist_nonneg,
        ENNReal.ofReal_mul (by positivity : 0 ≤ 2 ^ 61 * (L : ℝ) ^ 10)]
      congr 1
      simp [ENNReal.ofReal_mul, ENNReal.ofReal_pow]

omit [IsProbabilityMeasure P] in
/-- The mean is also one-half Hölder. -/
theorem empiricalProcess_continuous_ten (sample : IIDSample P ν) (f : T → X → ℝ)
    (h10 : ∀ t, MemLp (f t) 10 ν) (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x) ^ 10 ∂ν) ≤ (L : ℝ) ^ 10 * dist s t ^ 5)
    (hpath : ∀ x, Continuous (fun t ↦ f t x)) (n : ℕ) (w : Ω) :
    Continuous (fun t ↦ empiricalProcess sample f n t w) := by
  have hb (s t : T) : dist (∫ x, f s x ∂ν) (∫ x, f t x ∂ν) ≤
      (L : ℝ) * Real.sqrt (dist s t) := by
    let u (x : X) := f s x - f t x
    have hu : MemLp u 10 ν := (h10 s).sub (h10 t)
    have hj : (∫ x, u x ∂ν) ^ 10 ≤ ∫ x, u x ^ 10 ∂ν :=
      (show ConvexOn ℝ Set.univ (fun x : ℝ ↦ x ^ 10) from
        (show Even (10 : ℕ) by decide).convexOn_pow).map_integral_le
        (continuous_pow 10).continuousOn isClosed_univ (by simp)
        (hu.integrable (by norm_num)) (integrable_pow_of_ten hu 10 (by decide))
    rw [dist_eq_norm, Real.norm_eq_abs, ← integral_sub
      ((h10 s).integrable (by norm_num)) ((h10 t).integrable (by norm_num))]
    apply (pow_le_pow_iff_left₀ (abs_nonneg _) (by positivity) (by decide : (10 : ℕ) ≠ 0)).mp
    rw [mul_pow, show Real.sqrt (dist s t) ^ 10 = dist s t ^ 5 by
      rw [show (10 : ℕ) = 2 * 5 by decide, pow_mul, Real.sq_sqrt dist_nonneg],
      ← abs_pow, abs_of_nonneg (by positivity)]
    exact hj.trans (hLip s t)
  have hm : Continuous (fun t ↦ ∫ x, f t x ∂ν) := by
    apply continuous_iff_continuousAt.mpr
    intro s
    rw [ContinuousAt, tendsto_iff_dist_tendsto_zero]
    refine squeeze_zero (fun _ ↦ dist_nonneg) (fun t ↦ hb t s) ?_
    have hc : Continuous (fun t ↦ (L : ℝ) * Real.sqrt (dist t s)) := by fun_prop
    simpa using (hc.tendsto s)
  unfold empiricalProcess normalizedScore
  simp only [smul_eq_mul]
  apply Continuous.mul continuous_const
  exact continuous_finsetSum _ (fun i _ ↦ (hpath (sample.obs i w)).sub hm)

end Empirical
end Asymptotics.Chaining
end
