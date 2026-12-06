module

public import Asymptotics.Inference.Variance
public import Asymptotics.Uniform.Coverage
public import Mathlib.Probability.Distributions.Gaussian.Multivariate

set_option linter.style.header false

public section

open Filter Topology MeasureTheory Set ProbabilityTheory Matrix
open scoped NNReal ENNReal Matrix.Norms.Elementwise

namespace Asymptotics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- Pointwise Wald coverage from an efficient MLE and a consistent scalar
variance estimator. The event is defined even if the variance estimate is
negative at a finite sample size (then the square root is zero). -/
theorem Efficient.wald_coordinate_coverage
    {m : ℕ → Ω → V} {p : V} {J : Matrix (Fin d) (Fin d) ℝ}
    (heff : Efficient P m p J) (i : Fin d) {v : ℕ → Ω → ℝ}
    (hv : TendstoInMeasure P v atTop (fun _ ↦ J⁻¹ i i))
    (hvm : ∀ n, AEMeasurable (v n) P) {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |m n ω i - p i| ≤ z * Real.sqrt (v n ω / n)}) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) := by
  let σ := J⁻¹ i i
  have hpos : 0 < σ := (Matrix.posDef_inv_iff.mpr heff.1).diag_pos
  let Q := multivariateGaussian (0 : V) J⁻¹
  have hE : TendstoInDistribution (rootNError m p) atTop id (fun _ ↦ P) Q := heff.2
  let f (u : V × ℝ) : ℝ := |u.1 i| - z * Real.sqrt u.2
  have hf : Continuous f := by
    unfold f
    exact ((EuclideanSpace.proj (𝕜 := ℝ) i).continuous.comp continuous_fst).abs.sub
      (continuous_const.mul (Real.continuous_sqrt.comp continuous_snd))
  have hl := hE.continuous_comp_prodMk_of_tendstoInMeasure_const hf hv hvm
  let g (x : V) : ℝ := |x i| - z * Real.sqrt σ
  have hg : Measurable g := by
    unfold g
    exact ((EuclideanSpace.proj (𝕜 := ℝ) i).continuous.abs.sub continuous_const).measurable
  let R := Q.map g
  let : IsProbabilityMeasure R :=
    (Measure.isProbabilityMeasure_map_iff hg.aemeasurable).mpr inferInstance
  have hlim : TendstoInDistribution (fun n ω ↦ f (rootNError m p n ω, v n ω)) atTop
      id (fun _ ↦ P) R := by
    refine ⟨hl.forall_aemeasurable, aemeasurable_id, ?_⟩
    simpa only [Measure.map_id, R, g, f, id_eq, σ] using hl.tendsto
  let a : V → ℝ := fun x ↦ x i / Real.sqrt σ
  have ha : Measurable a := (EuclideanSpace.proj (𝕜 := ℝ) i).continuous.measurable.div_const _
  have hamap : Q.map a = gaussianReal 0 1 := by
    have hproj : Q.map (fun x : V ↦ x i) = gaussianReal 0 σ.toNNReal := by
      have h := (measurePreserving_eval_multivariateGaussian (μ := (0 : V))
        (Matrix.posDef_inv_iff.mpr heff.1).posSemidef (i := i)).map_eq
      simpa only [PiLp.zero_apply] using h
    change Q.map ((· / Real.sqrt σ) ∘ (fun x : V ↦ x i)) = _
    rw [← Measure.map_map (by fun_prop) (by fun_prop), hproj, gaussianReal_map_div_const, zero_div]
    congr 1
    apply NNReal.eq
    simp [NNReal.coe_div, Real.coe_toNNReal _ hpos.le, Real.sq_sqrt hpos.le, hpos.ne']
  have hevent : g ⁻¹' Iic 0 = a ⁻¹' Icc (-z) z := by
    ext x
    change |x i| - z * Real.sqrt σ ≤ 0 ↔ x i / Real.sqrt σ ∈ Icc (-z) z
    rw [mem_Icc, ← abs_le, abs_div, abs_of_pos (Real.sqrt_pos.mpr hpos),
      div_le_iff₀ (Real.sqrt_pos.mpr hpos)]
    constructor <;> intro h <;> linarith
  have hR : R (frontier (Iic 0)) = 0 := by
    rw [frontier_Iic, Measure.map_apply hg (measurableSet_singleton _)]
    have hsub : g ⁻¹' {0} ⊆ a ⁻¹' {-z, z} := by
      intro x hx
      have hx' : |x i| = z * Real.sqrt σ := by
        change |x i| - z * Real.sqrt σ = 0 at hx
        linarith
      have habs : |a x| = z := by
        change |x i / Real.sqrt σ| = z
        rw [abs_div, abs_of_pos (Real.sqrt_pos.mpr hpos), hx',
          mul_div_cancel_right₀ _ (Real.sqrt_pos.mpr hpos).ne']
      have hpair : a x = z ∨ a x = -z := abs_eq_abs.mp (habs.trans (abs_of_nonneg hz).symm)
      simp [hpair, or_comm]
    apply measure_mono_null hsub
    rw [← Measure.map_apply ha (by simp), hamap]
    let := nullSingletonClass_gaussianReal (μ := 0) (v := 1) one_ne_zero
    exact Set.Countable.measure_zero (by simp) _
  have hprob : R.real (Iic 0) = (gaussianReal 0 1).real (Icc (-z) z) := by
    simp only [Measure.real, R, Measure.map_apply hg measurableSet_Iic, hevent,
      ← Measure.map_apply ha measurableSet_Icc, hamap]
  have hc := Uniform.coverage_tendsto hlim measurableSet_Iic hR
  rw [hprob] at hc
  refine hc.congr' ((eventually_gt_atTop (0 : ℕ)).mono fun n hn ↦ ?_)
  congr 1
  ext ω
  have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  change |(rootNError m p n ω) i| - z * Real.sqrt (v n ω) ≤ 0 ↔ _
  simp only [rootNError, PiLp.smul_apply, PiLp.sub_apply, smul_eq_mul, abs_mul,
    abs_of_pos hs, Set.mem_ofPred_eq]
  rw [Real.sqrt_div' _ (show 0 ≤ (n : ℝ) by positivity), ← mul_div_assoc, le_div_iff₀ hs]
  constructor <;> intro h <;> linarith


/-- Pointwise coverage of the plug-in inverse-information Wald interval. -/
theorem Efficient.plugin_wald_coordinate_coverage
    {m : EstimatorSequence Ω V} {p : V} {I : V → Matrix (Fin d) (Fin d) ℝ}
    (heff : Efficient P m.estimate p (I p)) (hI : ContinuousAt I p)
    (i : Fin d) (hIm : Measurable (fun q ↦ (I q)⁻¹ i i))
    {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |m.estimate n ω i - p i| ≤
      z * Real.sqrt ((I (m.estimate n ω))⁻¹ i i / n)}) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) := by
  have hm := consistent_of_rootN_limit (m := m) heff.2
  have hV := inverse_information_consistent hm hI heff.1
  have hc : Continuous (fun A : Matrix (Fin d) (Fin d) ℝ ↦ A i i) := by fun_prop
  have hv := consistent_map (f := fun A : Matrix (Fin d) (Fin d) ℝ ↦ A i i)
    hV hc.continuousAt
  exact heff.wald_coordinate_coverage i hv
    (fun n ↦ (hIm.comp (m.measurable_estimate n)).aemeasurable) hz

end Asymptotics
end
