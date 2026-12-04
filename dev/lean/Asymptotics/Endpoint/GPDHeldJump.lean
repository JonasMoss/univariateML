module
public import Asymptotics.Endpoint.GPDJoint
public import UnivariateML.Family.LocScaleGPD
public import Asymptotics.Threshold.Extreme
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.Endpoint.GPDJoint

/-- Exact CDF on the normalized GPD's lower tail. -/
theorem lower_tail_cdf {α t : ℝ} (hα : 1 < α) (ht : 0 < t) (ht1 : t < 1) :
    cdf (powerBetaLaw α) t = 1-(1-t)^α := by
  let := powerBetaLaw_probability (show 0 < α by linarith)
  have he : (fun d : ℝ ↦ 1-d) ⁻¹' Ioi t = Iio (1-t) := by
    ext d
    simp only [mem_preimage,mem_Ioi,mem_Iio]
    constructor <;> intro h <;> linarith
  have hh : (powerBetaLaw α).real (Ioi t) = (1-t)^α := by
    rw [powerBetaLaw,measureReal_def,Measure.map_apply (by fun_prop) measurableSet_Ioi,
      he,← measureReal_def]
    exact distanceLaw_tail (by linarith) (by linarith) (by linarith)
  rw [cdf_eq_real, ← compl_Ioi, measureReal_compl measurableSet_Ioi, probReal_univ, hh]

/-- The sample minimum at normalized negative-shape GPD truth has an
exponential jump limit. No estimator consistency assumption is required. -/
theorem sample_min_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) :
    let := isProbabilityMeasure_expMeasure (show 0 < α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*Threshold.sampleMin s n ω)
      atTop id (fun _ ↦ P) (expMeasure α) := by
  let := powerBetaLaw_probability (show 0 < α by linarith)
  have hlin : HasDerivAt (fun t : ℝ ↦ 1-t) (-1) 0 := by
    simpa [Pi.sub_def, id] using (hasDerivAt_const (0:ℝ) (1:ℝ)).sub (hasDerivAt_id (0:ℝ))
  have hd : HasDerivAt (fun t : ℝ ↦ 1-(1-t)^α) α 0 := by
    have hpow : HasDerivAt (fun x : ℝ ↦ x^α) (α * 1^(α-1)) ((fun t : ℝ ↦ 1-t) 0) := by
      simpa using Real.hasDerivAt_rpow_const (x := (1:ℝ)) (p := α) (Or.inl one_ne_zero)
    have h := hpow.comp 0 hlin
    simpa [Function.comp_def, Pi.sub_def] using (hasDerivAt_const (0:ℝ) (1:ℝ)).sub h
  have hSlope : Tendsto (fun t : ℝ ↦ cdf (powerBetaLaw α) (0+t)/t) (𝓝[>] 0) (𝓝 α) := by
    apply hd.tendsto_slope_zero_right.congr'
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)), eventually_nhdsWithin_of_eventually_nhds
      (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))] with t ht ht1
    simp [lower_tail_cdf hα ht ht1,smul_eq_mul,div_eq_mul_inv,mul_comm]
  simpa using Threshold.lower_endpoint_limit s (θ:=0) (show 0 < α by linarith) hSlope

/-- Any feasible nonuniform finite-log maximizing threshold equals an
observed minimum, without assuming that the other coordinates are held. -/
theorem nonuniform_threshold_eq_min {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ ξ μ M : ℝ} (hξ : ξ ≠ -1)
    (hfit : ξ ∈ UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-μ) σ)
    (hM : ∀ i, M ≤ x i) (hobs : ∃ i, M = x i)
    (hm : ∀ q, ξ ∈ UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-q) σ →
      UnivariateML.GPD.logLik (fun i ↦ x i-q) σ ξ ≤
        UnivariateML.GPD.logLik (fun i ↦ x i-μ) σ ξ) :
    μ = M := by
  obtain ⟨i,hi⟩ := hobs
  have hh : μ ≤ M := by
    rw [hi]
    exact sub_nonneg.mp (hfit.2.2 i).1
  by_contra hne
  have hlt := hh.lt_of_ne hne
  obtain ⟨hs,hbetter⟩ := UnivariateML.LocScaleGPD.nonuniform_location_strict hn x hξ hfit hM hlt
  exact hbetter.not_ge (hm M hs)

end Asymptotics.Endpoint.GPDJoint
end
