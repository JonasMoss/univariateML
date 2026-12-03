module

public import Asymptotics.Inference.Pivot
public import Asymptotics.Endpoint.TriangFit
public import Asymptotics.Endpoint.PowerBetaGaussian

set_option linter.style.header false

public section
open Filter Set Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Endpoint.Triang
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Param}

/-- Three marginal pointwise Wald coverages of triangular global MLEs.
The endpoints have the critical rate and the mode has the ordinary rate. -/
theorem global_wald_coverage (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |(m.estimate n ω).1 - p.1| ≤
      z * Real.sqrt (((m.estimate n ω).2.1-(m.estimate n ω).1)*
        ((m.estimate n ω).2.2-(m.estimate n ω).1)) / rate n})
      atTop (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) ∧
    Tendsto (fun n ↦ P.real {ω | |(m.estimate n ω).2.1 - p.2.1| ≤
      z * Real.sqrt (((m.estimate n ω).2.1-(m.estimate n ω).1)*
        ((m.estimate n ω).2.1-(m.estimate n ω).2.2)) / rate n})
      atTop (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) ∧
    Tendsto (fun n ↦ P.real {ω | |(m.estimate n ω).2.2 - p.2.2| ≤
      z * Real.sqrt (((m.estimate n ω).2.2-(m.estimate n ω).1)*
        ((m.estimate n ω).2.1-(m.estimate n ω).2.2)) / Real.sqrt (n:ℝ)})
      atTop (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) := by
  let va (q : Param) := (q.2.1-q.1)*(q.2.2-q.1)
  let vb (q : Param) := (q.2.1-q.1)*(q.2.1-q.2.2)
  let vc (q : Param) := (q.2.2-q.1)*(q.2.1-q.2.2)
  have hva : 0 < va p := mul_pos (sub_pos.mpr (ha.trans hb)) (sub_pos.mpr ha)
  have hvb : 0 < vb p := mul_pos (sub_pos.mpr (ha.trans hb)) (sub_pos.mpr hb)
  have hvc : 0 < vc p := mul_pos (sub_pos.mpr ha) (sub_pos.mpr hb)
  have hCa : Continuous va := by unfold va; fun_prop
  have hCb : Continuous vb := by unfold vb; fun_prop
  have hCc : Continuous vc := by unfold vc; fun_prop
  have hcons := global_consistency ha hb s m hm
  have h := global_limit ha hb s m hm
  have hra : ∀ᶠ n in atTop, 0 < rate n := by
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have h' : (1:ℝ) < n := by exact_mod_cast hn
    exact Real.sqrt_pos.mpr (mul_pos (by linarith) (Real.log_pos h'))
  have hrc : ∀ᶠ n : ℕ in atTop, 0 < Real.sqrt (n:ℝ) :=
    (eventually_gt_atTop (0:ℕ)).mono fun n hn ↦ Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hla : TendstoInDistribution (fun n ω ↦ rate n*((m.estimate n ω).1-p.1))
      atTop id (fun _ ↦ P) (gaussianReal 0 (va p).toNNReal) := by
    have hp := h.continuous_comp (g := fun q : Param ↦ q.1) continuous_fst
    have he : (limitLaw p).map Prod.fst = gaussianReal 0 (va p).toNNReal := by
      rw [limitLaw, Measure.map_fst_prod, measure_univ, one_smul]
      congr 2
      unfold leftSlope va
      field_simp
    refine ⟨hp.forall_aemeasurable,aemeasurable_id,?_⟩
    simpa only [Function.comp_def, id_eq, Measure.map_id, he, scaledError] using hp.tendsto
  have hlb : TendstoInDistribution (fun n ω ↦ rate n*((m.estimate n ω).2.1-p.2.1))
      atTop id (fun _ ↦ P) (gaussianReal 0 (vb p).toNNReal) := by
    have hp := h.continuous_comp (g := fun q : Param ↦ q.2.1) (by fun_prop)
    have he : (limitLaw p).map (fun q : Param ↦ q.2.1) = gaussianReal 0 (vb p).toNNReal := by
      change (limitLaw p).map (Prod.fst ∘ Prod.snd) = _
      rw [← Measure.map_map (by fun_prop) (by fun_prop), limitLaw, Measure.map_snd_prod,
        measure_univ, one_smul, Measure.map_fst_prod, measure_univ, one_smul]
      congr 2
      unfold rightSlope vb
      field_simp
    refine ⟨hp.forall_aemeasurable,aemeasurable_id,?_⟩
    simpa only [Function.comp_def, id_eq, Measure.map_id, he, scaledError] using hp.tendsto
  have hlc : TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ)*((m.estimate n ω).2.2-p.2.2))
      atTop id (fun _ ↦ P) (gaussianReal 0 (vc p).toNNReal) := by
    have hp := h.continuous_comp (g := fun q : Param ↦ q.2.2) (by fun_prop)
    have he : (limitLaw p).map (fun q : Param ↦ q.2.2) = gaussianReal 0 (vc p).toNNReal := by
      change (limitLaw p).map (Prod.snd ∘ Prod.snd) = _
      rw [← Measure.map_map (by fun_prop) (by fun_prop), limitLaw, Measure.map_snd_prod,
        measure_univ, one_smul, Measure.map_snd_prod, measure_univ, one_smul]
    refine ⟨hp.forall_aemeasurable,aemeasurable_id,?_⟩
    simpa only [Function.comp_def, id_eq, Measure.map_id, he, scaledError] using hp.tendsto
  exact ⟨Inference.scalar_wald hva hra hla (consistent_map hcons hCa.continuousAt)
      (fun n ↦ (hCa.measurable.comp (m.measurable_estimate n)).aemeasurable) hz,
    Inference.scalar_wald hvb hra hlb (consistent_map hcons hCb.continuousAt)
      (fun n ↦ (hCb.measurable.comp (m.measurable_estimate n)).aemeasurable) hz,
    Inference.scalar_wald hvc hrc hlc (consistent_map hcons hCc.continuousAt)
      (fun n ↦ (hCc.measurable.comp (m.measurable_estimate n)).aemeasurable) hz⟩

end Asymptotics.Endpoint.Triang

namespace Asymptotics.Endpoint
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Known shape power-beta above the critical shape. -/
theorem powerBeta_regular_wald {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω))
    {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |B.estimate n ω-1| ≤
      z*Real.sqrt ((α-2)/α) / regularRate n}) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) := by
  apply Inference.scalar_wald (v := (α-2)/α) (V := fun _ _ ↦ (α-2)/α)
    (div_pos (sub_pos.mpr hα) (by linarith))
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  · exact powerBeta_regular_mle_limit hα s B hB
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [hε.not_ge]
  · exact fun _ ↦ aemeasurable_const
  · exact hz

/-- Known critical shape power-beta. No shape or rate plug-in is needed. -/
theorem powerBeta_critical_wald
    (s : IIDSample P (powerBetaLaw 2)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood 2 (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω))
    {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |B.estimate n ω-1| ≤
      z*Real.sqrt 1 / criticalRate n}) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) := by
  apply Inference.scalar_wald (v := 1) (V := fun _ _ ↦ 1) one_pos
  · filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have h' : (1:ℝ) < n := by exact_mod_cast hn
    exact Real.sqrt_pos.mpr (mul_pos (by linarith) (Real.log_pos h'))
  · simpa using powerBeta_critical_mle_limit s B hB
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [hε.not_ge]
  · exact fun _ ↦ aemeasurable_const
  · exact hz

end Asymptotics.Endpoint
end
