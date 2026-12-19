module

public import Asymptotics.Families.GB2CubicJoint

set_option linter.style.header false

/-! # The profiled width and gain jointly with the regular score

Profiling changes the likelihood path by a uniformly negligible error
while keeping the regular score fixed. The compact winner theorem
then carries the full score along with the selected width and gain.

## Deviations

The regular vector in the report is the score at truth. Identification
of an unrestricted fitted regular vector still needs localization.
-/

public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B T : ℝ}

theorem refit_vector (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (s : IIDSample P (law A B)) {K : ℕ → Search} (hK : LocalSearch K A B T) :
    ∃ Q : ProbabilityMeasure Paths, Marginals A B T Q ∧
      TendstoInDistribution
        (fun n ω ↦ (refit s hT K n ω, normalizedScore s (score A B) n ω))
        atTop (fun z : Paths × Triple ↦ (z.1 + driftPath A B T, z.2)) (fun _ ↦ P)
        ((Q : Measure Paths).prod
          (multivariateGaussian 0 (fixedInformation (sharpModel A B)))) := by
  obtain ⟨Q, hm, h⟩ := joint_limit hA hB hT s
  let N := multivariateGaussian 0 (fixedInformation (sharpModel A B))
  let F (f : Paths) := f + driftPath A B T
  have hf : Measurable F := (continuous_id.add continuous_const).measurable
  have hh : TendstoInDistribution
      (fun n ω ↦ (likelihood hA hB hT s n ω, normalizedScore s (score A B) n ω))
      atTop (Prod.map F id) (fun _ ↦ P) ((Q : Measure Paths).prod N) := by
    refine ⟨h.forall_aemeasurable, (hf.prodMap measurable_id).aemeasurable, ?_⟩
    have he : (⟨((Q : Measure Paths).prod N).map (Prod.map F id), by
        let := (hf.prodMap measurable_id).aemeasurable (μ := (Q : Measure Paths).prod N)
        infer_instance⟩ : ProbabilityMeasure (Paths × Triple)) =
        ⟨(((Q : Measure Paths).map F).prod N).map id, by
          let := hf.aemeasurable (μ := (Q : Measure Paths))
          infer_instance⟩ := by
      apply Subtype.ext
      simp only [← Measure.map_prod_map _ _ hf measurable_id,
        Measure.map_id]
    rw [he]
    exact h.tendsto
  refine ⟨Q, hm, limit_of_sub_tendstoInMeasure hh (fun n ↦
    (profiled_meas s hT (K n) n).prodMk (measurable_snd.comp_aemeasurable
      (h.forall_aemeasurable n))) ?_⟩
  apply tendstoInMeasure_iff_dist.mpr
  intro ε hε
  simpa only [dist_zero_right, Prod.norm_def, Prod.fst_sub, Prod.snd_sub,
    sub_self, norm_zero, max_eq_left (norm_nonneg _)] using
    tendstoInMeasure_iff_dist.mp (refit_error hA hB hT s hK) ε hε

theorem joint_winner (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (s : IIDSample P (law A B)) {K : ℕ → Search} (hK : LocalSearch K A B T) :
    let L := refit s hT K
    ∃ Q : ProbabilityMeasure Paths, Marginals A B T Q ∧
      ∀ a : ℕ → Ω → Window, (∀ n, AEMeasurable (a n) P) →
        Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (L n ω) univ (a n ω)}) atTop (𝓝 0) →
        TendstoInDistribution (fun n ω ↦
          (outcome T (L n ω) (a n ω), normalizedScore s (score A B) n ω))
          atTop (fun z : Paths × Triple ↦ (solution A B T z.1,z.2)) (fun _ ↦ P)
          ((Q : Measure Paths).prod
            (multivariateGaussian 0 (fixedInformation (sharpModel A B)))) := by
  intro L
  obtain ⟨Q, hm, h⟩ := refit_vector hA hB hT s hK
  refine ⟨Q, hm, ?_⟩
  intro a ha hmax
  let R (z : (Paths × Triple) × Window) := (outcome T z.1.1 z.2,z.1.2)
  have hc : Continuous R := ((outcome_continuous T).comp
    (continuous_fst.fst.prodMk continuous_snd)).prodMk continuous_fst.snd
  have hdiag := h.continuous_comp (g := fun z : Paths × Triple ↦ (z,z.1))
    (by fun_prop)
  apply compact_winner_report hc hdiag
  · exact fun n ↦ hc.measurable.comp_aemeasurable ((h.forall_aemeasurable n).prodMk (ha n))
  · exact hc.measurable.comp_aemeasurable (h.aemeasurable_limit.prodMk
      (best_measurable.comp_aemeasurable (measurable_fst.comp_aemeasurable h.aemeasurable_limit)))
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmax
      (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    exact fun ω h' hw ↦ h' ⟨a n ω,hw,rfl⟩
  · filter_upwards [Measure.quasiMeasurePreserving_fst.ae
      (hm.unique hA hB hT (driftPath A B T))] with z hz t ht
    rw [hz _ _ ht (best_max _)]
    rfl

end Asymptotics.GB2Cubic
end
