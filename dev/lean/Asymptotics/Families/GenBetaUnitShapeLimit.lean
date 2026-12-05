module

public import Asymptotics.Families.GenBetaSingularRidge
import all UnivariateML.Family.Endpoint2GeneralizedBeta

set_option linter.style.header false
set_option maxHeartbeats 400000

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.GenBetaUnitShapeLimit
open UnivariateML.Endpoint2GeneralizedBeta Asymptotics.Threshold GenBetaSingularRidge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

@[expose] noncomputable def L (b x : ℝ) (u : ℝ × ℝ) : ℝ :=
  log u.2 - log x - UnivariateML.Beta.logBeta (u.1,1) +
    u.1 * log ((x/b)^u.2)

@[expose] def productEstimate (m : EstimatorSequence Ω (ℝ × ℝ)) : EstimatorSequence Ω ℝ :=
  ⟨fun n w ↦ (m.estimate n w).1*(m.estimate n w).2,
    fun n ↦ (m.measurable_estimate n).fst.mul (m.measurable_estimate n).snd⟩

theorem sample_eq {b r : ℝ} (s : IIDSample P (powerLaw b r)) (n : ℕ) (w : Ω) (u : ℝ × ℝ) :
    sampleLogLikelihood s (L b) n w u = logLik (fun i : Fin n ↦ s.obs i w) b u.1 1 u.2 := by
  rw [sampleLogLikelihood_eq_fin]
  simp [finLogLikelihood,logLik,L,unitData]

theorem quotient_limit {b r : ℝ} (hb : 0 < b) (hr : 0 < r)
    (s : IIDSample P (powerLaw b r)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability s (L b) UnivariateML.Beta.domain m) :
    Consistent P (productEstimate m).estimate r ∧
    TendstoInDistribution (rootNError (productEstimate m).estimate r)
      atTop id (fun _ ↦ P) (gaussianReal 0 (r^2).toNNReal) := by
  have hlocal := held_rate_argmax hb hr s
  have hlimit := held_rate_limit hb hr s
  have herror : TendstoInMeasure P (fun n w ↦
      rootNError (productEstimate m).estimate r n w -
      rootNError (heldRate hb s) r n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono_ae
    filter_upwards [hlocal] with w hw
    intro he hf
    have h := (hw n hn (m.estimate n w) hf.1).mp (by
      intro u hu
      change logLik (fun i : Fin n ↦ s.obs i w) b u.1 1 u.2 ≤ logLik (fun i : Fin n ↦ s.obs i w) b (m.estimate n w).1 1 (m.estimate n w).2
      rw [← sample_eq s n w u, ← sample_eq s n w (m.estimate n w)]
      exact hf.2 hu)
    change (productEstimate m).estimate n w = heldRate hb s n w at h
    rw [show rootNError (productEstimate m).estimate r n w =
        rootNError (heldRate hb s) r n w by simp only [rootNError,h],
      sub_self, sub_zero, norm_zero] at he
    exact hε.not_ge he
  have hmeas (n : ℕ) : AEMeasurable (rootNError (productEstimate m).estimate r n) P :=
    by unfold rootNError; exact (((productEstimate m).measurable_estimate n).sub_const r).const_mul _ |>.aemeasurable
  have h := limit_of_sub_tendstoInMeasure hlimit hmeas herror
  exact ⟨consistent_of_rootN_limit h,h⟩

end Asymptotics.GenBetaUnitShapeLimit
end
