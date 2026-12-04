module

public import Asymptotics.Endpoint.GPDHeld
import all Asymptotics.Endpoint.GPDHeld

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Endpoint.GPDJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Regular fixed negative shape, in the unit endpoint chart. -/
theorem heldShape_regular_limit {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hm : HeldShapeFits s B) :
    TendstoInDistribution (fun n ω ↦ regularRate n * (B.estimate n ω - 1))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((α-2)/α).toNNReal) :=
  powerBeta_regular_mle_limit hα s B (heldShape_powerBeta (by linarith) s B hm)

/-- Transfer to the reported scale sigma = endpoint / alpha. -/
theorem heldShape_regular_scale {c α : ℝ} (hc : 0 < c) (hα : 2 < α)
    (s : IIDSample P (scaledTruthLaw c α)) (B : EstimatorSequence Ω ℝ)
    (hm : ScaledHeldShapeFits s B) :
    Consistent P (fun n ω ↦ B.estimate n ω / α) (c/α) ∧
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt n * (B.estimate n ω / α - c/α))
      atTop (fun z : ℝ ↦ (c/α)*z) (fun _ ↦ P)
      (gaussianReal 0 ((α-2)/α).toNNReal) := by
  have h := heldShape_regular_limit hα (normalizeSample hc s) (normalizedEndpoint c B)
    (normalized_heldShape hc s B hm)
  have hdist : TendstoInDistribution
      (fun (n : ℕ) ω ↦ Real.sqrt n * (B.estimate n ω / α-c/α))
      atTop (fun z : ℝ ↦ (c/α)*z) (fun _ ↦ P)
      (gaussianReal 0 ((α-2)/α).toNNReal) := by
    refine (h.continuous_comp (g := fun z : ℝ ↦ (c/α)*z)
      (continuous_const.mul continuous_id)).congr
      (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    change (c/α)*(Real.sqrt n*(B.estimate n ω/c-1)) = Real.sqrt n*(B.estimate n ω/α-c/α)
    field_simp [hc.ne',show α ≠ 0 by linarith]
    <;> ring
  let M : EstimatorSequence Ω ℝ :=
    ⟨fun n ω ↦ B.estimate n ω/α,fun n ↦ (B.measurable_estimate n).div_const α⟩
  exact ⟨consistent_of_rootN_limit (m := M) hdist,hdist⟩

end Asymptotics.Endpoint.GPDJoint
