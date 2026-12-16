module

public import Asymptotics.Families.TukeyExactLimit
public import Asymptotics.Families.TukeyNearLimit

set_option linter.style.header false

/-! # All-free Tukey estimator limits in the original coordinates

For a shape strictly between minus one and one half, the information
matrix gives the efficient Gaussian law. At minus one its inverse also
determines the projection direction. For exact fits the probability of
selecting the bound tends to one half.

## Deviations

The limits are pointwise and assume measurable estimator sequences.
The probability of exact contact is asserted only for exact maximizers
with probability tending to one.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Frechet (ExtendedMaximizes ExtendedNearMaximizes)

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V}

local notation "allFree" => Function.Embedding.refl (Fin 3)

private theorem full_trial : trialDomain allFree = fitDomain := by
  unfold trialDomain
  exact ite_eq_left ⟨⟨0, rfl⟩, ⟨2, rfl⟩⟩

private theorem full_chart (p : V) : slice allFree p = id := by
  funext z
  ext i
  exact Held.chart_free allFree p z i

variable (hp : p ∈ fitDomain) (hl : p 2 < 1 / 2)
  (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)

section Exact

variable (hm : ExtendedMaximizes s logE fitDomain m)

omit [IsProbabilityMeasure P] in
include hm in
private theorem full_exact :
    ExtendedMaximizes s (fun x z ↦ logE x (slice allFree p z))
      (slice allFree p ⁻¹' trialDomain allFree) m := by
  simpa only [full_trial, full_chart, id_eq, preimage_id] using hm

include hp hl hm

theorem full_interior_limit (hint : -1 < p 2) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have h := interior_exact_limit allFree (full_trial.symm ▸ hp) hl s m (full_exact s m hm)
    (fun _ _ ↦ hint)
  exact ⟨h.1, h.2.1⟩

theorem full_boundary_limit (hb : p 2 = -1) :
    OneBoundLimit P m.estimate p (EuclideanSpace.single 2 1) (information p) :=
  (boundary_exact_limit allFree (full_trial.symm ▸ hp) hl s m (full_exact s m hm)
    ⟨0, rfl⟩ hb 2 rfl).1

open scoped ENNReal in
theorem full_boundary_selection (hb : p 2 = -1) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2 = -1}) atTop (𝓝 (1 / 2)) := by
  simpa only [full_chart, id_eq] using
    boundary_selection allFree (full_trial.symm ▸ hp) hl s m (full_exact s m hm)
      ⟨0, rfl⟩ hb 2 rfl

end Exact

section Near

variable (slack : ℕ → Ω → ℝ) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
  (hm : ExtendedNearMaximizes s logE fitDomain m slack)

omit [IsProbabilityMeasure P] in
include hm in
private theorem full_near :
    ExtendedNearMaximizes s (fun x z ↦ logE x (slice allFree p z))
      (slice allFree p ⁻¹' trialDomain allFree) m slack := by
  simpa only [full_trial, full_chart, id_eq, preimage_id] using hm

include hp hl hs hm

theorem full_interior_near_limit (hint : -1 < p 2) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  interior_near_limit allFree (full_trial.symm ▸ hp) hl s m slack hs
    (full_near s m slack hm) (fun _ _ ↦ hint)

/-- Near fits have the same projected law. This does not imply exact contact. -/
theorem full_boundary_near_limit (hb : p 2 = -1) :
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (Face.project (EuclideanSpace.single 2 1)
        (Matrix.toEuclideanCLM (𝕜 := ℝ) (information p)⁻¹ (EuclideanSpace.single 2 1)))
      (fun _ ↦ P) (multivariateGaussian 0 (information p)⁻¹) :=
  boundary_near_limit allFree (full_trial.symm ▸ hp) hl s m slack hs
    (full_near s m slack hm) ⟨0, rfl⟩ hb 2 rfl

end Near

end Asymptotics.TukeyLambdaRegular.Seam

end
