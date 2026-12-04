module

public import Asymptotics.Families.TrGammaLocal
public import Asymptotics.Held.CoordinateGeneral

set_option linter.style.header false

@[expose] public section

open Set MeasureTheory

namespace Asymptotics.TrGamma.Held

open Asymptotics.Held

theorem mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Asymptotics.Held.chart (includeCoordinates e) p (freeTruth e p) z))
      (point (includeCoordinates e) (interior p hp) (freeTruth e p)).domain m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  let := law_isProbabilityMeasure hp
  obtain ⟨K,hK,hKD,hE⟩ := confine hp sample
  apply coordinate_mle_limit_confined (localLikelihood hp) (mean_hessian hp)
    (scoreMoments hp) hE _ e m hm
  intro ε hε
  apply compact_excludes hp sample hK hKD
    (hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const)))
    inter_subset_left
  intro h
  have hh := h.2
  change ε ≤ dist p p at hh
  rw [dist_self] at hh
  exact hε.not_ge hh

end Asymptotics.TrGamma.Held
