module

public import Asymptotics.Families.GB2HeldPowerScale

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory
open Asymptotics.Held
namespace Asymptotics.GB2.HeldPowerScale

/-- Coordinate embedding for one freely fitted beta shape:
coordinate zero is the reported shape1 and coordinate one is shape3. -/
def oneShape (i : Fin 2) : Fin 1 ↪ Fin 2 :=
  ⟨fun _ ↦ i, fun _ _ _ ↦ Subsingleton.elim _ _⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Both scale and power are held, as is the lower beta shape (shape3). -/
theorem held_shape3_mle_limit {v a : ℝ}
    (ha : 0 < a) {w : Free} (hw : w ∈ domain)
    (sample : IIDSample P (law v a w))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability sample
      (fun y z ↦ logDensity v a y
        (chart (includeCoordinates (oneShape 0)) w (freeTruth (oneShape 0) w) z))
      {z | chart (includeCoordinates (oneShape 0)) w (freeTruth (oneShape 0) w) z ∈ domain} m) :
    Consistent P m.estimate (freeTruth (oneShape 0) w) ∧
      Efficient P m.estimate (freeTruth (oneShape 0) w)
        ((information w).submatrix (oneShape 0) (oneShape 0)) :=
  slice_mle_limit ha hw sample (oneShape 0) m hm

/-- Both scale and power are held, as is the upper beta shape (shape1). -/
theorem held_shape1_mle_limit {v a : ℝ}
    (ha : 0 < a) {w : Free} (hw : w ∈ domain)
    (sample : IIDSample P (law v a w))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability sample
      (fun y z ↦ logDensity v a y
        (chart (includeCoordinates (oneShape 1)) w (freeTruth (oneShape 1) w) z))
      {z | chart (includeCoordinates (oneShape 1)) w (freeTruth (oneShape 1) w) z ∈ domain} m) :
    Consistent P m.estimate (freeTruth (oneShape 1) w) ∧
      Efficient P m.estimate (freeTruth (oneShape 1) w)
        ((information w).submatrix (oneShape 1) (oneShape 1)) :=
  slice_mle_limit ha hw sample (oneShape 1) m hm

end Asymptotics.GB2.HeldPowerScale
end
