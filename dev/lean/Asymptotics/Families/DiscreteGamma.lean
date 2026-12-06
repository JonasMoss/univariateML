module

public import Asymptotics.Convex.Gaussian
public import UnivariateML.Family.Discrete3DGamma
import all UnivariateML.Family.Discrete3DGamma
import Mathlib.MeasureTheory.Measure.Count

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.DiscreteGamma

open UnivariateML.Discrete3DGamma

noncomputable def law (a r : ℝ) : Measure ℕ :=
  Measure.count.withDensity (fun k ↦ ENNReal.ofReal (cellProb a r k))

/-- Log-rate, not rate, has strict cell concavity for every positive shape. -/
theorem logRate_concave {a : ℝ} (ha : 0 < a) (k : ℕ) :
    ConcaveOn ℝ univ (fun u : ℝ ↦ Real.log (cellProb a (Real.exp u) k)) :=
  (logRate_strictConcave ha k).concaveOn

/-- The earlier variance contraction proof covers the held-rate slice. -/
theorem shape_concave {r : ℝ} (hr : 0 < r) (k : ℕ) :
    ConcaveOn ℝ (Ioi 0) (fun a ↦ Real.log (cellProb a r k)) :=
  (log_cell_shape_strictConcave hr k).concaveOn

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

noncomputable def logRateLogDensity (a : ℝ) (k : ℕ) (q : V) : ℝ :=
  Real.log (cellProb a (Real.exp (q 0)) k)

noncomputable def shapeLogDensity (r : ℝ) (k : ℕ) (q : V) : ℝ :=
  Real.log (cellProb (q 0) r k)

theorem logRateLogDensity_concave {a : ℝ} (ha : 0 < a) (k : ℕ) :
    ConcaveOn ℝ univ (logRateLogDensity a k) :=
  (logRate_concave ha k).comp_linearMap (EuclideanSpace.proj 0).toLinearMap

theorem shapeLogDensity_concave {r : ℝ} (hr : 0 < r) (k : ℕ) :
    ConcaveOn ℝ {q : V | 0 < q 0} (shapeLogDensity r k) :=
  (shape_concave hr k).comp_linearMap (EuclideanSpace.proj 0).toLinearMap

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Conditional rate limit in log-rate coordinates for any positive held shape.
The score identities and stochastic remainder are not discharged here. -/
theorem heldShape_mle_limit {a : ℝ} (ha : 0 < a) (t : InteriorPoint V)
    (hD : t.domain = univ) (sample : IIDSample P (law a (Real.exp (t.truth 0))))
    (score : ℕ → V) (J : Matrix (Fin 1) (Fin 1) ℝ)
    (moments : ScoreMoments (law a (Real.exp (t.truth 0))) score J)
    (expansion : ∀ h : V, TendstoInMeasure P
      (fun n ω ↦ (∑ i ∈ Finset.range n,
        (logRateLogDensity a (sample.obs i ω) t.truth -
          logRateLogDensity a (sample.obs i ω) (t.truth + (Real.sqrt (n : ℝ))⁻¹ • h))) +
        ⟪normalizedScore sample score n ω, h⟫)
      atTop (fun _ ↦ ⟪op J h, h⟫ / 2))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logRateLogDensity a) t.domain m) :
    Consistent P m.estimate t.truth ∧ Efficient P m.estimate t.truth J := by
  have H : RegularConcaveLikelihood sample t (logRateLogDensity a) score J :=
    { toScoreMoments := moments
      concave := fun k ↦ by rw [hD]; exact logRateLogDensity_concave ha k
      pointwise := expansion }
  exact (H.mle_limit m hmax).2

/-- Conditional shape limit with positive rate held. -/
theorem heldRate_mle_limit {r : ℝ} (hr : 0 < r) (t : InteriorPoint V)
    (hD : t.domain = {q : V | 0 < q 0})
    (sample : IIDSample P (law (t.truth 0) r))
    (score : ℕ → V) (J : Matrix (Fin 1) (Fin 1) ℝ)
    (moments : ScoreMoments (law (t.truth 0) r) score J)
    (expansion : ∀ h : V, TendstoInMeasure P
      (fun n ω ↦ (∑ i ∈ Finset.range n,
        (shapeLogDensity r (sample.obs i ω) t.truth -
          shapeLogDensity r (sample.obs i ω) (t.truth + (Real.sqrt (n : ℝ))⁻¹ • h))) +
        ⟪normalizedScore sample score n ω, h⟫)
      atTop (fun _ ↦ ⟪op J h, h⟫ / 2))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (shapeLogDensity r) t.domain m) :
    Consistent P m.estimate t.truth ∧ Efficient P m.estimate t.truth J := by
  have H : RegularConcaveLikelihood sample t (shapeLogDensity r) score J :=
    { toScoreMoments := moments
      concave := fun k ↦ by rw [hD]; exact shapeLogDensity_concave hr k
      pointwise := expansion }
  exact (H.mle_limit m hmax).2

end Asymptotics.DiscreteGamma

end
