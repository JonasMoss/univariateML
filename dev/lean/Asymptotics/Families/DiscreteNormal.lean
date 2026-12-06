module

public import Asymptotics.Convex.Gaussian
public import UnivariateML.Family.Discrete3DNorm
import all UnivariateML.Family.Discrete3DNorm
import Mathlib.MeasureTheory.Measure.Count

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.DiscreteNormal

open UnivariateML.Discrete3DNorm

/-- Chart ordering is (scaled mean, inverse standard deviation). -/
noncomputable def cellLog (k : ℤ) (p : ℝ × ℝ) : ℝ :=
  workingCellLog k p - Real.log gaussianTotal

theorem cellLog_concave (k : ℤ) :
    ConcaveOn ℝ workingDomain (cellLog k) :=
  (workingCellLog_strictConcave k).concaveOn.sub (convexOn_const _ (convex_univ.prod (convex_Ioi _)))

theorem cellLog_eq (k : ℤ) {p : ℝ × ℝ} (hp : p ∈ workingDomain) :
    cellLog k p = Real.log (intervalProb (k*p.2-p.1) ((k+1)*p.2-p.1)) := by
  have h : 0 < p.2 := hp.2
  rw [cellLog, workingCellLog, intervalProb, Real.log_div]
  · exact (intervalMass_pos (by linarith)).ne'
  · exact gaussianTotal_pos.ne'

noncomputable def law (p : ℝ × ℝ) : Measure ℤ :=
  Measure.count.withDensity (fun k ↦ ENNReal.ofReal
    (intervalProb (k*p.2-p.1) ((k+1)*p.2-p.1)))

variable {d : ℕ} {Ω : Type*} [MeasurableSpace Ω]
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- All affine restrictions inherit the established cell concavity. -/
theorem affine_cellLog_concave (A : V →ᵃ[ℝ] (ℝ × ℝ)) (k : ℤ) :
    ConcaveOn ℝ (A ⁻¹' workingDomain) (fun q ↦ cellLog k (A q)) :=
  (cellLog_concave k).comp_affineMap A

/-- Conditional MLE limit, separating the already proved concavity from the
remaining score moments and stochastic remainder obligations. -/
theorem affine_mle_limit {P : Measure Ω} [IsProbabilityMeasure P]
    (A : V →ᵃ[ℝ] (ℝ × ℝ)) (t : InteriorPoint V)
    (hD : t.domain = A ⁻¹' workingDomain)
    (sample : IIDSample P (law (A t.truth)))
    (score : ℤ → V) (J : Matrix (Fin d) (Fin d) ℝ)
    (moments : ScoreMoments (law (A t.truth)) score J)
    (expansion : ∀ h : V, TendstoInMeasure P
      (fun n ω ↦ (∑ i ∈ Finset.range n,
        (cellLog (sample.obs i ω) (A t.truth) -
          cellLog (sample.obs i ω) (A (t.truth + (Real.sqrt (n : ℝ))⁻¹ • h)))) +
        ⟪normalizedScore sample score n ω, h⟫)
      atTop (fun _ ↦ ⟪op J h, h⟫ / 2))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (fun k q ↦ cellLog k (A q)) t.domain m) :
    Consistent P m.estimate t.truth ∧ Efficient P m.estimate t.truth J := by
  have H : RegularConcaveLikelihood sample t (fun k q ↦ cellLog k (A q)) score J :=
    { toScoreMoments := moments
      concave := fun k ↦ by rw [hD]; exact affine_cellLog_concave A k
      pointwise := expansion }
  exact (H.mle_limit m hmax).2

end Asymptotics.DiscreteNormal

end
