module

public import Asymptotics.Local.StrictConcavity
public import Asymptotics.Held.Limit

set_option linter.style.header false

/-!
# Uniqueness of the regular maximum on an affine slice

## Deviations

The free coordinates are isometric and the chart passes through truth.
The global domain may contain competitors outside the regular region.
-/

public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.LocalLikelihood
open Held

variable {d k : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- Restrict the regular curvature and full-domain gap to the same chart. -/
theorem global_unique_restrict {p : InteriorPoint V} {L : X → V → ℝ}
    {g : X → V → V} {H : X → V → V →L[ℝ] V} {J : Matrix (Fin d) (Fin d) ℝ}
    (h : LocalLikelihood (ν := ν) p L g H) (hJ : J.PosDef)
    (hm : (∫ x, H x p.truth ∂ν) = -Matrix.toEuclideanCLM (𝕜 := ℝ) J)
    (s : IIDSample P ν) (A : F →L[ℝ] V) (ha : Isometry A) (t : F) {D : Set V}
    (hd : p.domain ⊆ D)
    (hex : ∃ m, MaximizesInProbability s (fun x z ↦ L x (chart A p.truth t z))
      ((chart A p.truth t) ⁻¹' D) m)
    (hgap : ∀ {U : Set V}, U ∈ 𝓝 p.truth →
      ∃ δ > 0, Excludes P (meanGap s L p.truth) (D \ U) δ) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ chart A p.truth t ⁻¹' D ∧
      IsMaxOn (sampleLogLikelihood s (fun x z ↦ L x (chart A p.truth t z)) n ω)
        (chart A p.truth t ⁻¹' D) q}) atTop (𝓝 0) := by
  have hl := local_restrict h A ha t
  refine hl.global_unique (Held.information_posDef ha.injective hJ) ?_ s
    (preimage_mono hd) hex ?_
  · simpa only [point,chart,sub_self,map_zero,add_zero] using mean_hessian_restrict h A hm
  · exact slice_gap s (chart_isometry A ha p.truth t)
      (show chart A p.truth t t = p.truth by simp [chart]) hgap

end Asymptotics.LocalLikelihood
end
