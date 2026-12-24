module

public import Asymptotics.Confine.Pullback
public import Asymptotics.Families.InvPareto
public import Asymptotics.Held.Limit
public import Asymptotics.Held.Coordinates

import all Asymptotics.Families.LomaxRegular
import all Asymptotics.Families.InvPareto
import Mathlib.MeasureTheory.Group.MeasurableEquiv

set_option linter.style.header false

/-! # Coordinate restrictions of the Lomax likelihood

## Deviations

Each fit holds one coordinate fixed. The local likelihood and its
Hessian envelope come from the full two-coordinate model.
-/
public section

open Real Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace Matrix
open scoped Matrix InnerProductSpace
open scoped ENNReal

namespace Asymptotics.Lomax.Held

open Asymptotics.Held

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

@[expose] def sliceInterior (p : Parameter) (hp : p ∈ reportedDomain) : InteriorPoint Parameter :=
  ⟨reportedDomain,reportedDomain_open,p,hp⟩

noncomputable def explicitHessian (x : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  op (hessianMatrix x p)

/-- The held fits restrict the same local likelihood as the joint fit. -/
noncomputable def sliceLocal {p : Parameter} (hp : p ∈ reportedDomain) :
    LocalLikelihood (ν := reportedLaw p) (sliceInterior p hp) reportedLogDensity score explicitHessian :=
  Lomax.localLikelihood hp

theorem explicitHessian_eq {p : Parameter} (hp : p ∈ reportedDomain) (x : ℝ) :
    explicitHessian x p = Lomax.hessian x p := by
  rfl

theorem sliceMean {p : Parameter} (hp : p ∈ reportedDomain) :
    (∫ x, explicitHessian x p ∂reportedLaw p) = -op (information p) := by
  simp_rw [explicitHessian_eq hp]
  exact mean_hessian hp

/-- Both one-coordinate holds; the free coefficient is in its original units. -/
theorem mle_limit (i : Fin 2) {p : Parameter} (hp : p ∈ reportedDomain)
    (s : IIDSample P (reportedLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability s
      (fun x z ↦ reportedLogDensity x (Asymptotics.Held.chart (coordinate i) p (scalar (p i)) z))
      (point (coordinate i) (sliceInterior p hp) (scalar (p i))).domain m) :
    Consistent P m.estimate (scalar (p i)) ∧
      Efficient P m.estimate (scalar (p i))
        ((information p).submatrix (fun _ : Fin 1 ↦ i) (fun _ : Fin 1 ↦ i)) := by
  obtain ⟨K,hK,hKd,δ,hδ,hE⟩ := confines (p := toPair p) hp s
  let K' := toPair ⁻¹' K
  have he (S : Set (ℝ × ℝ)) (d : ℝ)
      (h : Excludes P (meanGap s safeLogDensity (toPair p)) S d) :
      Excludes P (meanGap s reportedLogDensity p) (toPair ⁻¹' S) d := by
    obtain ⟨G,hG,hb⟩ := h
    exact ⟨G,hG,fun n w hw q hq ↦ hb n w hw (toPair q) hq⟩
  have hconf : ∃ d > 0, Excludes P (meanGap s reportedLogDensity p)
      (reportedDomain \ K') d :=
    ⟨δ,hδ,he _ _ ((excludes_safe_iff s).mpr hE)⟩
  have hsep (ε : ℝ) (hε : 0 < ε) : ∃ d > 0,
      Excludes P (meanGap s reportedLogDensity p) (K' ∩ {q | ε ≤ dist q p}) d := by
    obtain ⟨d,hd,h⟩ := excludes_away_of_compact (p := toPair p) hK continuous_report
      (compact_separation hp s hKd) ε hε
    rw [report_toPair] at h
    exact ⟨d,hd,(he _ _ ((excludes_safe_iff s).mpr h)).mono (by
      intro q hq
      exact ⟨hq.1,by change ε ≤ dist (report (toPair q)) p; rw [report_toPair]; exact hq.2⟩) le_rfl⟩
  have h := mle_limit_confined (sliceLocal hp) (sliceMean hp)
    (scoreMoments hp) hconf hsep (coordinate i) (coordinate_isometry i)
    (scalar (p i)) m hm
  simpa [coordinate_information] using h

end Asymptotics.Lomax.Held

namespace Asymptotics.InvPareto.Held

open Asymptotics.Held

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Explicit reciprocal law, using the measurable involution rather than
the opaque checkpoint definition of the reciprocal equivalence. -/
@[expose] noncomputable def inverseLaw (p : Parameter) : Measure ℝ :=
  (Lomax.reportedLaw p).map (MeasurableEquiv.inv ℝ)

/-- Both inverse-Pareto single holds in the physical reciprocal law. -/
theorem mle_limit (i : Fin 2) {p : Parameter} (hp : p ∈ domain)
    (s : IIDSample P (inverseLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity x (chart (coordinate i) p (scalar (p i)) z))
      (point (coordinate i) (Lomax.Held.sliceInterior p hp) (scalar (p i))).domain m) :
    Consistent P m.estimate (scalar (p i)) ∧
      Efficient P m.estimate (scalar (p i))
        ((information p).submatrix (fun _ : Fin 1 ↦ i) (fun _ : Fin 1 ↦ i)) := by
  apply Lomax.Held.mle_limit i hp (sourceSample (p := p) s) m
  refine (IIDSample.maximizes_shift_iff (s := s) (t := sourceSample (p := p) s)
    (c := fun j w ↦ 2*Real.log (s.obs j w)) ?_ m).mpr hm
  intro j w z _
  exact (sub_add_cancel _ _).symm

end Asymptotics.InvPareto.Held

end
