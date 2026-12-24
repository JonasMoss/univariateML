module

public import Asymptotics.Families.CauchyLocScale
public import Asymptotics.Held.Limit
public import Asymptotics.Held.Coordinates

import Mathlib.LinearAlgebra.Matrix.Notation
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal BigOperators InnerProductSpace

namespace Asymptotics.CauchyLocScale.Held

open Asymptotics.CauchyLocScale
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

variable {p : Parameter}

/- Keep the held API definitionally compatible with the full model.
The consistency argument below uses the fitted slice. -/
@[expose] def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter :=
  CauchyLocScale.interior p hp

@[expose] noncomputable def hessian (x : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  CauchyLocScale.hessian x p

theorem hasFDerivAt_logDensity (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (logDensity x) (innerSL ℝ (score x p)) p :=
  CauchyLocScale.hasFDerivAt_logDensity hp x

theorem hasFDerivAt_score (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (score x) (hessian x p) p :=
  CauchyLocScale.hasFDerivAt_score hp x

noncomputable def localLikelihood (hp : p ∈ domain) :
    LocalLikelihood (ν := law p) (interior p hp) logDensity score hessian :=
  CauchyLocScale.localLikelihood hp

theorem mean_hessian (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -op (information p) :=
  CauchyLocScale.mean_hessian hp

theorem scoreMoments (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ score x p) (information p) :=
  CauchyLocScale.scoreMoments hp

/-- Cauchy location held at the truth, scale free. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Asymptotics.Held.chart (Asymptotics.Held.coordinate 1)
        p (Asymptotics.Held.scalar (p 1)) z))
      ((Asymptotics.Held.point (Asymptotics.Held.coordinate 1) (interior p hp)
        (Asymptotics.Held.scalar (p 1))).domain) m) :
    Consistent P m.estimate (Asymptotics.Held.scalar (p 1)) ∧
      Efficient P m.estimate (Asymptotics.Held.scalar (p 1))
        ((information p).submatrix (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1)) := by
  let A := Asymptotics.Held.coordinate 1
  let t := Asymptotics.Held.scalar (p 1)
  let f := Asymptotics.Held.chart A p t
  have ha := Asymptotics.Held.coordinate_isometry 1
  have hf := Asymptotics.Held.chart_isometry A ha p t
  have H : BlockWaldCondition (law p) 2 (compactify ∘ f) (f ⁻¹' domain) t
      (fun x z ↦ logDensity x (f z)) :=
    Asymptotics.Held.blockWald_restrict f (by simpa [f, Asymptotics.Held.chart] using blockWald hp)
  have hc : Consistent P m.estimate t := by
    apply H.consistent (by decide) _ (by simpa [f, Asymptotics.Held.chart] using hp)
      (fun x ↦ (continuousOn_logDensity x).comp hf.continuous.continuousOn (fun z hz ↦ hz)) sample m hm
    intro ε hε
    obtain ⟨V,hV,hpre⟩ :=
      compactify_isOpenEmbedding.isEmbedding.isInducing.isOpen_iff.mp
        (Metric.isOpen_ball (x := p) (ε := ε))
    refine ⟨V,hV,?_,?_⟩
    · change f t ∈ compactify ⁻¹' V
      rw [hpre]
      simpa [f, Asymptotics.Held.chart] using Metric.mem_ball_self (x := p) hε
    · intro z hz
      have hz' : f z ∈ compactify ⁻¹' V := hz.2
      rw [hpre, Metric.mem_ball] at hz'
      rw [Metric.mem_ball, ← hf.dist_eq]
      simpa [f, Asymptotics.Held.chart] using hz'
  have h := Asymptotics.Held.mle_limit_of_consistent (localLikelihood hp) (mean_hessian hp)
    (scoreMoments hp) A ha t m hc hm
  simpa [A, t, Asymptotics.Held.coordinate_information] using h

/-- The affine chart literally holds the location and reports scale. -/
theorem scaleChart_eq (p : Parameter) (z : EuclideanSpace ℝ (Fin 1)) :
    Asymptotics.Held.chart (Asymptotics.Held.coordinate 1) p
      (Asymptotics.Held.scalar (p 1)) z = WithLp.toLp 2 ![p 0,z 0] := by
  ext i
  fin_cases i <;>
    simp [Asymptotics.Held.chart, Asymptotics.Held.coordinate, Asymptotics.Held.line_apply,
      Asymptotics.Held.scalar, PiLp.single_apply] <;> ring

theorem scaleChart_domain (hp : p ∈ domain) :
    (Asymptotics.Held.point (Asymptotics.Held.coordinate 1) (interior p hp)
      (Asymptotics.Held.scalar (p 1))).domain =
      {z | 0 < z 0} := by
  ext z
  change (Asymptotics.Held.chart (Asymptotics.Held.coordinate 1) p
    (Asymptotics.Held.scalar (p 1)) z ∈ domain) ↔ _
  rw [scaleChart_eq]
  rfl

/-- Ordinary positive scale coordinate, fixed true location. -/
theorem mle_limit_scale {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (WithLp.toLp 2 ![p 0,z 0])) {z | 0 < z 0} m) :
    Consistent P m.estimate (Asymptotics.Held.scalar (p 1)) ∧
      Efficient P m.estimate (Asymptotics.Held.scalar (p 1))
        ((information p).submatrix (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1)) :=
  mle_limit hp sample m (by simpa only [scaleChart_eq, scaleChart_domain hp] using hm)

end Asymptotics.CauchyLocScale.Held
end
