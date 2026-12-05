module

public import Asymptotics.Families.GompertzBoundaryMoments
public import Asymptotics.Families.FaceHessianCommon
public import Asymptotics.Held.Coordinates

set_option linter.style.header false
set_option maxHeartbeats 600000

/-! # Full and initial-hazard-held Gompertz fits at exponential truth -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GompertzBoundary

noncomputable section

open Asymptotics.Gompertz Asymptotics.Face Asymptotics.FaceHessianCommon

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem closed_concave (x : ℝ) : ConcaveOn ℝ (coordinateDomain (1:Fin 2)) (clippedLog x) :=
  (ambient_clipped_concave x).subset (subset_univ _) (coordinateDomain_convex 1)

theorem mle_limit {p : V} (hp : p 1 = 0)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s clippedLog (coordinateDomain (1:Fin 2)) m) :
    let H := matrixInformation (clippedScoreMoments hp).posDef
    let b := argmax (C:=tangent (coordinateDomain (1:Fin 2)) p) isClosed_closure
      (zero_mem_tangent _ _ (show p ∈ coordinateDomain (1:Fin 2) by simp [coordinateDomain,hp,ambientPoint])) H
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  exact coordinate_limit (localLikelihood hp) (clippedScoreMoments hp) (clipped_mean_hessian hp)
    s 1 hp closed_concave joint_measurable m hm

theorem profile_lr {p : V} (hp : p 1 = 0)
    (s : IIDSample P (law p)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s clippedLog (coordinateDomain (1:Fin 2)) m)
    (hf : MaximizesInProbability s clippedLog (coordinateNull (1:Fin 2)) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s clippedLog n ω (m.estimate n ω) -
        sampleLogLikelihood s clippedLog n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw :=
  coordinate_lr (localLikelihood hp) (clippedScoreMoments hp) (clipped_mean_hessian hp)
    s 1 hp closed_concave joint_measurable m f hm hf

def heldChart (p : V) : U → V := Held.chart (Held.coordinate 1) p 0
def heldLog (p : V) (x : ℝ) (z : U) : ℝ := clippedLog x (heldChart p z)
def heldInformation (p : V) : Matrix (Fin 1) (Fin 1) ℝ :=
  Held.information (Held.coordinate 1) (information p)

theorem heldChart_zero (p : V) : heldChart p 0 = p := by simp [heldChart,Held.chart]

theorem heldChart_coordinates (p : V) (z : U) :
    heldChart p z 0 = p 0 ∧ heldChart p z 1 = p 1+z 0 := by
  simp [heldChart,Held.chart,Held.coordinate,Held.line_apply,PiLp.add_apply,PiLp.smul_apply,PiLp.single_apply]

theorem heldInformation_zero {p : V} (hp : p 1 = 0) :
    heldInformation p = !![2/(Real.exp (p 0))^2] := by
  rw [heldInformation,Held.coordinate_information,information_zero hp]
  ext i j
  fin_cases i
  fin_cases j
  rfl

theorem held_concave (p : V) (x : ℝ) :
    ConcaveOn ℝ (coordinateDomain (0:Fin 1)) (heldLog p x) := by
  let f : U →ᵃ[ℝ] V :=
    { toFun := heldChart p
      linear := (Held.coordinate 1).toLinearMap
      map_vadd' := by
        intro z v
        simp [heldChart,Held.chart,vadd_eq_add,map_add,add_sub_assoc,add_comm,add_left_comm] }
  exact ((ambient_clipped_concave x).comp_affineMap f).subset (subset_univ _) (coordinateDomain_convex 0)

theorem held_measurable (p : V) : Measurable (fun z : ℝ × U ↦ heldLog p z.1 z.2) := by
  change Measurable ((fun z : ℝ × V ↦ clippedLog z.1 z.2) ∘
    (fun z : ℝ × U ↦ (z.1,heldChart p z.2)))
  apply joint_measurable.comp
  unfold heldChart Held.chart
  fun_prop

theorem held_mle_limit {p : V} (hp : p 1 = 0)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (heldLog p) (coordinateDomain (0:Fin 1)) m) :
    let H := matrixInformation
      (Held.scoreMoments_restrict (clippedScoreMoments hp) (Held.coordinate 1)
        (Held.coordinate_isometry 1).injective).posDef
    let b := argmax (C:=tangent (coordinateDomain (0:Fin 1)) (0:U)) isClosed_closure
      (zero_mem_tangent _ _ (show (0:U) ∈ coordinateDomain (0:Fin 1) by simp [coordinateDomain,Held.point])) H
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (heldInformation p) : U → U)) (fun _ ↦ P)
      (multivariateGaussian 0 (heldInformation p)⁻¹) := by
  let H := Held.local_restrict (localLikelihood hp) (Held.coordinate 1) (Held.coordinate_isometry 1) (0:U)
  have S := Held.scoreMoments_restrict (clippedScoreMoments hp) (Held.coordinate 1)
    (Held.coordinate_isometry 1).injective
  have hmean := Held.mean_hessian_restrict (localLikelihood hp) (Held.coordinate 1) (clipped_mean_hessian hp)
  have hmean' : (∫ x, Held.compress (Held.coordinate 1) (clippedHessian x (heldChart p 0)) ∂law p) =
      -op (heldInformation p) := by simpa [heldChart_zero,heldInformation,ambientPoint] using hmean
  exact coordinate_limit H (by simpa [Held.point,Held.chart,ambientPoint,heldInformation] using S)
    hmean' s 0 rfl (held_concave p) (held_measurable p) m hm

theorem held_profile_lr {p : V} (hp : p 1 = 0)
    (s : IIDSample P (law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (heldLog p) (coordinateDomain (0:Fin 1)) m)
    (hf : MaximizesInProbability s (heldLog p) (coordinateNull (0:Fin 1)) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (heldLog p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (heldLog p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  let H := Held.local_restrict (localLikelihood hp) (Held.coordinate 1) (Held.coordinate_isometry 1) (0:U)
  have S := Held.scoreMoments_restrict (clippedScoreMoments hp) (Held.coordinate 1)
    (Held.coordinate_isometry 1).injective
  have hmean := Held.mean_hessian_restrict (localLikelihood hp) (Held.coordinate 1) (clipped_mean_hessian hp)
  have hmean' : (∫ x, Held.compress (Held.coordinate 1) (clippedHessian x (heldChart p 0)) ∂law p) =
      -op (heldInformation p) := by simpa [heldChart_zero,heldInformation,ambientPoint] using hmean
  exact coordinate_lr H (by simpa [Held.point,Held.chart,ambientPoint,heldInformation] using S) hmean'
    s 0 rfl (held_concave p) (held_measurable p) m f hm hf

end
end Asymptotics.GompertzBoundary
end
