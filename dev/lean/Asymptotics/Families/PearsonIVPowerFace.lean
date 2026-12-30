module

public import Asymptotics.Families.PearsonIVLocal
public import Asymptotics.Face.Hessian
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Constrained Pearson IV likelihood limits

The ambient Hessian yields the tangent-cone limit under an arbitrary
convex restriction containing the truth, including a free power at its
lower bound one. Coordinate holds are applied before the projection.

## Deviations

The result assumes consistency and maximization in probability. The
limit is stated as a Gaussian projection, without selecting a particular
active set for the quadratic program.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

open Face FaceHessianCommon

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private theorem joint_meas : Measurable (fun z : ℝ × V ↦ L z.1 z.2) := by
  have hm : Measurable (fun p : V ↦ normalizer (p 2) (p 3)) := by
    exact (show Measurable (fun z : V × ℝ ↦ kernel (z.1 2) (z.1 3) z.2) by
      unfold kernel tilt
      fun_prop).stronglyMeasurable.integral_prod_right'.measurable
  have hn : Measurable (fun z : ℝ × V ↦ normalizer (z.2 2) (z.2 3)) := hm.comp measurable_snd
  unfold L logDensity tilt
  fun_prop

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}

local notation "U" => EuclideanSpace ℝ (Fin k)

private theorem restricted_limit {ν : Measure ℝ} (z : InteriorPoint U)
    {D : Set U} (hd : Convex ℝ D) (ht : z.truth ∈ D)
    {ℓ : ℝ → U → ℝ} {g : ℝ → U → U} {Hess : ℝ → U → U →L[ℝ] U}
    (h : LocalLikelihood (ν := ν) z ℓ g Hess)
    (hmeas : Measurable (fun x : ℝ × U ↦ ℓ x.1 x.2))
    {M : Matrix (Fin k) (Fin k) ℝ}
    (hs : ScoreMoments ν (fun x ↦ g x z.truth) M)
    (hh : (∫ x, Hess x z.truth ∂ν) = -op M)
    (s : IIDSample P ν) (m : EstimatorSequence Ω U)
    (hc : Consistent P m.estimate z.truth)
    (hm : MaximizesInProbability s ℓ D m) :
    let b := argmax (C := tangent D z.truth) isClosed_closure (zero_mem_tangent _ _ ht)
      (matrixInformation hs.posDef)
    TendstoInDistribution (rootNError m.estimate z.truth) atTop
      (b ∘ (op M : U → U)) (fun _ ↦ P) (multivariateGaussian 0 M⁻¹) := by
  have he := joint_expansions h hh (matrixInformation hs.posDef) s (D := D)
  have hall (f : Ω → U) (hf : AEMeasurable f P) (n : ℕ) :
      AEMeasurable (fun ω ↦ sampleLogLikelihood s ℓ n ω (f ω)) P := by
    unfold sampleLogLikelihood
    exact Finset.aemeasurable_fun_sum _ fun i _ ↦
      hmeas.comp_aemeasurable ((s.law i).aemeasurable.prodMk hf)
  exact (Face.local_mle_limit hd ht (matrixInformation hs.posDef)
    (FaceHessianCommon.score_clt hs s) he.1 he.2 m hm hc
    (fun n ↦ (hall _ (m.measurable_estimate n).aemeasurable n).sub
      (hall _ aemeasurable_const n))).1

theorem convex_mle_limit (hp : p ∈ proper) (s : IIDSample P (law p))
    {D : Set V} (hd : Convex ℝ D) (ht : p ∈ D) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate p) (hm : MaximizesInProbability s L D m) :
    let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent _ _ ht)
      (matrixInformation (moments hp).posDef)
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  obtain ⟨h⟩ := local_likelihood hp (D := univ) univ_mem
  exact restricted_limit _ hd ht h joint_meas (moments hp) (mean_hessian hp) s m hc hm


private def heldTruth (hp : p ∈ proper) (e : Fin k ↪ Fin 4) :=
  Held.point (Held.includeCoordinates e) (interiorPoint p hp univ univ_mem) (Held.freeTruth e p)

private def heldChart (e : Fin k ↪ Fin 4) (p : V) :=
  Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)

private def heldLog (e : Fin k ↪ Fin 4) (p : V) (x : ℝ) (z : U) := L x (heldChart e p z)

private def heldGradient (e : Fin k ↪ Fin 4) (p : V) (x : ℝ) (z : U) :=
  (Held.includeCoordinates e).adjoint (score x (heldChart e p z))

private def heldHessian (e : Fin k ↪ Fin 4) (p : V) (x : ℝ) (z : U) :=
  Held.compress (Held.includeCoordinates e) (hessian x (heldChart e p z))

private theorem heldLocal (hp : p ∈ proper) (e : Fin k ↪ Fin 4) :
    Nonempty (LocalLikelihood (ν := law p) (heldTruth hp e) (heldLog e p)
      (heldGradient e p) (heldHessian e p)) := by
  obtain ⟨h⟩ := local_likelihood hp (D := univ) univ_mem
  exact ⟨Held.local_restrict h (Held.includeCoordinates e)
    (Held.includeCoordinates_isometry e) (Held.freeTruth e p)⟩

private theorem heldMoments (hp : p ∈ proper) (e : Fin k ↪ Fin 4) :
    ScoreMoments (law p) (fun x ↦ heldGradient e p x (Held.freeTruth e p))
      ((information p).submatrix e e) := by
  let _ := probability hp
  have h := Held.scoreMoments_restrict (moments hp) (Held.includeCoordinates e)
    (Held.includeCoordinates_isometry e).injective
  rw [Held.includeCoordinates_information] at h
  simp only [heldGradient, heldChart, Held.chart, sub_self, map_zero, add_zero]
  exact h

private theorem heldMean (hp : p ∈ proper) (e : Fin k ↪ Fin 4) :
    (∫ x, heldHessian e p x (Held.freeTruth e p) ∂law p) =
      -op ((information p).submatrix e e) := by
  obtain ⟨h⟩ := local_likelihood hp (D := univ) univ_mem
  have h' := Held.mean_hessian_restrict h (Held.includeCoordinates e) (mean_hessian hp)
  rw [Held.includeCoordinates_information] at h'
  simp only [heldHessian, heldChart, Held.chart, sub_self, map_zero, add_zero]
  exact h'

private theorem heldMeas (p : V) (e : Fin k ↪ Fin 4) :
    Measurable (fun z : ℝ × U ↦ heldLog e p z.1 z.2) := by
  have hC : Continuous (heldChart e p) := by unfold heldChart Held.chart; fun_prop
  have hm : Measurable (fun z : ℝ × U ↦ (z.1, heldChart e p z.2)) :=
    measurable_fst.prodMk (hC.measurable.comp measurable_snd)
  have h := joint_meas.comp hm
  exact h

theorem convex_held_mle_limit (hp : p ∈ proper) (s : IIDSample P (law p))
    (e : Fin k ↪ Fin 4) {D : Set U} (hd : Convex ℝ D) (ht : Held.freeTruth e p ∈ D)
    (m : EstimatorSequence Ω U) (hc : Consistent P m.estimate (Held.freeTruth e p))
    (hm : MaximizesInProbability s
      (fun x z ↦ L x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z)) D m) :
    let M := (information p).submatrix e e
    let b := argmax (C := tangent D (Held.freeTruth e p)) isClosed_closure
      (zero_mem_tangent _ _ ht) (matrixInformation ((moments hp).posDef.submatrix e.injective))
    TendstoInDistribution (rootNError m.estimate (Held.freeTruth e p)) atTop
      (b ∘ (op M : U → U)) (fun _ ↦ P) (multivariateGaussian 0 M⁻¹) := by
  obtain ⟨h⟩ := heldLocal hp e
  exact restricted_limit (heldTruth hp e) hd ht h (heldMeas p e)
    (heldMoments hp e) (heldMean hp e) s m hc hm

end
end Asymptotics.PearsonIV.Mixed
end
