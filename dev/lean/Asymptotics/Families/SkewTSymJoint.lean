module

public import Asymptotics.Families.SkewTSymProjection
public import Asymptotics.Families.SkewTSymAffine

import all Asymptotics.Families.FaceHessianCommon

set_option linter.style.header false

/-! # The global mixed-rate law at normal truth

One Gaussian vector determines the centered fits, the two negative
log gains and the three different physical rates. Both fits are
measurable global choices in the closure.

## Deviations

The full and restricted choices need only win with probability tending
to one. The joint report standardizes at the true location and scale.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTSym
noncomputable section

open ProbabilityTheory RealInnerProductSpace Chaining
open scoped ENNReal NNReal
open Twopiece3NormalDirect (V N)
open Supp3STSymmetric (efficientScore information scoreMoments)
open Singular.SkewNormal (truth score logDensity shellLikelihood)
local notation "G₀" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
open SkewNormalInterior (law)
open SkewTFace (Choice nullSet)
open Face
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) information
local notation "Q" => multivariateGaussian 0 information⁻¹

open Singular.SkewNormal (truthAt)
local notation "H" => faceInformation scoreMoments.posDef
local notation "e" => EuclideanSpace.basisFun (Fin 4) ℝ 3
variable {s : IIDSample P (law truth)} {m r : EstimatorSequence Ω V}

def joint (s : IIDSample P (law truth)) (m r : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  (normalizedScore s efficientScore n ω, fitPair s obj 0 (centered m) n ω,
    fitPair s obj 0 (centered r) n ω)

def limitPair (z : V) :=
  (J z, conePair space zero_mem H (J z), conePair (space ∩ nullSet) null_mem H (J z))

theorem limitPair_eq (z : V) :
    limitPair z = (J z, (clip z, criterion J (J z) (clip z)),
      (dropTail z, criterion J (J z) (dropTail z))) := by
  obtain ⟨hu, hv, _⟩ := projections z
  unfold limitPair conePair
  dsimp only [conePair] at hu hv ⊢
  rw [hu, hv]

theorem joint_law (hm : Choice univ s m) (hr : Choice nullSet s r) :
    TendstoInDistribution (joint s m r) atTop limitPair (fun _ ↦ P) Q := by
  refine peeling_nested space_convex null_convex inter_subset_left zero_mem null_mem H
    (score_law s) (peeling s) (centered m) (centered r) (full_max hm) (null_max hr)
    (consistent (mem_univ _) hm) (consistent rfl hr) ?_ ?_
  · intro a n
    unfold sampleLogLikelihood
    apply Finset.aemeasurable_fun_sum
    intro i _
    have hi := obj_joint_measurable.comp_aemeasurable
      ((s.law i).aemeasurable.prodMk (a.measurable_estimate n).aemeasurable)
    exact hi
  intro n
  unfold sampleLogLikelihood
  apply Finset.aemeasurable_fun_sum
  intro i _
  have hi := (obj_measurable 0).comp_aemeasurable (s.law i).aemeasurable
  exact hi

theorem gain_eq (z : V) :
    SkewTFace.difference (limitPair z) = (max 0 (z 3)) ^ 2 / (2 / 3) := by
  rw [limitPair_eq]
  exact (projections z).2.2

theorem gain_law : HasLaw (SkewTFace.difference ∘ limitPair) FaceHessianCommon.chiBarLaw Q := by
  have hm := scoreMoments.posDef
  let A := Matrix.toEuclideanCLM (𝕜 := ℝ) information⁻¹
  have hmid : J (A e) = e := by
    unfold A
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.mul_nonsing_inv _
      ((Matrix.isUnit_iff_isUnit_det _).mp hm.isUnit), map_one]
    rfl
  have hpos : 0 < ⟪e, A e⟫ := by
    unfold A
    rw [Matrix.inner_toEuclideanCLM]
    have hv : e ≠ 0 := by simp
    simpa using (Matrix.posDef_inv_iff.mpr hm).dotProduct_mulVec_pos
      (show WithLp.ofLp e ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hn := gaussian_standardized_coordinate (Matrix.posDef_inv_iff.mpr hm).posSemidef hpos
  exact halfspace_argmax_lr_law isClosed_closure isClosed_closure
    (tangent_convex _ _ space_convex zero_mem) (tangent_convex _ _ null_convex null_mem)
    (zero_mem_tangent _ _ zero_mem) (zero_mem_tangent _ _ null_mem)
    H full_tangent null_tangent (fun z : V ↦ (rfl : J z = J z)) hmid hpos hn

theorem lr_law (hm : Choice univ s m) (hr : Choice nullSet s r) :
    TendstoInDistribution (SkewTFace.twiceGain s m r) atTop id (fun _ ↦ P)
      FaceHessianCommon.chiBarLaw := by
  have hl := (joint_law hm hr).continuous_comp
    (show Continuous SkewTFace.difference by unfold SkewTFace.difference; fun_prop)
  have he (n : ℕ) : SkewTFace.difference ∘ joint s m r n = SkewTFace.twiceGain s m r n := by
    ext ω
    simp only [Function.comp_apply, SkewTFace.twiceGain, SkewTFace.difference, SkewTFace.joint,
      joint, fitPair, centered_log, sub_sub_sub_cancel_left]
  refine ⟨fun n ↦ by rw [← he]; exact hl.forall_aemeasurable n, aemeasurable_id, ?_⟩
  simpa only [he, gain_law.map_eq, Measure.map_id] using! hl.tendsto

variable {μ σ : ℝ} {a : IIDSample P (law (truthAt μ σ))}

theorem reported_law (hσ : 0 < σ) (hm : Choice univ a m) (hr : Choice nullSet a r) :
    TendstoInDistribution (fun n ω ↦
      (joint (standardSample hσ a) (standardFit μ σ m) (standardFit μ σ r) n ω,
        mixed (standardFit μ σ m) n ω, mixed (standardFit μ σ r) n ω)) atTop
      (fun z ↦ (limitPair z, mixedLimit (clip z), mixedLimit (dropTail z))) (fun _ ↦ P) Q := by
  have hl := joint_law (standard_choice hσ (Or.inl rfl) hm) (standard_choice hσ (Or.inr rfl) hr)
  have hm' := joint_mixed (m := standardFit μ σ m) hl (f := fun y ↦ y.2.1.1)
    (by fun_prop) (fun _ _ ↦ rfl)
  have hr' := joint_mixed (m := standardFit μ σ r) hm' (f := fun y ↦ y.1.2.2.1)
    (by fun_prop) (fun _ _ ↦ rfl)
  let g : ((V × (V × ℝ) × (V × ℝ)) × V) × V → (V × (V × ℝ) × (V × ℝ)) × V × V :=
    fun y ↦ (y.1.1, y.1.2, y.2)
  have hg := hr'.continuous_comp (show Continuous g by unfold g; fun_prop)
  simpa only [Function.comp_def, g, limitPair_eq] using hg

end
end Asymptotics.SkewTSym
end
