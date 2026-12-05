module

public import Asymptotics.Families.TwoPieceStudentLimit
public import Asymptotics.Families.RelativeScoreHeld
import all Asymptotics.Families.FiniteNear

set_option linter.style.header false

/-! # Two-piece Student held-coordinate likelihood limits -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TwoPieceStudentRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def slice {k : ℕ} (e : Fin k ↪ Fin 4) (p : V) :
    EuclideanSpace ℝ (Fin k) → V :=
  Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)

theorem held_near_mle_limit {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : FiniteNear.NearMaximizes sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  letI := probability hp
  have hf : Isometry (slice e p) :=
    Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _
  have ht : slice e p (Held.freeTruth e p)=p := by simp [slice,Held.chart]
  have hcons := Held.near_consistent_of_excludes sample hf (by rw [ht]; exact hp)
    (by rw [ht]; exact fun ε hε ↦ excludes_outside_ball hp sample hε) m hfit
  let H := relativeLikelihood hp
  let A := Held.includeCoordinates e
  have ha := Held.includeCoordinates_isometry e
  have hs := Held.scoreMoments_restrict (scoreMoments hp) A ha.injective
  let H' := Held.relative_restrict H A ha (Held.freeTruth e p)
  let I := Held.information A (information p)
  let J := Held.matrixEquiv hs.posDef
  have hJ := Held.matrixEquiv_operator hs.posDef
  have hmean : (∫ x, Held.compress A (hessian x p) ∂law p)=-(J : _ →L[ℝ] _) := by
    rw [hJ]
    exact Held.relative_mean_hessian_restrict H A (mean_hessian hp)
  have hinner (v w : EuclideanSpace ℝ (Fin k)) :
      ⟪J v,w⟫_ℝ=⟪Matrix.toEuclideanCLM (𝕜:=ℝ) (information p) (A v),A w⟫_ℝ := by
    change ⟪(J : _ →L[ℝ] _) v,w⟫_ℝ=_
    rw [hJ,Held.information_operator,ContinuousLinearMap.comp_apply,ContinuousLinearMap.adjoint_inner_left]
    rfl
  have he := H'.efficient_near_mle_limit J hmean
    (by intro v w; rw [hinner,hinner]; exact information_symmetric hp _ _)
    (by intro v hv; rw [hinner]; exact information_positive hp _ (fun h ↦ hv (ha.injective (h.trans (map_zero A).symm))))
    sample m I hs hJ hcons hfit
  have hl := he.2
  rw [show Held.information A (information p)=(information p).submatrix e e from Held.includeCoordinates_information e _] at hl
  exact hl

theorem held_mle_limit {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  apply held_near_mle_limit hp sample e m
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw h
  exact hw ⟨h.1,fun q hq ↦ (h.2 hq).trans (le_add_of_nonneg_right hε.le)⟩

def oneFree (i : Fin 4) : Fin 1 ↪ Fin 4 :=
  ⟨fun _ ↦ i,fun _ _ _ ↦ Subsingleton.elim _ _⟩

def twoFree (i j : Fin 4) (h : i≠j) : Fin 2 ↪ Fin 4 :=
  ⟨![i,j],by intro a b hab; fin_cases a <;> fin_cases b <;> simp_all⟩

def threeFree (i j l : Fin 4) (hij : i≠j) (hil : i≠l) (hjl : j≠l) : Fin 3 ↪ Fin 4 :=
  ⟨![i,j,l],by intro a b hab; fin_cases a <;> fin_cases b <;> simp_all⟩

theorem hold_mean {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 3)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (threeFree 1 2 3 (by decide) (by decide) (by decide)) p z))
      (slice (threeFree 1 2 3 (by decide) (by decide) (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (threeFree 1 2 3 (by decide) (by decide) (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (threeFree 1 2 3 (by decide) (by decide) (by decide)) p)
        ((information p).submatrix (threeFree 1 2 3 (by decide) (by decide) (by decide)) (threeFree 1 2 3 (by decide) (by decide) (by decide))) :=
  held_mle_limit hp sample (threeFree 1 2 3 (by decide) (by decide) (by decide)) m hfit

theorem hold_sd {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 3)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (threeFree 0 2 3 (by decide) (by decide) (by decide)) p z))
      (slice (threeFree 0 2 3 (by decide) (by decide) (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (threeFree 0 2 3 (by decide) (by decide) (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (threeFree 0 2 3 (by decide) (by decide) (by decide)) p)
        ((information p).submatrix (threeFree 0 2 3 (by decide) (by decide) (by decide)) (threeFree 0 2 3 (by decide) (by decide) (by decide))) :=
  held_mle_limit hp sample (threeFree 0 2 3 (by decide) (by decide) (by decide)) m hfit

theorem hold_xi {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 3)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (threeFree 0 1 3 (by decide) (by decide) (by decide)) p z))
      (slice (threeFree 0 1 3 (by decide) (by decide) (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (threeFree 0 1 3 (by decide) (by decide) (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (threeFree 0 1 3 (by decide) (by decide) (by decide)) p)
        ((information p).submatrix (threeFree 0 1 3 (by decide) (by decide) (by decide)) (threeFree 0 1 3 (by decide) (by decide) (by decide))) :=
  held_mle_limit hp sample (threeFree 0 1 3 (by decide) (by decide) (by decide)) m hfit

theorem hold_nu {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 3)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (threeFree 0 1 2 (by decide) (by decide) (by decide)) p z))
      (slice (threeFree 0 1 2 (by decide) (by decide) (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (threeFree 0 1 2 (by decide) (by decide) (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (threeFree 0 1 2 (by decide) (by decide) (by decide)) p)
        ((information p).submatrix (threeFree 0 1 2 (by decide) (by decide) (by decide)) (threeFree 0 1 2 (by decide) (by decide) (by decide))) :=
  held_mle_limit hp sample (threeFree 0 1 2 (by decide) (by decide) (by decide)) m hfit

theorem hold_mean_sd {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (twoFree 2 3 (by decide)) p z))
      (slice (twoFree 2 3 (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 2 3 (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 2 3 (by decide)) p)
        ((information p).submatrix (twoFree 2 3 (by decide)) (twoFree 2 3 (by decide))) :=
  held_mle_limit hp sample (twoFree 2 3 (by decide)) m hfit

theorem hold_mean_xi {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (twoFree 1 3 (by decide)) p z))
      (slice (twoFree 1 3 (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 1 3 (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 1 3 (by decide)) p)
        ((information p).submatrix (twoFree 1 3 (by decide)) (twoFree 1 3 (by decide))) :=
  held_mle_limit hp sample (twoFree 1 3 (by decide)) m hfit

theorem hold_mean_nu {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (twoFree 1 2 (by decide)) p z))
      (slice (twoFree 1 2 (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 1 2 (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 1 2 (by decide)) p)
        ((information p).submatrix (twoFree 1 2 (by decide)) (twoFree 1 2 (by decide))) :=
  held_mle_limit hp sample (twoFree 1 2 (by decide)) m hfit

theorem hold_sd_xi {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (twoFree 0 3 (by decide)) p z))
      (slice (twoFree 0 3 (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0 3 (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0 3 (by decide)) p)
        ((information p).submatrix (twoFree 0 3 (by decide)) (twoFree 0 3 (by decide))) :=
  held_mle_limit hp sample (twoFree 0 3 (by decide)) m hfit

theorem hold_nu_sd {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (twoFree 0 2 (by decide)) p z))
      (slice (twoFree 0 2 (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0 2 (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0 2 (by decide)) p)
        ((information p).submatrix (twoFree 0 2 (by decide)) (twoFree 0 2 (by decide))) :=
  held_mle_limit hp sample (twoFree 0 2 (by decide)) m hfit

theorem hold_nu_xi {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (twoFree 0 1 (by decide)) p z))
      (slice (twoFree 0 1 (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0 1 (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0 1 (by decide)) p)
        ((information p).submatrix (twoFree 0 1 (by decide)) (twoFree 0 1 (by decide))) :=
  held_mle_limit hp sample (twoFree 0 1 (by decide)) m hfit

theorem hold_mean_sd_xi {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (oneFree 3) p z))
      (slice (oneFree 3) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 3) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 3) p)
        ((information p).submatrix (oneFree 3) (oneFree 3)) :=
  held_mle_limit hp sample (oneFree 3) m hfit

theorem hold_mean_nu_sd {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (oneFree 2) p z))
      (slice (oneFree 2) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 2) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 2) p)
        ((information p).submatrix (oneFree 2) (oneFree 2)) :=
  held_mle_limit hp sample (oneFree 2) m hfit

theorem hold_mean_nu_xi {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (oneFree 1) p z))
      (slice (oneFree 1) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 1) p)
        ((information p).submatrix (oneFree 1) (oneFree 1)) :=
  held_mle_limit hp sample (oneFree 1) m hfit

theorem hold_nu_sd_xi {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (oneFree 0) p z))
      (slice (oneFree 0) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 0) p)
        ((information p).submatrix (oneFree 0) (oneFree 0)) :=
  held_mle_limit hp sample (oneFree 0) m hfit

end Asymptotics.TwoPieceStudentRegular
