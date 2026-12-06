module

public import Asymptotics.Families.TwoPieceNormalLimit
public import Asymptotics.Families.C1Held
import all Asymptotics.Families.FiniteNear

set_option linter.style.header false

/-! # Two-piece normal held-coordinate likelihood limits -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TwoPieceNormalRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def slice {k : ℕ} (e : Fin k ↪ Fin 3) (p : V) :
    EuclideanSpace ℝ (Fin k) → V :=
  Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)

theorem held_near_mle_limit {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (hk : 0<k) (hk4 : k<4)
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
  obtain ⟨H⟩ := localLikelihood hp
  let A := Held.includeCoordinates e
  have ha := Held.includeCoordinates_isometry e
  have hs := Held.scoreMoments_restrict (scoreMoments hp) A ha.injective
  let H' := Held.c1_restrict H (scoreMoments hp) (informationEquiv_operator hp) A ha (Held.freeTruth e p)
  have he := H'.efficient_near_mle_limit hk hk4 sample m (Held.information A (information p)) hs
    (Held.matrixEquiv_operator (Held.information_posDef ha.injective (information_posDef hp)))
    hcons hfit
  have hl := he.2
  rw [show Held.information A (information p)=(information p).submatrix e e from Held.includeCoordinates_information e _] at hl
  exact hl

theorem held_mle_limit {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (hk : 0<k) (hk4 : k<4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  apply held_near_mle_limit hp sample e hk hk4 m
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw h
  exact hw ⟨h.1,fun q hq ↦ (h.2 hq).trans (le_add_of_nonneg_right hε.le)⟩

def oneFree (i : Fin 3) : Fin 1 ↪ Fin 3 :=
  ⟨fun _ ↦ i,fun _ _ _ ↦ Subsingleton.elim _ _⟩

def twoFree (i j : Fin 3) (h : i≠j) : Fin 2 ↪ Fin 3 :=
  ⟨![i,j],by intro a b hab; fin_cases a <;> fin_cases b <;> simp_all⟩

theorem hold_mean {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (twoFree 1 2 (by decide)) p z))
      (slice (twoFree 1 2 (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 1 2 (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 1 2 (by decide)) p)
        ((information p).submatrix (twoFree 1 2 (by decide)) (twoFree 1 2 (by decide))) :=
  held_mle_limit hp sample (twoFree 1 2 (by decide)) (by decide) (by decide) m hfit

theorem hold_mean_sd {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (oneFree 2) p z))
      (slice (oneFree 2) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 2) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 2) p)
        ((information p).submatrix (oneFree 2) (oneFree 2)) :=
  held_mle_limit hp sample (oneFree 2) (by decide) (by decide) m hfit

theorem hold_mean_xi {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (oneFree 1) p z))
      (slice (oneFree 1) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 1) p)
        ((information p).submatrix (oneFree 1) (oneFree 1)) :=
  held_mle_limit hp sample (oneFree 1) (by decide) (by decide) m hfit

theorem hold_sd {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (twoFree 0 2 (by decide)) p z))
      (slice (twoFree 0 2 (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0 2 (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0 2 (by decide)) p)
        ((information p).submatrix (twoFree 0 2 (by decide)) (twoFree 0 2 (by decide))) :=
  held_mle_limit hp sample (twoFree 0 2 (by decide)) (by decide) (by decide) m hfit

theorem hold_sd_xi {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (oneFree 0) p z))
      (slice (oneFree 0) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 0) p)
        ((information p).submatrix (oneFree 0) (oneFree 0)) :=
  held_mle_limit hp sample (oneFree 0) (by decide) (by decide) m hfit

theorem hold_xi {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice (twoFree 0 1 (by decide)) p z))
      (slice (twoFree 0 1 (by decide)) p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0 1 (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0 1 (by decide)) p)
        ((information p).submatrix (twoFree 0 1 (by decide)) (twoFree 0 1 (by decide))) :=
  held_mle_limit hp sample (twoFree 0 1 (by decide)) (by decide) (by decide) m hfit

end Asymptotics.TwoPieceNormalRegular
