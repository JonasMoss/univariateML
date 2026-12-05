module

public import Asymptotics.Families.TukeyLambdaLimit

set_option linter.style.header false

/-! # Reported all-free and held Tukey lambda limits -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular

open Frechet (ExtendedMaximizes ExtendedNearMaximizes)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def slice {k : ℕ} (e : Fin k ↪ Fin 3) (p : V) :
    EuclideanSpace ℝ (Fin k) → V :=
  Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)

theorem held_near_mle_limit {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' fitDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  have h := slice_near_mle_limit hp s (Held.includeCoordinates e)
    (Held.includeCoordinates_isometry e) (Held.freeTruth e p) m slack hs0 hs hm
  rw [Held.includeCoordinates_information] at h
  exact h

theorem held_mle_limit {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) :=
  held_near_mle_limit hp s e m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl)
    (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge]) hm.near_zero

theorem near_mle_limit {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s logE fitDomain m slack) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let e := Function.Embedding.refl (Fin 3)
  have ht : Held.freeTruth e p=p := rfl
  have hc : slice e p=id := by
    funext z
    ext i
    exact Held.chart_free e p z i
  have hm' : ExtendedNearMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' fitDomain) m slack := by
    simpa only [hc,id_eq,preimage_id] using hm
  have h := held_near_mle_limit hp s e m slack hs0 hs hm'
  simpa only [ht,show (information p).submatrix e e=information p from rfl] using h

theorem mle_limit {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : ExtendedMaximizes s logE fitDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  near_mle_limit hp s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl)
    (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge]) hm.near_zero

def oneFree (i : Fin 3) : Fin 1 ↪ Fin 3 :=
  ⟨fun _ ↦ i,fun _ _ _ ↦ Subsingleton.elim _ _⟩

def twoFree (i j : Fin 3) (h : i≠j) : Fin 2 ↪ Fin 3 :=
  ⟨![i,j],by intro a b hab; fin_cases a <;> fin_cases b <;> simp_all⟩

theorem hold_lambda {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hm : ExtendedMaximizes s (fun x z ↦ logE x (slice (twoFree 0 1 (by decide)) p z))
      (slice (twoFree 0 1 (by decide)) p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0 1 (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0 1 (by decide)) p)
        ((information p).submatrix (twoFree 0 1 (by decide)) (twoFree 0 1 (by decide))) :=
  held_mle_limit hp s (twoFree 0 1 (by decide)) m hm

theorem hold_lambda_mu {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : ExtendedMaximizes s (fun x z ↦ logE x (slice (oneFree 1) p z))
      (slice (oneFree 1) p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 1) p)
        ((information p).submatrix (oneFree 1) (oneFree 1)) :=
  held_mle_limit hp s (oneFree 1) m hm

theorem hold_lambda_sigma {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : ExtendedMaximizes s (fun x z ↦ logE x (slice (oneFree 0) p z))
      (slice (oneFree 0) p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 0) p)
        ((information p).submatrix (oneFree 0) (oneFree 0)) :=
  held_mle_limit hp s (oneFree 0) m hm

theorem hold_mu_bounded {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hm : ExtendedMaximizes s (fun x z ↦ logE x (slice (twoFree 1 2 (by decide)) p z))
      (slice (twoFree 1 2 (by decide)) p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 1 2 (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 1 2 (by decide)) p)
        ((information p).submatrix (twoFree 1 2 (by decide)) (twoFree 1 2 (by decide))) :=
  held_mle_limit hp s (twoFree 1 2 (by decide)) m hm

theorem hold_sigma {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hm : ExtendedMaximizes s (fun x z ↦ logE x (slice (twoFree 0 2 (by decide)) p z))
      (slice (twoFree 0 2 (by decide)) p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0 2 (by decide)) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0 2 (by decide)) p)
        ((information p).submatrix (twoFree 0 2 (by decide)) (twoFree 0 2 (by decide))) :=
  held_mle_limit hp s (twoFree 0 2 (by decide)) m hm

end Asymptotics.TukeyLambdaRegular
