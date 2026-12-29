module

public import UnivariateML.Generic.AE4Analytic
import all UnivariateML.Generic.AE4Analytic

set_option linter.style.header false

/-!
# Analytic incidence with a choice of equation at each level

The equation can represent an interior score tie or a contact with a
support endpoint. Both the equation and its order of vanishing can vary
across levels. These choices give only countably many strata.

## Deviations
None.
-/

public section
open Set Filter MeasureTheory ContinuousLinearMap
open scoped Topology ContDiff

namespace UnivariateML.AEContact

private theorem fixed_incidence {d n : ℕ} (hd : d < n)
    (f : Fin n → (Fin d → ℝ) × ℝ → ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p : Fin d → ℝ,
      (∀ i, AnalyticAt ℝ (f i) (p, x i) ∧ f i (p, x i) = 0 ∧
        ¬ ∀ᶠ t in 𝓝 (x i), f i (p, t) = 0) → False := by
  classical
  let S : Set ((Fin d → ℝ) × (Fin n → ℝ)) := {z | ∀ i,
    AnalyticAt ℝ (f i) (z.1, z.2 i) ∧ f i (z.1, z.2 i) = 0 ∧
      ¬ ∀ᶠ t in 𝓝 (z.2 i), f i (z.1, t) = 0}
  let F (k : Fin n → ℕ) (z : (Fin d → ℝ) × (Fin n → ℝ)) (i : Fin n) :=
    iteratedDeriv (k i) (fun t ↦ f i (z.1, t)) (z.2 i)
  let T (k : Fin n → ℕ) := {z ∈ S | F k z = 0 ∧ ∀ i,
    iteratedDeriv (k i + 1) (fun t ↦ f i (z.1, t)) (z.2 i) ≠ 0}
  have smooth (k : Fin n → ℕ) (z) (hz : z ∈ T k) : ContDiffAt ℝ 1 (F k) z := by
    apply contDiffAt_pi.mpr
    intro i
    let g : ((Fin d → ℝ) × (Fin n → ℝ)) → ((Fin d → ℝ) × ℝ) :=
      fun y ↦ (y.1, y.2 i)
    have hg : AnalyticAt ℝ g z := by
      apply analyticAt_fst.prod
      exact AnalyticAt.comp ((proj i : (Fin n → ℝ) →L[ℝ] ℝ).analyticAt _) analyticAt_snd
    have hc : AnalyticAt ℝ (fun y ↦
        iteratedDeriv (k i) (fun t ↦ f i ((g y).1, t)) (g y).2) z :=
      AnalyticAt.comp (f := g) (x := z) (AE4Analytic.iterated_analytic (hz.1 i).1 (k i)) hg
    exact hc.contDiffAt
  have h := UnivariateML.AE1Incidence.ae_no_implicit_incidence hd T F
    (fun _ _ hz ↦ hz.2.1) smooth ?_
  · filter_upwards [h] with x hx p hp
    have hmult (i : Fin n) : ∃ k : ℕ,
        iteratedDeriv k (fun t ↦ f i (p, t)) (x i) = 0 ∧
        iteratedDeriv (k + 1) (fun t ↦ f i (p, t)) (x i) ≠ 0 :=
      AE4Analytic.multiplicity ((hp i).1.comp (analyticAt_const.prod analyticAt_id))
        (hp i).2.2 (hp i).2.1
    choose k hk using hmult
    exact hx k p ⟨hp, funext fun i ↦ (hk i).1, fun i ↦ (hk i).2⟩
  · intro k z hz
    let a (i : Fin n) := iteratedDeriv (k i + 1) (fun t ↦ f i (z.1, t)) (z.2 i)
    let e : (Fin n → ℝ) ≃L[ℝ] (Fin n → ℝ) :=
      ContinuousLinearEquiv.piCongrRight (fun i ↦
        (LinearEquiv.smulOfNeZero ℝ ℝ (a i) (hz.2.2 i)).toContinuousLinearEquiv)
    have hs := smooth k z hz
    have hd : HasFDerivAt (fun x ↦ F k (z.1, x))
        (fderiv ℝ (F k) z ∘L inr ℝ (Fin d → ℝ) (Fin n → ℝ)) z.2 := by
      have hin : HasFDerivAt (fun x : Fin n → ℝ ↦ (z.1, x))
          (inr ℝ (Fin d → ℝ) (Fin n → ℝ)) z.2 := by
        simpa using ((inr ℝ (Fin d → ℝ) (Fin n → ℝ)).hasFDerivAt
          (x := z.2)).const_add (z.1, 0)
      exact hs.differentiableAt_one.hasFDerivAt.comp z.2 hin
    have he : HasFDerivAt (fun x ↦ F k (z.1, x)) (e : _ →L[ℝ] _) z.2 := by
      apply hasFDerivAt_pi''
      intro i
      have hi : AnalyticAt ℝ (iteratedDeriv (k i) (fun t ↦ f i (z.1, t))) (z.2 i) :=
        (AE4Analytic.iterated_analytic (hz.1 i).1 (k i)).comp (analyticAt_const.prod analyticAt_id)
      have hder := hi.differentiableAt.hasDerivAt
      rw [← iteratedDeriv_succ] at hder
      exact hder.comp_hasFDerivAt z.2 (proj i : (Fin n → ℝ) →L[ℝ] ℝ).hasFDerivAt
    rw [hd.unique he]
    exact isInvertible_equiv


/-- Outside a null set, no parameter can realize a simultaneous choice
of isolated analytic roots at more levels than its dimension. -/
theorem ae_incidence {d n : ℕ} {ι : Type} [Countable ι] (hd : d < n)
    (f : ι → (Fin d → ℝ) × ℝ → ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p : Fin d → ℝ,
      (∀ i, ∃ j, AnalyticAt ℝ (f j) (p, x i) ∧ f j (p, x i) = 0 ∧
        ¬ ∀ᶠ t in 𝓝 (x i), f j (p, t) = 0) → False := by
  classical
  filter_upwards [ae_all_iff.mpr (fun j : Fin n → ι ↦ fixed_incidence hd (f ∘ j))] with x hx p hp
  choose j hj using hp
  exact hx j p hj

/-- Coordinate-free form for a finite-dimensional parameter space. -/
theorem ae_incidence_finrank {E : Type} [NormedAddCommGroup E] [NormedSpace ℝ E]
    [FiniteDimensional ℝ E] {n : ℕ} {ι : Type} [Countable ι] (hd : Module.finrank ℝ E < n)
    (f : ι → E × ℝ → ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p : E,
      (∀ i, ∃ j, AnalyticAt ℝ (f j) (p, x i) ∧ f j (p, x i) = 0 ∧
        ¬ ∀ᶠ t in 𝓝 (x i), f j (p, t) = 0) → False := by
  let e := (Module.finBasis ℝ E).equivFun.toContinuousLinearEquiv
  let g : (Fin (Module.finrank ℝ E) → ℝ) × ℝ → E × ℝ := fun z ↦ (e.symm z.1, z.2)
  have hg (z) : AnalyticAt ℝ g z :=
    (AnalyticAt.comp (e.symm.toContinuousLinearMap.analyticAt _) analyticAt_fst).prod analyticAt_snd
  filter_upwards [ae_incidence hd (fun j ↦ f j ∘ g)] with x hx p hp
  apply hx (e p)
  intro i
  obtain ⟨j, ha, hz, hn⟩ := hp i
  refine ⟨j, AnalyticAt.comp ?_ (hg _), ?_, ?_⟩
  · simpa [g] using ha
  · simpa [Function.comp_def, g] using hz
  · simpa [Function.comp_def, g] using hn

end UnivariateML.AEContact
