module

public import Asymptotics.Families.FKMLBothBasic
import all Asymptotics.Families.FKMLMixedHeld
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fast shape stationarity at the one-shape FKML reference fit

## Deviations
Issue #114. Location, scale and the slow shape stay fixed at truth.
The reference need only be globally optimal eventually almost surely.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

variable [IsProbabilityMeasure P] {B : ℕ → Ω → Chart} {a b : Option ℝ}

theorem both_stationary (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = none) (hs : side d b a = some (orient d q).2.2)
    (hfB : HeldFit s hq q.1.1 (some q.1.2) a b B) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let z := orient d q
      let β := (orient d (B n w)).2.1 - z.2.1
      (orient d (B n w)).2.1 ∈ Ioo (0 : ℝ) 1 ∧
        β = -shift z (orient d (B n w)) * (orient d (B n w)).2.1 ∧
        ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
          quantile (z.2.1 + β) z.2.2 (u i) = quantile z.2.1 z.2.2 ((fromSide s d).obs i w)) ∧
          ∑ i ∈ Finset.range n, leftScore (z.2.1 + β) z.2.2 (u i) = 0 := by
  have hk : q ∈ holds (some q.1.1) (some q.1.2) a b := by
    cases d <;> simp [side, orient] at hd hs <;> simp [hd, hs, holds, allowed]
  filter_upwards [sample_interior s, hfB, held_fast_stationary s d hq ht hr hk hd hfB]
    with w hw hfit hstat
  filter_upwards [hfit, hstat] with n hn h
  have he : (B n w).1 = q.1 := Prod.ext hn.1.2.1.1 hn.1.2.1.2
  have h₁ : (orient d (B n w)).1 = (orient d q).1 := by cases d <;> simp [orient, he]
  have h₂ : (orient d (B n w)).2.2 = (orient d q).2.2 := by
    have hx := ((fixed_holds d).mpr hn.1.2).2.2
    rw [hs] at hx
    exact hx
  let u := fun i ↦ mark d (fittedProb (B n w) (physical q (s.obs i w)))
  refine ⟨h.1, fast_shape_shift d hq (by linarith [ht.1]) h.1.1 he, u, ?_, ?_⟩
  · intro i hi
    refine ⟨mark_mem d (h.2.1 i hi).1, ?_⟩
    have hphys : physical (orient d (B n w)) (u i) =
        physical (orient d q) ((fromSide s d).obs i w) := by
      unfold u
      rw [fromSide_obs s d hw, orient_physical, orient_physical, (h.2.1 i hi).2]
    simp only [physical, h₁, h₂, add_right_inj] at hphys
    rw [add_sub_cancel]
    exact mul_left_cancel₀ (orient_domain d hq).1.ne' hphys
  rw [add_sub_cancel, ← h₂]
  exact h.2.2

end Asymptotics.FKMLMixed
