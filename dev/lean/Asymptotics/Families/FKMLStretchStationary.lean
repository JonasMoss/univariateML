module

public import Asymptotics.Families.FKMLMixedHeldScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Scale stationarity for the mixed FKML scale reference

## Deviations
Issue #114. Location and both shapes stay at truth. For either orientation,
the ordinary log-scale score sums to zero at the reference fit.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {q : Chart} {B : ℕ → Ω → Chart}

theorem stretch_stationary_closed (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hfB : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) B) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let z := orient d q
      let b := (B n w).1.2 / q.1.2 - 1
      shift z (orient d (B n w)) = b ∧
        ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
          gap z.2.1 z.2.2 ((fromSide s d).obs i w) + b = (1 + b) * gap z.2.1 z.2.2 (u i)) ∧
          ∑ i ∈ Finset.range n, scaleScore z.2.1 z.2.2 (u i) = 0 := by
  filter_upwards [held_scale_equation_closed s d hq ht hr hfB] with w hw
  filter_upwards [hw] with n hn
  let u := fun i ↦ mark d (fittedProb (B n w) (physical q (s.obs i w)))
  dsimp only
  rw [← hn.2.1, add_sub_cancel_left]
  refine ⟨rfl, u, hn.2.2, ?_⟩
  apply Eq.trans _ hn.1
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [shift_eq]
  simp [score, u, neg_div]

theorem stretch_stationary (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hfB : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) B) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let z := orient d q
      let b := (B n w).1.2 / q.1.2 - 1
      shift z (orient d (B n w)) = b ∧
        ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
          gap z.2.1 z.2.2 ((fromSide s d).obs i w) + b = (1 + b) * gap z.2.1 z.2.2 (u i)) ∧
          ∑ i ∈ Finset.range n, scaleScore z.2.1 z.2.2 (u i) = 0 :=
  stretch_stationary_closed s d hq ⟨ht.1.le, ht.2⟩ hr hfB

end Asymptotics.FKMLMixed
