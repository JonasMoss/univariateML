module

public import Asymptotics.Families.FKMLPivotData
import Asymptotics.Families.FKMLShiftStationary
import Asymptotics.Families.FKMLStretchStationary
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Stationarity at the reference for the fast FKML shape

## Deviations
Issue #114. The reference holds both shapes at truth. Its free parameter
is location or scale according to the chosen tangent.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {B : ℕ → Ω → Chart}

theorem pivot_stationary_closed (s : IIDSample P unitLaw) (d k : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hfB : PivotBase s hq k B) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let z := orient d q
      let b := shift z (orient d (B n w))
      ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap z.2.1 z.2.2 (u i) = pivotGap k (gap z.2.1 z.2.2 ((fromSide s d).obs i w)) b) ∧
        ∑ i ∈ Finset.range n, pivotRef k z.2.1 z.2.2 (u i) = 0 := by
  cases k
  · filter_upwards [ref_stationary_closed s d hq ht hr (B := B) hfB] with w hw
    filter_upwards [hw] with n hn
    obtain ⟨he,u,hu,hs⟩ := hn
    exact ⟨u, fun i hi ↦ ⟨(hu i hi).1, by
      simpa only [pivotGap, Bool.false_eq_true, ↓reduceIte, he, sub_eq_add_neg] using
        (hu i hi).2⟩, hs⟩
  filter_upwards [stretch_stationary_closed s d hq ht hr (B := B) hfB, hfB] with w hw hf
  filter_upwards [hw,hf] with n hn hfit
  obtain ⟨he,u,hu,hs⟩ := hn
  refine ⟨u, fun i hi ↦ ⟨(hu i hi).1, ?_⟩, hs⟩
  rw [pivotGap, ite_eq_left rfl, he, eq_div_iff (by
    rw [add_sub_cancel]; exact (div_pos hfit.1.1.1 hq.1).ne'), mul_comm]
  exact (hu i hi).2.symm

theorem pivot_stationary (s : IIDSample P unitLaw) (d k : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hfB : PivotBase s hq k B) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let z := orient d q
      let b := shift z (orient d (B n w))
      ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap z.2.1 z.2.2 (u i) = pivotGap k (gap z.2.1 z.2.2 ((fromSide s d).obs i w)) b) ∧
        ∑ i ∈ Finset.range n, pivotRef k z.2.1 z.2.2 (u i) = 0 :=
  pivot_stationary_closed s d k hq ⟨ht.1.le, ht.2⟩ hr hfB

end Asymptotics.FKMLMixed
