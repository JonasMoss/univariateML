module

public import Asymptotics.Families.FKMLShiftData
public import Asymptotics.Families.FKMLShiftClose
import all Asymptotics.Families.FKMLMixedStationary
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Location stationarity of the mixed FKML reference fit

## Deviations
Issue #114. Scale and both shapes are held at their true values. The
reference only needs to maximize the likelihood eventually almost surely.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {q : Chart} {B : ℕ → Ω → Chart}

theorem ref_stationary_closed (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hfB : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) B) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let z := orient d q
      let b := locStep z (orient d (B n w))
      (shift z (orient d (B n w)) = -(z.2.1 * b)) ∧
        ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
          gap z.2.1 z.2.2 (u i) = gap z.2.1 z.2.2 ((fromSide s d).obs i w) - z.2.1 * b) ∧
          ∑ i ∈ Finset.range n, locationScore z.2.1 z.2.2 (u i) = 0 := by
  let z := orient d q
  have hz : z ∈ domain := orient_domain d hq
  have ht0 : 0 < z.2.1 := by unfold z; linarith [ht.1]
  have hr1 : z.2.2 < 1 := by unfold z; linarith [hr.2]
  have h₁ : q.2.1 < 1 ∧ q.2.2 < 1 := by
    cases d
    · exact ⟨ht.2, hr1⟩
    exact ⟨hr1, ht.2⟩
  filter_upwards [sample_interior s, hfB,
    global_stationary s hq h₁.1 h₁.2 (by simp [holds, allowed]) hfB] with w hw hwB hwu
  filter_upwards [hwB, hwu] with n hn hu
  let y := orient d (B n w)
  let u := fun i ↦ mark d (fittedProb (B n w) (physical q (s.obs i w)))
  have ha : (B n w).2 = q.2 := Prod.ext hn.1.2.2.1 hn.1.2.2.2
  have hey : y.2 = z.2 := by cases d <;> simp [y, z, orient, ha]
  have hσ : (B n w).1.2 = q.1.2 := hn.1.2.1.2
  have hσ' : y.1.2 = z.1.2 := by cases d <;> exact hσ
  have hshift := shift_locStep hz ht0 hσ' (congrArg Prod.fst hey)
  refine ⟨hshift, u, ?_, ?_⟩
  · intro i hi
    refine ⟨mark_mem d (hu.1 i hi).1, ?_⟩
    have he : physical y (u i) = physical z ((fromSide s d).obs i w) := by
      unfold u z y
      rw [fromSide_obs s d hw, orient_physical, orient_physical, (hu.1 i hi).2]
    have hty : 0 < y.2.1 := by rw [hey]; exact ht0
    have hunit : unit y = unit z := by rw [unit, unit, hσ', hey]
    have he' := fit_gap hz ht0 hty he
    have hu₀ : 0 < unit z := div_pos hz.1 ht0
    rw [hshift, hunit, hey, mul_div_cancel_left₀ _ hu₀.ne'] at he'
    exact he'.symm
  have hl := orient_zero (z := B n w) d hu.2
  change (∑ i ∈ Finset.range n, FKMLFractionalDensity.score y.2.1 y.2.2 (u i)) = 0 at hl
  rw [hey] at hl
  simp_rw [shift_eq] at hl
  rw [← Finset.sum_div, Finset.sum_neg_distrib, div_eq_zero_iff] at hl
  exact neg_eq_zero.mp (hl.resolve_right ht0.ne')

theorem ref_stationary (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hfB : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) B) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let z := orient d q
      let b := locStep z (orient d (B n w))
      (shift z (orient d (B n w)) = -(z.2.1 * b)) ∧
        ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
          gap z.2.1 z.2.2 (u i) = gap z.2.1 z.2.2 ((fromSide s d).obs i w) - z.2.1 * b) ∧
          ∑ i ∈ Finset.range n, locationScore z.2.1 z.2.2 (u i) = 0 :=
  ref_stationary_closed s d hq ⟨ht.1.le, ht.2⟩ hr hfB

end Asymptotics.FKMLMixed
