module

public import Asymptotics.Families.GenBetaRidgeContestLimit
public import Asymptotics.Families.GenBetaRidgeExtend
public import Asymptotics.Families.GenBetaRidgeForce
public import Asymptotics.Basic.WinnerCDF
public import Asymptotics.Basic.RaceMargin

set_option linter.style.header false

/-! # Location and sign of the ridge fit jointly with height and bulk

Use a pair of different thresholds to certify the sign and location
of every winner. Increments of the resulting subdistribution and its
complement give matching limits, including the normal bulk factor.

## Deviations

This version uses retained lattice height and the bulk score. Only
the mark itself is evaluated at the fitted parameters.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P (expMeasure 1)) {a l q : ℕ → Ω → ℝ}
  (ha : ∀ n, AEMeasurable (a n) P) (hq : ∀ n, AEMeasurable (q n) P)
  (hw : ∀ᶠ i in highProbability P, Winner (fun j : Fin i.1 ↦ s.obs j i.2)
    (a i.1 i.2) (l i.1 i.2) (q i.1 i.2))

include ha hq hw

private theorem interior_mark {r : ℝ} (hr : r ∈ Ioo (0 : ℝ) 1) (e : Bool) (x z : ℝ) :
    Tendsto (fun n ↦ P.real (total s x z n ∩ chosen a q r e n)) atTop
      (𝓝 (r / 2 * (gumbelCDF x * normalCDF z))) := by
  let M := chosen a q r e
  have hm : ∀ n, NullMeasurableSet (M n) P := marked_null ha hq r e
  have hr' : r / 2 ∈ Icc (0 : ℝ) 1 := ⟨by linarith [hr.1], by linarith [hr.2]⟩
  have hb (A : Set Ω) : P.real A ∈ Icc (0 : ℝ) 1 :=
    ⟨measureReal_nonneg, (measureReal_mono (subset_univ _)).trans_eq probReal_univ⟩
  rw [← mul_assoc]
  refine winner_limit (f := fun u n ↦ P.real (total s u z n ∩ M n))
    (g := fun u n ↦ P.real (total s u z n ∩ (M n)ᶜ)) hr'
    (show 0 ≤ normalCDF z from measureReal_nonneg) (fun _ _ ↦ hb _) (fun _ _ ↦ hb _)
    ?_ ?_ ?_ x
  · intro u v huv b h
    obtain ⟨k, hk, hkr, t, ht, hbt⟩ := race_margin hr huv h
    exact event_increment (total_null s u z) hm (Eventually.of_forall (total_mono s huv.le z))
      (Eventually.of_forall (total_mono s ht.1.le z))
      (Eventually.of_forall (contest_sub s k e le_rfl huv.le z))
      (force_left s hw hk hkr e ht.1 v z) (contest_limit s hk e v u z)
      (total_limit s t z) hbt
  · intro u v huv b h
    obtain ⟨k, hk, hkr, t, ht, hbt⟩ := race_margin_right hr huv h
    exact event_increment (total_null s u z) (M := fun n ↦ (M n)ᶜ) (fun n ↦ (hm n).compl)
      (Eventually.of_forall (total_mono s huv.le z))
      (Eventually.of_forall (total_mono s ht.1.le z))
      (Eventually.of_forall (contest_sub s k e huv.le le_rfl z))
      (force_right s hw hk hkr e ht.1 v z) (contest_limit s hk e u v z)
      (total_limit s t z) hbt
  · intro u
    exact (total_limit s u z).congr' (Eventually.of_forall fun n ↦
      (measureReal_inter_add_sdiff₀ (s := total s u z n) (hm n)).symm)

theorem retained_mark (r : ℝ) (e : Bool) (x z : ℝ) :
    Tendsto (fun n ↦ P.real (total s x z n ∩ chosen a q r e n)) atTop
      (𝓝 (max 0 (min 1 r) / 2 * (gumbelCDF x * normalCDF z))) :=
  extend_mark s ha hq x z (total_limit s x z)
    (fun _ hr b ↦ interior_mark s ha hq hw hr b x z) r e

end
end Asymptotics.GenBetaRidge
end
