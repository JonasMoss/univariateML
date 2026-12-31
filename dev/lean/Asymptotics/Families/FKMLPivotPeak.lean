module

public import Asymptotics.Families.FKMLPivotData
import Asymptotics.Families.FKMLStretchPeak
import Asymptotics.Families.FKMLMixedLocation
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Reference peak for the joint fractional shape comparison

## Deviations
Issue #114. Both shapes are fixed at truth in the reference fit.
The free parameter is location or scale. Either orientation is allowed,
including the lower constraint for the opposite shape.
-/

@[expose] public section
noncomputable section
open Set Filter MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {q : Chart}

/-- The same reference supplies the joint endpoint and central score
law and a bounded pole score with probability tending to one. -/
theorem pivot_reference (s : IIDSample P unitLaw) (d k : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ B : ℕ → Ω → Chart, PivotBase s hq k B ∧
      PeakLaw (gaps s d q) (scaledShift d q B) (central s d q) ∧
      (∀ᶠ i in highProbability P, Accurate (gaps s d q) i.1 i.2 (scaledShift d q B i.1 i.2) 1) := by
  cases k
  · obtain ⟨B, hm, hf⟩ := location_reference s hq
    exact ⟨B, hf, location_peak s d hq ht hr hm hf,
      global_accurate s d hq ht hr (by simp [holds, allowed]) hm hf
        (location_small_drift s d hq ht hr hm hf) 1 one_pos⟩
  obtain ⟨B, hm, hf⟩ := scale_reference s hq
  refine ⟨B, hf, stretch_peak s d hq ht hr hm hf,
    held_accurate s d hq ht hr (by simp [holds, allowed]) hm hf ?_ 1 one_pos⟩
  rcases le_or_gt (orient d q).2.2 0 with h|h
  · exact unbounded_held_scale_residual s d hq ht ⟨hr.1, h⟩ hm hf
  exact held_scale_residual s d hq ht ⟨h, hr.2⟩ hm hf

end Asymptotics.FKMLMixed
