module

public import Asymptotics.Families.FKMLScaleOnly
public import Asymptotics.Families.FKMLStrongSelection
import all Asymptotics.Families.FKMLMixedHeldFast
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A measurable scale reference and its joint limit in the mixed FKML regime

## Deviations
Issue #114. The reference holds location and both shapes at truth.
The selection is globally optimal almost surely for all sufficiently
large samples. The endpoint law retains the central score jointly.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {Q : ℕ → Ω → Chart}

/-- A measurable global reference with location and both shapes fixed. -/
theorem scale_reference (s : IIDSample P unitLaw) (hq : q ∈ domain) :
    ∃ Q : ℕ → Ω → Chart, (∀ n, AEMeasurable (Q n) P) ∧
      HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) Q := by
  obtain ⟨m, hm⟩ := Strong.selection hq (observed s hq)
    (holds_closed (some q.1.1) none (some q.2.1) (some q.2.2)) (by simp [holds, allowed])
  refine ⟨m.estimate, fun n ↦ (m.measurable_estimate n).aemeasurable, ?_⟩
  filter_upwards [hm] with w hw
  filter_upwards [eventually_ge_atTop 3] with n hn using hw.1 n hn

/-- The scale-only reference has the Poisson endpoint and gain law jointly
with the independent Gaussian score, for either orientation. -/
theorem stretch_peak (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) Q) :
    PeakLaw (gaps s d q) (scaledShift d q Q) (central s d q) := by
  refine peak_of_residual s d hq ht hr (by simp [holds, allowed]) hm hf ?_
  rcases le_or_gt (orient d q).2.2 0 with h | h
  · exact unbounded_held_scale_residual s d hq ht ⟨hr.1, h⟩ hm hf
  exact held_scale_residual s d hq ht ⟨h, hr.2⟩ hm hf

end Asymptotics.FKMLMixed
