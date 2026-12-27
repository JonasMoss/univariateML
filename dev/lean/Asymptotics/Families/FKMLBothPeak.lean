module

public import Asymptotics.Families.FKMLBothBasic
import all Asymptotics.Families.FKMLMixedHeldFast
public import Asymptotics.Families.FKMLStrongSelection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A measurable fast-shape reference with the joint score limit

## Deviations
Issue #114. The reference alone has the slow shape held at truth.
Only its endpoint displacement and the score at truth enter the limit.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

variable [IsProbabilityMeasure P]

theorem both_reference (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ a b : Option ℝ, side d a b = none ∧ side d b a = some (orient d q).2.2 ∧
      ∃ B : ℕ → Ω → Chart, HeldFit s hq q.1.1 (some q.1.2) a b B ∧
        PeakLaw (gaps s d q) (scaledShift d q B) (central s d q) := by
  let a := if d then some q.2.1 else none
  let b := if d then none else some q.2.2
  have hd : side d a b = none := by cases d <;> rfl
  have hs : side d b a = some (orient d q).2.2 := by cases d <;> rfl
  have hk : q ∈ holds (some q.1.1) (some q.1.2) a b := by
    cases d <;> simp [a, b, holds, allowed]
  obtain ⟨M, hM⟩ := Strong.selection hq (observed s hq) (holds_closed _ _ _ _) hk
  have hm : ∀ n, AEMeasurable (M.estimate n) P := fun n ↦ (M.measurable_estimate n).aemeasurable
  have hf : HeldFit s hq q.1.1 (some q.1.2) a b M.estimate := by
    filter_upwards [hM] with w hw
    filter_upwards [eventually_ge_atTop 3] with n hn using hw.1 n hn
  exact ⟨a, b, hd, hs, M.estimate, hf, peak_of_residual s d hq ht hr hk hm hf
    (fast_residual_of_envelope s d hq ht hr hk hd hs hm hf
      (fast_envelope (orient_domain d hq) ht hr))⟩

end Asymptotics.FKMLMixed
