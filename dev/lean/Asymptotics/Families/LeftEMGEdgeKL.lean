module

public import Asymptotics.Confine.SupportGap
public import Asymptotics.Families.LeftEMGEdgeTruth

set_option linter.style.header false

/-! # A strict expected log likelihood gap at the exponential face

## Deviations

This applies to positive continuous densities. The competing sharp
endpoint laws require separate arguments.
-/

public section
open Real Set MeasureTheory
namespace Asymptotics.LeftEMGEdgeTruth
open LeftEMGEdgeSample

theorem strict_floor {e c : ℝ} (hc : 0 < c) {G : ℝ → ℝ} (hG : Continuous G)
    (hGi : Integrable (fun x ↦ exp (G x))) (hGn : (∫ x, exp (G x)) = 1) :
    ∃ g : ℝ → ℝ, Measurable g ∧ Integrable g (translated e c) ∧ (∀ x, G x ≤ g x) ∧
      (∫ x, g x ∂translated e c) < ∫ x, truthLog e c x ∂translated e c := by
  let := prob (e := e) hc
  apply support_gap (S := Ioi e) measurableSet_Ioi _
    (by unfold truthLog; fun_prop) hG.measurable _ (truth_integrable hc) hGi hGn
  · rw [compl_Ioi]
    exact (isOpen_Iio.measure_pos volume nonempty_Iio).trans_le (measure_mono Iio_subset_Iic_self)
  · rw [truth_law hc]
    congr 1

end Asymptotics.LeftEMGEdgeTruth
