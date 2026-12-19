module

public import Asymptotics.Families.GenBetaSoftLocal
public import Asymptotics.Families.GenBetaSoftJoint
public import Asymptotics.Families.GenBetaSoftBulk

set_option linter.style.header false

/-! # Transfer from the generalized beta likelihood to the left gamma race

The comparison is uniform over both parameters. Restricting it to
one coordinate at a time gives the width argmax and the rate equation.

## Deviations

The strict shift and true rate are both positive. The sharp fit
is included as a candidate with zero width.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaSoft
noncomputable section

open ProbabilityTheory Face LeftGammaRace
open scoped ENNReal
variable {n : ℕ} {r c : ℝ} {x : Fin n → ℝ} {v : ℝ × ℝ} {q : ℝ}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P (expMeasure r)} {m : EstimatorSequence Ω (ℝ × ℝ)}
  {Q : EstimatorSequence Ω ℝ}

open LeftGammaClosure Twopiece4GedGlobalPoisson Twopiece4GedPathLaw

theorem Global.approx (hw : Global s c m Q) (hr : 0 < r) (hc : 0 < c) : Approx s m := by
  have hl := preliminary hr hc s
  refine ⟨hw.consistent hr hl, hw.feasible hr, hw.tight hr hc hl, ?_⟩
  intro R hR ε he
  filter_upwards [hw.window hr hc (show 0 < R + 2 * r by positivity) he, hw.feasible hr,
    hw.close hr hl hr] with i hi hd hf hn ht t h
  have ha : (m.estimate i.1 i.2).1 ≤ R + 2 * r := by linarith [(abs_lt.mp hf).2]
  exact hi hn (by linarith) _ ⟨hd.1, ha⟩ t ⟨h.1, by linarith [h.2]⟩

theorem Global.bulk (hw : Global s c m Q) (hr : 0 < r) (hc : 0 < c) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ sqrt (n : ℝ) *
      ((m.estimate n ω).1⁻¹ - empiricalMean s id n ω)) atTop (fun _ ↦ 0) := by
  have h := hw.approx hr hc
  apply bulk_inverse_negligible hr s m h.rate h.feasible h.tight
  intro R hR ε he
  filter_upwards [hw.window hr hc hR he, h.feasible] with i hi hd hn ht A hA
  exact hi hn ht A hA _ ⟨hd.2, ht⟩

theorem Global.hard_law (hw : Global s c m Q) (hr : 0 < r) (hc : 0 < c) :
    TendstoInDistribution (fun n w ↦ hardBranch (m.estimate n w).2)
      atTop (fun z ↦ hardBranch (globalShape z)) (fun _ ↦ P) law :=
  hardBranch_limit hr s m (hw.approx hr hc) (hw.gap hr hc (preliminary hr hc s))

end
end Asymptotics.GenBetaSoft
end
