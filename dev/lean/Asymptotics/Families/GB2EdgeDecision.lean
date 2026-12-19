module

public import Asymptotics.Families.GB2EdgeLaw
public import Asymptotics.Basic.BinaryDecision

set_option linter.style.header false

/-! # Probability of selecting the hard endpoint in the GB2 edge experiment

The joint report includes a binary coordinate recording exact hard
selection. Its convergence gives the selection probability even if the
limiting widths have an atom at zero.

## Deviations

The joint limit law is assumed. The hard indicator makes no distinction
between the open axes and the finite GB2.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge

theorem hard_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {F : ℕ → Ω → Statistic} {W : Path → Report} (hm : Measurable W)
    (hf : ∀ n, ∀ᵐ ω ∂P, (F n ω).2.1.2.2.2.2 = 0 ∨ (F n ω).2.1.2.2.2.2 = 1)
    (hw : ∀ᵐ x ∂stdExpSpace, (W x).2.2.2.2 = 0 ∨ (W x).2.2.2.2 = 1)
    (ht : TendstoInDistribution F atTop (fun z : Path × ℝ ↦ (z.1 0, W z.1, z.2))
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1))) :
    Tendsto (fun n ↦ P {ω | (F n ω).2.1.2.2.2.2 = 1}) atTop
      (𝓝 (stdExpSpace {x | (W x).2.2.2.2 = 1})) := by
  have hp : MeasurePreserving Prod.fst (stdExpSpace.prod (gaussianReal 0 1)) stdExpSpace :=
    measurePreserving_fst
  have hm' : MeasurableSet {x | (W x).2.2.2.2 = 1} :=
    measurableSet_eq_fun hm.snd.snd.snd.snd measurable_const
  rw [← hp.measure_preimage hm'.nullMeasurableSet]
  apply BinaryDecision.indicator_tendsto (fun n ω ↦ (F n ω).2.1.2.2.2.2 = 1)
    (fun z : Path × ℝ ↦ (W z.1).2.2.2.2 = 1)
  have hc : Continuous (fun s : Statistic ↦ s.2.1.2.2.2.2) := by fun_prop
  apply (ht.continuous_comp hc).congr
  · intro n
    filter_upwards [hf n] with ω hω
    rcases hω with h|h <;> simp [h]
  · filter_upwards [hp.quasiMeasurePreserving.ae hw] with z hz
    rcases hz with h|h <;> simp [h]

end Asymptotics.GB2Edge
end
