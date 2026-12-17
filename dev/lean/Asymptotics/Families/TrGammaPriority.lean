module

public import Asymptotics.Basic.BinaryDecision
public import Asymptotics.Basic.SelectionPriority
public import Asymptotics.Families.TrGammaPreference
public import Asymptotics.Families.LeftGammaClosure

set_option linter.style.header false

/-! # Exact attainment probabilities at the transformed-gamma edge

Both tie preferences have the same limiting sharp decision probability.
Consequently the sharp and positive-width maxima are jointly attained
with probability tending to zero.

## Deviations

The events concern the closed profile in exponential coordinates. The
result makes no uniqueness claim within either branch.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TrGammaPriority
open TrGammaPreference LeftGammaRace LeftGammaClosure
open Twopiece4GedGlobalPoisson (globalShape)
open Twopiece4GedPathLaw (law)
open GenGammaFreePowerConfine (failure_inter)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem sharp_probability (ha : 0 < a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | (m.estimate n w).2 = 0}) atTop
      (𝓝 (law {z | globalShape z = 0})) :=
  BinaryDecision.indicator_tendsto (fun n w ↦ (m.estimate n w).2 = 0)
    (fun z ↦ globalShape z = 0) (hardBranch_limit ha s m hm)

theorem limits (ha : 0 < a) (s : IIDSample P (expMeasure a)) :
    Tendsto (fun n ↦ P {w | hard s n w}) atTop (𝓝 (law {z | globalShape z = 0})) ∧
    Tendsto (fun n ↦ P {w | finite s n w}) atTop (𝓝 (1 - law {z | globalShape z = 0})) ∧
    Tendsto (fun n ↦ P {w | hard s n w ∧ finite s n w}) atTop (𝓝 0) := by
  obtain ⟨h,hh,he⟩ := exists_prefer_hard ha s
  obtain ⟨f,hf,fe⟩ := exists_prefer ha s
  let H (n : ℕ) := {w | hard s n w ↔ (h.estimate n w).2 = 0}
  let F (n : ℕ) := {w | finite s n w ↔ 0 < (f.estimate n w).2}
  let E (n : ℕ) := {w | fitEvent s f n w}
  let N (n : ℕ) := {_w : Ω | 0 < n}
  have hN : Tendsto (fun n ↦ P (N n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    simp [N,hn]
  have hG := failure_inter (G := fun n ↦ H n ∩ F n) (H := fun n ↦ E n ∩ N n)
    (failure_inter (G := H) (H := F) he fe) (failure_inter (G := E) hf hN)
  apply SelectionPriority.limits
    (A := fun n ↦ {w | (h.estimate n w).2 = 0})
    (B := fun n ↦ {w | (f.estimate n w).2 = 0})
    (H := fun n ↦ {w | hard s n w}) (F := fun n ↦ {w | finite s n w})
    (fun n ↦ measurableSet_eq_fun (h.measurable_estimate n).snd measurable_const)
    (fun n ↦ measurableSet_eq_fun (f.measurable_estimate n).snd measurable_const)
    (sharp_probability ha s h hh) (sharp_probability ha s f hf) hG
  intro n w hw
  have hn : 0 < n := hw.2.2
  have fit : fitEvent s f n w := hw.2.1
  have hm : hard s n w ↔ (h.estimate n w).2 = 0 := hw.1.1
  have fm : finite s n w ↔ 0 < (f.estimate n w).2 := hw.1.2
  refine ⟨hm,fm.trans ?_,fun hz ↦ hm.mp ⟨hn,_,(fit hn).1,hz,(fit hn).2⟩⟩
  exact ⟨fun hp ↦ hp.ne',fun hne ↦ lt_of_le_of_ne (fit hn).1.2 (Ne.symm hne)⟩

end Asymptotics.TrGammaPriority
end
