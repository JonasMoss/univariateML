module

public import Asymptotics.Basic.SelectionPriority
public import Asymptotics.Families.GedTransferLaw
public import Asymptotics.Families.GedPhysicalClosure
import Asymptotics.Families.GedPhysicalPreference

set_option linter.style.header false

/-! # Actual attainment probabilities at the uniform GED limit

Opposite preferences among global maximizers have the same limiting
selection probability. Thus even an exact tie between a closed uniform
interval and an attained finite-shape optimum has vanishing probability.

## Deviations

The ordinary likelihood is in kernel coordinates. We make no uniqueness
claim within either the finite or uniform branch.
-/

public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.GedTransfer
open GedPhysical (Param win ordinary)
open GedMovingGain (fraction fraction_pos)
open BhattRace (law)
open Threshold (uniformLaw)

variable {r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
private theorem success {held : Bool} {s : IIDSample P (uniformLaw 0 1)}
    (e : EstimatorSequence Ω Param)
    (he : ∀ n, 2 ≤ n → ∀ᵐ ω ∂P, win r held (data s n ω) (e.estimate n ω)) :
    Tendsto (fun n ↦ P {ω | ¬ win r held (data s n ω) (e.estimate n ω)}) atTop (𝓝 0) := by
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (he n hn)).symm

theorem attainment (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) (s : IIDSample P (uniformLaw 0 1)) :
    Tendsto (fun n ↦ P {ω | ∃ p, win r held (data s n ω) p ∧ p.2 = 0}) atTop
      (𝓝 (law {w | GedWinner.winner (fraction r) held (fraction_pos hr) w = 0})) ∧
    Tendsto (fun n ↦ P {ω | ∃ y, IsGreatest (ordinary r held (data s n ω)) y}) atTop
      (𝓝 (1 - law {w | GedWinner.winner (fraction r) held (fraction_pos hr) w = 0})) ∧
    Tendsto (fun n ↦ P {ω | (∃ p, win r held (data s n ω) p ∧ p.2 = 0) ∧
      ∃ y, IsGreatest (ordinary r held (data s n ω)) y}) atTop (𝓝 0) := by
  obtain ⟨h,hh⟩ := GedPhysical.exists_prefer true held hr s
  obtain ⟨f,hf⟩ := GedPhysical.exists_prefer false held hr s
  let H (n : ℕ) := {ω | ∃ p, win r held (data s n ω) p ∧ p.2 = 0}
  let F (n : ℕ) := {ω | ∃ y, IsGreatest (ordinary r held (data s n ω)) y}
  let G (n : ℕ) := {ω | (ω ∈ H n ↔ (h.estimate n ω).2 = 0) ∧
    (ω ∈ F n ↔ 0 < (f.estimate n ω).2) ∧ win r held (data s n ω) (f.estimate n ω)}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_ge_atTop 2] with n hn
    suffices ∀ᵐ ω ∂P, ω ∈ G n from (ae_iff.mp this).symm
    filter_upwards [hh n hn, hf n hn] with ω hw fw
    exact ⟨hw.2,(GedPhysical.finite_iff hr).trans fw.2,fw.1⟩
  apply SelectionPriority.limits
    (A := fun n ↦ {ω | (h.estimate n ω).2 = 0})
    (B := fun n ↦ {ω | (f.estimate n ω).2 = 0}) (H := H) (F := F)
    (fun n ↦ measurableSet_eq_fun (h.measurable_estimate n).snd measurable_const)
    (fun n ↦ measurableSet_eq_fun (f.measurable_estimate n).snd measurable_const)
    (selection held hr s h (success h fun n hn ↦ (hh n hn).mono fun _ a ↦ a.1))
    (selection held hr s f (success f fun n hn ↦ (hf n hn).mono fun _ a ↦ a.1)) hG
  intro n ω hω
  refine ⟨hω.1,hω.2.1.trans ?_,fun hz ↦ hω.1.mp ⟨_,hω.2.2,hz⟩⟩
  exact ⟨fun ht ↦ ht.ne',fun hn ↦ lt_of_le_of_ne hω.2.2.1.1.2.1 (Ne.symm hn)⟩

end Asymptotics.GedTransfer
