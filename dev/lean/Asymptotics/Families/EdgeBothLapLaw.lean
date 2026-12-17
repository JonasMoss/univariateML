module

public import Asymptotics.Families.EdgeBothLapEvent
public import Asymptotics.Families.EdgeBothChart

set_option linter.style.header false

/-! # Second-order global half-Laplace law with both moments held

Exact selection on one common event supplies the shape decision and
contact identities. The likelihood gain has order 1/n, with the squared
first exponential arrival as its limit after multiplication by n.

## Deviations

The simultaneous selection event is the remaining input at this step.
The comparison concerns the inclusive likelihood in oriented coordinates.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "N" => (fun u ↦ log (powerScale u))
local notation "S" => bothSet powerHalf 0 1
local notation "L" => power 1

def LapFitLaw (s : IIDSample P (powerHalf 1)) : Prop :=
  (∃ D A r, LineFit s L N powPhi 1 1 1 S D A r) ∧ LapAll s ∧
  ∀ D A r, LineFit s L N powPhi 1 1 1 S D A r →
    Tendsto (fun n : ℕ ↦ P {ω | ¬ LapSelected (fun i : Fin n ↦ s.obs i ω)
      (D n ω) (A n ω) (r n ω)}) atTop (𝓝 0) ∧
    TendstoInDistribution (fun (n : ℕ) ω ↦
      (n * ⨅ i : Fin n, s.obs i ω, D n ω, A n ω,
        (n : ℝ) * freeGain L N powPhi 1 1 (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω)))
      atTop (fun w ↦ (clock w 0, clock w 0, clock w 0, (clock w 0)^2)) (fun _ ↦ P) spacingLaw

theorem LapAll.fit_law {s : IIDSample P (powerHalf 1)} (h : LapAll s) : LapFitLaw s := by
  have hp : powerScale 1 = 1 := by norm_num [powerScale]
  obtain ⟨G, hg⟩ := power_both_chart one_pos
  have he := power_both_exists le_rfl s hg
  refine ⟨?_, h, ?_⟩
  · exact (congrArg (fun c : ℝ ↦ ∃ D A r, LineFit s (power c) N powPhi 1 c 1 S D A r) hp).mp he
  intro D A r hf
  have ht : Tendsto (fun n : ℕ ↦ P {ω | ¬ LapSelected (fun i : Fin n ↦ s.obs i ω)
      (D n ω) (A n ω) (r n ω)}) atTop (𝓝 0) := by
    unfold LapAll at h
    have hu := h.add hf.exact
    rw [zero_add] at hu
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hu
      (fun _ ↦ bot_le) ?_
    intro n
    refine (measure_mono ?_).trans (measure_union_le _ _)
    intro ω hbad
    exact or_iff_not_imp_right.mpr fun hfit hgood ↦ hbad (hgood _ _ _ (not_not.mp hfit))
  refine ⟨ht, lap_joint_limit s (g := fun n ω ↦ freeGain L N powPhi 1 1
    (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω)) ?_ ?_⟩
  · intro n
    obtain ⟨hL, hN, hφ⟩ := power_gain_meas 1
    exact (hf.meas n).fst.prodMk ((hf.meas n).snd.fst.prodMk
      (hf.sample_meas hL hN hφ n).snd.snd)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
    (fun _ ↦ bot_le) ?_
  intro n
  apply measure_mono
  intro ω hbad hgood
  exact hbad ⟨hgood.1, hgood.2.1, hgood.2.2.1⟩

end Asymptotics.ThinEdge
