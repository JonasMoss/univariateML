module

public import Asymptotics.Families.EdgeClockDense
public import Asymptotics.Families.EdgeDenseWinner
public import Asymptotics.Families.EdgeSoftWinner

set_option linter.style.header false

/-! # Neither width decision has limiting probability one

Combining the dense-arrival event with a strict comparison proves
positive probability of hard contact. An unusually long first gap
gives positive probability of a win with positive width.

## Deviations

The probabilities concern a measurable choice of Poisson optimizer.
The proof does not require uniqueness or evaluate the exact mass.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {L : ℝ → ℝ → ℝ} {c v : ℝ} {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

theorem Family.contact_probability (h : Family L c v) (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w)) :
    0 < spacingLaw {w | edgeWidth (a w) = 0} ∧ spacingLaw {w | edgeWidth (a w) = 0} < 1 := by
  constructor
  · obtain ⟨r, hr, hstrict⟩ := h.dense_strict
    refine (clock_dense hr).trans_le (measure_mono_ae ?_)
    filter_upwards [hw, clock_rate] with w hi ht hd
    cases he : a w with
    | none => rfl
    | some p =>
      rw [he] at hi
      exact ((hstrict ht.diverges hd p.1 p.2 (hi.1 p rfl)).not_ge
        (hi.2 (show none ∈ feasible by simp [feasible]))).elim
  have hm : Measurable edgeWidth := measurable_trial_iff.mpr measurable_snd
  have hh : MeasurableSet {w | edgeWidth (a w) = 0} :=
    (hm.comp ha) (measurableSet_singleton _)
  apply lt_of_not_ge
  intro hle
  have hz : spacingLaw {w | edgeWidth (a w) = 0}ᶜ = 0 := by
    rw [prob_compl_eq_one_sub hh, tsub_eq_zero_of_le hle]
  exact (h.soft_probability hw).not_ge
    ((measure_mono (fun _ hp ↦ (show 0 < edgeWidth (a _) from hp).ne')).trans hz.le)

end Asymptotics.ThinEdge
