module

public import Asymptotics.Families.SmoothingPoissonWinner

set_option linter.style.header false

/-! # The measurable winner of the infinite EMG edge experiment

The infimum of the finite contrasts is jointly upper semicontinuous
at positive widths. On good paths it agrees with the infinite contrast.
This gives a measurable maximizer and value before proving uniqueness.
Varying adjacent spacings then excludes ties, including exact hard ties.

## Deviations

These results concern the Poisson experiment and the rate-profiled
chart, with the hard trial at the origin. Entering the chart from the
full estimator requires a separate global argument.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.LeftEMGEdgeWinner
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open LeftEMGEdgeRace LeftEMGEdgePenalty LeftEMGEdgeWindow LeftEMGEdgeUnique

abbrev Path := ℕ → ℝ

theorem limit_eq : limit = SmoothingPoissonWinner.contrast loss := by
  funext x p
  simp only [limit, criterion, SmoothingPoissonWinner.contrast, sub_sub]

theorem measurable_limit : Measurable (Function.uncurry limit) := by
  rw [limit_eq]
  exact SmoothingPoissonWinner.measurable_contrast loss_kernel

/-- Existence on every good path, including all the local spacing
perturbations needed to identify the maximizer. -/
theorem attained {x : Path} (hx : ∀ j, 0 < x j) (hg : (headTail x).1 ∈ goodTail)
    (hu : Upper x) : ∃ p ∈ insert (0 : Point) smooth, IsMaxOn (limit x) (insert 0 smooth) p := by
  obtain ⟨A, hA, hy⟩ := race_of_upper hx hu
  obtain ⟨K, W, hc⟩ := window hx hg (m := fun _ ↦ 1) tendsto_const_nhds hA hy
  exact W.exists_limit (W.attain hc)

theorem exists_winner :
    ∃ a : Path → Point, Measurable a ∧ ∀ x, a x ∈ insert 0 smooth ∧
      (x ∈ good → IsMaxOn (limit x) (insert 0 smooth) (a x)) := by
  rw [limit_eq]
  exact SmoothingPoissonWinner.exists_winner loss_kernel fun x hx ↦ by
    simpa only [limit_eq] using attained hx.1 hx.2.1 hx.2.2

noncomputable def winner : Path → Point := exists_winner.choose

theorem measurable_winner : Measurable winner := exists_winner.choose_spec.1

noncomputable def value (x : Path) : ℝ := limit x (winner x)

theorem measurable_value : Measurable value :=
  measurable_limit.comp (measurable_id.prodMk measurable_winner)

theorem winner_spec (x : Path) (hx : x ∈ good) :
    winner x ∈ insert 0 smooth ∧ IsMaxOn (limit x) (insert 0 smooth) (winner x) :=
  ⟨(exists_winner.choose_spec.2 x).1, (exists_winner.choose_spec.2 x).2 hx⟩

theorem value_lub (x : Path) (hx : ∀ j, 0 < x j) (hg : (headTail x).1 ∈ goodTail)
    (hu : Upper x) : IsLUB (limit x '' insert (0 : Point) smooth) (value x) := by
  obtain ⟨hp,hm⟩ := winner_spec x ⟨hx,hg,hu⟩
  exact hm.isLUB hp

theorem unique : ∀ᵐ x ∂stdExpSpace, {p | p ∈ insert (0 : Point) smooth ∧
    IsMaxOn (limit x) (insert 0 smooth) p}.Subsingleton :=
  LeftEMGEdgeUnique.ae_unique measurable_value value_lub gap_upper_ae

theorem unique_winner : ∀ᵐ x ∂stdExpSpace, ∀ p : Point,
    (p ∈ insert 0 smooth ∧ IsMaxOn (limit x) (insert 0 smooth) p) ↔ p = winner x := by
  filter_upwards [raw_positive, tail_good, gap_upper_ae, unique] with x hx hg hu hi
  have hw := winner_spec x ⟨hx,hg,hu⟩
  intro p
  exact ⟨fun hp ↦ hi hp hw, fun he ↦ he.symm ▸ hw⟩

end Asymptotics.LeftEMGEdgeWinner
