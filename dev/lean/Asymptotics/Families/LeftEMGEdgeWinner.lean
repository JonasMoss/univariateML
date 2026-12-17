module

public import Asymptotics.Basic.SmoothingSelector
public import Asymptotics.Families.LeftEMGEdgeUnique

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

theorem smooth_sigma : IsSigmaCompact smooth := by
  have he : smooth = range (fun p : Point ↦ (p.1, exp p.2)) := by
    ext p
    constructor
    · intro hp
      exact ⟨(p.1, log p.2), Prod.ext rfl (exp_log hp)⟩
    · rintro ⟨q,rfl⟩
      exact exp_pos _
  rw [he]
  exact isSigmaCompact_range (continuous_fst.prodMk (Real.continuous_exp.comp continuous_snd))

theorem measurable_limit : Measurable (Function.uncurry limit) := by
  have hl := loss_continuous.measurable
  unfold Function.uncurry limit criterion
  refine Measurable.ite (measurableSet_lt measurable_const measurable_snd.snd)
    (Measurable.sub (Measurable.sub (by fun_prop) (hl.comp (by fun_prop)))
      (Measurable.tsum fun i ↦ hl.comp ?_)) measurable_const
  unfold gap
  fun_prop

private noncomputable def finite (n : ℕ) (x : Path) (p : Point) :=
  p.1 - loss (-p.1 / p.2) - ∑ i ∈ Finset.range n, loss ((gap x i - p.1) / p.2)

private noncomputable def envelope (x : Path) (p : Point) : EReal :=
  ⨅ n : ℕ, (finite n x p : EReal)

private theorem envelope_usc :
    UpperSemicontinuousOn (Function.uncurry envelope) (univ ×ˢ smooth) := by
  apply upperSemicontinuousOn_iInf (f := fun n (z : Path × Point) ↦ (finite n z.1 z.2 : EReal))
  intro n
  apply ContinuousOn.upperSemicontinuousOn
  apply continuous_coe_real_ereal.comp_continuousOn
  have hl := loss_continuous
  intro z hz
  have hp : 0 < z.2.2 := hz.2
  apply ContinuousAt.continuousWithinAt
  unfold finite gap
  fun_prop (disch := exact hp.ne')

private theorem envelope_eq {x : Path} (hx : ∀ j, 0 < x j) (hg : (headTail x).1 ∈ goodTail)
    (p : Point) (hp : p ∈ smooth) : envelope x p = limit x p := by
  have ht : 0 < p.2 := hp
  rw [limit, ite_eq_left ht]
  apply iInf_eq_of_tendsto
  · intro a b hab
    apply EReal.coe_le_coe
    apply sub_le_sub_left
    exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr hab)
      (fun _ _ _ ↦ loss_nonneg _)
  · exact (continuous_coe_real_ereal.tendsto _).comp
      ((penalty_summable hx hg p.1 ht).hasSum.tendsto_sum_nat.const_sub _)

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
  obtain ⟨a, ha, hw⟩ := SmoothingWinner.selector (0 : Point) smooth_sigma
    ⟨(0,1), (zero_lt_one : (0 : ℝ) < 1)⟩ measurable_limit envelope_usc
  refine ⟨a, ha, fun x ↦ ⟨(hw x).1, ?_⟩⟩
  rintro ⟨hx,hg,hu⟩
  exact ((hw x).2 (envelope_eq hx hg) (attained hx hg hu)).1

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
