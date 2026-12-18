module

public import Asymptotics.Families.SmoothingPoissonWinner
public import Asymptotics.Families.LeftEMGEdgeWinner
public import Asymptotics.Families.SkewTHalfKernel
public import Asymptotics.Families.SkewTHalfWindow

set_option linter.style.header false

/-! # The skew-Student winner at a half-Student truth

The hard candidate competes with every positive width. On almost every
spacing path all maximizers agree, including when the hard candidate wins.

## Deviations

The inverse degrees of freedom is fixed in [0,1]. Measurability is in
the exponential spacings for each fixed truth. The finite-sample choice
and its convergence are separate questions.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewTHalfUnique

open LeftEMGEdgeWindow (Point smooth gap_upper_ae)
open LeftEMGEdgeWinner (Path)
open LeftEMGEdgeUnique (good good_ae)
open SkewTHalfPenalty SkewTHalfWindow

variable {t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1)

include ht in
theorem exists_winner :
    ∃ a : Path → Point, Measurable a ∧ ∀ x, a x ∈ insert 0 smooth ∧
      (x ∈ good → IsMaxOn (limit t x) (insert 0 smooth) (a x)) :=
  SmoothingPoissonWinner.exists_winner (loss_kernel ht) (fun _ hx ↦ attained ht hx)

noncomputable def winner : Path → Point := (exists_winner ht).choose

theorem measurable_winner : Measurable (winner ht) := (exists_winner ht).choose_spec.1

noncomputable def value (x : Path) : ℝ := limit t x (winner ht x)

theorem measurable_value : Measurable (value ht) :=
  (SmoothingPoissonWinner.measurable_contrast (loss_kernel ht)).comp
    (measurable_id.prodMk (measurable_winner ht))

theorem winner_spec (x : Path) (hx : x ∈ good) :
    winner ht x ∈ insert 0 smooth ∧ IsMaxOn (limit t x) (insert 0 smooth) (winner ht x) :=
  ⟨((exists_winner ht).choose_spec.2 x).1, ((exists_winner ht).choose_spec.2 x).2 hx⟩

include ht in
theorem unique : ∀ᵐ x ∂stdExpSpace, {p | p ∈ insert (0 : Point) smooth ∧
    IsMaxOn (limit t x) (insert 0 smooth) p}.Subsingleton := by
  refine SmoothingPoissonWinner.unique (loss_kernel ht) (SkewTHalfKernel.kernel ht.1)
    (funext (SkewTHalfKernel.kernel_loss ht.1)) (measurable_value ht) ?_
  intro x hx
  obtain ⟨hp, hm⟩ := winner_spec ht x hx
  exact hm.isLUB hp

theorem unique_winner : ∀ᵐ x ∂stdExpSpace, ∀ p : Point,
    (p ∈ insert 0 smooth ∧ IsMaxOn (limit t x) (insert 0 smooth) p) ↔ p = winner ht x := by
  filter_upwards [good_ae gap_upper_ae, unique ht] with x hx hi
  have hw := winner_spec ht x hx
  intro p
  exact ⟨fun hp ↦ hi hp hw, fun he ↦ he.symm ▸ hw⟩

theorem limit_zero (x : Path) : limit 0 x = LeftEMGEdgeWindow.limit x := by
  ext p
  simp only [limit, penalty, loss, SkewStudentCDF.cdfInv, ↓reduceIte,
    LeftEMGEdgeWindow.limit, LeftEMGEdgeRace.criterion, LeftEMGEdgeRace.loss, sub_sub]

/-- At zero inverse degrees of freedom the entire winner, including
the hard decision and the selected gain, agrees with the Gaussian edge. -/
theorem winner_zero (h : (0 : ℝ) ∈ Icc (0 : ℝ) 1) :
    ∀ᵐ x ∂stdExpSpace, winner h x = LeftEMGEdgeWinner.winner x ∧
      value h x = LeftEMGEdgeWinner.value x := by
  filter_upwards [good_ae gap_upper_ae, LeftEMGEdgeWinner.unique_winner] with x hx hu
  have hw := winner_spec h x hx
  rw [limit_zero] at hw
  have he := (hu _).mp hw
  exact ⟨he, by rw [value, limit_zero, he]; rfl⟩

end Asymptotics.SkewTHalfUnique
