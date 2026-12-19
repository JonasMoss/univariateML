module

public import Asymptotics.Families.GenBetaRidgeOmitted
public import Asymptotics.Families.GenBetaRidgeSmallBlock
import Asymptotics.Families.GenBetaRidgeIndependent
import Asymptotics.Basic.Bonferroni

set_option linter.style.header false

/-! # Excursions between retained Gaussian blocks

Restrict the grid to each gap and to the terminal remainder. The union
bound and the short-block estimate control all these restrictions at once,
independently of the number of grid points.

## Deviations

The bound allows overlapping intervals and repeated or empty grids.
It does not assume independence between the omitted intervals.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

private theorem duplicated_prob {J : Type} [Fintype J] (t : J → ℝ) (u : ℝ) :
    (gridGaussian (fun i : Bool × J ↦ exp (t i.2))).real {w | ∃ i, u < signs i.1 * w i} =
      blockProb t signs u := by
  have hl : HasLaw (fun x (i : Bool × J) ↦ x i.2)
      (gridGaussian (fun i : Bool × J ↦ exp (t i.2))) (blockLaw t) :=
    grid_project Prod.snd (fun _ _ ↦ rfl)
  have hm : MeasurableSet {w : Bool × J → ℝ | ∃ i, u < signs i.1 * w i} := by
    rw [Set.ofPred_exists]
    exact MeasurableSet.iUnion fun i ↦ measurableSet_lt measurable_const (by fun_prop)
  rw [← hl.measureReal_eq hm]
  simp [blockProb, exceed, Prod.exists]

private theorem cover_bound {J : Type} [Fintype J] (t : J → ℝ) (m : ℕ) (c : Fin m → ℝ)
    {u d b D : ℝ} (hd : 0 ≤ d) (hD : 0 ≤ D)
    (ht : ∀ j, (∃ i, t j - c i ∈ Icc 0 d) ∨ t j - b ∈ Icc 0 D)
    (p : ℝ → ℝ)
    (hp : ∀ {K : Type} [Fintype K] (r : K → ℝ) (a T : ℝ), 0 ≤ T →
      (∀ k, r k - a ∈ Icc 0 T) → blockProb r signs u ≤ p T) :
    blockProb t signs u ≤ m * p d + p D := by
  classical
  let U (a T : ℝ) := {j | t j - a ∈ Icc 0 T}
  let E (a T : ℝ) := {x : J → ℝ | ∃ s, ∃ j : U a T, u < signs s * x j.val}
  have he (a T : ℝ) (hT : 0 ≤ T) : (blockLaw t).real (E a T) ≤ p T := by
    have hl : HasLaw (fun x (j : U a T) ↦ x j.val)
        (blockLaw (fun j : U a T ↦ t j.val)) (blockLaw t) :=
      grid_project Subtype.val (fun _ _ ↦ rfl)
    exact (hl.measureReal_eq (exceed_measurable signs u)).trans_le
      (hp (fun j : U a T ↦ t j.val) a T hT (fun j ↦ j.property))
  have hs : exceed (J := J) signs u ⊆ (⋃ i, E (c i) d) ∪ E b D := by
    rintro x ⟨s, j, hx⟩
    rcases ht j with ⟨i, hi⟩ | hj
    · exact Or.inl (mem_iUnion.mpr ⟨i, s, ⟨j, hi⟩, hx⟩)
    · exact Or.inr ⟨s, ⟨j, hj⟩, hx⟩
  refine (measureReal_mono (μ := blockLaw t) hs).trans
    ((measureReal_union_le _ _).trans (add_le_add ?_ (he b D hD)))
  simpa only [Fintype.card_fin] using
    Bonferroni.union_upper (P := blockLaw t) (fun i ↦ E (c i) d) (fun i ↦ he (c i) d hd)

theorem gap_tail (x : ℝ) :
    ∃ e : ℕ → ℝ, Tendsto e atTop (𝓝 0) ∧
      ∀ᶠ n in atTop, ∀ {J : Type} [Fintype J] (t : J → ℝ), (∀ j, omitted n (t j)) →
        (gridGaussian (fun i : Bool × J ↦ exp (t i.2))).real
          {w | ∃ i, level x n < signs i.1 * w i} ≤ e n := by
  obtain ⟨C, _, h⟩ := small_block x
  refine ⟨_, omitted_zero C, ?_⟩
  filter_upwards [h, radius_atTop.eventually (eventually_ge_atTop 0),
    blockLength_top.eventually (eventually_ge_atTop 0)] with n hn hr hb
  intro J _ t ht
  rw [duplicated_prob]
  exact cover_bound t (blockCount n) (fun i ↦ origin n i + blockLength n)
    (b := log n - 10 * radius n - 2 * blockLength n)
    (d := 60 * radius n) (D := 2 * blockLength n)
    (by positivity) (by positivity) ht (fun T ↦ C * (T + 1) / log n) hn

end Asymptotics.GenBetaRidge
end
