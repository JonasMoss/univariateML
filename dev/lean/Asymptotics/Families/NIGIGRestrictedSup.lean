module

public import Asymptotics.Families.NIGIGApprox
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fitted IG supremum on the full sample

The restricted fit compares all translated and reflected positive-rate
inverse Gaussian trials supporting the sample. Strict exceedance of a
given likelihood level persists in a neighborhood of the sample, so
the real supremum is Borel measurable.

## Deviations

The real supremum is zero on unbounded samples by convention. This
module neither presupposes nor establishes attainment of the supremum.
-/

@[expose] public section
open Set Real Topology Filter MeasureTheory
open UnivariateML.NIGFaces
namespace Asymptotics.NIGIGRestricted
open NIGDistinctEscape NIGContinuationIGIdentify

variable {n : ℕ} {ε : ℝ}

noncomputable def values (y : Fin n → ℝ) : Set ℝ :=
  {b | ∃ σ H T u : ℝ, (σ = 1 ∨ σ = -1) ∧ 0 < H ∧ 0 < T ∧ (∀ j, 0 < σ * (y j - u)) ∧
    b = ∑ j, log (igDensity H T (σ * (y j - u)))}

noncomputable def supLog (y : Fin n → ℝ) := sSup (values y)

theorem values_nonempty (y : Fin n → ℝ) : (values y).Nonempty := by
  obtain ⟨a, ha⟩ := (finite_range y).bddBelow
  refine ⟨_, 1, 1, 1, a - 1, .inl rfl, one_pos, one_pos, ?_, rfl⟩
  intro i
  simpa only [one_mul, sub_pos] using
    (sub_lt_self a one_pos).trans_le (ha (mem_range_self i))

theorem values_eq (he : ε = 1 ∨ ε = -1) (μ : ℝ) (y : Fin n → ℝ) :
    values (fun i ↦ ε * (y i - μ)) = values y := by
  ext b
  constructor
  · rintro ⟨σ, H, T, u, hs, hh, ht, hx, hb⟩
    have h (x : ℝ) : ε * σ * (x - (μ + ε * u)) = σ * (ε * (x - μ) - u) := by
      rcases he with rfl | rfl <;> ring
    refine ⟨ε * σ, H, T, μ + ε * u, ?_, hh, ht, ?_, ?_⟩
    · rcases he with rfl | rfl <;> rcases hs with rfl | rfl <;> norm_num
    · simpa only [h] using hx
    · simpa only [h] using hb
  · rintro ⟨σ, H, T, u, hs, hh, ht, hx, hb⟩
    have h (x : ℝ) : ε * σ * (ε * (x - μ) - ε * (u - μ)) = σ * (x - u) := by
      rcases he with rfl | rfl <;> ring
    refine ⟨ε * σ, H, T, ε * (u - μ), ?_, hh, ht, ?_, ?_⟩
    · rcases he with rfl | rfl <;> rcases hs with rfl | rfl <;> norm_num
    · simpa only [h] using hx
    · simpa only [h] using hb

theorem sup_eq (he : ε = 1 ∨ ε = -1) (μ : ℝ) (y : Fin n → ℝ) :
    supLog (fun i ↦ ε * (y i - μ)) = supLog y :=
  congrArg sSup (values_eq he μ y)

private theorem exceeds_open (n : ℕ) (a : ℝ) :
    IsOpen {y : Fin n → ℝ | ∃ b ∈ values y, a < b} := by
  apply isOpen_iff_mem_nhds.mpr
  rintro y ⟨b, ⟨σ, H, T, u, hs, hh, ht, hx, rfl⟩, hb⟩
  let f (j : Fin n) (x : Fin n → ℝ) := σ * (x j - u)
  have hf (j : Fin n) : Continuous (f j) := by unfold f; fun_prop
  have hx' : ∀ᶠ x in 𝓝 y, ∀ j, 0 < f j x :=
    eventually_all.mpr fun j ↦ (hf j).continuousAt.eventually (lt_mem_nhds (hx j))
  have hc : ContinuousAt (fun x ↦ ∑ j, log (igDensity H T (f j x))) y := by
    unfold ContinuousAt
    apply tendsto_finsetSum
    intro j _
    exact (((igDensity_continuous hh ht.le).comp (hf j)).continuousAt.log
      ((side_pos_iff hh).mpr (hx j)).ne').tendsto
  filter_upwards [hx', hc.eventually (lt_mem_nhds hb)] with x hpos hgt
  exact ⟨_, ⟨σ, H, T, u, hs, hh, ht, hpos, rfl⟩, hgt⟩

theorem measurable_supLog (n : ℕ) : Measurable (supLog (n := n)) := by
  have hm : MeasurableSet {y : Fin n → ℝ | BddAbove (values y)} := by
    have he : {y : Fin n → ℝ | BddAbove (values y)} =
        ⋃ k : ℕ, {y : Fin n → ℝ | ∃ b ∈ values y, (k : ℝ) < b}ᶜ := by
      ext y
      rw [mem_iUnion]
      constructor
      · rintro ⟨a, ha⟩
        obtain ⟨k, hk⟩ := exists_nat_ge a
        exact ⟨k, fun ⟨_, hb, hgt⟩ ↦ hgt.not_ge ((ha hb).trans hk)⟩
      · rintro ⟨k, hk⟩
        exact ⟨k, fun b hb ↦ le_of_not_gt fun ht ↦ hk ⟨b, hb, ht⟩⟩
    rw [he]
    exact MeasurableSet.iUnion fun k ↦ (exceeds_open n k).measurableSet.compl
  apply measurable_of_Ioi
  intro a
  have he : supLog (n := n) ⁻¹' Ioi a =
      ({y | BddAbove (values y)} ∩ {y | ∃ b ∈ values y, a < b}) ∪
      ({y | BddAbove (values y)}ᶜ ∩ {y | a < (0 : ℝ)}) := by
    ext y
    by_cases hb : BddAbove (values y)
    · simp only [supLog, mem_preimage, mem_Ioi, lt_csSup_iff hb (values_nonempty y),
        mem_union, mem_inter_iff, mem_compl_iff, mem_ofPred_eq, hb, true_and, not_true,
        false_and, or_false]
    · simp [supLog, hb]
  rw [he]
  exact (hm.inter (exceeds_open n a).measurableSet).union
    (hm.compl.inter (measurableSet_lt measurable_const measurable_const))

end Asymptotics.NIGIGRestricted
