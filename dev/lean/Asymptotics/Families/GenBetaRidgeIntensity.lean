module

public import Asymptotics.Families.GenBetaRidgeBlock

set_option linter.style.header false

/-! # Extreme levels and opposite signs on one ridge block

The two-sided intensity at the Gumbel level is twice the one-sided
intensity. Inclusion-exclusion then rules out opposite signs on the
same block to first order.

## Deviations

The grid can vary with the sample size. The result concerns high
points on this grid and makes no uniqueness claim for their locations.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {J : ℕ → Type} [∀ n, Fintype (J n)] {S : Type*} [Fintype S]

def signs : Bool → ℝ := fun b ↦ if b then 1 else -1

theorem signs_abs (b : Bool) : |signs b| = 1 := by cases b <;> simp [signs]

theorem signs_injective : Function.Injective signs := by
  intro a b
  cases a <;> cases b <;> norm_num [signs]

variable (t : ∀ n, J n → ℝ) (x : ℝ)
  (ht : ∀ᶠ n in atTop, ∀ j, t n j ∈ Icc 0 (blockLength n))
  (hm : ∀ᶠ n in atTop, ∀ y ∈ Icc 0 (blockLength n), ∃ j, |y - t n j| ≤ 1 / (level x n) ^ 2)

include ht hm in
theorem block_intensity (σ : S → ℝ) (hs : ∀ s, |σ s| = 1) (hi : Function.Injective σ) :
    Tendsto (fun n : ℕ ↦ log n / blockLength n * blockProb (t n) σ (level x n))
      atTop (𝓝 ((Fintype.card S : ℝ) / 2 * exp (-x))) := by
  have h := (block_limit t σ hs hi (level_top x) blockLength_top
    (blockLength_le x) ht hm).const_mul (π / frequency * exp (-x))
  have hk := frequency_pos
  have he := exp_pos x
  rw [show π / frequency * exp (-x) * (Fintype.card S * (frequency / (2 * π))) =
      (Fintype.card S : ℝ) / 2 * exp (-x) by field_simp] at h
  refine h.congr' ?_
  filter_upwards [exp_level x] with n hn
  rw [hn, exp_neg]
  field_simp

include ht hm in
theorem block_opposite :
    Tendsto (fun n : ℕ ↦ log n / blockLength n * (blockLaw (t n)).real
      (hit id 1 (level x n) ∩ hit id (-1) (level x n))) atTop (𝓝 0) := by
  have hone (s : ℝ) (hs : |s| = 1) :
      Tendsto (fun n : ℕ ↦ log n / blockLength n * (blockLaw (t n)).real (hit id s (level x n)))
        atTop (𝓝 (1 / 2 * exp (-x))) := by
    simpa [blockProb, exceed, hit] using block_intensity t x ht hm (fun _ : Unit ↦ s)
      (fun _ ↦ hs) (Function.injective_of_subsingleton _)
  have h := ((hone 1 (by simp)).add (hone (-1) (by simp))).sub
    (block_intensity t x ht hm signs signs_abs signs_injective)
  rw [show (1 : ℝ) / 2 * exp (-x) + 1 / 2 * exp (-x) -
      (Fintype.card Bool : ℝ) / 2 * exp (-x) = 0 by simp; ring] at h
  refine h.congr' (Eventually.of_forall fun n ↦ ?_)
  have hu : exceed (J := J n) signs (level x n) =
      hit id 1 (level x n) ∪ hit id (-1) (level x n) := by
    ext w
    simp only [exceed, hit, mem_union, mem_ofPred_eq, Bool.exists_bool, signs, id_eq]
    simp [or_comm]
  have he := measureReal_union_add_inter (μ := blockLaw (t n)) (s := hit id 1 (level x n))
    (hit_measurable id (-1) (level x n))
  dsimp only [blockProb]
  rw [hu, ← mul_add, ← he, mul_add]
  ring

end
end Asymptotics.GenBetaRidge
end
