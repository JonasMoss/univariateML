module

public import Asymptotics.Families.GenBetaRidgeIntensity
public import Asymptotics.Families.GenBetaRidgeIndependent
public import Asymptotics.Families.GenBetaRidgeBlockCount
public import Asymptotics.Basic.RarePower

set_option linter.style.header false

/-! # The Gumbel law for independent ridge blocks

At the ridge threshold the probability of no excursion on any
independent copy converges to the standard Gumbel CDF for both signs,
and to its square root for either sign alone.

## Deviations

Each copy has the exact Gaussian law within the block. Decoupling
distinct retained blocks from a single scan requires another comparison.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {J : ℕ → Type} [∀ n, Fintype (J n)] {S : Type*} [Fintype S]

variable (t : ∀ n, J n → ℝ) (x : ℝ)
  (ht : ∀ᶠ n in atTop, ∀ j, t n j ∈ Icc 0 (blockLength n))
  (hm : ∀ᶠ n in atTop, ∀ y ∈ Icc 0 (blockLength n), ∃ j, |y - t n j| ≤ 1 / (level x n) ^ 2)

include ht hm in
theorem independent_limit (σ : S → ℝ) (hs : ∀ s, |σ s| = 1) (hi : Function.Injective σ)
    {m : ℕ → ℕ} {a : ℝ}
    (ha : Tendsto (fun n ↦ (m n : ℝ) * (blockLength n / log n)) atTop (𝓝 a)) :
    Tendsto (fun n ↦ (Measure.pi (fun _ : Fin (m n) ↦ blockLaw (t n))).real
      (noHit (J := J n) (m n) σ (level x n))) atTop
      (𝓝 (exp (-(a * (Fintype.card S / 2 * exp (-x)))))) := by
  simp_rw [independent_prob]
  have hl := block_intensity t x ht hm σ hs hi
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have he : ∀ᶠ n : ℕ in atTop, blockLength n / log n * (log n / blockLength n) = 1 := by
    filter_upwards [hlog.eventually (eventually_gt_atTop 0),
      blockLength_top.eventually (eventually_gt_atTop 0)] with n hn hb
    change 0 < log n at hn
    field_simp
  apply BlockPacking.rare_power
  · have hp := block_ratio.mul hl
    rw [zero_mul] at hp
    refine hp.congr' ?_
    filter_upwards [he] with n hn
    rw [← mul_assoc, hn, one_mul]
  · refine (ha.mul hl).congr' ?_
    filter_upwards [he] with n hn
    rw [mul_assoc, ← mul_assoc (blockLength n / log n), hn, one_mul]

include ht hm in
theorem independent_gumbel :
    Tendsto (fun n ↦ (Measure.pi (fun _ : Fin (blockCount n) ↦ blockLaw (t n))).real
      (noHit (J := J n) (blockCount n) signs (level x n))) atTop (𝓝 (exp (-exp (-x)))) := by
  simpa using independent_limit t x ht hm signs signs_abs signs_injective block_fraction

#print axioms independent_gumbel


end
end Asymptotics.GenBetaRidge
end
