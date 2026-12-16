module

public import UnivariateML.Family.Trunc3Zero
import Mathlib.Tactic.IntervalCases

/-! Global size fits under zero inflation, with fixed binomial probability.
Deviations: the four-fit theorem is for the stated two observations and holds.
The general four-fit bound is a written proof. -/

@[expose] public section

open Set
namespace UnivariateML.TruncZero

noncomputable section

private def scaled (n : ℕ) : ℝ :=
  (3/32768 + (1/2 : ℝ)^n) * ((n.choose 9 : ℝ) * (1/2 : ℝ)^n)

private theorem scaled_eq {n : ℕ} (hn : 9 ≤ n) :
    inflatedBinom n 1 (fun _ : Fin 1 ↦ 9) (1/2, 3/32771) =
      (32768/32771 : ℝ)^2 * scaled n := by
  simp only [inflatedBinom, scaled, pow_one, Fin.prod_univ_one, show (1:ℝ) - 1/2 = 1/2 by norm_num]
  have h : (1/2 : ℝ)^9 * (1/2 : ℝ)^(n-9) = (1/2 : ℝ)^n := by
    rw [← pow_add, Nat.add_sub_of_le hn]
  rw [mul_assoc (n.choose 9 : ℝ), h]
  ring

private theorem scaled_step {n : ℕ} (hn : 17 ≤ n) : scaled (n+1) ≤ scaled n := by
  have h : (n+1).choose 9 ≤ n.choose 9 * 2 := by
    apply Nat.le_of_mul_le_mul_right _ (show 0 < n+1-9 by omega)
    rw [← Nat.choose_mul_succ_eq, mul_assoc]
    exact Nat.mul_le_mul_left _ (by omega)
  have hh : ((n+1).choose 9 : ℝ) ≤ (n.choose 9 : ℝ) * 2 := by exact_mod_cast h
  unfold scaled
  rw [pow_succ]
  refine mul_le_mul (by linarith [show 0 ≤ (1/2 : ℝ)^n by positivity]) ?_
    (by positivity) (by positivity)
  nlinarith [mul_le_mul_of_nonneg_right hh (show 0 ≤ (1/2 : ℝ)^n by positivity)]

private theorem scaled_tail (n : ℕ) (hn : 17 ≤ n) : scaled n ≤ scaled 17 := by
  induction n, hn using Nat.le_induction with
  | base => exact le_rfl
  | succ n hn ih => exact (scaled_step hn).trans ih

set_option maxHeartbeats 800000 in
-- Compute all nine binomial coefficients and compare the exact rational likelihoods.
private theorem scaled_peak (n : ℕ) (hn : 9 ≤ n) :
    scaled n ≤ 10010/2^29 ∧ (scaled n = 10010/2^29 ↔ n ∈ Icc 13 16) := by
  by_cases h : 17 ≤ n
  · have h17 : scaled 17 < 10010/2^29 := by
      norm_num [scaled, Nat.choose_eq_descFactorial_div_factorial, Nat.descFactorial, Nat.factorial]
    have lt := (scaled_tail n h).trans_lt h17
    exact ⟨lt.le, iff_of_false lt.ne (fun h' ↦ by have := h'.2; omega)⟩
  · interval_cases n <;>
      norm_num [scaled, mem_Icc, Nat.choose_eq_descFactorial_div_factorial,
        Nat.descFactorial, Nat.factorial]

/-- For counts 0 and 9, exactly sizes 13 through 16 maximize the likelihood. -/
theorem four_sizes :
    let F := fun n : ℕ ↦ inflatedBinom n 1 (fun _ : Fin 1 ↦ 9) (1/2, 3/32771)
    ∀ n ∈ Ici 9, IsMaxOn F (Ici 9) n ↔ n ∈ Icc 13 16 := by
  intro F n hn
  have h13 := (scaled_peak 13 (by decide)).2.mpr (by simp)
  have fac : 0 < (32768/32771 : ℝ)^2 := by norm_num
  constructor
  · intro hm
    have h : F 13 ≤ F n := hm (a := 13) (by simp)
    unfold F at h
    rw [scaled_eq (by decide : 9 ≤ 13), scaled_eq hn, h13] at h
    exact (scaled_peak n hn).2.mp
      (le_antisymm (scaled_peak n hn).1 ((mul_le_mul_iff_right₀ fac).mp h))
  · intro hw j hj
    change F j ≤ F n
    unfold F
    rw [scaled_eq hj, scaled_eq hn, (scaled_peak n hn).2.mpr hw]
    exact mul_le_mul_of_nonneg_left (scaled_peak j hj).1 fac.le

end
end UnivariateML.TruncZero
