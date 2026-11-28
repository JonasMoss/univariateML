module

public import Mathlib.Analysis.SpecialFunctions.Log.Deriv

@[expose] public section

namespace UnivariateML.W1Bounds

open Finset

/-- Enclose an exponential on an interval using a Taylor bound at each
endpoint. The endpoints and the error bounds can be computed over rationals. -/
theorem exp_mem_Icc {a b x : ℝ} (hx : x ∈ Set.Icc a b)
    (ha : |a| ≤ 1) (hb : |b| ≤ 1) {n : ℕ} (hn : 0 < n) :
    Real.exp x ∈ Set.Icc
      ((∑ i ∈ range n, a ^ i / i.factorial) - |a| ^ n * (n.succ / (n.factorial * n)))
      ((∑ i ∈ range n, b ^ i / i.factorial) + |b| ^ n * (n.succ / (n.factorial * n))) := by
  have hlo := (abs_le.mp (Real.exp_bound ha hn)).1
  have hhi := (abs_le.mp (Real.exp_bound hb hn)).2
  exact ⟨(by linarith : _ ≤ Real.exp a).trans (Real.exp_le_exp.mpr hx.1),
    (Real.exp_le_exp.mpr hx.2).trans (by linarith)⟩

/-- Reduce a bounded interval to the Taylor domain by dividing its
endpoints by a positive natural number. Clipping the lower bound at zero
keeps exponentiation monotone. -/
theorem exp_mem_Icc_scaled {a b x : ℝ} {m n : ℕ} (hx : x ∈ Set.Icc a b)
    (hm : 0 < m) (ha : |a / m| ≤ 1) (hb : |b / m| ≤ 1) (hn : 0 < n) :
    let lo := a / m
    let hi := b / m
    let err := fun u : ℝ ↦ |u| ^ n * (n.succ / (n.factorial * n))
    Real.exp x ∈ Set.Icc
      (max 0 ((∑ i ∈ range n, lo ^ i / i.factorial) - err lo) ^ m)
      (((∑ i ∈ range n, hi ^ i / i.factorial) + err hi) ^ m) := by
  have hm' : 0 < (m : ℝ) := Nat.cast_pos.mpr hm
  have h := exp_mem_Icc
    (show x / m ∈ Set.Icc (a / m) (b / m) from
      ⟨div_le_div_of_nonneg_right hx.1 hm'.le, div_le_div_of_nonneg_right hx.2 hm'.le⟩)
    ha hb hn
  have heq : Real.exp (x / m) ^ m = Real.exp x := by
    rw [← Real.exp_nat_mul]
    congr 1
    field_simp
  rw [← heq]
  exact ⟨pow_le_pow_left₀ (le_max_left _ _)
    (max_le (Real.exp_pos _).le h.1) _, pow_le_pow_left₀ (Real.exp_pos _).le h.2 _⟩

/-- Enclose a logarithm at a positive argument at least one, using the
series at the rational transform `(x-1)/(x+1)`. -/
theorem log_mem_Icc {x : ℝ} (hx : 1 ≤ x) (n : ℕ) :
    let t := (x - 1) / (x + 1)
    Real.log x ∈ Set.Icc
      (2 * ∑ i ∈ range n, t ^ (2 * i + 1) / (2 * i + 1))
      (2 * ((∑ i ∈ range n, t ^ (2 * i + 1) / (2 * i + 1)) +
        t ^ (2 * n + 1) / (1 - t ^ 2))) := by
  let t := (x - 1) / (x + 1)
  have hden : 0 < x + 1 := by linarith
  have ht : 0 ≤ t := div_nonneg (sub_nonneg.mpr hx) hden.le
  have ht' : t < 1 := (div_lt_one hden).mpr (by linarith)
  have heq : (1 + t) / (1 - t) = x := by
    apply (div_eq_iff (sub_ne_zero.mpr ht'.ne.symm)).2
    dsimp [t]
    field_simp
    ring
  have hlo := Real.sum_range_le_log_div ht ht' n
  have hhi := Real.log_div_le_sum_range_add ht ht' n
  rw [heq] at hlo hhi
  exact ⟨by linarith, by linarith⟩

end UnivariateML.W1Bounds

end
