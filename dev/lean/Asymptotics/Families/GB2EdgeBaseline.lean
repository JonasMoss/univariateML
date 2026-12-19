module

public import Asymptotics.Families.GB2EdgeRanks
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # The hard exponential baseline from Rényi spacings

Summing all centered ranks cancels the spacing denominators. Thus the
bulk rate of the fitted hard trial depends on just the first and last
arrival, and tends to one along every path satisfying the arrival law.

## Deviations

The rate for zero or one observation is assigned the value one.
The likelihood identity is for samples of at least two observations.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

def hardRate (E : ℕ → ℝ) (m : ℕ) := if 1 < m then (m:ℝ) / (E (m-1) - E 0) else 1

variable {E : ℕ → ℝ}

theorem hardRate_pos (h : StrictMono E) (m : ℕ) : 0 < hardRate E m := by
  unfold hardRate
  split_ifs with hm
  · exact div_pos (Nat.cast_pos.mpr (by omega)) (sub_pos.mpr (h (by omega)))
  · exact one_pos

theorem hardRate_limit (hE : Tendsto (fun n ↦ E n / (n : ℝ)) atTop (𝓝 1)) :
    Tendsto (hardRate E) atTop (𝓝 1) := by
  apply (tendsto_add_atTop_iff_nat 1).mp
  have ht := tendsto_natCast_atTop_atTop (R := ℝ)
  have ha := (tendsto_const_nhds (x := (1:ℝ))).div_atTop ht
  have hb := (tendsto_const_nhds (x := E 0)).div_atTop ht
  have hu := (ha.const_add 1).div (hE.sub hb) (by norm_num)
  rw [add_zero,sub_zero,div_one] at hu
  apply hu.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [hardRate,ite_eq_left (show 1 < n+1 by omega),Nat.add_sub_cancel,
    Nat.cast_add, Nat.cast_one, Pi.div_apply, ← sub_div]
  have hne : (n : ℝ) ≠ 0 := by positivity
  rw [show 1 + 1/(n : ℝ) = ((n : ℝ)+1)/n by field_simp, div_div_div_cancel_right₀ hne]

private theorem sum_prefix (f : ℕ → ℝ) (n : ℕ) :
    (∑ i ∈ Finset.range (n+1), ∑ j ∈ Finset.range i, f j) =
      ∑ j ∈ Finset.range n, ((n : ℝ)-j)*f j := by
  induction n with
  | zero => simp
  | succ n ih =>
    rw [Finset.sum_range_succ,ih,Finset.sum_range_succ f,
      Finset.sum_range_succ (fun j ↦ ((↑(n+1:ℕ):ℝ)-j)*f j),← add_assoc, ← Finset.sum_add_distrib]
    push_cast
    congr 1
    · exact Finset.sum_congr rfl fun _ _ ↦ by ring
    · ring

private theorem depth_formula (E : ℕ → ℝ) (n i : ℕ) :
    depth E (n+1) i = ((n+1:ℕ):ℝ) * ∑ j ∈ Finset.range i,
      (E (j+1) - E j) / ((n-j:ℕ):ℝ) := by
  unfold depth OrderedArrivals.coupled
  rw [Finset.sum_range_succ' _ i, Finset.sum_range_one, add_sub_cancel_right,Finset.mul_sum]
  simp only [spacing,Nat.succ_sub_succ_eq_sub]

theorem depth_sum (E : ℕ → ℝ) (n : ℕ) :
    (∑ i ∈ Finset.range (n+1), depth E (n+1) i / ((n+1:ℕ):ℝ)) = E n - E 0 := by
  simp_rw [depth_formula,mul_div_cancel_left₀ _ (by positivity : ((n+1:ℕ):ℝ) ≠ 0)]
  rw [sum_prefix,← Finset.sum_range_sub E]
  apply Finset.sum_congr rfl
  intro j hj
  have hne : (n : ℝ) - j ≠ 0 := (sub_pos.mpr (by exact_mod_cast Finset.mem_range.mp hj)).ne'
  rw [Nat.cast_sub (Finset.mem_range.mp hj).le, mul_div_cancel₀ _ hne]

theorem hardRate_sum (_h : StrictMono E) {n : ℕ} (hn : 1 < n) :
    (∑ i ∈ Finset.range n, depth E n i / n) = n / hardRate E n := by
  cases n with
  | zero => omega
  | succ n =>
    rw [hardRate,ite_eq_left hn,Nat.add_sub_cancel,depth_sum,
      div_div_cancel₀ (by positivity : ((n+1:ℕ):ℝ) ≠ 0)]

end
end Asymptotics.GB2Edge
end
