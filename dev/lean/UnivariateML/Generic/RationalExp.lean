module

public import UnivariateML.Generic.W1Bounds
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Executable rational bounds for exponential and logarithm witnesses

## Deviations
The reduction factor and series length are supplied. The checker can
reject correct witnesses when the chosen precision is insufficient.
-/

@[expose] public section

namespace UnivariateML.Generic.RationalExp

open Real Finset Set

structure Box where
  lo : ℚ
  hi : ℚ

def Box.Has (b : Box) (x : ℝ) := x ∈ Icc (b.lo : ℝ) (b.hi : ℝ)

def series (n : ℕ) (u : ℚ) := ∑ j ∈ range n, u ^ j / j.factorial

def err (n : ℕ) (u : ℚ) := |u| ^ n * ((n.succ : ℚ) / (n.factorial * (n : ℚ)))

def bounds (m n : ℕ) (x : ℚ) : Box :=
  let u := x / m
  ⟨max 0 (series n u - err n u) ^ m, (series n u + err n u) ^ m⟩

def Covers (m n : ℕ) (x : ℚ) := 0 < m ∧ 0 < n ∧ |x / m| ≤ 1

instance (m n : ℕ) (x : ℚ) : Decidable (Covers m n x) := by
  unfold Covers
  infer_instance

theorem bounds_correct {m n : ℕ} {x : ℚ} (h : Covers m n x) :
    (bounds m n x).Has (exp x) := by
  have hr : |(x : ℝ) / m| ≤ 1 := by exact_mod_cast h.2.2
  have he := W1Bounds.exp_mem_Icc_scaled (show (x : ℝ) ∈ Icc (x : ℝ) (x : ℝ) from
    ⟨le_rfl, le_rfl⟩) h.1 hr hr h.2.1
  simp only [Box.Has, bounds, series, err]
  push_cast
  simpa only [Nat.cast_succ] using he

/-- Verify proposed bounds on log x by checking the inverse function. -/
def LogCheck (m n : ℕ) (x : ℚ) (z : Box) :=
  Covers m n z.lo ∧ Covers m n z.hi ∧
  (bounds m n z.lo).hi ≤ x ∧ x ≤ (bounds m n z.hi).lo

instance (m n : ℕ) (x : ℚ) (z : Box) : Decidable (LogCheck m n x z) := by
  unfold LogCheck
  infer_instance

theorem log_correct {m n : ℕ} {x : ℚ} {z : Box} (hx : 0 < x) (h : LogCheck m n x z) :
    z.Has (log x) := by
  have hp : 0 < (x : ℝ) := by exact_mod_cast hx
  exact ⟨(le_log_iff_exp_le hp).mpr ((bounds_correct h.1).2.trans (by exact_mod_cast h.2.2.1)),
    (log_le_iff_le_exp hp).mpr (le_trans (by exact_mod_cast h.2.2.2)
      (bounds_correct h.2.1).1)⟩

def PowerCheck (m n : ℕ) (k : ℚ) (z w : Box) :=
  Covers m n (k * z.lo) ∧ Covers m n (k * z.hi) ∧
  w.lo ≤ (bounds m n (k * z.lo)).lo ∧ (bounds m n (k * z.hi)).hi ≤ w.hi

instance (m n : ℕ) (k : ℚ) (z w : Box) : Decidable (PowerCheck m n k z w) := by
  unfold PowerCheck
  infer_instance

theorem power_correct {m n : ℕ} {k : ℚ} {z w : Box} {y : ℝ} (hk : 0 < k)
    (hz : z.Has y) (h : PowerCheck m n k z w) : w.Has (exp (k * y)) := by
  have hp : 0 ≤ (k : ℝ) := by exact_mod_cast hk.le
  have hl := bounds_correct h.1
  have hu := bounds_correct h.2.1
  unfold Box.Has at hl hu
  rw [Rat.cast_mul] at hl hu
  exact ⟨(le_trans (by exact_mod_cast h.2.2.1) hl.1).trans
      (exp_le_exp.mpr (mul_le_mul_of_nonneg_left hz.1 hp)),
    (exp_le_exp.mpr (mul_le_mul_of_nonneg_left hz.2 hp)).trans
      (hu.2.trans (by exact_mod_cast h.2.2.2))⟩

end UnivariateML.Generic.RationalExp
