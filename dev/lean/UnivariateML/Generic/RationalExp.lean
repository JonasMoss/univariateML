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
def DirectLog (m n : ℕ) (x : ℚ) (z : Box) :=
  Covers m n z.lo ∧ Covers m n z.hi ∧
  (bounds m n z.lo).hi ≤ x ∧ x ≤ (bounds m n z.hi).lo

instance (m n : ℕ) (x : ℚ) (z : Box) : Decidable (DirectLog m n x z) := by
  unfold DirectLog
  infer_instance

theorem direct_correct {m n : ℕ} {x : ℚ} {z : Box} (hx : 0 < x) (h : DirectLog m n x z) :
    z.Has (log x) := by
  have hp : 0 < (x : ℝ) := by exact_mod_cast hx
  exact ⟨(le_log_iff_exp_le hp).mpr ((bounds_correct h.1).2.trans (by exact_mod_cast h.2.2.1)),
    (log_le_iff_le_exp hp).mpr (le_trans (by exact_mod_cast h.2.2.2)
      (bounds_correct h.2.1).1)⟩

/-- A fixed enclosure checked by the same Taylor bounds as any other log. -/
def logTwoBox : Box :=
  let q : ℚ := 6931471805599453094172321214581765680755001343602552
  ⟨q / 10^52, (q+1) / 10^52⟩

/-- The exponent is a heuristic. Soundness holds for any integer. -/
def binade (x : ℚ) : ℤ := (x.num.natAbs.log2 : ℤ) - x.den.log2

def offLo (e : ℤ) : ℚ := min (e * logTwoBox.lo) (e * logTwoBox.hi)
def offHi (e : ℤ) : ℚ := max (e * logTwoBox.lo) (e * logTwoBox.hi)

def ReducedLog (n : ℕ) (x : ℚ) (z : Box) (e : ℤ) :=
  DirectLog 6 48 2 logTwoBox ∧
  DirectLog 2 n (x / 2^e) ⟨z.lo - offLo e, z.hi - offHi e⟩

instance (n : ℕ) (x : ℚ) (z : Box) (e : ℤ) : Decidable (ReducedLog n x z e) := by
  unfold ReducedLog
  infer_instance

theorem reduced_correct {n : ℕ} {x : ℚ} {z : Box} {e : ℤ}
    (hx : 0 < x) (h : ReducedLog n x z e) : z.Has (log x) := by
  have ht := direct_correct (by norm_num : (0 : ℚ) < 2) h.1
  have hu := direct_correct (show 0 < x / (2 : ℚ)^e by positivity) h.2
  change (logTwoBox.lo : ℝ) ≤ log ((2 : ℚ) : ℝ) ∧
    log ((2 : ℚ) : ℝ) ≤ logTwoBox.hi at ht
  push_cast at ht
  have ho : (offLo e : ℝ) ≤ e * log 2 ∧ e * log 2 ≤ (offHi e : ℝ) := by
    unfold offLo offHi
    push_cast
    rcases le_total (0 : ℝ) e with he|he
    · exact ⟨(min_le_left _ _).trans (mul_le_mul_of_nonneg_left ht.1 he),
        (mul_le_mul_of_nonneg_left ht.2 he).trans (le_max_right _ _)⟩
    · exact ⟨(min_le_right _ _).trans (mul_le_mul_of_nonpos_left ht.2 he),
        (mul_le_mul_of_nonpos_left ht.1 he).trans (le_max_left _ _)⟩
  simp only [Box.Has, Set.mem_Icc, Rat.cast_sub, Rat.cast_div, Rat.cast_zpow,
    Rat.cast_ofNat] at hu
  rw [Real.log_div (by exact_mod_cast hx.ne') (by positivity), Real.log_zpow] at hu
  exact ⟨by linarith [hu.1, ho.1], by linarith [hu.2, ho.2]⟩

def LogCheck (m n : ℕ) (x : ℚ) (z : Box) :=
  if m = 16 ∧ (16 < |z.lo| ∨ 16 < |z.hi|) then ReducedLog n x z (binade x)
  else DirectLog m n x z

instance (m n : ℕ) (x : ℚ) (z : Box) : Decidable (LogCheck m n x z) := by
  unfold LogCheck
  infer_instance

theorem log_correct {m n : ℕ} {x : ℚ} {z : Box} (hx : 0 < x) (h : LogCheck m n x z) :
    z.Has (log x) := by
  unfold LogCheck at h
  split at h
  · exact reduced_correct hx h
  · exact direct_correct hx h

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
