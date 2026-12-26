module

public import UnivariateML.Family.Lomax
public import UnivariateML.Family.LogisticCheck
public import UnivariateML.Generic.Binary64Search
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Single-parameter Lomax rounding

For fixed rate, enclose the reciprocal mean log by rational interval arithmetic.
For fixed shape, the log-rate derivative at a positive rational rate is rational.
Evaluate it exactly at rounding cuts, allowing equality at owned endpoints.

## Deviations

These sufficient checks require finite words and strictly positive observations.
Constant samples and a rounded free parameter of positive zero are allowed.
The sufficient test for shape overflow uses the upper bound log(1 + t) ≤ t.
-/

@[expose] public section
namespace UnivariateML.Lomax.Check
open Set Real Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Logistic.Check (pointBox Fits fits_correct)
open Weibull.Check (rational cast_rational lowerCut upperCut)

variable {n m d : ℕ} {xs : Fin n → ℕ} {rate κ : ℕ}

def Inputs (xs : Fin n → ℕ) (w : ℕ) :=
  0 < n ∧ (∀ i, finite (xs i) ∧ 0 < rational (xs i)) ∧ finite w ∧ 0 < rational w

instance (xs : Fin n → ℕ) (w : ℕ) : Decidable (Inputs xs w) := by
  unfold Inputs finite
  infer_instance

theorem Inputs.correct {w : ℕ} (h : Inputs xs w) :
    (∀ i, finite (xs i)) ∧ (∀ i, 0 < (decode ∘ xs) i) ∧ finite w ∧ 0 < decode w := by
  refine ⟨fun i ↦ (h.2.1 i).1, fun i ↦ ?_, h.2.2.1, ?_⟩
  · rw [Function.comp_apply, ← cast_rational]
    exact Rat.cast_pos.mpr (h.2.1 i).2
  · rw [← cast_rational]
    exact Rat.cast_pos.mpr h.2.2.2

-- Work over exact rationals so reciprocation never rounds the observations.
namespace Conditional
variable (inv : Bool)

def data (x : ℚ) := if inv then x⁻¹ else x

noncomputable def obs (xs : Fin n → ℕ) (i : Fin n) :=
  if inv then (decode (xs i))⁻¹ else decode (xs i)

theorem data_pos {x : ℚ} (h : 0 < x) : 0 < data inv x := by
  unfold data
  split <;> positivity

theorem obs_pos (h : ∀ i, 0 < (decode ∘ xs) i) (i : Fin n) : 0 < obs inv xs i := by
  have hx : 0 < decode (xs i) := h i
  unfold obs
  split <;> positivity

def HeldRate (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (rate κ : ℕ) :=
  Inputs xs rate ∧ finite κ ∧
  (∀ i, LogCheck m d (1 + rational rate * data inv (rational (xs i))) (z i)) ∧
  0 < (total z).lo ∧ Fits (product (pointBox n) (inverse (total z))) κ

instance (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (rate κ : ℕ) :
    Decidable (HeldRate inv m d xs z rate κ) := by
  unfold HeldRate finite
  infer_instance

theorem HeldRate.certified {z : Fin n → Box} (h : HeldRate inv m d xs z rate κ) :
    (∀ i, finite (xs i)) ∧ finite rate ∧ 0 < decode rate ∧
    ∃ k, 0 < k ∧ IsMaxOn (fun a ↦ logLik (obs inv xs) a (decode rate)) (Ioi 0) k ∧
      rounds k κ ∧ ∀ a, 0 < a →
        IsMaxOn (fun b ↦ logLik (obs inv xs) b (decode rate)) (Ioi 0) a → a = k := by
  obtain ⟨inp, fw, logs, pos, fit⟩ := h
  obtain ⟨fx, hx0, fr, hr⟩ := inp.correct
  have hx := obs_pos inv hx0
  obtain ⟨k, ⟨hk, best⟩, uniq⟩ := heldRate_unique inp.1 hx hr
  refine ⟨fx, fr, hr, k, hk, best, ?_, fun a ha hm ↦ uniq a ⟨ha, hm⟩⟩
  have eq : k = shape (obs inv xs) (decode rate) := by
    by_contra ne
    have H := shape_profile inp.1 hx hr
    exact (H.2 k hk ne).not_ge (best H.1)
  have hz (i : Fin n) : (z i).Has (log (1 + decode rate * (obs inv xs) i)) := by
    have H := log_correct (add_pos zero_lt_one
      (mul_pos inp.2.2.2 (data_pos inv (inp.2.1 i).2))) (logs i)
    cases inv <;> simpa only [Bool.false_eq_true, ↓reduceIte, Rat.cast_add, Rat.cast_one,
      Rat.cast_mul, data, obs, Rat.cast_inv, cast_rational]
      using H
  rw [eq, shape, avg, inv_div, div_eq_mul_inv]
  apply fits_correct fw fit
  have hn : (pointBox n).Has (n : ℝ) := by
    simpa using (show (pointBox n).Has ((n : ℚ) : ℝ) from ⟨le_rfl, le_rfl⟩)
  exact product_has hn (inverse_has pos (total_has hz))

def cutScore (xs : Fin n → ℕ) (κ : ℕ) (c : ℚ) : ℚ :=
  n - (rational κ + 1) * ∑ i, (1 - (1 + c * data inv (rational (xs i)))⁻¹)

def HeldShape (xs : Fin n → ℕ) (rate κ : ℕ) :=
  Inputs xs κ ∧ finite rate ∧
  (lowerCut rate ≤ 0 ∨ 0 < cutScore inv xs κ (lowerCut rate) ∨
    cutScore inv xs κ (lowerCut rate) = 0 ∧ mag rate % 2 = 0) ∧
  0 < upperCut rate ∧ (cutScore inv xs κ (upperCut rate) < 0 ∨
    cutScore inv xs κ (upperCut rate) = 0 ∧ ownsRight rate)

instance (xs : Fin n → ℕ) (rate κ : ℕ) : Decidable (HeldShape inv xs rate κ) := by
  unfold HeldShape finite ownsRight
  infer_instance

theorem cutScore_correct {c : ℚ} (hc : 0 < c) :
    (cutScore inv xs κ c : ℝ) = logRateScore (obs inv xs) (decode κ) (log c) := by
  unfold cutScore logRateScore
  rw [exp_log (Rat.cast_pos.mpr hc)]
  push_cast
  cases inv <;> simp [data, obs, Rat.cast_inv, cast_rational]

private theorem score_zero {r : ℝ} (hn : 0 < n) (hx : ∀ i, 0 < (obs inv xs) i)
    (hk : 0 < decode κ) (hr : 0 < r)
    (best : IsMaxOn (logLik (obs inv xs) (decode κ)) (Ioi 0) r) :
    logRateScore (obs inv xs) (decode κ) (log r) = 0 := by
  have hd := (heldShape_score_strictAnti hn hx hk).1
  have mx : IsMaxOn (fun s ↦ logLik (obs inv xs) (decode κ) (exp s)) univ (log r) := by
    intro t _
    change logLik _ _ (exp t) ≤ logLik _ _ (exp (log r))
    rw [exp_log hr]
    exact best (exp_pos t)
  exact (mx.isLocalMax Filter.univ_mem).hasDerivAt_eq_zero (hd (log r))

theorem HeldShape.certified (h : HeldShape inv xs rate κ) :
    (∀ i, finite (xs i)) ∧ finite κ ∧ 0 < decode κ ∧
    ∃ r, 0 < r ∧ IsMaxOn (logLik (obs inv xs) (decode κ)) (Ioi 0) r ∧
      rounds r rate ∧ ∀ a, 0 < a →
        IsMaxOn (logLik (obs inv xs) (decode κ)) (Ioi 0) a → a = r := by
  obtain ⟨inp, fw, leftOk, hu, rightOk⟩ := h
  obtain ⟨fx, hx0, fk, hk⟩ := inp.correct
  have hx := obs_pos inv hx0
  obtain ⟨r, ⟨hr, best⟩, uniq⟩ := heldShape_unique inp.1 hx hk
  refine ⟨fx, fk, hk, r, hr, best, ?_, fun a ha hm ↦ uniq a ⟨ha, hm⟩⟩
  have anti := (heldShape_score_strictAnti inp.1 hx hk).2
  have zero := score_zero inv inp.1 hx hk hr best
  have crossing (c : ℚ) (hc : 0 < c) :
      (0 < cutScore inv xs κ c ↔ (c : ℝ) < r) ∧
      (cutScore inv xs κ c = 0 ↔ (c : ℝ) = r) ∧
      (cutScore inv xs κ c < 0 ↔ r < (c : ℝ)) := by
    have hp := Rat.cast_pos (K := ℝ) |>.mpr hc
    rw [← Rat.cast_pos (K := ℝ), ← Rat.cast_eq_zero (α := ℝ),
      ← Rat.cast_lt_zero (K := ℝ), cutScore_correct inv hc, ← zero,
      anti.lt_iff_gt, anti.injective.eq_iff, anti.lt_iff_gt,
      log_lt_log_iff hp hr, log_injOn_pos.eq_iff hp hr, log_lt_log_iff hr hp]
    exact ⟨Iff.rfl, Iff.rfl, Iff.rfl⟩
  have l : (lowerCut rate : ℝ) < r ∨ (lowerCut rate : ℝ) = r ∧ mag rate % 2 = 0 := by
    by_cases hl : lowerCut rate ≤ 0
    · exact Or.inl ((Rat.cast_nonpos.mpr hl).trans_lt hr)
    obtain ⟨lt, eq, _⟩ := crossing _ (lt_of_not_ge hl)
    rw [← lt, ← eq]
    exact leftOk.resolve_left hl
  obtain ⟨_, eq, gt⟩ := crossing _ hu
  rw [gt, eq, (eq_comm : (upperCut rate : ℝ) = r ↔ _)] at rightOk
  apply signed_cell fw
  unfold lowerCut at l
  unfold upperCut at rightOk
  push_cast at l rightOk
  exact ⟨l, rightOk⟩

end Conditional

abbrev cutScore (xs : Fin n → ℕ) (κ : ℕ) (c : ℚ) := Conditional.cutScore false xs κ c

theorem cutScore_correct {c : ℚ} (hc : 0 < c) :
    (cutScore xs κ c : ℝ) = logRateScore (decode ∘ xs) (decode κ) (log c) :=
  Conditional.cutScore_correct false hc

abbrev HeldRate (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (rate κ : ℕ) :=
  Conditional.HeldRate false m d xs z rate κ

theorem HeldRate.certified {z : Fin n → Box} (h : HeldRate m d xs z rate κ) :
    (∀ i, finite (xs i)) ∧ finite rate ∧ 0 < decode rate ∧
    ∃ k, 0 < k ∧ IsMaxOn (fun a ↦ logLik (decode ∘ xs) a (decode rate)) (Ioi 0) k ∧
      rounds k κ ∧ ∀ a, 0 < a →
        IsMaxOn (fun b ↦ logLik (decode ∘ xs) b (decode rate)) (Ioi 0) a → a = k :=
  Conditional.HeldRate.certified false h

abbrev HeldShape (xs : Fin n → ℕ) (rate κ : ℕ) :=
  Conditional.HeldShape false xs rate κ

theorem HeldShape.certified (h : HeldShape xs rate κ) :
    (∀ i, finite (xs i)) ∧ finite κ ∧ 0 < decode κ ∧
    ∃ r, 0 < r ∧ IsMaxOn (logLik (decode ∘ xs) (decode κ)) (Ioi 0) r ∧
      rounds r rate ∧ ∀ a, 0 < a →
        IsMaxOn (logLik (decode ∘ xs) (decode κ)) (Ioi 0) a → a = r :=
  Conditional.HeldShape.certified false h

def limit : ℚ := (cut (stop - 1) : ℚ) * (2 ^ 1075 : ℚ)⁻¹

theorem cast_limit : (limit : ℝ) = (cut (stop - 1) : ℝ) * unit := by
  unfold limit unit
  push_cast
  rfl

def RateOverflow (xs : Fin n → ℕ) (κ : ℕ) :=
  Inputs xs κ ∧ 0 < limit ∧ 0 ≤ cutScore xs κ limit

instance (xs : Fin n → ℕ) (κ : ℕ) : Decidable (RateOverflow xs κ) := by
  unfold RateOverflow
  infer_instance

theorem RateOverflow.certified (h : RateOverflow xs κ) :
    (∀ i, finite (xs i)) ∧ finite κ ∧ 0 < decode κ ∧
    ∃ r, 0 < r ∧ IsMaxOn (logLik (decode ∘ xs) (decode κ)) (Ioi 0) r ∧
      (∀ w, ¬ rounds r w) ∧ ∀ a, 0 < a →
        IsMaxOn (logLik (decode ∘ xs) (decode κ)) (Ioi 0) a → a = r := by
  obtain ⟨inp, hp, sign⟩ := h
  obtain ⟨fx, hx, fk, hk⟩ := inp.correct
  obtain ⟨r, ⟨hr, best⟩, uniq⟩ := heldShape_unique inp.1 hx hk
  refine ⟨fx, fk, hk, r, hr, best, ?_, fun a ha hm ↦ uniq a ⟨ha, hm⟩⟩
  have anti := (heldShape_score_strictAnti inp.1 hx hk).2
  have zero : logRateScore (decode ∘ xs) (decode κ) (log r) = 0 :=
    Conditional.score_zero false inp.1 hx hk hr best
  have le := Rat.cast_nonneg (K := ℝ) |>.mpr sign
  rw [cutScore_correct hp, ← zero, anti.le_iff_ge,
      log_le_log_iff (Rat.cast_pos.mpr hp) hr, cast_limit] at le
  exact Search.no_rounds_of_overflow (le.trans (le_abs_self _))

/-- A sufficient overflow test using log(1 + t) ≤ t. -/
def ShapeOverflow (xs : Fin n → ℕ) (rate : ℕ) :=
  Inputs xs rate ∧ 0 < limit ∧
    limit * (∑ i, rational rate * rational (xs i)) ≤ n

instance (xs : Fin n → ℕ) (rate : ℕ) : Decidable (ShapeOverflow xs rate) := by
  unfold ShapeOverflow
  infer_instance

theorem ShapeOverflow.certified (h : ShapeOverflow xs rate) :
    ∃ k, 0 < k ∧ (∀ a > 0, a ≠ k →
      logLik (decode ∘ xs) a (decode rate) < logLik (decode ∘ xs) k (decode rate)) ∧
      ∀ w, ¬ rounds k w := by
  obtain ⟨inp, hp, bound⟩ := h
  obtain ⟨_, hx, _, hr⟩ := inp.correct
  obtain ⟨pos, best⟩ := shape_profile inp.1 hx hr
  refine ⟨_, pos, best, Search.no_rounds_of_overflow ?_⟩
  rw [abs_of_pos pos, ← cast_limit, shape, avg, inv_div]
  have ht (i : Fin n) := mul_pos hr (hx i)
  have hs := Finset.sum_pos (s := Finset.univ)
    (fun i _ ↦ Real.log_pos (show 1 < 1 + decode rate * (decode ∘ xs) i by
      linarith [ht i])) (Finset.univ_nonempty_iff.mpr (Fin.pos_iff_nonempty.mp inp.1))
  apply (le_div_iff₀ hs).mpr
  have H := Rat.cast_le (K := ℝ) |>.mpr bound
  push_cast at H
  simp only [cast_rational] at H
  refine le_trans (mul_le_mul_of_nonneg_left (Finset.sum_le_sum ?_)
    (Rat.cast_pos.mpr hp).le) H
  intro i _
  simpa using log_le_sub_one_of_pos (add_pos zero_lt_one (ht i))

end UnivariateML.Lomax.Check
