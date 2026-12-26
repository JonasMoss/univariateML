module

public import UnivariateML.Family.Lomax
public import UnivariateML.Family.LogisticCheck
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

def HeldRate (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (rate κ : ℕ) :=
  Inputs xs rate ∧ finite κ ∧
  (∀ i, LogCheck m d (1 + rational rate * rational (xs i)) (z i)) ∧
  0 < (total z).lo ∧ Fits (product (pointBox n) (inverse (total z))) κ

instance (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (rate κ : ℕ) :
    Decidable (HeldRate m d xs z rate κ) := by
  unfold HeldRate finite
  infer_instance

theorem HeldRate.certified {z : Fin n → Box} (h : HeldRate m d xs z rate κ) :
    (∀ i, finite (xs i)) ∧ finite rate ∧ 0 < decode rate ∧
    ∃ k, 0 < k ∧ IsMaxOn (fun a ↦ logLik (decode ∘ xs) a (decode rate)) (Ioi 0) k ∧
      rounds k κ ∧ ∀ a, 0 < a →
        IsMaxOn (fun b ↦ logLik (decode ∘ xs) b (decode rate)) (Ioi 0) a → a = k := by
  obtain ⟨inp, fw, logs, pos, fit⟩ := h
  obtain ⟨fx, hx, fr, hr⟩ := inp.correct
  obtain ⟨k, ⟨hk, best⟩, uniq⟩ := heldRate_unique inp.1 hx hr
  refine ⟨fx, fr, hr, k, hk, best, ?_, fun a ha hm ↦ uniq a ⟨ha, hm⟩⟩
  have eq : k = shape (decode ∘ xs) (decode rate) := by
    by_contra ne
    have H := shape_profile inp.1 hx hr
    exact (H.2 k hk ne).not_ge (best H.1)
  have hz (i : Fin n) : (z i).Has (log (1 + decode rate * (decode ∘ xs) i)) := by
    have H := log_correct (add_pos zero_lt_one (mul_pos inp.2.2.2 (inp.2.1 i).2)) (logs i)
    simpa only [Rat.cast_add, Rat.cast_one, Rat.cast_mul, cast_rational, Function.comp_apply] using H
  rw [eq, shape, avg, inv_div, div_eq_mul_inv]
  apply fits_correct fw fit
  have hn : (pointBox n).Has (n : ℝ) := by
    simpa using (show (pointBox n).Has ((n : ℚ) : ℝ) from ⟨le_rfl, le_rfl⟩)
  exact product_has hn (inverse_has pos (total_has hz))

def cutScore (xs : Fin n → ℕ) (κ : ℕ) (c : ℚ) : ℚ :=
  n - (rational κ + 1) * ∑ i, (1 - (1 + c * rational (xs i))⁻¹)

def HeldShape (xs : Fin n → ℕ) (rate κ : ℕ) :=
  Inputs xs κ ∧ finite rate ∧
  (lowerCut rate ≤ 0 ∨ 0 < cutScore xs κ (lowerCut rate) ∨
    cutScore xs κ (lowerCut rate) = 0 ∧ mag rate % 2 = 0) ∧
  0 < upperCut rate ∧ (cutScore xs κ (upperCut rate) < 0 ∨
    cutScore xs κ (upperCut rate) = 0 ∧ ownsRight rate)

instance (xs : Fin n → ℕ) (rate κ : ℕ) : Decidable (HeldShape xs rate κ) := by
  unfold HeldShape finite ownsRight
  infer_instance

theorem cutScore_correct {c : ℚ} (hc : 0 < c) :
    (cutScore xs κ c : ℝ) = logRateScore (decode ∘ xs) (decode κ) (log c) := by
  unfold cutScore logRateScore
  rw [exp_log (Rat.cast_pos.mpr hc)]
  push_cast
  simp only [cast_rational, Function.comp_apply]

theorem HeldShape.certified (h : HeldShape xs rate κ) :
    (∀ i, finite (xs i)) ∧ finite κ ∧ 0 < decode κ ∧
    ∃ r, 0 < r ∧ IsMaxOn (logLik (decode ∘ xs) (decode κ)) (Ioi 0) r ∧
      rounds r rate ∧ ∀ a, 0 < a →
        IsMaxOn (logLik (decode ∘ xs) (decode κ)) (Ioi 0) a → a = r := by
  obtain ⟨inp, fw, leftOk, hu, rightOk⟩ := h
  obtain ⟨fx, hx, fk, hk⟩ := inp.correct
  obtain ⟨r, ⟨hr, best⟩, uniq⟩ := heldShape_unique inp.1 hx hk
  refine ⟨fx, fk, hk, r, hr, best, ?_, fun a ha hm ↦ uniq a ⟨ha, hm⟩⟩
  obtain ⟨hd, anti⟩ := heldShape_score_strictAnti inp.1 hx hk
  have mx : IsMaxOn (fun s ↦ logLik (decode ∘ xs) (decode κ) (exp s)) univ (log r) := by
    intro t _
    change logLik _ _ (exp t) ≤ logLik _ _ (exp (log r))
    rw [exp_log hr]
    exact best (exp_pos t)
  have zero := (mx.isLocalMax Filter.univ_mem).hasDerivAt_eq_zero (hd (log r))
  have crossing (c : ℚ) (hc : 0 < c) :
      (0 < cutScore xs κ c ↔ (c : ℝ) < r) ∧
      (cutScore xs κ c = 0 ↔ (c : ℝ) = r) ∧
      (cutScore xs κ c < 0 ↔ r < (c : ℝ)) := by
    have hp := Rat.cast_pos (K := ℝ) |>.mpr hc
    rw [← Rat.cast_pos (K := ℝ), ← Rat.cast_eq_zero (α := ℝ),
      ← Rat.cast_lt_zero (K := ℝ), cutScore_correct hc, ← zero,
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

end UnivariateML.Lomax.Check
