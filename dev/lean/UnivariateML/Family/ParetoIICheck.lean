module

public import UnivariateML.Family.Transfers
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Conditional Pareto II rounding

Subtract the fixed threshold in the rationals. Compare the Lomax log-rate
score at reciprocal scale cuts, reversing the order once.

## Deviations

These tests require positive excesses and finite words. Endpoint contacts
and overflow are outside this checker.
-/

@[expose] public section
namespace UnivariateML.Transfer.ParetoII.Check
open Set Real Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Logistic.Check (pointBox Fits fits_correct)
open Weibull.Check (rational cast_rational lowerCut upperCut)

variable {n m d μ k s : ℕ} {xs : Fin n → ℕ}

def Inputs (xs : Fin n → ℕ) (μ w : ℕ) :=
  0 < n ∧ finite μ ∧ (∀ i, finite (xs i) ∧ rational μ < rational (xs i)) ∧
  finite w ∧ 0 < rational w

instance (xs : Fin n → ℕ) (μ w : ℕ) : Decidable (Inputs xs μ w) := by
  unfold Inputs finite
  infer_instance

theorem Inputs.correct {w : ℕ} (h : Inputs xs μ w) :
    (∀ i, decode μ < (decode ∘ xs) i) ∧ 0 < decode w := by
  constructor
  · intro i
    simpa only [Function.comp_apply, cast_rational] using
      (Rat.cast_lt (K := ℝ)).mpr (h.2.2.1 i).2
  · rw [← cast_rational]
    exact Rat.cast_pos.mpr h.2.2.2.2

def gap (xs : Fin n → ℕ) (μ : ℕ) (i : Fin n) := rational (xs i) - rational μ

def HeldScale (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (μ s k : ℕ) :=
  Inputs xs μ s ∧ finite k ∧
  (∀ i, LogCheck m d (1 + (rational s)⁻¹ * gap xs μ i) (z i)) ∧
  0 < (total z).lo ∧ Fits (product (pointBox n) (inverse (total z))) k

instance (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (μ s k : ℕ) :
    Decidable (HeldScale m d xs z μ s k) := by
  unfold HeldScale finite
  infer_instance

theorem HeldScale.certified {z : Fin n → Box} (h : HeldScale m d xs z μ s k) :
    ∃ a, rounds a k ∧ ∀ b, 0 < b ∧
      IsMaxOn (fun t ↦ logLik (decode ∘ xs) (decode μ) t (decode s)) (Ioi 0) b ↔ b = a := by
  obtain ⟨inp, fw, logs, pos, fit⟩ := h
  obtain ⟨hx, hs⟩ := inp.correct
  obtain ⟨a, ⟨ha, best⟩, uniq⟩ := heldScale_unique inp.1 hx hs
  refine ⟨a, ?_, fun b ↦ ⟨fun hb ↦ uniq b hb, fun e ↦ e.symm ▸ ⟨ha, best⟩⟩⟩
  let y := excess (decode ∘ xs) (decode μ)
  have hy (i) : 0 < y i := sub_pos.mpr (hx i)
  have eq : a = Lomax.shape y (decode s)⁻¹ := by
    by_contra ne
    have H := Lomax.shape_profile inp.1 hy (inv_pos.mpr hs)
    have le := best H.1
    simp only [logLik_transfer] at le
    exact (H.2 a ha ne).not_ge le
  have hz (i : Fin n) : (z i).Has (log (1 + (decode s)⁻¹ * y i)) := by
    have hp : 0 < gap xs μ i := sub_pos.mpr (inp.2.2.1 i).2
    have H := log_correct (add_pos zero_lt_one (mul_pos (inv_pos.mpr inp.2.2.2.2) hp)) (logs i)
    simpa only [gap, y, excess, Function.comp_apply, Rat.cast_add, Rat.cast_one, Rat.cast_mul,
      Rat.cast_inv, Rat.cast_sub, cast_rational] using H
  rw [eq, Lomax.shape, Lomax.avg, inv_div, div_eq_mul_inv]
  apply fits_correct fw fit
  have hn : (pointBox n).Has (n : ℝ) := by
    simpa using (show (pointBox n).Has ((n : ℚ) : ℝ) from ⟨le_rfl, le_rfl⟩)
  exact product_has hn (inverse_has pos (total_has hz))

def score (xs : Fin n → ℕ) (μ k : ℕ) (c : ℚ) :=
  n - (rational k + 1) * ∑ i, (1 - (1 + c⁻¹ * gap xs μ i)⁻¹)

def HeldShape (xs : Fin n → ℕ) (μ s k : ℕ) :=
  Inputs xs μ k ∧ finite s ∧
  (lowerCut s ≤ 0 ∨ score xs μ k (lowerCut s) < 0 ∨
    score xs μ k (lowerCut s) = 0 ∧ mag s % 2 = 0) ∧
  0 < upperCut s ∧ (0 < score xs μ k (upperCut s) ∨
    score xs μ k (upperCut s) = 0 ∧ ownsRight s)

instance (xs : Fin n → ℕ) (μ s k : ℕ) : Decidable (HeldShape xs μ s k) := by
  unfold HeldShape finite ownsRight
  infer_instance

theorem HeldShape.certified (h : HeldShape xs μ s k) :
    ∃ a, rounds a s ∧ ∀ b, 0 < b ∧
      IsMaxOn (logLik (decode ∘ xs) (decode μ) (decode k)) (Ioi 0) b ↔ b = a := by
  obtain ⟨inp, fw, leftOk, hu, rightOk⟩ := h
  obtain ⟨hx, hk⟩ := inp.correct
  obtain ⟨a, ⟨ha, best⟩, uniq⟩ := heldShape_unique inp.1 hx hk
  refine ⟨a, ?_, fun b ↦ ⟨fun hb ↦ uniq b hb, fun e ↦ e.symm ▸ ⟨ha, best⟩⟩⟩
  let y := excess (decode ∘ xs) (decode μ)
  have hy (i) : 0 < y i := sub_pos.mpr (hx i)
  obtain ⟨hd, anti⟩ := Lomax.heldShape_score_strictAnti inp.1 hy hk
  have hp : 0 < a := ha
  have mx : IsMaxOn (fun t ↦ Lomax.logLik y (decode k) (exp t)) univ (log a⁻¹) := by
    intro t _
    have le := best (inv_pos.mpr (exp_pos t))
    change logLik _ _ _ (exp t)⁻¹ ≤ logLik _ _ _ a at le
    change Lomax.logLik y (decode k) (exp t) ≤ Lomax.logLik y (decode k) (exp (log a⁻¹))
    simp only [logLik_transfer, inv_inv] at le
    simpa only [exp_log (inv_pos.mpr hp)] using le
  have zero := (mx.isLocalMax Filter.univ_mem).hasDerivAt_eq_zero (hd (log a⁻¹))
  have crossing (c : ℚ) (hc : 0 < c) :
      (score xs μ k c < 0 ↔ (c : ℝ) < a) ∧
      (score xs μ k c = 0 ↔ (c : ℝ) = a) ∧
      (0 < score xs μ k c ↔ a < (c : ℝ)) := by
    have pc := Rat.cast_pos (K := ℝ) |>.mpr hc
    have eq : (score xs μ k c : ℝ) = Lomax.logRateScore y (decode k) (log (c : ℝ)⁻¹) := by
      unfold score Lomax.logRateScore
      rw [exp_log (inv_pos.mpr pc)]
      simp [gap, y, excess, cast_rational]
    rw [← Rat.cast_pos (K := ℝ), ← Rat.cast_eq_zero (α := ℝ),
      ← Rat.cast_lt_zero (K := ℝ), eq, ← zero, anti.lt_iff_gt, anti.injective.eq_iff,
      anti.lt_iff_gt, log_lt_log_iff (inv_pos.mpr hp) (inv_pos.mpr pc),
      log_injOn_pos.eq_iff (inv_pos.mpr pc) (inv_pos.mpr hp),
      log_lt_log_iff (inv_pos.mpr pc) (inv_pos.mpr hp),
      inv_lt_inv₀ hp pc, inv_lt_inv₀ pc hp, inv_inj]
    exact ⟨Iff.rfl, Iff.rfl, Iff.rfl⟩
  have l : (lowerCut s : ℝ) < a ∨ (lowerCut s : ℝ) = a ∧ mag s % 2 = 0 := by
    by_cases hl : lowerCut s ≤ 0
    · exact Or.inl ((Rat.cast_nonpos.mpr hl).trans_lt hp)
    obtain ⟨lt, eq, _⟩ := crossing _ (lt_of_not_ge hl)
    rw [← lt, ← eq]
    exact leftOk.resolve_left hl
  obtain ⟨_, eq, gt⟩ := crossing _ hu
  rw [gt, eq, (eq_comm : (upperCut s : ℝ) = a ↔ _)] at rightOk
  apply signed_cell fw
  unfold lowerCut at l
  unfold upperCut at rightOk
  push_cast at l rightOk
  exact ⟨l, rightOk⟩

end UnivariateML.Transfer.ParetoII.Check
