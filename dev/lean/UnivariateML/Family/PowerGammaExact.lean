module

public import UnivariateML.Family.PowerGammaCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact rational scales at integer powers

Verify the powered moment equation without evaluating logarithms at
binary64 midpoints.

## Deviations

Both shapes are held. The supplied positive scale must be rational.
-/

@[expose] public section
namespace UnivariateML.PowerGamma.Check
open Real Set Generic.Binary64
open Weibull.Check (rational cast_rational)
open Logistic.Check (pointBox)
open Gamma.Check (WordCheck WordResult)

variable {n p a c : ℕ} {xs : Fin n → ℕ} {inv : Bool} {e : ℤ} {q : ℚ}

def Exact (inv : Bool) (xs : Fin n → ℕ) (p a : ℕ) (e : ℤ) (q : ℚ) (c : ℕ) :=
  0 < n ∧ finite p ∧ 0 < rational p ∧ finite a ∧ 0 < rational a ∧
  (∀ i, finite (xs i) ∧ 0 < rational (xs i)) ∧
  exponent inv p = e ∧ 0 < q ∧
  (∑ i, rational (xs i) ^ e) / n = rational a * q ^ e ∧ WordCheck (pointBox q) c

instance (inv : Bool) (xs : Fin n → ℕ) (p a : ℕ) (e : ℤ) (q : ℚ) (c : ℕ) :
    Decidable (Exact inv xs p a e q c) := by
  unfold Exact finite
  infer_instance

theorem Exact.correct (h : Exact inv xs p a e q c) :
    WordResult q c ∧ ∀ z, z ∈ Ioi 0 ∧
      IsMaxOn (logLik inv (decode ∘ xs) (decode p) (decode a)) (Ioi 0) z ↔ z = q := by
  obtain ⟨hn, _, hp, _, ha, data, he, hq, eq, hw⟩ := h
  have pos : 0 < decode p := by rw [← cast_rational]; exact Rat.cast_pos.mpr hp
  have hk : 0 < decode a := by rw [← cast_rational]; exact Rat.cast_pos.mpr ha
  have hx (i : Fin n) : 0 < (decode ∘ xs) i := by
    rw [Function.comp_apply, ← cast_rational]
    exact Rat.cast_pos.mpr (data i).2
  have hs : signed inv (decode p) = (e : ℝ) := by
    rw [← Rat.cast_intCast, ← he]
    cases inv <;> simp [signed, exponent, cast_rational]
  have hnz : signed inv (decode p) ≠ 0 := by
    cases inv <;> simp [signed, pos.ne']
  have pow (i : Fin n) : sample inv (decode ∘ xs) (decode p) i =
      ((decode ∘ xs) i) ^ e := by
    rw [sample, hs, ← Real.rpow_intCast, Real.rpow_def_of_pos (hx i), mul_comm]
  have hm : Gamma.avg (sample inv (decode ∘ xs) (decode p)) = decode a * (q : ℝ) ^ e := by
    have t := congrArg (fun u : ℚ ↦ (u : ℝ)) eq
    simpa [Gamma.avg, pow, cast_rational] using t
  have hq' : 0 < (q : ℝ) := Rat.cast_pos.mpr hq
  have sc : scale inv (decode ∘ xs) (decode p) (decode a) = q := by
    unfold scale
    rw [hm, log_mul hk.ne' (by positivity), log_zpow, ← hs, add_sub_cancel_left,
      mul_div_cancel_left₀ _ hnz, exp_log hq']
  refine ⟨hw.correct ⟨le_rfl, le_rfl⟩, fun z ↦ ?_⟩
  rw [heldShape inv hn hx pos hk, sc]

end UnivariateML.PowerGamma.Check
