module

public import UnivariateML.Family.AsymmetricProfile
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Face certificates for very small standardized residuals

When the two fixed shapes are equal and large, the exponential of each
standardized residual can be much closer to one than a fixed decimal grid
can resolve. Compute the four face enclosures as exact rationals directly
from the short exponential series. The existing rectangle checker validates
the series domain and the score signs. Input logs and the restored scale
use separate, longer series.

## Deviations
The test is sufficient. It requires a rectangle with separated face scores,
small standardized residuals and finite binary64 outputs.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Balanced

open Real Generic.RationalExp Generic.Binary64 Logistic.Bounds Logistic.Check Public
open Weibull.Check (rational cast_rational)

variable {n : ℕ}

def powers (z : Fin n → Box) (c k : Box) (i : Fin n) : Box :=
  let t := product k (diff (z i) c)
  ⟨(bounds 1 6 t.lo).lo, (bounds 1 6 t.hi).hi⟩

def witness (z : Fin n → Box) (c k : Box) : Witness n :=
  ⟨c, k, powers z (pointBox c.lo) k, powers z (pointBox c.hi) k,
    powers z c (pointBox k.lo), powers z c (pointBox k.hi)⟩

def Accept (f : Model) (xs : Fin n → ℕ) (z : Fin n → Box)
    (c k s : Box) (e : ℤ) (a b : ℕ) :=
  (∀ i, finite (xs i)) ∧ (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
  (∀ i, 0 < rational (xs i) - f.threshold ∧
    LogCheck 16 48 (rational (xs i) - f.threshold) (z i)) ∧
  Check.Accept 1 6 f.upper f.lower z (witness z c k) ∧ finite a ∧ Fits k a ∧
  DirectLog 6 48 2 logTwoBox ∧ PowerCheck 2 48 1 (reduced c e) s ∧
  finite b ∧ Fits (restore s e) b

instance (f : Model) (xs : Fin n → ℕ) (z : Fin n → Box)
    (c k s : Box) (e : ℤ) (a b : ℕ) : Decidable (Accept f xs z c k s e a b) := by
  unfold Accept finite
  infer_instance

theorem certified {f : Model} {xs : Fin n → ℕ} {z : Fin n → Box}
    {c k s : Box} {e : ℤ} {a b : ℕ} (h : Accept f xs z c k s e a b) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive q → q = p) ∧
      rounds p.1 a ∧ rounds p.2 b := by
  obtain ⟨hfin, ⟨i, j, hij⟩, hz, hw, ha, fa, hl, hs, hb, fb⟩ := h
  have hx (i : Fin n) : f.threshold < (decode ∘ xs) i := by
    rw [Function.comp_apply, ← cast_rational]
    exact Rat.cast_lt.mpr (sub_pos.mp (hz i).1)
  have hne : LocationScale.Nonconstant (decode ∘ xs) := by
    refine ⟨i, j, ?_⟩
    rw [Function.comp_apply, Function.comp_apply, ← cast_rational, ← cast_rational]
    exact_mod_cast hij
  have hy (i : Fin n) : (z i).Has (logs f (decode ∘ xs) i) := by
    unfold logs
    simpa only [Rat.cast_sub, cast_rational, Function.comp_apply] using
      log_correct (hz i).1 (hz i).2
  obtain ⟨p, hp, hm, hu, ht⟩ := maximum hx hne hw.1 hw.2.1
  obtain ⟨hc, hk⟩ := Check.correct hw hy (logs_vary hx hne) ht
  simp only [transform, inv_inv] at hk
  have hr := restored (show 0 < p.2 from hp.2) (show c.Has (log p.2) from hc) hl hs
  exact ⟨hfin, p, hp, hm, hu, fits_correct ha fa hk, fits_correct hb fb hr⟩

end UnivariateML.AsymmetricLogistic.Balanced
