module

public import UnivariateML.Family.BurrHeld
public import UnivariateML.Family.GammaCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Certified first shape for Burr and inverse Burr

Hold the second shape and scale fixed. For inverse Burr exchange the
numerator and denominator of the data ratio before taking its logarithm.
The optimal first shape is the reciprocal mean of the softplus terms.

## Deviations

The normalized log likelihood omits the data-only log Jacobian.
The Taylor budget has to cover each scaled log ratio. Existence of a
witness within any fixed budget is outside this result.
-/

@[expose] public section
namespace UnivariateML.BurrRate.Check
open Real Set Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Weibull.Check (rational cast_rational)
open Gamma.Check (average average_has LogBox WordCheck WordResult plus plus_has)
open Logistic.Check (pointBox)

variable {n m d p a b : ℕ} {xs : Fin n → ℕ} {inv : Bool}

structure Witness (n : ℕ) where
  logs : Fin n → Box
  powers : Fin n → Box
  terms : Fin n → Box

def ratio (inv : Bool) (x a : ℕ) :=
  if inv then rational a / rational x else rational x / rational a

noncomputable def logs (inv : Bool) (x : Fin n → ℝ) (a : ℝ) :=
  fun i ↦ log (if inv then a / x i else x i / a)

noncomputable def logLik (inv : Bool) (x : Fin n → ℝ) (p a k : ℝ) :=
  BurrHeld.scaleLik (logs inv x a) (p, k)

def Accept (inv : Bool) (m d : ℕ) (xs : Fin n → ℕ) (p a : ℕ) (w : Witness n) (b : ℕ) :=
  0 < n ∧ finite p ∧ 0 < rational p ∧ finite a ∧ 0 < rational a ∧
  (∀ i, finite (xs i) ∧ 0 < rational (xs i) ∧
    LogCheck m d (ratio inv (xs i) a) (w.logs i) ∧
    PowerCheck m d (rational p) (w.logs i) (w.powers i) ∧
    LogBox m d (plus (pointBox 1) (w.powers i)) (w.terms i)) ∧
  0 < (average w.terms).lo ∧ WordCheck (inverse (average w.terms)) b

instance (inv : Bool) (m d : ℕ) (xs : Fin n → ℕ) (p a : ℕ) (w : Witness n) (b : ℕ) :
    Decidable (Accept inv m d xs p a w b) := by
  unfold Accept finite
  infer_instance

theorem Accept.correct {w : Witness n} (h : Accept inv m d xs p a w b) :
    0 < decode p ∧ 0 < decode a ∧ (∀ i, 0 < decode (xs i)) ∧
    ∃ k, WordResult k b ∧ ∀ t, t ∈ Ioi (0 : ℝ) ∧
      IsMaxOn (logLik inv (decode ∘ xs) (decode p) (decode a)) (Ioi 0) t ↔ t = k := by
  obtain ⟨hn, _, hp, _, ha, data, pos, word⟩ := h
  have hp' : 0 < decode p := by rw [← cast_rational]; exact Rat.cast_pos.mpr hp
  have ha' : 0 < decode a := by rw [← cast_rational]; exact Rat.cast_pos.mpr ha
  have hx (i : Fin n) : 0 < decode (xs i) := by
    rw [← cast_rational]
    exact Rat.cast_pos.mpr (data i).2.1
  let z := logs inv (decode ∘ xs) (decode a)
  obtain ⟨hk, hm, hu⟩ := BurrHeld.scale_bestK hn z hp'
  refine ⟨hp', ha', hx, BurrHeld.bestK z (decode p), ?_,
    fun t ↦ ⟨fun ht ↦ hu t ht.1 ht.2, by rintro rfl; exact ⟨hk, hm⟩⟩⟩
  apply word.correct
  apply inverse_has pos
  apply average_has (y := fun i ↦ BurrHeld.softplus (decode p * z i))
  intro i
  obtain ⟨_, hi, hl, he, ht⟩ := data i
  have hq : 0 < ratio inv (xs i) a := by
    unfold ratio
    split
    · exact div_pos ha hi
    · exact div_pos hi ha
  have hz : (w.logs i).Has (z i) := by
    simpa [ratio, apply_ite Rat.cast, cast_rational, z, logs] using log_correct hq hl
  have hw := power_correct hp hz he
  rw [cast_rational] at hw
  exact ht.correct (plus_has (by simp [Box.Has, pointBox]) hw)

end UnivariateML.BurrRate.Check
