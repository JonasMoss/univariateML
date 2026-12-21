module

public import UnivariateML.Family.LogisticHeld
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact reflection for logistic location with a held spread

## Deviations
The caller supplies a pairing of observation indices. Acceptance verifies
the pairing and the rounded word, including ties. Failure is inconclusive.
The sample may be constant because the positive spread is held fixed.
-/

@[expose] public section

namespace UnivariateML.Held

open Set Generic.Binary64 Weibull.Check Logistic.Check

variable {n : ℕ}

def AcceptReflection (xs : Fin n → ℕ) (fixed : ℕ) (pairing : Fin n → Fin n)
    (word : ℕ) (c : ℚ) :=
  finite fixed ∧ 0 < rational fixed ∧ (∀ i, finite (xs i)) ∧ finite word ∧
  Logistic.Sym.Add (rational ∘ xs) pairing c ∧ Fits (pointBox c) word

instance (xs : Fin n → ℕ) (fixed : ℕ) (pairing : Fin n → Fin n)
    (word : ℕ) (c : ℚ) : Decidable (AcceptReflection xs fixed pairing word c) := by
  unfold AcceptReflection finite
  infer_instance

/-- The common center is determined by the first observation and its partner. -/
def reflection (xs : Fin n → ℕ) (fixed : ℕ) (pairing : Fin n → Fin n) (word : ℕ) : Bool :=
  if hn : 0 < n then
    let i : Fin n := ⟨0, hn⟩
    let c := (rational (xs i) + rational (xs (pairing i))) / 2
    decide (AcceptReflection xs fixed pairing word c)
  else false

theorem reflection_correct {xs : Fin n → ℕ} {fixed word : ℕ} {pairing : Fin n → Fin n}
    (h : reflection xs fixed pairing word = true) :
    finite fixed ∧ 0 < decode fixed ∧ (∀ i, finite (xs i)) ∧
    ∃ c, (∀ t, IsMaxOn (fun u ↦ LocationScale.logLik LocScaleInstances.logisticLoss
      (decode ∘ xs) (u, decode fixed)) univ t ↔ t = c) ∧ rounds c word := by
  unfold reflection at h
  split at h
  · rename_i hn
    let i : Fin n := ⟨0, hn⟩
    let c := (rational (xs i) + rational (xs (pairing i))) / 2
    obtain ⟨hf, hs, hx, hw, hp, hc⟩ := of_decide_eq_true h
    have hpos : 0 < decode fixed := by
      rw [← cast_rational]
      exact Rat.cast_pos.mpr hs
    refine ⟨hf, hpos, hx, c, ?_, fits_correct hw hc ⟨le_rfl, le_rfl⟩⟩
    have hz : Logistic.loc (decode ∘ xs) c (decode fixed)⁻¹ = 0 := by
      rw [← data_rational]
      exact Logistic.Sym.add_correct hp _
    simpa only [Logistic.objective_eq, inv_inv] using
      Logistic.Held.center_zero hn (inv_pos.mpr hpos) hz
  · contradiction

end UnivariateML.Held
