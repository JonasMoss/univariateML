module

public import UnivariateML.Family.GompertzCheck
public import UnivariateML.Family.GammaCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Initial hazard with fixed Gompertz growth

## Deviations

Direct exponential witnesses have a finite Taylor budget. The proof
certifies a word or excludes finite rounding at overflow.
-/

@[expose] public section
namespace UnivariateML.Gompertz.HazardCheck
open Set Real Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Logistic.Check (pointBox)
open Weibull.Check (rational cast_rational)
open Gamma.Check (WordCheck WordResult)

variable {n m d a b : ℕ} {xs : Fin n → ℕ} {z : Fin n → Box}

def Input (xs : Fin n → ℕ) (b : ℕ) :=
  0 < n ∧ finite b ∧ 0 < rational b ∧ ∀ i, finite (xs i) ∧ 0 ≤ rational (xs i)

instance (xs : Fin n → ℕ) (b : ℕ) : Decidable (Input xs b) := by
  unfold Input finite
  infer_instance

def Accept (m d : ℕ) (xs : Fin n → ℕ) (b : ℕ) (z : Fin n → Box) (a : ℕ) :=
  Input xs b ∧ (∃ i, 0 < rational (xs i)) ∧
  (∀ i, PowerCheck m d (rational b) (pointBox (rational (xs i))) (z i)) ∧
  0 < (Check.den z).lo ∧ WordCheck (Check.rate (rational b) z) a

instance (m d : ℕ) (xs : Fin n → ℕ) (b : ℕ) (z : Fin n → Box) (a : ℕ) :
    Decidable (Accept m d xs b z a) := by
  unfold Accept
  infer_instance

private theorem pt (x : ℚ) : (pointBox x).Has x := ⟨le_rfl, le_rfl⟩

theorem Accept.correct (h : Accept m d xs b z a) :
    0 < decode b ∧ ∃ t, WordResult t a ∧ ∀ u, u ∈ Ioi 0 ∧
      IsMaxOn (fun v ↦ logLik (decode ∘ xs) v (decode b)) (Ioi 0) u ↔ u = t := by
  obtain ⟨⟨hn, _, hb, data⟩, ⟨i, hi⟩, hz, hd, hw⟩ := h
  have hp : 0 < decode b := by rw [← cast_rational]; exact Rat.cast_pos.mpr hb
  have hx (j : Fin n) : 0 ≤ (decode ∘ xs) j := by
    rw [Function.comp_apply, ← cast_rational]
    exact Rat.cast_nonneg.mpr (data j).2
  have hs : 0 < sampleSum (decode ∘ xs) := by
    refine Finset.sum_pos' (fun j _ ↦ hx j) ⟨i, Finset.mem_univ _, ?_⟩
    rw [Function.comp_apply, ← cast_rational]
    exact Rat.cast_pos.mpr hi
  obtain ⟨ha, hu⟩ := heldRate hn _ hx hs (decode b)
  refine ⟨hp, _, hw.correct ?_, fun u ↦ ⟨fun h ↦ (hu u h.1).mp h.2,
    by rintro rfl; exact ⟨ha, (hu _ ha).mpr rfl⟩⟩⟩
  have he (j : Fin n) : (z j).Has (exp (decode b * (decode ∘ xs) j)) := by
    simpa only [cast_rational, Function.comp_apply] using power_correct hb (pt _) (hz j)
  have den : (Check.den z).Has (Check.denom (decode ∘ xs) (decode b)) :=
    total_has fun j ↦ diff_has (he j) (by simpa using pt 1)
  have num : (pointBox (n * rational b)).Has (n * decode b) := by
    simpa [cast_rational] using pt (n * rational b)
  have hr := product_has num (inverse_has hd den)
  rw [Check.denom_eq, mul_inv, ← mul_assoc, mul_inv_cancel_right₀ hp.ne'] at hr
  simpa only [Check.rate, hazard, div_eq_mul_inv] using hr

def Zero (xs : Fin n → ℕ) (b : ℕ) := Input xs b ∧ ∀ i, rational (xs i) = 0

instance (xs : Fin n → ℕ) (b : ℕ) : Decidable (Zero xs b) := by
  unfold Zero
  infer_instance

theorem Zero.correct (h : Zero xs b) :
    0 < decode b ∧ Filter.Tendsto (fun a ↦ logLik (decode ∘ xs) a (decode b))
      Filter.atTop Filter.atTop := by
  refine ⟨by rw [← cast_rational]; exact Rat.cast_pos.mpr h.1.2.2.1,
    heldRate_zero h.1.1 _ (fun i ↦ ?_) _⟩
  rw [Function.comp_apply, ← cast_rational, h.2 i, Rat.cast_zero]

end UnivariateML.Gompertz.HazardCheck
