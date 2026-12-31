module

public import UnivariateML.Generic.AEContactBase
public import Mathlib.Order.Filter.Extr
import Mathlib.Tactic

set_option linter.style.header false

/-! # Positive weighted likelihood maxima in product and log coordinates -/

public section
open Set Real
namespace UnivariateML.AEContact

variable {n : ℕ} {P : Type} {D : Set P} {f : ℝ → P → ℝ} {w : Fin n → ℕ}
  {x : Sample n} {p : P}

/-- A zero factor excludes a candidate. Positive counts are essential here. -/
theorem wins_iff_product (hw : ∀ i, 0 < w i) (hf : ∀ q ∈ D, ∀ y, 0 ≤ f y q) :
    Wins f D w x p ↔ p ∈ D ∧ 0 < ∏ i, f (x i) p ^ w i ∧
      IsMaxOn (fun q ↦ ∏ i, f (x i) q ^ w i) D p := by
  let L (q : P) := ∏ i, f (x i) q ^ w i
  have pos {q} (h : Valid f D x q) : 0 < L q :=
    Finset.prod_pos fun i _ ↦ pow_pos (h.2 i) _
  have valid {q} (hq : q ∈ D) (h : 0 < L q) : Valid f D x q := by
    refine ⟨hq, fun i ↦ (hf q hq _).lt_of_ne ?_⟩
    intro he
    exact h.ne' (Finset.prod_eq_zero (Finset.mem_univ i) (by rw [← he, zero_pow (hw i).ne']))
  have eqlog {q} (h : Valid f D x q) : log (L q) = total f w x q := by
    unfold L total
    rw [log_prod (fun i _ ↦ pow_ne_zero _ (h.2 i).ne')]
    simp only [log_pow]
  constructor
  · intro hp
    refine ⟨hp.1.1, pos hp.1, ?_⟩
    intro q hq
    by_cases h : 0 < L q
    · apply (log_le_log_iff h (pos hp.1)).mp
      rw [eqlog (valid hq h), eqlog hp.1]
      exact hp.2 q (valid hq h)
    exact (not_lt.mp h).trans (pos hp.1).le
  · rintro ⟨hp,h,hm⟩
    refine ⟨valid hp h, fun q hq ↦ ?_⟩
    rw [← eqlog hq, ← eqlog (valid hp h)]
    exact (log_le_log_iff (pos hq) h).mpr (hm hq.1)

end UnivariateML.AEContact
