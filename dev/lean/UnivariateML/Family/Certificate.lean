module

public import UnivariateML.Family.NormalFit
public import UnivariateML.Family.WeibullCheck
public import UnivariateML.Generic.ScalarFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Typed checks for the first portable certificate format

## Deviations
The claims start at the parsed values. Byte decoding, IO, the native
producer and compilation are outside these theorems. The normal result
is recomputed. A Weibull witness must establish strict cut separation
and leave both rounded parameters positive.
-/

@[expose] public section

namespace UnivariateML.Certificate

open Generic.Binary64 Generic.RationalExp

variable {n : ℕ}

def normal (xs : Fin n → ℕ) (out : Normal.WordFit.Outcome) : Bool :=
  decide (Normal.WordFit.fit xs = out)

theorem normal_correct {xs : Fin n → ℕ} {out : Normal.WordFit.Outcome}
    (ok : normal xs out = true) : Normal.WordFit.Correct xs out := by
  have he : Normal.WordFit.fit xs = out := of_decide_eq_true ok
  exact he ▸ Normal.WordFit.fit_correct xs

def weibull (xs : Fin n → ℕ) (shape scale : ℕ) (z : Fin n → Box)
    (a b : Weibull.Check.Probe n) : Bool :=
  decide (0 < shape ∧ shape < stop ∧ 0 < scale ∧ scale < stop) &&
    Weibull.Check.check 6 34 xs z a b shape scale

/-- Every global maximum equals the certified pair of real parameters.
The two reported words also remain in the public parameter domain. -/
theorem weibull_correct {xs : Fin n → ℕ} {shape scale : ℕ} {z : Fin n → Box}
    {a b : Weibull.Check.Probe n} (ok : weibull xs shape scale z a b = true) :
    (∀ i, finite (xs i) ∧ 0 < decode (xs i)) ∧
    (decode shape, decode scale) ∈ Weibull.domain ∧
    ∃ p : ℝ × ℝ, (∀ q, q ∈ Weibull.domain ∧ IsMaxOn
      (fun r ↦ Weibull.logLik (decode ∘ xs) r.1 r.2) Weibull.domain q ↔ q = p) ∧
      rounds p.1 shape ∧ rounds p.2 scale := by
  obtain ⟨hw, hc⟩ := Bool.and_eq_true_iff.mp ok
  obtain ⟨hs, _, ht, _⟩ := of_decide_eq_true hw
  obtain ⟨hx, p, ⟨hp, hr, hv⟩, _⟩ := Weibull.Check.check_correct hc
  have hy := fun i ↦ (hx i).2
  have h := (of_decide_eq_true hc).2
  obtain ⟨i, j, ne⟩ := h.2.2.1
  have hd : (decode ∘ xs) i ≠ (decode ∘ xs) j := by
    rw [← Weibull.Check.data_rational]
    simp only [Weibull.Check.data, Function.comp_apply]
    exact_mod_cast ne
  obtain ⟨q, _, uniq⟩ := Weibull.jointMLE (x := decode ∘ xs) h.1 hy ⟨i, j, hd⟩
  refine ⟨hx, ⟨(Generic.ScalarFit.positive_word (le_of_lt hp.1.1) hr).mp hs.ne',
    (Generic.ScalarFit.positive_word (le_of_lt hp.1.2) hv).mp ht.ne'⟩, p, ?_, hr, hv⟩
  exact fun r ↦ ⟨fun h ↦ (uniq r h).trans (uniq p hp).symm, fun he ↦ he.symm ▸ hp⟩

end UnivariateML.Certificate
