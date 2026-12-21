module

public import UnivariateML.Family.WeibullHeld
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global uniqueness for held Weibull and Fréchet certificates

## Deviations
The Fréchet inputs are exact positive excesses at a fixed threshold.
Free shape uses one positive spread score to rule out the unbounded case.
The maximizers are unique on the full positive parameter axis.
-/

@[expose] public section

namespace UnivariateML

open Set Real

variable {n : ℕ} {x : Fin n → ℝ}

private theorem unique_of_strict_peak {f : ℝ → ℝ} {s : ℝ} (hs : 0 < s)
    (h : ∀ a > 0, a ≠ s → f a < f s) :
    ∃! a, a ∈ Ioi (0 : ℝ) ∧ IsMaxOn f (Ioi 0) a := by
  refine ⟨s, ⟨hs, ?_⟩, ?_⟩
  · intro a ha
    by_cases he : a = s
    · exact le_of_eq (congrArg f he)
    · exact (h a ha he).le
  · intro a ha
    by_contra ne
    exact (h a ha.1 ne).not_ge (ha.2 hs)

namespace Weibull.Held

theorem center_unique {k : ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i) (hk : 0 < k) :
    ∃! a, a ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ logLik x k t) (Ioi 0) a := by
  obtain ⟨hs, _, peak⟩ := heldShape hn hx hk
  exact unique_of_strict_peak hs peak

theorem precision_unique {a u : ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i) (ha : 0 < a)
    (hu : 0 < u) (ht : 0 < spread (logSample x) (log a) u) :
    ∃! k, k ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ logLik x t a) (Ioi 0) k :=
  heldScale hn hx ha (differs hn hu ht)

end Weibull.Held

namespace Frechet.Held

open Weibull.Inverse
open Weibull.Held (spread)

theorem center_unique {k : ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i) (hk : 0 < k) :
    ∃! a, a ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ logLik x k t) (Ioi 0) a := by
  obtain ⟨hs, _, peak⟩ := heldShape hn hx hk
  exact unique_of_strict_peak hs peak

theorem precision_unique {a u : ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i) (ha : 0 < a)
    (hu : 0 < u) (ht : 0 < spread (fun i ↦ -log (x i)) (-log a) u) :
    ∃! k, k ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ logLik x t a) (Ioi 0) k := by
  have he : Weibull.logSample (reciprocal x) = fun i ↦ -log (x i) :=
    funext fun i ↦ log_inv _
  rw [← he, ← log_inv a] at ht
  obtain ⟨i, hi⟩ := Weibull.Held.differs hn hu ht
  exact heldScale hn hx ha ⟨i, fun h ↦ hi (congrArg Inv.inv h)⟩

end Frechet.Held

end UnivariateML
