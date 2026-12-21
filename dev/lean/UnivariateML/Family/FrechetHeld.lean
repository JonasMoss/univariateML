module

public import UnivariateML.Family.WeibullHeld
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Conditional Fréchet localization at fixed threshold

The observations are exact positive excesses above the held threshold.
Reciprocation converts the conditional likelihood to Weibull up to a
data-only Jacobian. Scale cuts reverse under this change of variables.

## Deviations
These are real inequalities conditional on strict score signs. They do
not cover a free threshold, equality at a cut or machine arithmetic.
-/

@[expose] public section

namespace UnivariateML.Frechet.Held

open Real Set Weibull.Inverse
open Weibull (logSample)
open Weibull.Held (loc spread)

variable {n : ℕ} {x : Fin n → ℝ}

private theorem logs (x : Fin n → ℝ) :
    logSample (reciprocal x) = fun i ↦ -log (x i) := by
  funext i
  exact log_inv _

/-- With shape fixed, compare the Weibull log scale to the logarithms
of the reciprocal cuts to enclose the public Fréchet scale. -/
theorem center {k l u : ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i) (hk : 0 < k)
    (hl : 0 < l) (hu : 0 < u)
    (hs : 0 < loc (fun i ↦ -log (x i)) (-log u) k)
    (ht : loc (fun i ↦ -log (x i)) (-log l) k < 0) :
    ∃! a, (a ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ logLik x k t) (Ioi 0) a) ∧
      a ∈ Ioo l u := by
  have hr (i) : 0 < reciprocal x i := inv_pos.mpr (hx i)
  rw [← logs x, ← log_inv u] at hs
  rw [← logs x, ← log_inv l] at ht
  obtain ⟨a, ⟨⟨ha, best⟩, bounds⟩, _⟩ := Weibull.Held.center hn hr hk hs ht
  have h₁ := (log_lt_log_iff (inv_pos.mpr hu) ha).mp bounds.1
  have h₂ := (log_lt_log_iff ha (inv_pos.mpr hl)).mp bounds.2
  have hpos : 0 < a⁻¹ := inv_pos.mpr ha
  have hmax : IsMaxOn (fun t ↦ logLik x k t) (Ioi 0) a⁻¹ := by
    intro t h
    change logLik x k t ≤ logLik x k a⁻¹
    rw [logLik_reciprocal hx k h, logLik_reciprocal hx k hpos, inv_inv]
    exact sub_le_sub_right (best (inv_pos.mpr h)) _
  refine ⟨a⁻¹, ⟨⟨hpos, hmax⟩, ?_, ?_⟩, ?_⟩
  · simpa only [inv_inv] using (inv_lt_inv₀ (inv_pos.mpr hl) ha).mpr h₂
  · simpa only [inv_inv] using (inv_lt_inv₀ ha (inv_pos.mpr hu)).mpr h₁
  · obtain ⟨hp, _, strict⟩ := heldShape hn hx hk
    have eq {t : ℝ} (h : t ∈ Ioi (0 : ℝ))
        (hm : IsMaxOn (fun v ↦ logLik x k v) (Ioi 0) t) : t = scale x k := by
      by_contra ne
      exact (strict t h ne).not_ge (hm hp)
    exact fun t ht ↦ (eq ht.1.1 ht.1.2).trans (eq hpos hmax).symm

/-- Holding Fréchet scale fixes the reciprocal Weibull scale, while
the two shape coordinates coincide. -/
theorem precision {a l u : ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i) (ha : 0 < a)
    (hl : 0 < l) (hu : 0 < u)
    (hs : spread (fun i ↦ -log (x i)) (-log a) l < 0)
    (ht : 0 < spread (fun i ↦ -log (x i)) (-log a) u) :
    ∃! k, (k ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ logLik x t a) (Ioi 0) k) ∧
      k ∈ Ioo l u := by
  have hr (i) : 0 < reciprocal x i := inv_pos.mpr (hx i)
  rw [← logs x, ← log_inv a] at hs ht
  have H := Weibull.Held.precision hn hr (inv_pos.mpr ha) hl hu hs ht
  have eq (k : ℝ) :
      IsMaxOn (fun t ↦ logLik x t a) (Ioi 0) k ↔
      IsMaxOn (fun t ↦ Weibull.logLik (reciprocal x) t a⁻¹) (Ioi 0) k := by
    change (∀ t ∈ Ioi (0 : ℝ), logLik x t a ≤ logLik x k a) ↔ _
    simp_rw [logLik_reciprocal hx _ ha, sub_le_sub_iff_right]
    rfl
  simpa only [eq] using H

end UnivariateML.Frechet.Held
