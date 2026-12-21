module

public import UnivariateML.Family.GumbelCheck
public import UnivariateML.Family.WeibullHeld
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Conditional Gumbel fits from transformed Weibull scores

The Weibull log sample is exactly the negated Gumbel sample. Both
coordinate maps reverse order, so each upper public cut supplies the
lower probe in Weibull coordinates.

## Deviations
These are real implications from strict endpoint inequalities.
For a free scale both endpoints must be positive. The upper precision
sign excludes the unbounded sample at the held location.
-/

@[expose] public section

namespace UnivariateML.Gumbel.Held

open Real Set

variable {n : ℕ} {x : Fin n → ℝ}

private theorem log_transform (x : Fin n → ℝ) :
    Weibull.logSample (transform x) = fun i ↦ -x i := by
  funext i
  exact log_exp _

/-- A location interval maps to the opposite interval in log scale. -/
theorem center {s l u : ℝ} (hn : 0 < n) (hs : 0 < s)
    (hl : 0 < Weibull.Held.loc (fun i ↦ -x i) (-u) s⁻¹)
    (hu : Weibull.Held.loc (fun i ↦ -x i) (-l) s⁻¹ < 0) :
    ∃! c, IsMaxOn (fun t ↦ logLik x t s) univ c ∧ c ∈ Ioo l u := by
  rw [← log_transform x] at hl hu
  obtain ⟨a, ⟨⟨ha, best⟩, h⟩, uniq⟩ :=
    Weibull.Held.center hn (fun _ ↦ exp_pos _) (inv_pos.mpr hs) hl hu
  refine ⟨-log a, ⟨?_, lt_neg.mpr h.2, neg_lt.mpr h.1⟩, ?_⟩
  · intro t _
    change logLik x t s ≤ logLik x (-log a) s
    rw [logLik_weibull, logLik_weibull, neg_neg, exp_log ha]
    exact sub_le_sub_right (best (exp_pos _)) _
  · rintro c ⟨hc, hcl, hcu⟩
    have hi : log (exp (-c)) ∈ Ioo (-u) (-l) := by
      rw [log_exp]
      exact ⟨neg_lt_neg hcu, neg_lt_neg hcl⟩
    have ht : logLik x (-log a) s ≤ logLik x c s := hc (mem_univ _)
    rw [logLik_weibull, logLik_weibull, neg_neg, exp_log ha, sub_le_sub_iff_right] at ht
    have he := uniq _ ⟨⟨exp_pos (-c), fun t ht' ↦ (best ht').trans ht⟩, hi⟩
    rw [← he, log_exp, neg_neg]

/-- An interval for the positive scale reverses under reciprocation. -/
theorem precision {c l u : ℝ} (hn : 0 < n) (hl : 0 < l) (hu : 0 < u)
    (hs : Weibull.Held.spread (fun i ↦ -x i) (-c) u⁻¹ < 0)
    (ht : 0 < Weibull.Held.spread (fun i ↦ -x i) (-c) l⁻¹) :
    ∃! s, (s ∈ Ioi (0 : ℝ) ∧ IsMaxOn (logLik x c) (Ioi 0) s) ∧ s ∈ Ioo l u := by
  rw [← log_transform x, ← log_exp (-c)] at hs ht
  obtain ⟨k, ⟨⟨hk, best⟩, h⟩, uniq⟩ :=
    Weibull.Held.precision hn (fun _ ↦ exp_pos _) (exp_pos (-c))
      (inv_pos.mpr hu) (inv_pos.mpr hl) hs ht
  have hlo : l < k⁻¹ := by
    simpa only [inv_inv] using (inv_lt_inv₀ (inv_pos.mpr hl) hk).mpr h.2
  have hhi : k⁻¹ < u := by
    simpa only [inv_inv] using (inv_lt_inv₀ hk (inv_pos.mpr hu)).mpr h.1
  refine ⟨k⁻¹, ⟨⟨inv_pos.mpr hk, ?_⟩, hlo, hhi⟩, ?_⟩
  · intro s hs'
    change logLik x c s ≤ logLik x c k⁻¹
    rw [logLik_weibull, logLik_weibull, inv_inv]
    exact sub_le_sub_right (best (inv_pos.mpr hs')) _
  · rintro s ⟨⟨hs', hmax⟩, hsl, hsu⟩
    have hi : s⁻¹ ∈ Ioo u⁻¹ l⁻¹ :=
      ⟨(inv_lt_inv₀ hu hs').mpr hsu, (inv_lt_inv₀ hs' hl).mpr hsl⟩
    have hm : logLik x c k⁻¹ ≤ logLik x c s := hmax (inv_pos.mpr hk)
    rw [logLik_weibull, logLik_weibull, inv_inv, sub_le_sub_iff_right] at hm
    have he := uniq _ ⟨⟨inv_pos.mpr hs', fun t ht' ↦ (best ht').trans hm⟩, hi⟩
    rw [← he, inv_inv]

end UnivariateML.Gumbel.Held
