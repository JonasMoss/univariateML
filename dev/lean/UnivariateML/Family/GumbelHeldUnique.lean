module

public import UnivariateML.Family.GumbelHeld

set_option linter.style.header false

/-!
# Global uniqueness for conditional Gumbel fits

## Deviations
The held scale must be positive. A single strict spread sign for the
held-location fit suffices to rule out concentration at that location.
Neither uniqueness claim restricts competing parameters to a bracket.
-/

@[expose] public section

namespace UnivariateML.Gumbel.Held

open Real Set

variable {n : ℕ} {x : Fin n → ℝ}

/-- At positive fixed scale the unique maximizing location is minus the
logarithm of the transformed Weibull power mean. -/
theorem center_unique {s : ℝ} (hn : 0 < n) (hs : 0 < s) :
    ∃! c, IsMaxOn (fun t ↦ logLik x t s) univ c := by
  let a := Weibull.scale (transform x) s⁻¹
  obtain ⟨ha, _, best⟩ := Weibull.heldShape hn (x := transform x)
    (fun _ ↦ exp_pos _) (inv_pos.mpr hs)
  have strict (c : ℝ) (hc : c ≠ -log a) : logLik x c s < logLik x (-log a) s := by
    have ne : exp (-c) ≠ a := fun e ↦ hc (by rw [← e, log_exp, neg_neg])
    rw [logLik_weibull, logLik_weibull, neg_neg, exp_log ha]
    exact sub_lt_sub_right (best _ (exp_pos _) ne) _
  refine ⟨-log a, ?_, ?_⟩
  · intro c _
    by_cases h : c = -log a
    · exact le_of_eq (congrArg (fun t ↦ logLik x t s) h)
    · exact (strict c h).le
  · intro c hc
    exact Classical.byContradiction fun ne ↦
      (strict c ne).not_ge (hc (mem_univ _))

/-- At fixed location a strict upper precision sign ensures a unique
maximizing scale over the entire positive half-line. -/
theorem precision_unique {c l : ℝ} (hn : 0 < n) (hl : 0 < l)
    (ht : 0 < Weibull.Held.spread (fun i ↦ -x i) (-c) l⁻¹) :
    ∃! s, s ∈ Ioi (0 : ℝ) ∧ IsMaxOn (logLik x c) (Ioi 0) s := by
  have hs : 0 < Weibull.Held.spread (Weibull.logSample (transform x))
      (log (exp (-c))) l⁻¹ := by
    have he : Weibull.logSample (transform x) = fun i ↦ -x i := funext fun i ↦ log_exp _
    rw [he, log_exp]
    exact ht
  obtain ⟨k, ⟨hk, best⟩, uniq⟩ :=
    Weibull.heldScale hn (fun _ ↦ exp_pos _) (exp_pos (-c))
      (Weibull.Held.differs hn (inv_pos.mpr hl) hs)
  refine ⟨k⁻¹, ⟨inv_pos.mpr hk, ?_⟩, ?_⟩
  · intro s hs'
    change logLik x c s ≤ logLik x c k⁻¹
    rw [logLik_weibull, logLik_weibull, inv_inv]
    exact sub_le_sub_right (best (inv_pos.mpr hs')) _
  · rintro s ⟨hs', hmax⟩
    have hm : logLik x c k⁻¹ ≤ logLik x c s := hmax (inv_pos.mpr hk)
    rw [logLik_weibull, logLik_weibull, inv_inv, sub_le_sub_iff_right] at hm
    have he := uniq _ ⟨inv_pos.mpr hs', fun t ht' ↦ (best ht').trans hm⟩
    rw [← he, inv_inv]

end UnivariateML.Gumbel.Held
