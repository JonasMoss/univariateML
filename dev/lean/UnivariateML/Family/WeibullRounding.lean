module

public import UnivariateML.Generic.Rounding
public import UnivariateML.Family.Weibull

set_option linter.style.header false

/-!
# Certifying the shape of the global Weibull fit

## Deviations
Only the shape is certified here. Exact sign inequalities and rounding
cell membership of the probes must be proved by the caller.
-/

@[expose] public section

open Set
namespace UnivariateML.Weibull

open UnivariateML.Generic.Rounding

/-- The joint MLE theorem supplies global optimality. Profiling at its shape
gives a zero score, so the two signs localize that same maximizer. -/
theorem shape_certificate {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j)
    {a b l u : ℝ} {left right : Prop} (ha : 0 < a) (hb : 0 < b)
    (hsa : 0 ≤ score x a) (hsb : score x b ≤ 0)
    (hca : a ∈ cell l u left right) (hcb : b ∈ cell l u left right) :
    ∃! p : ℝ × ℝ, (p ∈ domain ∧ IsMaxOn (fun q ↦ logLik x q.1 q.2) domain p) ∧
      p.1 ∈ cell l u left right := by
  obtain ⟨p, hp, hu⟩ := jointMLE hn hx hne
  refine ⟨p, ⟨hp, ?_⟩, fun q hq ↦ hu q hq.1⟩
  have hk : 0 < p.1 := hp.1.1
  have hm : IsMaxOn (profile x) (Ioi 0) p.1 := by
    intro k h
    have hle : profile x k ≤ logLik x p.1 p.2 :=
      hp.2 (show (k, scale x k) ∈ domain from ⟨h, (heldShape hn hx h).1⟩)
    apply hle.trans
    by_cases he : p.2 = scale x p.1
    · exact le_of_eq (congrArg (logLik x p.1) he)
    · exact ((heldShape hn hx hk).2.2 p.2 hp.1.2 he).le
  have hz := (hm.isLocalMax (Ioi_mem_nhds hk)).hasDerivAt_eq_zero (hasDerivAt_profile hn hx hk)
  have hzero : score x p.1 = 0 := (mul_eq_zero.mp hz).resolve_left
    (Nat.cast_ne_zero.mpr hn.ne')
  exact in_cell hca hcb (bracket (score_strictAnti hn x) ha hb hk hzero hsa hsb)

end UnivariateML.Weibull
