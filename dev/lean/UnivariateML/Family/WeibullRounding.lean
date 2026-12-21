module

public import UnivariateML.Generic.Binary64
import Mathlib.Analysis.MeanInequalitiesPow
import Mathlib.Tactic
public import UnivariateML.Generic.Rounding
public import UnivariateML.Family.Weibull

set_option linter.style.header false

/-!
# Certifying the joint Weibull fit

## Deviations
Exact sign inequalities and rounding
cell membership of the probes must be proved by the caller.
-/

@[expose] public section

open Set
namespace UnivariateML.Weibull

open UnivariateML.Generic.Rounding

private theorem at_maximum {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) {p : ℝ × ℝ}
    (hp : p ∈ domain ∧ IsMaxOn (fun q ↦ logLik x q.1 q.2) domain p) :
    score x p.1 = 0 ∧ p.2 = scale x p.1 := by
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
  refine ⟨hzero, ?_⟩
  by_contra ne
  have hs := heldShape hn hx hk
  exact (hs.2.2 _ hp.1.2 ne).not_ge
    (hp.2 (show (p.1, scale x p.1) ∈ domain from ⟨hk, hs.1⟩))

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
  exact in_cell hca hcb (bracket (score_strictAnti hn x) ha hb hp.1.1
    (at_maximum hn hx hp).1 hsa hsb)

open Real Generic.Binary64

variable {n : ℕ} {x : Fin n → ℝ}

/-- Apply Jensen to the powered sample with exponent b/a. -/
theorem scale_mono (hn : 0 < n) (hx : ∀ i, 0 < x i) :
    MonotoneOn (scale x) (Ioi 0) := by
  intro a ha b hb hab
  change 0 < a at ha
  change 0 < b at hb
  have hN : (0 : ℝ) < n := by exact_mod_cast hn
  have pa := heldShape hn hx ha
  have pb := heldShape hn hx hb
  have h := Real.rpow_arith_mean_le_arith_mean_rpow Finset.univ
    (fun _ : Fin n ↦ (n : ℝ)⁻¹) (fun i ↦ x i ^ a) (fun _ _ ↦ by positivity)
    (by simp [hN.ne']) (fun i _ ↦ Real.rpow_nonneg (hx i).le _)
    ((one_le_div ha).mpr hab)
  have e (y : ℝ) (hy : 0 < y) : (y ^ a) ^ (b / a) = y ^ b := by
    rw [← Real.rpow_mul hy.le, mul_div_cancel₀ _ ha.ne']
  simp only [e _ (hx _), ← div_eq_inv_mul, ← Finset.sum_div] at h
  apply (Real.rpow_le_rpow_iff pa.1.le pb.1.le hb).mp
  rw [← e _ pa.1, pa.2.1, pb.2.1]
  exact h

/-- Both words refer to one global maximizer, even if a cut is attained. -/
theorem joint_certificate (hn : 0 < n) (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j) {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hsa : 0 ≤ score x a) (hsb : score x b ≤ 0)
    {w v : ℕ} (hw : finite w) (hv : finite v)
    (hk : ∀ t ∈ Icc a b, t ∈ cell (left w * unit) (right w * unit)
      (mag w % 2 = 0) (ownsRight w))
    (hl : ∀ t ∈ Icc (scale x a) (scale x b), t ∈ cell (left v * unit) (right v * unit)
      (mag v % 2 = 0) (ownsRight v)) :
    ∃! p : ℝ × ℝ, (p ∈ domain ∧ IsMaxOn (fun q ↦ logLik x q.1 q.2) domain p) ∧
      rounds p.1 w ∧ rounds p.2 v := by
  obtain ⟨p, hp, hu⟩ := jointMLE hn hx hne
  obtain ⟨hz, eq⟩ := at_maximum hn hx hp
  have h := bracket (score_strictAnti hn x) ha hb hp.1.1 hz hsa hsb
  refine ⟨p, ⟨hp, signed_cell hw (hk _ h), signed_cell hv (hl _ ?_)⟩, fun r hr ↦ hu r hr.1⟩
  rw [eq]
  exact increasing ((scale_mono hn hx).mono (fun _ ht ↦ ha.trans_le ht.1)) h

end UnivariateML.Weibull
