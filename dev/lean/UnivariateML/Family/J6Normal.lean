module

public import UnivariateML.Family.ClosedForm
public import UnivariateML.Family.Transfers2
public import Mathlib.Analysis.SpecialFunctions.Log.Deriv

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Filter Set
open scoped Topology

namespace UnivariateML.Normal

variable {n : ℕ}

/-- Atlas norm / mean / failure. At zero residual the likelihood diverges along
positive standard deviations tending to zero. -/
theorem j6_heldMean_collapse (hn : 0 < n) {x : Fin n → ℝ} {μ : ℝ}
    (h : residual x μ = 0) :
    Tendsto (logLik x μ) (𝓝[>] 0) atTop := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have ht := Real.tendsto_log_nhdsGT_zero.const_mul_atBot_of_neg (neg_lt_zero.mpr hn')
  have ht' := tendsto_atTop_add_const_left (𝓝[>] (0 : ℝ))
    (-(n : ℝ) / 2 * Real.log (2 * Real.pi)) ht
  apply ht'.congr'
  filter_upwards [self_mem_nhdsWithin] with s hs
  rw [logLik_formula x μ (show 0 < s from hs), h, zero_div, sub_zero]
  ring

/-- Atlas norm / all free / failure. On constant data, setting the mean to the
common observation gives divergence along positive shrinking scales. -/
theorem j6_constant_collapse (hn : 0 < n) {x : Fin n → ℝ} {μ : ℝ}
    (h : ∀ i, x i = μ) :
    Tendsto (logLik x μ) (𝓝[>] 0) atTop :=
  j6_heldMean_collapse hn (by simp [residual, h])

/-- Atlas norm / all free / criterion. A global maximum exists exactly on
nonconstant data. -/
theorem j6_joint_criterion (hn : 0 < n) (x : Fin n → ℝ) :
    (∃ p : ℝ × ℝ, p ∈ domain ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ logLik x q.1 q.2) domain p) ↔ ∃ i j, x i ≠ x j := by
  refine ⟨?_, fun h ↦ ((existsUnique_mle_iff hn x).mpr h).exists⟩
  rintro ⟨p, _, hp⟩
  by_contra h
  apply constant_unbounded hn h
  exact ⟨logLik x p.1 p.2, by rintro _ ⟨q, hq, rfl⟩; exact hp hq⟩

/-- Atlas norm / mean / criterion. A global maximum exists exactly when the
residual sum of squares about the held mean is positive. -/
theorem j6_heldMean_criterion (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    (∃ s, s ∈ Ioi 0 ∧ IsMaxOn (logLik x μ) (Ioi 0) s) ↔
      0 < residual x μ := by
  have he : 0 < residual x μ ↔ ∃ i, x i ≠ μ := by
    constructor
    · intro h
      by_contra h'
      have he : ∀ i, x i = μ := by simpa using h'
      simp [residual, he] at h
    · rintro ⟨i, hi⟩
      exact Finset.sum_pos' (fun j _ ↦ sq_nonneg (x j - μ))
        ⟨i, Finset.mem_univ _, sq_pos_of_ne_zero (sub_ne_zero.mpr hi)⟩
  rw [he]
  refine ⟨?_, fun h ↦ ((existsUnique_heldMean_iff hn x μ).mpr h).exists⟩
  rintro ⟨s, _, hs⟩
  by_contra h
  apply heldMean_unbounded hn (by simpa using h : ∀ i, x i = μ)
  exact ⟨logLik x μ s, by rintro _ ⟨q, hq, rfl⟩; exact hs hq⟩

end UnivariateML.Normal

namespace UnivariateML.LogitNormal

variable {n : ℕ}

/-- Atlas logitnorm / all free / failure. A constant interior sample
diverges at the common logit along positive shrinking scales. -/
theorem j6_constant_collapse (hn : 0 < n) {x : Fin n → ℝ} {c : ℝ}
    (_hc : c ∈ Ioo 0 1) (h : ∀ i, x i = c) :
    Tendsto (logLik x (logit c)) (𝓝[>] 0) atTop := by
  refine (tendsto_atTop_add_const_right _ (-(∑ i, Real.log (x i * (1 - x i))))
    (Normal.j6_constant_collapse hn (x := logits x) (μ := logit c)
      (fun i ↦ congrArg logit (h i)))).congr ?_
  intro s
  rw [logLik_logit, sub_eq_add_neg]

/-- Atlas logitnorm / all free / criterion. Finite attainment is equivalent
to nonconstant interior data. -/
theorem j6_joint_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, x i ∈ Ioo 0 1) :
    (∃ p : ℝ × ℝ, p ∈ Normal.domain ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ logLik x q.1 q.2) Normal.domain p) ↔
    ∃ i j, x i ≠ x j := by
  refine ⟨?_, fun h ↦ ((existsUnique_mle_iff hn hx).mpr h).exists⟩
  rintro ⟨p, _, hp⟩
  by_contra h
  apply constant_unbounded hn h
  exact ⟨logLik x p.1 p.2, by rintro _ ⟨q, hq, rfl⟩; exact hp hq⟩

/-- Atlas logitnorm / mu / criterion. Finite attainment is equivalent to
some transformed observation differing from the held location. -/
theorem j6_heldLocation_criterion (hn : 0 < n) (x : Fin n → ℝ)
    (_hx : ∀ i, x i ∈ Ioo 0 1) (μ : ℝ) :
    (∃ s ∈ Ioi 0, IsMaxOn (logLik x μ) (Ioi 0) s) ↔ ∃ i, logits x i ≠ μ := by
  refine ⟨?_, fun h ↦ ((existsUnique_heldLocation_iff hn x μ).mpr h).exists⟩
  rintro ⟨s, _, hs⟩
  by_contra h
  apply heldLocation_unbounded hn (by simpa using h : ∀ i, logits x i = μ)
  exact ⟨logLik x μ s, by rintro _ ⟨q, hq, rfl⟩; exact hs hq⟩

end UnivariateML.LogitNormal

end
