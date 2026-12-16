module

public import UnivariateML.Family.Frechet
import all UnivariateML.Family.Frechet
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

/-!
# From a local Fréchet maximum to a strict global fit

The scale score at a local maximum forces the scale onto the profile.
At that profile point the gap score vanishes. The strictly decreasing
power-sum ratio then gives a unique global optimum.

## Deviations

Shape is fixed and positive. The result is conditional on an interior
local maximum and imposes no collapse threshold, tie restriction or
almost sure existence assumption. Gaps are nonnegative and the location
is measured by its positive distance below the centering point.
-/

public section

open Set Filter Topology Real UnivariateML.Frechet

namespace Asymptotics.Frechet

variable {n : ℕ} {g : Fin n → ℝ} {k e σ : ℝ}

private theorem scale_of_local (hn : 0 < n) (hg : ∀ i, 0 ≤ g i) (hk : 0 < k)
    (he : 0 < e) (hσ : 0 < σ)
    (hm : IsLocalMax (fun u : ℝ × ℝ ↦ logLik g k u.1 u.2) (e, σ)) :
    σ = scale g k e := by
  let t := σ ^ k
  have ht : 0 < t := rpow_pos_of_pos hσ _
  let f := fun a : ℝ ↦ (e, a ^ k⁻¹)
  have hft : f t = (e, σ) := by
    simp [f, t, ← rpow_mul hσ.le, hk.ne']
  have hf : ContinuousAt f t :=
    continuousAt_const.prodMk (continuousAt_id.rpow_const (Or.inl ht.ne'))
  rw [← hft] at hm
  have hl : IsLocalMax (fun a : ℝ ↦ n * log k + n * log a -
      (k + 1) * (∑ i, log (g i + e)) - a * powerSum g k e) t := by
    apply (hm.comp_continuous hf).congr
    filter_upwards [Ioi_mem_nhds ht] with a ha
    change 0 < a at ha
    change logLik g k e (a ^ k⁻¹) = _
    rw [logLik_eq hg he (rpow_pos_of_pos ha _), ← rpow_mul ha.le, inv_mul_cancel₀ hk.ne',
      rpow_one]
  have hzero := hl.hasDerivAt_eq_zero
    (((((hasDerivAt_log ht.ne').const_mul (n : ℝ)).const_add _).sub_const _).sub
      ((hasDerivAt_id t).mul_const (powerSum g k e)))
  rw [one_mul, ← div_eq_mul_inv, sub_eq_zero] at hzero
  obtain ⟨hs, hp, _⟩ := heldShape hn hg hk he
  apply (rpow_left_inj hσ.le hs.le hk.ne').mp
  rw [hp]
  exact (eq_div_iff (powerSum_pos hn hg he k).ne').mpr
    (by rw [mul_comm]; exact ((div_eq_iff ht.ne').mp hzero).symm)

private theorem nonconstant_at_root (hn : 0 < n) (hg : ∀ i, 0 ≤ g i)
    (he : 0 < e) (h : (n : ℝ) * k * ratio g k e = k + 1) :
    ∃ i j, g i ≠ g j := by
  by_contra! hc
  let i : Fin n := ⟨0, hn⟩
  have hp : 0 < g i + e := add_pos_of_nonneg_of_pos (hg i) he
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hs (r : ℝ) : powerSum g r e = (n : ℝ) * (g i + e) ^ (-r) := by
    simp [powerSum, fun j ↦ hc j i]
  have hr : ratio g k e = (n : ℝ)⁻¹ := by
    rw [ratio, hs, hs, hs, neg_add, rpow_add hp]
    have hk := rpow_pos_of_pos hp (-k)
    have h1 := rpow_pos_of_pos hp (-1)
    field_simp
  rw [hr, mul_comm (n : ℝ), mul_assoc, mul_inv_cancel₀ hn'.ne', mul_one] at h
  linarith

private theorem strict_profile_of_root (hn : 0 < n) (hg : ∀ i, 0 ≤ g i) (hk : 0 < k)
    (he : 0 < e) (hc : (n : ℝ) * k * ratio g k e = k + 1)
    (z : ℝ) (hz : 0 < z) (hne : z ≠ e) : profile g k z < profile g k e := by
  have hnk := mul_pos (show 0 < (n : ℝ) by exact_mod_cast hn) hk
  have ha := ratio_strictAntiOn hn hg hk (nonconstant_at_root hn hg he hc)
  have hp : ContinuousOn (profile g k) (Ioi 0) :=
    fun _ h ↦ (hasDerivAt_profile hn hg hk h).continuousAt.continuousWithinAt
  rcases lt_or_gt_of_ne hne with h | h
  · have hs : Icc z e ⊆ Ioi (0 : ℝ) := fun _ hy ↦ hz.trans_le hy.1
    have hm : StrictMonoOn (profile g k) (Icc z e) := by
      apply strictMonoOn_of_deriv_pos (convex_Icc z e) (hp.mono hs)
      intro y hy
      rw [interior_Icc] at hy
      have hy₀ := hz.trans hy.1
      rw [(hasDerivAt_profile hn hg hk hy₀).deriv, ← hc]
      exact mul_pos (powerSum_pos hn hg hy₀ 1)
        (sub_pos.mpr (mul_lt_mul_of_pos_left (ha hy₀ he hy.2) hnk))
    exact hm ⟨le_rfl, h.le⟩ ⟨h.le, le_rfl⟩ h
  · have hs : Icc e z ⊆ Ioi (0 : ℝ) := fun _ hy ↦ he.trans_le hy.1
    have hm : StrictAntiOn (profile g k) (Icc e z) := by
      apply strictAntiOn_of_deriv_neg (convex_Icc e z) (hp.mono hs)
      intro y hy
      rw [interior_Icc] at hy
      have hy₀ := he.trans hy.1
      rw [(hasDerivAt_profile hn hg hk hy₀).deriv, ← hc]
      exact mul_neg_of_pos_of_neg (powerSum_pos hn hg hy₀ 1)
        (sub_neg.mpr (mul_lt_mul_of_pos_left (ha he hy₀ hy.1) hnk))
    exact hm ⟨le_rfl, h.le⟩ ⟨h.le, le_rfl⟩ h

/-- At any fixed positive shape, a joint interior local maximum strictly
beats every other feasible threshold and scale. -/
theorem fixed_joint_strict (hn : 0 < n) (hg : ∀ i, 0 ≤ g i) (hk : 0 < k)
    (he : 0 < e) (hσ : 0 < σ)
    (hm : IsLocalMax (fun u : ℝ × ℝ ↦ logLik g k u.1 u.2) (e, σ))
    (q : ℝ × ℝ) (hq : q ∈ domain) (hne : q ≠ (e, σ)) :
    logLik g k q.1 q.2 < logLik g k e σ := by
  have heq := scale_of_local hn hg hk he hσ hm
  subst σ
  have hsc : ContinuousAt (scale g k) e := by
    exact (continuousAt_const.div (hasDerivAt_powerSum hg he k).continuousAt
      (powerSum_pos hn hg he k).ne').rpow_const (Or.inr (inv_nonneg.mpr hk.le))
  have hl : IsLocalMax (profile g k) e :=
    hm.comp_continuous (g := fun x ↦ (x, scale g k x)) (b := e) (continuousAt_id.prodMk hsc)
  have hr := hl.hasDerivAt_eq_zero (hasDerivAt_profile hn hg hk he)
  have hc := sub_eq_zero.mp ((mul_eq_zero.mp hr).resolve_left (powerSum_pos hn hg he 1).ne')
  by_cases h : q.1 = e
  · have hs : q.2 ≠ scale g k e := fun hs ↦ hne (Prod.ext h hs)
    rw [h]
    exact (heldShape hn hg hk he).2.2 q.2 hq.2 hs
  · exact (logLik_le_profile hn hg hk hq.1 hq.2).trans_lt
      (strict_profile_of_root hn hg hk he hc q.1 hq.1 h)

end Asymptotics.Frechet

end
