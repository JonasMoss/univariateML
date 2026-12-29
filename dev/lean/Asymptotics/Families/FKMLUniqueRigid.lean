module

public import Mathlib.Analysis.SpecialFunctions.Pow.Continuity
import Mathlib.Analysis.Analytic.Uniqueness
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Affine rigidity of FKML quantile derivatives

A negative power identifies its singular endpoint and exponent. Matching the
remaining term there identifies the scale, even when it is constant.

## Deviations
None. The argument also applies to shapes below the fitted square.
-/

public section
open Filter Real Set
open scoped Topology
namespace Asymptotics.FKMLGlobal

variable {a b A B c e s t u₀ : ℝ}

private structure MatchSlope (a b A B c e s t u₀ : ℝ) : Prop where
  hc : 0 < c
  hs : 0 < s
  ht : 0 < t
  hu : u₀ ∈ Ioo 0 1
  hv : c * u₀ + e ∈ Ioo 0 1
  eq : ∀ᶠ u in 𝓝 u₀, s * (u ^ (a - 1) + (1 - u) ^ (b - 1)) =
    t * ((c * u + e) ^ (A - 1) + (1 - (c * u + e)) ^ (B - 1))

namespace MatchSlope

private lemma swap (h : MatchSlope a b A B c e s t u₀) :
    MatchSlope A B a b c⁻¹ (-(c⁻¹ * e)) t s (c * u₀ + e) := by
  have hi : ∀ u : ℝ, c⁻¹ * (c * u + e) + -(c⁻¹ * e) = u := by
    intro u
    rw [mul_add, inv_mul_cancel_left₀ h.hc.ne']
    ring
  refine ⟨inv_pos.mpr h.hc, h.ht, h.hs, h.hv, by rw [hi]; exact h.hu, ?_⟩
  have ht : Tendsto (fun v : ℝ ↦ c⁻¹ * v + -(c⁻¹ * e)) (𝓝 (c * u₀ + e)) (𝓝 u₀) :=
    (show ContinuousAt (fun v : ℝ ↦ c⁻¹ * v + -(c⁻¹ * e)) (c * u₀ + e)
      from by fun_prop).tendsto.trans (by simp [hi])
  filter_upwards [ht.eventually h.eq] with v hv
  have hh : c * (c⁻¹ * v + -(c⁻¹ * e)) + e = v := by
    rw [mul_add, mul_neg, mul_inv_cancel_left₀ h.hc.ne', mul_inv_cancel_left₀ h.hc.ne']
    ring
  rw [hh] at hv
  exact hv.symm

private lemma flip (h : MatchSlope a b A B c e s t u₀) :
    MatchSlope b a B A c (1 - c - e) s t (1 - u₀) := by
  have hu := h.hu
  have hv := h.hv
  refine ⟨h.hc, h.hs, h.ht, ⟨by linarith [hu.2], by linarith [hu.1]⟩,
    ⟨by linarith [hv.2], by linarith [hv.1]⟩, ?_⟩
  have ht : Tendsto (fun v : ℝ ↦ 1 - v) (𝓝 (1 - u₀)) (𝓝 u₀) := by
    simpa using (tendsto_const_nhds (x := (1 : ℝ))).sub (tendsto_id (x := 𝓝 (1 - u₀)))
  filter_upwards [ht.eventually h.eq] with v he
  rw [sub_sub_cancel, show c * (1 - v) + e = 1 - (c * v + (1 - c - e)) by ring,
    sub_sub_cancel, add_comm (_ ^ _), add_comm ((1 - _) ^ _) ((_ * _ + _) ^ _)] at he
  exact he

private lemma analytic_power {f : ℝ → ℝ} {x y : ℝ} (hf : AnalyticAt ℝ f x)
    (hx : 0 < f x ∨ y = 1) : AnalyticAt ℝ (fun u ↦ f u ^ (y - 1)) x := by
  rcases hx with hx | rfl
  · refine ((hf.log hx).mul (analyticAt_const (v := y - 1))).rexp.congr ?_
    filter_upwards [hf.continuousAt.eventually (lt_mem_nhds hx)] with u hu
    exact (Real.rpow_def_of_pos hu (y - 1)).symm
  · simp only [sub_self, Real.rpow_zero]
    exact analyticAt_const

private lemma at_left (h : MatchSlope a b A B c e s t u₀) (he : 0 ≤ e ∨ A = 1) :
    ∀ᶠ u in 𝓝[>] (0 : ℝ), s * (u ^ (a - 1) + (1 - u) ^ (b - 1)) =
      t * ((c * u + e) ^ (A - 1) + (1 - (c * u + e)) ^ (B - 1)) := by
  let U := Ioc (0 : ℝ) u₀
  have hl : AnalyticOnNhd ℝ (fun u : ℝ ↦ s * (u ^ (a - 1) + (1 - u) ^ (b - 1))) U := by
    intro u hu
    exact analyticAt_const.mul ((analytic_power analyticAt_id (.inl hu.1)).add
      (analytic_power (analyticAt_const.sub analyticAt_id) (.inl (sub_pos.mpr (hu.2.trans_lt h.hu.2)))))
  have hr : AnalyticOnNhd ℝ (fun u : ℝ ↦
      t * ((c * u + e) ^ (A - 1) + (1 - (c * u + e)) ^ (B - 1))) U := by
    intro u hu
    have hv : AnalyticAt ℝ (fun v : ℝ ↦ c * v + e) u :=
      (analyticAt_const.mul analyticAt_id).add analyticAt_const
    refine analyticAt_const.mul ((analytic_power hv ?_).add
      (analytic_power (analyticAt_const.sub hv) (.inl ?_)))
    · exact he.imp_left (fun he' ↦ add_pos_of_pos_of_nonneg (mul_pos h.hc hu.1) he')
    · exact sub_pos.mpr ((add_le_add_left (mul_le_mul_of_nonneg_left hu.2 h.hc.le) e).trans_lt h.hv.2)
  have heq := hl.eqOn_of_preconnected_of_eventuallyEq hr isPreconnected_Ioc
    (show u₀ ∈ U from ⟨h.hu.1, le_rfl⟩) h.eq
  filter_upwards [Ioc_mem_nhdsGT h.hu.1] with u hu using heq hu

end MatchSlope
end Asymptotics.FKMLGlobal
