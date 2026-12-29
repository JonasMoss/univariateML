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


private lemma pow_zero {p : ℝ} (hp : 0 < p) :
    Tendsto (fun u : ℝ ↦ u ^ p) (𝓝[>] 0) (𝓝 0) := by
  simpa [Real.zero_rpow hp.ne'] using
    (show Tendsto id (𝓝[>] (0 : ℝ)) (𝓝 0) from nhdsWithin_le_nhds).rpow_const (.inr hp.le)

private lemma norm_limit (ha : a < 1) (s b : ℝ) :
    Tendsto (fun u : ℝ ↦ u ^ (1 - a) * (s * (u ^ (a - 1) + (1 - u) ^ (b - 1))))
      (𝓝[>] 0) (𝓝 s) := by
  have hd : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hr : Tendsto (fun u : ℝ ↦ (1 - u) ^ (b - 1)) (𝓝[>] 0) (𝓝 1) := by
    simpa using ((tendsto_const_nhds (x := (1 : ℝ))).sub hd).rpow_const
      (p := b - 1) (.inl (by norm_num))
  have hp : Tendsto (fun u : ℝ ↦ s * (1 + u ^ (1 - a) * (1 - u) ^ (b - 1)))
      (𝓝[>] 0) (𝓝 s) := by
    simpa using (((pow_zero (sub_pos.mpr ha)).mul hr).const_add 1).const_mul s
  apply hp.congr'
  filter_upwards [self_mem_nhdsWithin] with u hu
  have hmul : u ^ (1 - a) * u ^ (a - 1) = 1 := by
    rw [← Real.rpow_add (show 0 < u from hu), show 1 - a + (a - 1) = 0 by ring, Real.rpow_zero]
  nth_rw 1 [← hmul]
  ring

private lemma endpoint (h : MatchSlope a b A B c e s t u₀) (ha : a < 1) :
    e ≤ 0 ∧ A ≠ 1 := by
  by_contra! hn
  have he : 0 < e ∨ A = 1 := or_iff_not_imp_left.mpr (fun hle ↦ hn (le_of_not_gt hle))
  have hd : Tendsto (fun u : ℝ ↦ c * u + e) (𝓝[>] 0) (𝓝 e) := by
    have h0 : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    simpa using (h0.const_mul c).add_const e
  have he' : e < 1 := by linarith [h.hv.2, mul_pos h.hc h.hu.1]
  have hl : Tendsto (fun u : ℝ ↦ (c * u + e) ^ (A - 1)) (𝓝[>] 0) (𝓝 (e ^ (A - 1))) :=
    hd.rpow_const (he.imp (fun p ↦ p.ne') (by rintro rfl; simp))
  have hr := ((tendsto_const_nhds (x := (1 : ℝ))).sub hd).rpow_const (p := B - 1)
    (.inl (sub_pos.mpr he').ne')
  have ht := (pow_zero (sub_pos.mpr ha)).mul ((hl.add hr).const_mul t)
  rw [zero_mul] at ht
  apply h.hs.ne'
  apply tendsto_nhds_unique (norm_limit ha s b)
  apply ht.congr'
  filter_upwards [h.at_left (he.imp_left le_of_lt)] with u hu
  rw [hu]

private lemma exponent (h : MatchSlope a b A B c 0 s t u₀) (ha : a < 1) :
    A ≤ a := by
  by_contra! hlt
  have hd : Tendsto (fun u : ℝ ↦ c * u) (𝓝[>] 0) (𝓝 0) := by
    have h0 : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    simpa using h0.const_mul c
  have hr := ((tendsto_const_nhds (x := (1 : ℝ))).sub hd).rpow_const (p := B - 1)
    (.inl (by norm_num))
  have ht := (((pow_zero (sub_pos.mpr hlt)).const_mul (c ^ (A - 1))).add
    ((pow_zero (sub_pos.mpr ha)).mul hr)).const_mul t
  simp only [mul_zero, zero_mul, add_zero] at ht
  apply h.hs.ne'
  apply tendsto_nhds_unique (norm_limit ha s b)
  apply ht.congr'
  filter_upwards [h.at_left (.inl le_rfl), self_mem_nhdsWithin] with u hu hp
  rw [hu, add_zero, Real.mul_rpow h.hc.le (show 0 ≤ u from le_of_lt hp),
    show A - a = (1 - a) + (A - 1) by ring, Real.rpow_add (show 0 < u from hp)]
  ring


private lemma scales (h : MatchSlope a b a B c 0 s t u₀) (ha : a < 1) :
    c = 1 ∧ s = t ∧ b = B := by
  have hd : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hd' : Tendsto (fun u : ℝ ↦ c * u) (𝓝[>] 0) (𝓝 0) := by
    simpa using hd.const_mul c
  have hr := ((tendsto_const_nhds (x := (1 : ℝ))).sub hd').rpow_const (p := B - 1)
    (.inl (by norm_num))
  have hl := ((tendsto_const_nhds (x := (1 : ℝ))).sub hd).rpow_const (p := b - 1)
    (.inl (by norm_num))
  have hlead : s = t * c ^ (a - 1) := by
    have ht := (((pow_zero (sub_pos.mpr ha)).mul hr).const_add (c ^ (a - 1))).const_mul t
    simp only [zero_mul, add_zero] at ht
    apply tendsto_nhds_unique (norm_limit ha s b)
    apply ht.congr'
    filter_upwards [h.at_left (.inl le_rfl), self_mem_nhdsWithin] with u hu hp
    rw [hu, add_zero, Real.mul_rpow h.hc.le (show 0 ≤ u from le_of_lt hp)]
    have hmul : u ^ (1 - a) * u ^ (a - 1) = 1 := by
      rw [← Real.rpow_add (show 0 < u from hp), show 1 - a + (a - 1) = 0 by ring, Real.rpow_zero]
    linear_combination -t * c ^ (a - 1) * hmul
  have hrest : ∀ u : ℝ, 0 < u →
      s * (u ^ (a - 1) + (1 - u) ^ (b - 1)) =
        t * ((c * u + 0) ^ (a - 1) + (1 - (c * u + 0)) ^ (B - 1)) →
      s * (1 - u) ^ (b - 1) = t * (1 - c * u) ^ (B - 1) := by
    intro u hu heq
    rw [add_zero, Real.mul_rpow h.hc.le hu.le] at heq
    linear_combination heq - u ^ (a - 1) * hlead
  have hst : s = t := by
    have hl' := hl.const_mul s
    have hr' := hr.const_mul t
    simp only [sub_zero, Real.one_rpow, mul_one] at hl' hr'
    apply tendsto_nhds_unique hl'
    apply hr'.congr'
    filter_upwards [h.at_left (.inl le_rfl), self_mem_nhdsWithin] with u hu hp
    exact (hrest u hp hu).symm
  have hc : c = 1 := by
    apply (Real.rpow_left_inj h.hc.le zero_le_one (sub_ne_zero.mpr ha.ne)).mp
    rw [Real.one_rpow]
    apply mul_left_cancel₀ h.ht.ne'
    rw [← hlead, mul_one, hst]
  refine ⟨hc, hst, ?_⟩
  have heq := hrest u₀ h.hu.1 h.eq.self_of_nhds
  rw [hc, one_mul, hst] at heq
  have he := (Real.rpow_right_inj (sub_pos.mpr h.hu.2) (by linarith [h.hu.1])).mp
    (mul_left_cancel₀ h.ht.ne' heq)
  linarith

private lemma left (h : MatchSlope a b A B c e s t u₀) (ha : a < 1) (hA : A ≤ 1) :
    c = 1 ∧ e = 0 ∧ s = t ∧ a = A ∧ b = B := by
  obtain ⟨he,hne⟩ := h.endpoint ha
  have hA' := hA.lt_of_ne hne
  have he' := (h.swap.endpoint hA').1
  have heq := le_antisymm he
    (nonneg_of_mul_nonneg_right (neg_nonpos.mp he') (inv_pos.mpr h.hc))
  subst e
  have hs := h.swap
  rw [mul_zero, neg_zero] at hs
  have hsame := le_antisymm (hs.exponent hA') (h.exponent ha)
  subst A
  obtain ⟨hc, hst, hb⟩ := h.scales ha
  exact ⟨hc, rfl, hst, rfl, hb⟩

private lemma one_side (h : MatchSlope a b A B c e s t u₀)
    (ha : a ≤ 1) (hA : A ≤ 1) :
    (a = 1 ∧ A = 1) ∨ (c = 1 ∧ e = 0 ∧ s = t ∧ a = A ∧ b = B) := by
  obtain ha | rfl := ha.lt_or_eq
  · exact .inr (h.left ha hA)
  obtain hA | rfl := hA.lt_or_eq
  · exact False.elim ((h.swap.endpoint hA).2 rfl)
  exact .inl ⟨rfl, rfl⟩

end MatchSlope

/-- A local affine change of quantile preserving the FKML slope is trivial
unless both parameter pairs give uniform laws. -/
theorem affine_rigid {a b A B c e s S u₀ : ℝ}
    (ha : a ≤ 1) (hb : b ≤ 1) (hA : A ≤ 1) (hB : B ≤ 1)
    (hc : 0 < c) (hs : 0 < s) (hS : 0 < S)
    (hu : u₀ ∈ Ioo 0 1) (hv : c * u₀ + e ∈ Ioo 0 1)
    (h : ∀ᶠ u in 𝓝 u₀, s * (u ^ (a - 1) + (1 - u) ^ (b - 1)) =
      c * S * ((c * u + e) ^ (A - 1) + (1 - (c * u + e)) ^ (B - 1))) :
    (a = 1 ∧ b = 1 ∧ A = 1 ∧ B = 1) ∨ (c = 1 ∧ e = 0 ∧ s = S ∧ a = A ∧ b = B) := by
  have hm : MatchSlope a b A B c e s (c * S) u₀ := ⟨hc, hs, mul_pos hc hS, hu, hv, h⟩
  rcases hm.one_side ha hA with ⟨ha', hA'⟩ | ⟨rfl, he, hs', ha', hb'⟩
  · rcases hm.flip.one_side hb hB with ⟨hb', hB'⟩ | ⟨rfl, he, hs', hb', ha''⟩
    · exact .inl ⟨ha', hb', hA', hB'⟩
    · exact .inr ⟨rfl, by linarith, by simpa using hs', ha'', hb'⟩
  · exact .inr ⟨rfl, he, by simpa using hs', ha', hb'⟩

end Asymptotics.FKMLGlobal
