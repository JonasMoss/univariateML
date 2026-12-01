module

public import UnivariateML.Family.NIG2Escape

import Mathlib.Tactic

set_option linter.style.header false

/-! Identification of NIG parameters from the two leading log-density tails
and a monotone comparison at the common location. -/

@[expose] public section

namespace UnivariateML.NIG3Identification

open Set Filter Real
open scoped Topology
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse UnivariateML.NIGExponent UnivariateML.NIGBessel

noncomputable section

private theorem sqrt_shape_pos {a b : ℝ} (hb : |b| < a) : 0 < √(a^2-b^2) := by
  have h := (sq_lt_sq₀ (abs_nonneg b) ((abs_nonneg b).trans hb.le)).2 hb
  rw [sq_abs] at h
  exact sqrt_pos.2 (sub_pos.mpr h)

private theorem scaled_pos {z : ℝ} (hz : 0 ≤ z) : 0 < scaled z :=
  zero_lt_one.trans_le (scaled_small_bounds hz).1

private theorem log_tail {a b d m : ℝ} (ha : 0 < a) (hd : 0 < d) :
    Tendsto (fun x ↦ log (density a b d (x-m))+(a-b)*x+(3/2)*log x) atTop
      (𝓝 ((1/2)*log (a*d^2/(2*π))+(a-b)*m+d*√(a^2-b^2))) := by
  let Q x := q d (x-m)
  have hQp (x : ℝ) : 0 < Q x := by unfold Q q; positivity
  have hQ2 (x : ℝ) : (Q x)^2 = d^2+(x-m)^2 := sq_sqrt (by positivity)
  have hy : Tendsto (fun x : ℝ ↦ x-m) atTop atTop :=
    tendsto_atTop_add_const_right _ (-m) tendsto_id
  have hQ : Tendsto Q atTop atTop := by
    apply tendsto_atTop_mono _ hy
    intro x
    by_cases hx : 0 ≤ x-m
    · apply (sq_le_sq₀ hx (hQp x).le).1
      rw [hQ2]
      exact le_add_of_nonneg_left (sq_nonneg d)
    · exact (le_of_not_ge hx).trans (hQp x).le
  have hdif : Tendsto (fun x ↦ Q x-(x-m)) atTop (𝓝 0) := by
    have hden : Tendsto (fun x ↦ Q x+(x-m)) atTop atTop := hQ.atTop_add_atTop hy
    have h := (tendsto_inv_atTop_zero.comp hden).const_mul (d^2)
    rw [mul_zero] at h
    apply h.congr'
    filter_upwards [hy.eventually (eventually_gt_atTop (0:ℝ))] with x hx
    simp only [Function.comp_apply]
    field_simp [show Q x+(x-m) ≠ 0 from (add_pos (hQp x) hx).ne']
    nlinarith only [hQ2 x]
  have hrat : Tendsto (fun x ↦ Q x/x) atTop (𝓝 1) := by
    have h := ((hdif.sub (tendsto_const_nhds (x := m))).mul tendsto_inv_atTop_zero).const_add 1
    rw [mul_zero, add_zero] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
    field_simp [hx.ne']
    ring
  have hlog := (continuousAt_log one_ne_zero).tendsto.comp hrat
  rw [log_one] at hlog
  have hnormal : Tendsto (fun x ↦ normalized (a*Q x)) atTop (𝓝 1) :=
    normalized_tendsto_one.comp (hQ.const_mul_atTop ha)
  have hNlog := (continuousAt_log one_ne_zero).tendsto.comp hnormal
  rw [log_one] at hNlog
  have hlim := ((hlog.const_mul (-(3/2:ℝ))).sub (hdif.const_mul a)).add hNlog
  simp only [mul_zero,sub_zero,add_zero] at hlim
  have H := hlim.const_add ((1/2)*log (a*d^2/(2*π))+(a-b)*m+d*√(a^2-b^2))
  rw [add_zero] at H
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
  have hq := hQp x
  have hN : 0 < normalized (a*Q x) :=
    zero_lt_one.trans_le (normalized_bounds (by positivity)).1
  rw [density_eq_normalized ha hd, log_mul (by positivity) hN.ne',
    log_mul (by positivity) (exp_pos _).ne', log_exp,
    log_sqrt (by positivity)]
  rw [log_div (show a*d^2 ≠ 0 by positivity) (show 2*π*(Q x)^3 ≠ 0 by positivity),
    log_mul (by positivity : 2*π ≠ 0) (by positivity : (Q x)^3 ≠ 0), log_pow]
  simp only [Function.comp_apply]
  rw [log_div hq.ne' hx.ne', log_div (by positivity : a*d^2 ≠ 0) (by positivity : 2*π ≠ 0)]
  change _ = _ + -(a*Q x-b*(x-m)-d*√(a^2-b^2)) + _ + _ + _
  ring

private theorem center_ratio_anti :
    StrictAntiOn (fun z : ℝ ↦ scaled z*exp (-z)/(z^2)) (Ioi 0) := by
  apply strictAntiOn_of_deriv_neg (convex_Ioi _)
  · intro z hz
    exact ((((scaled_hasDerivAt hz).mul (((hasDerivAt_id z).neg).exp)).div
      ((hasDerivAt_id z).pow 2) (pow_ne_zero _ (show 0 < z from hz).ne')).continuousAt.continuousWithinAt)
  · intro z hz
    rw [interior_Ioi] at hz
    have h0 : 0 < z := hz
    have hs := scaled_pos h0.le
    let slopeValue :=
      ((slope z*exp (-z)+scaled z*(exp (-z)* -1))*z^2-
        scaled z*exp (-z)*(2*z^1*1))/(z^2)^2
    have hder : HasDerivAt (fun z : ℝ ↦ scaled z*exp (-z)/z^2) slopeValue z := by
      have hh := ((scaled_hasDerivAt h0).mul ((hasDerivAt_id z).neg.exp)).div
        ((hasDerivAt_id z).pow 2) (pow_ne_zero _ h0.ne')
      convert hh using 1 <;> rfl
    rw [hder.deriv]
    unfold slopeValue
    apply div_neg_of_neg_of_pos _ (by positivity)
    have hle := (slope_bounds h0).2
    have hmul := (le_div_iff₀ (by positivity : 0 < 2*z)).1 hle
    change (slope z*exp (-z)+scaled z*(exp (-z)* -1))*z^2-
      scaled z*exp (-z)*(2*z^1*1) < 0
    have hneg : slope z*z^2-scaled z*z^2-2*scaled z*z < 0 := by
      nlinarith only [mul_nonneg (sub_nonneg.mpr hmul) h0.le,
        mul_pos hs h0, mul_pos hs (sq_pos_of_pos h0)]
    nlinarith only [mul_neg_of_pos_of_neg (exp_pos (-z)) hneg]

private theorem coefficient_eq {a a' C L : ℝ}
    (h : Tendsto (fun x : ℝ ↦ C+(a-a')*x) atTop (𝓝 L)) : a = a' := by
  have ht := h.mul tendsto_inv_atTop_zero
  rw [mul_zero] at ht
  have ht' := (tendsto_inv_atTop_zero.const_mul C).add (tendsto_const_nhds (x := a-a'))
  rw [mul_zero, zero_add] at ht'
  have he : a-a' = 0 := by
    apply tendsto_nhds_unique ht'
    apply ht.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
    change (C+(a-a')*x)*x⁻¹ = C*x⁻¹+(a-a')
    field_simp [hx.ne']
  exact sub_eq_zero.mp he

private theorem tail_difference {a a' b b' d d' m m' C : ℝ}
    (ha : 0 < a) (ha' : 0 < a') (hd : 0 < d) (hd' : 0 < d')
    (h : ∀ x, log (density a b d (x-m))-log (density a' b' d' (x-m')) = C) :
    a-b = a'-b' ∧ C =
      ((1/2)*log (a*d^2/(2*π))+(a-b)*m+d*√(a^2-b^2)) -
      ((1/2)*log (a'*d'^2/(2*π))+(a'-b')*m'+d'*√(a'^2-b'^2)) := by
  have H := (log_tail (b := b) (m := m) ha hd).sub (log_tail (b := b') (m := m') ha' hd')
  have hlim := H.congr (fun x ↦ by
    have hx := h x
    change _ - _ = C+((a-b)-(a'-b'))*x
    linarith only [hx])
  have he := coefficient_eq hlim
  rw [he,sub_self] at hlim
  simp only [zero_mul,add_zero] at hlim
  exact ⟨he,by rw [he]; exact tendsto_nhds_unique tendsto_const_nhds hlim⟩

/-- If two feasible NIG log densities differ by a constant on the real line,
their four parameters coincide. -/
theorem eq_of_constant_log_density_difference {p p' : Param} (hp : p ∈ feasible)
    (hp' : p' ∈ feasible) {C : ℝ}
    (h : ∀ x, log (density p.1 p.2.1 p.2.2.1 (x-p.2.2.2)) -
      log (density p'.1 p'.2.1 p'.2.2.1 (x-p'.2.2.2)) = C) : p = p' := by
  rcases p with ⟨a,b,d,m⟩
  rcases p' with ⟨a',b',d',m'⟩
  have hd : 0 < d := hp.1
  have hd' : 0 < d' := hp'.1
  have ha : 0 < a := (abs_nonneg b).trans_lt hp.2
  have ha' : 0 < a' := (abs_nonneg b').trans_lt hp'.2
  change ∀ x, log (density a b d (x-m))-log (density a' b' d' (x-m')) = C at h
  obtain ⟨he,hr⟩ := tail_difference ha ha' hd hd' h
  have hflip (x : ℝ) :
      log (density a (-b) d (x- -m))-log (density a' (-b') d' (x- -m')) = C := by
    rw [show x - -m = -(-x-m) by ring,show x - -m' = -(-x-m') by ring,
      density_reflect,density_reflect]
    exact h (-x)
  obtain ⟨he',hl⟩ := tail_difference ha ha' hd hd' hflip
  have hea : a = a' := by linarith only [he,he']
  have heb : b = b' := by linarith only [he,he']
  subst a'
  subst b'
  have hem : m = m' := by
    simp only [neg_sq] at hl
    have hh : 2*a*(m-m') = 0 := by linarith only [hr,hl]
    exact sub_eq_zero.mp ((mul_eq_zero.mp hh).resolve_left (by positivity))
  subst m'
  have hc (δ : ℝ) (hδ : 0 < δ) :
      log (density a b δ 0) - ((1/2)*log (a*δ^2/(2*π)) + δ*√(a^2-b^2)) =
      log (a^2/π * (scaled (a*δ)*exp (-(a*δ))/(a*δ)^2)) -
        (1/2)*log (a/(2*π)) := by
    have hs : 0 < scaled (a*δ) := scaled_pos (by positivity)
    let A := a^2/π * (scaled (a*δ)*exp (-(a*δ))/(a*δ)^2)
    have hA : 0 < A := by dsimp [A]; positivity
    have hcenter : density a b δ 0 = δ*A*exp (δ*√(a^2-b^2)) := by
      unfold density prefactor exponent q A
      rw [sq (0:ℝ),mul_zero,add_zero,sqrt_sq hδ.le, mul_zero,sub_zero,
        neg_sub, sub_eq_add_neg, exp_add]
      field_simp [ha.ne',hδ.ne',pi_ne_zero]
    have hnorm : a*δ^2/(2*π) = a/(2*π)*δ^2 := by ring
    change log (density a b δ 0) - ((1/2)*log (a*δ^2/(2*π)) + δ*√(a^2-b^2)) =
      log A - (1/2)*log (a/(2*π))
    rw [hcenter, log_mul (by positivity) (exp_pos _).ne', log_exp, log_mul hδ.ne' hA.ne',
      hnorm, log_mul (show a/(2*π) ≠ 0 by positivity) (pow_ne_zero _ hδ.ne'),log_pow]
    ring
  have hm := h m
  rw [sub_self] at hm
  have hlog : log (a^2/π * (scaled (a*d)*exp (-(a*d))/(a*d)^2)) =
      log (a^2/π * (scaled (a*d')*exp (-(a*d'))/(a*d')^2)) := by
    linarith only [hr,hm,hc d hd,hc d' hd']
  have hv (δ : ℝ) (hδ : 0 < δ) :
      0 < a^2/π * (scaled (a*δ)*exp (-(a*δ))/(a*δ)^2) := by
    have hs := scaled_pos (show 0 ≤ a*δ by positivity)
    positivity
  have heq := log_injOn_pos (show _ ∈ Ioi 0 from hv d hd)
    (show _ ∈ Ioi 0 from hv d' hd') hlog
  have hf := mul_left_cancel₀ (show a^2/π ≠ 0 by positivity) heq
  have had := center_ratio_anti.injOn (show a*d ∈ Ioi 0 from mul_pos ha hd)
    (show a*d' ∈ Ioi 0 from mul_pos ha hd') hf
  have hed := mul_left_cancel₀ ha.ne' had
  subst d'
  rfl

end
end UnivariateML.NIG3Identification
end
