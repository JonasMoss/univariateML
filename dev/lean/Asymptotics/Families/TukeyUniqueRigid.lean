module

import Mathlib.Analysis.Analytic.IsolatedZeros
public import Mathlib.Analysis.Convex.SpecificFunctions.Pow
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Rigidity of the classical Tukey quantile slope above shape one

On any interior overlap of two location-scale fits with common shape above one,
an affine rescaling of probability cannot preserve the quantile slope up to a
constant unless the fits agree or the shape is two (uniform).
-/

public section

open Set Filter Topology Real

namespace TukeyUnique

private theorem chord_ne {p x y : ℝ} (hp : 0 < p) (hp' : p ≠ 1)
    (hx : x ∈ Ioo (0 : ℝ) 1) (hy : y ∈ openSegment ℝ x (1 - x)) (hne : x ≠ 1 - x) :
    x ^ p + (1 - x) ^ p ≠ y ^ p + (1 - y) ^ p := by
  obtain ⟨a,b,ha,hb,hab,he⟩ := hy
  simp only [smul_eq_mul] at he
  have he' : b * x + a * (1 - x) = 1 - y := by linarith
  have hx' : x ∈ Ici (0 : ℝ) := hx.1.le
  have h1x : 1 - x ∈ Ici (0 : ℝ) := sub_nonneg.mpr hx.2.le
  intro h
  rcases hp'.lt_or_gt with hlt | hgt
  · have h1 := (Real.strictConcaveOn_rpow hp hlt).2 hx' h1x hne ha hb hab
    have h2 := (Real.strictConcaveOn_rpow hp hlt).2 hx' h1x hne hb ha (by linarith)
    simp only [smul_eq_mul, he, he'] at h1 h2
    linarith [congrArg (fun t ↦ t * (x ^ p + (1 - x) ^ p)) hab]
  · have h1 := (strictConvexOn_rpow hgt).2 hx' h1x hne ha hb hab
    have h2 := (strictConvexOn_rpow hgt).2 hx' h1x hne hb ha (by linarith)
    simp only [smul_eq_mul, he, he'] at h1 h2
    linarith [congrArg (fun t ↦ t * (x ^ p + (1 - x) ^ p)) hab]

private theorem same_side {p x y : ℝ} (hp : 0 < p) (hp' : p ≠ 1)
    (hx : x ∈ Ioo (0 : ℝ) 1) (hy : y ∈ Ioo (0 : ℝ) 1) (hs : 1 < x + y)
    (h : x ^ p + (1 - x) ^ p = y ^ p + (1 - y) ^ p) : x = y := by
  rcases lt_trichotomy x y with hxy | hxy | hxy
  · refine False.elim (chord_ne hp hp' hy ?_ (by linarith) h.symm)
    rw [openSegment_symm, openSegment_eq_Ioo (by linarith : 1-y < y)]
    exact ⟨by linarith,hxy⟩
  · exact hxy
  · refine False.elim (chord_ne hp hp' hx ?_ (by linarith) h)
    rw [openSegment_symm, openSegment_eq_Ioo (by linarith : 1-x < x)]
    exact ⟨by linarith,hxy⟩

private theorem power_analytic {x : ℝ} {f : ℝ → ℝ} (p : ℝ)
    (hf : AnalyticAt ℝ f x) (hx : 0 < f x) : AnalyticAt ℝ (fun u ↦ f u ^ p) x := by
  refine ((hf.log hx).mul (analyticAt_const (v := p))).rexp.congr ?_
  filter_upwards [hf.continuousAt.eventually (lt_mem_nhds hx)] with u hu
  exact (Real.rpow_def_of_pos hu p).symm

/-- Local proportionality extends analytically to the full overlap. At the point
where the two probabilities sum to one, symmetry identifies the constant.
Strict convexity or concavity then identifies the affine map on the right. -/
theorem affine_rigid {a s S c e u₀ : ℝ} (ha : 1 < a) (h2 : a ≠ 2)
    (hs : 0 < s) (_hS : 0 < S) (hc : 0 < c) (hu : u₀ ∈ Ioo (0 : ℝ) 1)
    (hv : c * u₀ + e ∈ Ioo (0 : ℝ) 1)
    (h : ∀ᶠ u in 𝓝 u₀, s * (u ^ (a-1) + (1-u) ^ (a-1)) =
      c * S * ((c*u+e) ^ (a-1) + (1-(c*u+e)) ^ (a-1))) :
    c = 1 ∧ e = 0 ∧ s = S := by
  let U := Ioo (0 : ℝ) 1 ∩ Ioo (-e / c) ((1 - e) / c)
  have mem (u : ℝ) : u ∈ U ↔ u ∈ Ioo (0 : ℝ) 1 ∧ c * u + e ∈ Ioo (0 : ℝ) 1 := by
    simp only [U, mem_inter_iff, mem_Ioo, div_lt_iff₀ hc, lt_div_iff₀ hc]
    constructor <;> rintro ⟨h₁,h₂,h₃⟩ <;> exact ⟨h₁,by linarith,by linarith⟩
  have hl : AnalyticOnNhd ℝ (fun u : ℝ ↦ s * (u ^ (a-1) + (1-u) ^ (a-1))) U := by
    intro u hu'
    have h0 := ((mem u).mp hu').1
    exact analyticAt_const.mul ((power_analytic _ analyticAt_id h0.1).add
      (power_analytic _ (analyticAt_const.sub analyticAt_id) (sub_pos.mpr h0.2)))
  have hr : AnalyticOnNhd ℝ (fun u : ℝ ↦ c*S*((c*u+e)^(a-1) + (1-(c*u+e))^(a-1))) U := by
    intro u hu'
    have h0 := ((mem u).mp hu').2
    have hf : AnalyticAt ℝ (fun t ↦ c*t+e) u :=
      (analyticAt_const.mul analyticAt_id).add analyticAt_const
    exact analyticAt_const.mul ((power_analytic _ hf h0.1).add
      (power_analytic _ (analyticAt_const.sub hf) (sub_pos.mpr h0.2)))
  have hU : Convex ℝ U := (convex_Ioo _ _).inter (convex_Ioo _ _)
  have he := hl.eqOn_of_preconnected_of_eventuallyEq hr hU.isPreconnected
    ((mem u₀).mpr ⟨hu,hv⟩) h
  let x := (1-e)/(1+c)
  have hx0 : 0 < x := div_pos (by nlinarith [hv.2, hu.1]) (by linarith)
  have hx1 : x < 1 := (div_lt_iff₀ (by linarith : 0 < 1+c)).mpr (by nlinarith [hv.1, hu.2])
  have hcross : c*x+e = 1-x := by
    have : x * (1+c) = 1-e := div_mul_cancel₀ _ (by linarith)
    linarith
  have hx : x ∈ U := (mem x).mpr ⟨⟨hx0,hx1⟩,by linarith,by linarith⟩
  have heq : s = c*S := by
    have hh := he hx
    dsimp only at hh
    rw [hcross, sub_sub_cancel, add_comm ((1-x)^(a-1))] at hh
    exact mul_right_cancel₀ (ne_of_gt (add_pos (rpow_pos_of_pos hx0 _)
      (rpow_pos_of_pos (sub_pos.mpr hx1) _))) hh
  have hid (u : ℝ) (hu' : u ∈ U) (hxu : x < u) : u = c*u+e := by
    have h0 := (mem u).mp hu'
    refine same_side (p := a-1) (by linarith) (by intro h1; apply h2; linarith)
      h0.1 h0.2 (by nlinarith) ?_
    have hh := he hu'
    dsimp only at hh
    rw [← heq] at hh
    exact mul_left_cancel₀ hs.ne' hh
  have ho : IsOpen U := isOpen_Ioo.inter isOpen_Ioo
  obtain ⟨l,r,⟨hlx,hxr⟩,hsub⟩ := mem_nhds_iff_exists_Ioo_subset.mp (ho.mem_nhds hx)
  obtain ⟨y,hxy,hyr⟩ := exists_between hxr
  obtain ⟨z,hyz,hzr⟩ := exists_between hyr
  have ey := hid y (hsub ⟨hlx.trans hxy,hyr⟩) hxy
  have ez := hid z (hsub ⟨hlx.trans (hxy.trans hyz),hzr⟩) (hxy.trans hyz)
  have hc1 : c = 1 := mul_right_cancel₀ (sub_pos.mpr hyz).ne' (by linarith)
  subst c
  exact ⟨rfl,by linarith,by linarith⟩

end TukeyUnique
