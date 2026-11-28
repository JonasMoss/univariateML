module

public import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
public import Mathlib.Analysis.Convex.Slope
public import Mathlib.Analysis.SpecialFunctions.ExpDeriv
public import Mathlib.Analysis.Calculus.Deriv.Slope

import Mathlib.Tactic

/-!
# Gamma ratios with bounded increments

Adjacent unit secants control the error uniformly, including at zero increment.
-/

@[expose] public section

open Real Filter Set
open scoped Topology

namespace UnivariateML.GB3GammaRatio

private theorem logGamma_step {x : ℝ} (hx : 0 < x) :
    log (Gamma (x + 1)) - log (Gamma x) = log x := by
  rw [Gamma_add_one hx.ne', log_mul hx.ne' (Gamma_pos_of_pos hx).ne']
  ring

private theorem log_ratio_tendsto (a : ℝ) :
    Tendsto (fun x : ℝ ↦ log (x + a) - log x) atTop (𝓝 0) := by
  have h : Tendsto (fun x : ℝ ↦ 1 + a * x⁻¹) atTop (𝓝 1) := by
    simpa using tendsto_const_nhds.add (tendsto_inv_atTop_zero.const_mul a)
  have hl := (continuousAt_log one_ne_zero).tendsto.comp h
  rw [log_one] at hl
  apply hl.congr'
  filter_upwards [eventually_gt_atTop (max 0 (-a))] with x hx
  have hx₀ := (le_max_left 0 (-a)).trans_lt hx
  have hxa : 0 < x + a := by linarith [(le_max_right 0 (-a)).trans_lt hx]
  rw [← log_div hxa.ne' hx₀.ne']
  change log (1 + a * x⁻¹) = _
  congr 1
  field_simp [hx₀.ne']

/-- The log-gamma ratio error tends to zero uniformly over all
nonnegative increments in a fixed bounded interval. -/
theorem uniform_log_gamma_ratio {P : ℝ} (hP : 0 ≤ P) :
    ∀ ε > (0 : ℝ), ∀ᶠ x : ℝ in atTop, ∀ p ∈ Icc 0 P,
      |log (Gamma (x + p)) - log (Gamma x) - p * log x| < ε := by
  intro ε hε
  have hl := (log_ratio_tendsto (-1)).const_mul P
  have hu := (log_ratio_tendsto P).const_mul P
  rw [mul_zero] at hl hu
  filter_upwards [eventually_gt_atTop (1 : ℝ), hl.eventually (Ioi_mem_nhds (neg_neg_of_pos hε)),
    hu.eventually (Iio_mem_nhds hε)] with x hx hL hU p hp
  change -ε < P * (log (x + (-1 : ℝ)) - log x) at hL
  change P * (log (x + P) - log x) < ε at hU
  obtain hp₀ | he := hp.1.lt_or_eq
  · have hx₀ : 0 < x := one_pos.trans hx
    have hm : 0 < x - 1 := sub_pos.mpr hx
    have hxp := add_pos hx₀ hp₀
    have h₁ := convexOn_log_Gamma.slope_mono_adjacent
      (x := x - 1) (y := x) (z := x + p) hm hxp (by linarith) (by linarith)
    simp only [Function.comp_apply, sub_sub_cancel, add_sub_cancel_left, div_one] at h₁
    have he : log (Gamma x) - log (Gamma (x - 1)) = log (x - 1) := by
      simpa only [sub_add_cancel] using logGamma_step hm
    rw [he] at h₁
    have h₁ := (le_div_iff₀ hp₀).mp h₁
    have h₂ := convexOn_log_Gamma.slope_mono_adjacent
      (x := x) (y := x + p) (z := x + p + 1) hx₀ (add_pos hxp one_pos) (by linarith) (by linarith)
    simp only [Function.comp_apply, add_sub_cancel_left, div_one, logGamma_step hxp] at h₂
    have h₂ := (div_le_iff₀ hp₀).mp h₂
    have hlog₁ : log (x - 1) ≤ log x := log_le_log hm (by linarith)
    have hlog₂ : log x ≤ log (x + P) := log_le_log hx₀ (by linarith)
    have hlog₃ : log (x + p) ≤ log (x + P) := log_le_log hxp (by linarith [hp.2])
    rw [show x + (-1 : ℝ) = x - 1 by ring] at hL
    have hmul₁ := mul_le_mul_of_nonpos_right hp.2 (sub_nonpos.mpr hlog₁)
    have hmul₂ := mul_le_mul_of_nonneg_left hlog₃ hp.1
    have hmul₃ := mul_le_mul_of_nonneg_right hp.2 (sub_nonneg.mpr hlog₂)
    exact abs_lt.mpr ⟨by nlinarith only [h₁, hL, hmul₁],
      by nlinarith only [h₂, hU, hmul₂, hmul₃]⟩
  · subst p
    simpa using hε

theorem normalized_exp_gap {ι : Type*} {l : Filter ι} {a y : ι → ℝ} {Y : ℝ}
    (ha : Tendsto a l (𝓝 0)) (hy : Tendsto y l (𝓝 Y))
    (hpos : ∀ᶠ j in l, 0 < a j ∧ 0 < y j) :
    Tendsto (fun j ↦ (1 - exp (-(a j * y j))) / a j) l (𝓝 Y) := by
  have hder : HasDerivAt (fun t : ℝ ↦ 1 - exp (-t)) 1 0 := by
    simpa using ((hasDerivAt_id (0 : ℝ)).neg.exp).const_sub 1
  have htt : Tendsto (fun j ↦ a j * y j) l (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨by simpa using ha.mul hy,
      hpos.mono fun _ h ↦ mul_pos h.1 h.2⟩
  have h := (hder.tendsto_slope_zero_right.comp htt).mul hy
  simp only [zero_add, neg_zero, exp_zero, sub_self, sub_zero, smul_eq_mul, one_mul] at h
  apply h.congr'
  filter_upwards [hpos] with j hj
  change (a j * y j)⁻¹ * (1 - exp (-(a j * y j))) * y j = _
  field_simp [hj.1.ne', hj.2.ne']

end UnivariateML.GB3GammaRatio

end
