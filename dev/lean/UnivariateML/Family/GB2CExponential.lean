module

public import UnivariateML.Family.GBTGB2

import Mathlib.Tactic

set_option linter.style.header false

/-! # The two-finite-rate large-power GB2 seam

## Deviations

The two rates converge to positive finite values. The one-infinite-rate
and two-infinite-rate cases require estimates in a different chart.
-/

@[expose] public section

open Real Filter Set
open scoped Topology

namespace UnivariateML.GB2CExponential

private theorem softplus_decomp (z : ℝ) :
    log (1 + exp z) = max z 0 + log (1 + exp (-|z|)) := by
  rcases le_or_gt 0 z with h | h
  · have he : 1 + exp z = (1 + exp (-z)) * exp z := by
      rw [add_mul, one_mul, ← exp_add, neg_add_cancel, exp_zero, add_comm]
    rw [abs_of_nonneg h, max_eq_left h, he, log_mul (by positivity) (exp_pos _).ne', log_exp,
      add_comm]
  · rw [abs_of_neg h, max_eq_right h.le, neg_neg, zero_add]

private theorem loss_eq (v : ℝ) {a p q : ℝ} (ha : 0 < a) (y : ℝ) :
    GBTGB2.logDensity v a p q y =
      log a - Beta.logBeta (p, q)
        - (a * p) * max (v - y) 0 - (a * q) * max (y - v) 0
        - (p + q) * log (1 + exp (-|a * (y - v)|)) := by
  let z := a * (y - v)
  have hs : log (1 - sigmoid z) = -log (1 + exp z) := by
    rw [← sigmoid_neg, sigmoid_def, neg_neg, log_inv]
  have hmax (d : ℝ) : max (a * d) 0 = a * max d 0 := by
    rw [mul_max_of_nonneg _ _ ha.le, mul_zero]
  unfold GBTGB2.logDensity
  change log a - Beta.logBeta (p, q) + p * log (sigmoid z) +
    q * log (1 - sigmoid z) = _
  rw [hs, sigmoid_def, log_inv, softplus_decomp (-z), softplus_decomp z, abs_neg]
  dsimp only [z]
  rw [show -(a * (y - v)) = a * (v - y) by ring, hmax, hmax]
  ring

private theorem gamma_step_log {x : ℝ} (hx : 0 < x) :
    log (Real.Gamma (x + 1)) = log x + log (Real.Gamma x) := by
  rw [Gamma_add_one hx.ne', log_mul hx.ne' (Gamma_pos_of_pos hx).ne']

private theorem normalizer_eq {a p q : ℝ} (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    log a - Beta.logBeta (p, q) =
      log ((a * p) * (a * q) / (a * p + a * q)) +
        (log (Real.Gamma (p + q + 1)) - log (Real.Gamma (p + 1)) - log (Real.Gamma (q + 1))) := by
  have hpq := add_pos hp hq
  have hrate : (a * p) * (a * q) / (a * p + a * q) = a * p * q / (p + q) := by
    rw [← mul_add]
    field_simp [ha.ne', hpq.ne']
  rw [hrate, log_div (mul_pos (mul_pos ha hp) hq).ne' hpq.ne',
    log_mul (mul_pos ha hp).ne' hq.ne', log_mul ha.ne' hp.ne',
    Beta.logBeta, Beta.normalizer,
    log_div (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq)).ne'
      (Gamma_pos_of_pos hpq).ne',
    log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hq).ne',
    gamma_step_log hpq, gamma_step_log hp, gamma_step_log hq]
  ring

private theorem small_shape {ι : Type*} {l : Filter ι} {a p : ι → ℝ} {A : ℝ}
    (ha : Tendsto a l atTop) (hp : Tendsto (fun j ↦ a j * p j) l (𝓝 A)) :
    Tendsto p l (𝓝 0) := by
  apply (hp.div_atTop ha).congr'
  filter_upwards [ha.eventually (eventually_gt_atTop 0)] with j hj
  field_simp [hj.ne']

private theorem logGamma_continuousAt_one : ContinuousAt (fun x : ℝ ↦ log (Real.Gamma x)) 1 :=
  (Real.differentiableAt_Gamma (fun k ↦ by
    have := Nat.cast_nonneg (α := ℝ) k
    linarith)).continuousAt.log (by simp)

/-- When both large-power tail rates have positive finite limits,
the GB2 log density converges to asymmetric Laplace pointwise,
including at every observation tied at the limiting cutoff. -/
theorem two_finite_rates {ι : Type*} {l : Filter ι} {a p q v : ι → ℝ}
    {A D μ y : ℝ} (hA : 0 < A) (hD : 0 < D)
    (ha : Tendsto a l atTop)
    (hp : Tendsto (fun j ↦ a j * p j) l (𝓝 A))
    (hq : Tendsto (fun j ↦ a j * q j) l (𝓝 D))
    (hv : Tendsto v l (𝓝 μ)) :
    Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) (p j) (q j) y) l
      (𝓝 (log (A * D / (A + D)) - A * max (μ - y) 0 - D * max (y - μ) 0)) := by
  have hp₀ := small_shape ha hp
  have hq₀ := small_shape ha hq
  have hpos : ∀ᶠ j in l, 0 < a j ∧ 0 < p j ∧ 0 < q j := by
    filter_upwards [ha.eventually (eventually_gt_atTop 0), hp.eventually (Ioi_mem_nhds hA),
      hq.eventually (Ioi_mem_nhds hD)] with j haj hpj hqj
    exact ⟨haj, pos_of_mul_pos_right hpj haj.le, pos_of_mul_pos_right hqj haj.le⟩
  have hΓ := logGamma_continuousAt_one.tendsto
  have hg₁ := (hp₀.add hq₀).add_const 1
  have hg₂ := hp₀.add_const 1
  have hg₃ := hq₀.add_const 1
  simp only [zero_add] at hg₁ hg₂ hg₃
  have hg := ((hΓ.comp hg₁).sub (hΓ.comp hg₂)).sub (hΓ.comp hg₃)
  simp only [Gamma_one, log_one, sub_zero, Function.comp_def] at hg
  have hn := (((hp.mul hq).div (hp.add hq) (add_pos hA hD).ne').log
    (div_pos (mul_pos hA hD) (add_pos hA hD)).ne').add hg
  rw [add_zero] at hn
  have hnorm : Tendsto (fun j ↦ log (a j) - Beta.logBeta (p j, q j)) l
      (𝓝 (log (A * D / (A + D)))) := by
    apply hn.congr'
    filter_upwards [hpos] with j hj
    exact (normalizer_eq hj.1 hj.2.1 hj.2.2).symm
  have hpen : Tendsto (fun j ↦ (p j + q j) * log (1 + exp (-|a j * (y - v j)|))) l (𝓝 0) := by
    have hu := (hp₀.add hq₀).mul_const (log 2)
    simp only [add_zero, zero_mul] at hu
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
    · filter_upwards [hpos] with j hj
      exact mul_nonneg (add_nonneg hj.2.1.le hj.2.2.le)
        (log_nonneg (le_add_of_nonneg_right (exp_pos _).le))
    · filter_upwards [hpos] with j hj
      apply mul_le_mul_of_nonneg_left _ (add_nonneg hj.2.1.le hj.2.2.le)
      apply log_le_log (by positivity)
      have h := exp_le_exp.mpr (neg_nonpos.mpr (abs_nonneg (a j * (y - v j))))
      rw [exp_zero] at h
      linarith only [h]
  have hL := hp.mul ((hv.sub_const y).max (tendsto_const_nhds (x := (0 : ℝ))))
  have hR := hq.mul ((hv.const_sub y).max (tendsto_const_nhds (x := (0 : ℝ))))
  have ht := ((hnorm.sub hL).sub hR).sub hpen
  simp only [sub_zero] at ht
  apply ht.congr'
  filter_upwards [hpos] with j hj
  exact (loss_eq (v j) hj.1 (p := p j) (q := q j) y).symm

/-- Every positive pair of limiting rates is reachable by a GB2 path
at the desired cutoff. The sample sum includes the unpenalized cusp. -/
theorem two_finite_rates_path {n : ℕ} (y : Fin n → ℝ) {A D μ : ℝ}
    (hA : 0 < A) (hD : 0 < D) :
    Tendsto (fun a : ℝ ↦ ∑ i, GBTGB2.logDensity μ a (A / a) (D / a) (y i)) atTop
      (𝓝 (∑ i, (log (A * D / (A + D)) - A * max (μ - y i) 0 - D * max (y i - μ) 0))) := by
  have hrate (B : ℝ) : Tendsto (fun a : ℝ ↦ a * (B / a)) atTop (𝓝 B) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with a ha
    field_simp [ha.ne']
  exact tendsto_finsetSum Finset.univ fun i _ ↦ two_finite_rates (y := y i)
    hA hD tendsto_id (hrate A) (hrate D) tendsto_const_nhds

end UnivariateML.GB2CExponential
end
