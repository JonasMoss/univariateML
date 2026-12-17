module

public import Asymptotics.Basic.SmoothingUnique
public import Asymptotics.Families.LeftEMGEdgeRace

set_option linter.style.header false

/-! # Identification by the Gaussian endpoint penalty

The coefficient of the quadratic term in the log of a far-mark score
determines the width. At that width the inverse Mills ratio is strictly
decreasing, so just one score determines the displacement.

## Deviations

The result verifies the analytic kernel conditions for the uniqueness
theorem. Its probability and attainment hypotheses remain separate.
-/

@[expose] public section

open Real Filter Topology

namespace Asymptotics.LeftEMGEdgeKernel

open UnivariateML.SkewLSGaussian EMGRegular LeftEMGEdgeProfile LeftEMGEdgeRace

/-- Leading log-score coefficient along the right tail. -/
theorem log_score_quadratic (d : ℝ) {a : ℝ} (ha : 0 < a) :
    Tendsto (fun x : ℝ ↦ log (R ((x - d) / a) / a) / x ^ 2) atTop
      (𝓝 (-((1 / a) ^ 2) / 2)) := by
  have harg : Tendsto (fun x : ℝ ↦ (x - d) / a) atTop atTop := by
    refine tendsto_atTop.2 fun b ↦ ?_
    filter_upwards [eventually_ge_atTop (b * a + d)] with x hx
    exact (le_div_iff₀ ha).mpr (by linarith)
  have hlog := (continuousAt_log one_ne_zero).tendsto.comp (cdf_atTop.comp harg)
  have hinv : Tendsto (fun x : ℝ ↦ x⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero
  have h₁ := (((hlog.const_sub (log (φ 0))).sub_const (log a)).mul (hinv.pow 2))
  have h₂ := ((((hinv.const_mul d).const_sub 1).div_const a).pow 2).div_const 2
  have h := h₁.sub h₂
  simp only [zero_pow (by decide : 2 ≠ 0), mul_zero, sub_zero, zero_sub, Function.comp_def,
    neg_div] at h ⊢
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with x hx
  rw [log_div (R_pos _).ne' ha.ne', R, log_div (phi_pos _).ne' (cdf_pos _).ne',
    show φ ((x - d) / a) = φ 0 * exp (-(((x - d) / a)^2 / 2)) by simp [phi_formula],
    log_mul (phi_pos 0).ne' (exp_ne_zero _), log_exp]
  field_simp
  ring

theorem identifies {d e a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (u : ℕ → ℝ) (hu : Tendsto u atTop atTop)
    (he : ∀ᶠ n in atTop, R ((u n - d) / a) / a = R ((u n - e) / b) / b) :
    d = e ∧ a = b := by
  have h := tendsto_nhds_unique_of_eventuallyEq ((log_score_quadratic d ha).comp hu)
    ((log_score_quadratic e hb).comp hu)
    (he.mono fun n hn ↦ congrArg (fun z ↦ log z / (u n)^2) hn)
  have hab : a = b := by
    have h' : 1 / a = 1 / b := by nlinarith [div_pos one_pos ha, div_pos one_pos hb]
    simpa only [one_div,inv_inj] using h'
  subst b
  obtain ⟨n,hn⟩ := he.exists
  have h' := ratio_strictAnti.injective (div_left_inj₀ ha.ne' |>.mp hn)
  exact ⟨sub_right_injective ((div_left_inj₀ ha.ne').mp h'), rfl⟩

/-- Negative log Gaussian CDF, with the inverse Mills ratio as its score. -/
noncomputable def gaussian : SmoothingUnique.Penalty where
  loss := LeftEMGEdgeRace.loss
  score := R
  derivative z := ((cdf_hasDerivAt z).log (cdf_pos z).ne').neg
  positive := R_pos
  decreasing := loss_antitone
  identifies := identifies

end Asymptotics.LeftEMGEdgeKernel
