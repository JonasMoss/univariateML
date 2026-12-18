module

public import Asymptotics.Families.GB2NormalRecovery
public import Asymptotics.Families.GB2NormalSlopeLimit
public import Asymptotics.Families.GB2NormalNormalization
public import Asymptotics.Families.GB2NormalQuadratic

set_option linter.style.header false

/-!
# Identifying the normal corner from log densities

Log concavity transfers convergence of the log densities to convergence
of their slopes. The quadratic differential equation then recovers the mode,
log scale, signed shape and height. All four coefficients are unscaled.

## Deviations

This is deterministic identification given pointwise convergence at the
standard normal law. The empirical likelihood comparison is separate.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.GB2Normal

theorem identified {p : ℕ → GB2NormalQuadratic.Chart} (hh : ∀ n, 0 ≤ (p n).2.2.2)
    (hl : ∀ y, Tendsto (fun n ↦ logDensity (p n).1 (exp (p n).2.1) (p n).2.2.1 (p n).2.2.2 y)
      atTop (𝓝 (logDensity 0 1 0 0 y))) :
    Tendsto p atTop (𝓝 0) := by
  choose G H using fun n ↦ profile (p n).2.2.1 (hh n)
  have hS := fun n ↦ exp_pos (p n).2.1
  obtain ⟨tM,tS,tx,th⟩ := recover hS hh H (slope_limit hS H hl)
  have tv : Tendsto (fun n ↦ (p n).2.1) atTop (𝓝 0) := by
    simpa only [log_exp, log_one] using tS.log one_ne_zero
  exact tM.prodMk_nhds (tv.prodMk_nhds (tx.prodMk_nhds th))

theorem valid (M x : ℝ) {S h : ℝ} (hS : 0 < S) (hh : 0 ≤ h) :
    Continuous (logDensity M S x h) ∧ ConcaveOn ℝ univ (logDensity M S x h) ∧
    Integrable (fun y ↦ exp (logDensity M S x h y)) volume ∧
    (∫ y, exp (logDensity M S x h y)) = 1 := by
  obtain ⟨G,H⟩ := profile x hh
  have hc : Continuous (logDensity M S x h) :=
    continuous_iff_continuousAt.mpr fun y ↦ (H.scaled_deriv M S y).continuousAt
  have hi : (∫ y, exp (logDensity M S x h y)) = 1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le)
      (Real.continuous_exp.comp hc).aestronglyMeasurable, normalized hS hh, ENNReal.toReal_one]
  exact ⟨hc,concave_logDensity M x hS hh,
    Integrable.of_integral_ne_zero (hi.trans_ne one_ne_zero),hi⟩

theorem truth_integrable : Integrable (logDensity 0 1 0 0) (gaussianReal 0 1) := by
  unfold logDensity
  simp only [standardLog,lt_self_iff_false,ite_false,ite_true,sub_zero,div_one,log_one]
  exact (integrable_const _).sub ((Face.StudentT.gaussian_power_integrable 2).div_const 2)

theorem truth_windows (a b : ℝ) (hab : a < b) : 0 < gaussianReal 0 1 (Ioo a b) := by
  apply pos_iff_ne_zero.mpr
  intro hn
  have hz := gaussianReal_absolutelyContinuous' _ one_ne_zero hn
  rw [Real.volume_Ioo] at hz
  exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hab)).ne' hz

end Asymptotics.GB2Normal
end
