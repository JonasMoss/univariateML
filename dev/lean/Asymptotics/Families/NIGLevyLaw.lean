module

public import Asymptotics.Families.NIGSecondLevyLaplace
import all UnivariateML.Family.NIG2Mixture
import Mathlib.Tactic

set_option linter.style.header false

/-! # The zero-rate inverse Gaussian is a probability law

The Laplace transform tends to one at the origin. Monotone convergence
identifies that limit with the total mass without assuming integrability
of the density in advance.

## Deviations

This is the positive orientation in distances from the true threshold.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.NIGLevyLaw
open NIGContinuationIGLaw NIGSecondLevyLaplace UnivariateML.NIGFaces

theorem positive_side (h : ℝ) : ∀ᵐ x ∂law h 0, 0 < x := by
  unfold law
  rw [ae_withDensity_iff (UnivariateML.NIG2Mixture.measurable_ig h 0).ennreal_ofReal]
  exact ae_of_all _ fun x hx ↦ by
    by_contra hn
    exact hx (by simp [igDensity, hn])

theorem probability {h : ℝ} (hh : 0 < h) : IsProbabilityMeasure (law h 0) := by
  obtain ⟨u, hu, hn, ht⟩ := exists_seq_strictMono_tendsto (0 : ℝ)
  let f (n : ℕ) (x : ℝ) := ENNReal.ofReal (exp (u n * x))
  have hlim : Tendsto (fun n ↦ ∫⁻ x, f n x ∂law h 0) atTop
      (𝓝 (∫⁻ _x, (1 : ℝ≥0∞) ∂law h 0)) := by
    apply lintegral_tendsto_of_tendsto_of_monotone
    · intro n
      unfold f
      fun_prop
    · filter_upwards [positive_side h] with x hx i j hij
      exact ENNReal.ofReal_le_ofReal (exp_le_exp.mpr (mul_le_mul_of_nonneg_right
        (hu.monotone hij) hx.le))
    · exact ae_of_all _ fun x ↦ by
        simpa only [f, Function.comp_apply, zero_mul, exp_zero, ENNReal.ofReal_one] using
          ENNReal.tendsto_ofReal (Real.continuous_exp.continuousAt.tendsto.comp (ht.mul_const x))
  have he (n : ℕ) : (∫⁻ x, f n x ∂law h 0) =
      ENNReal.ofReal (exp (-sqrt (2 * h * (-u n)))) := by
    have hl := levy_mgf hh (hn n)
    have hi : Integrable (fun x : ℝ ↦ exp (u n * x)) (law h 0) :=
      Integrable.of_integral_ne_zero (hl.trans_ne (exp_pos _).ne')
    rw [← hl]
    exact (ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun _ ↦ (exp_pos _).le)).symm
  simp only [he, lintegral_const, one_mul] at hlim
  exact ⟨tendsto_nhds_unique hlim (by
    simpa only [Function.comp_apply, neg_zero, mul_zero, sqrt_zero, exp_zero,
      ENNReal.ofReal_one] using
      ENNReal.tendsto_ofReal (Real.continuous_exp.continuousAt.tendsto.comp
        (ht.neg.const_mul (2 * h)).sqrt.neg))⟩

end Asymptotics.NIGLevyLaw
