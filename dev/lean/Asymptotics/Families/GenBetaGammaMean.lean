module

public import Asymptotics.Families.GenBetaGammaEnvelope
public import Asymptotics.Families.GenBetaGammaResidual
public import Asymptotics.Families.GenBetaGammaTilt
public import Asymptotics.Families.CenteredLogNormalizer

set_option linter.style.header false

/-! # Quadratic log normalizer of the generalized beta gamma face

An integrable bound for the exponential of the centered change comes
from a linear bound in log distance. A different bound controls its
derivative and is quadratic in log distance.

## Deviations

Positive rate and positive upper shape distinct from one. Derivatives
are taken relative to the nonnegative squared-power half-space.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaGamma
noncomputable section

open ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
open GenBetaGammaScore (V raw score information)
open GenBetaGammaFaceChart (correction)
variable {q r : ℝ} {h : V}
local notation "μ" => gammaMeasure q r

open GenBetaGammaScore (scoreMoments)
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) (information q r)

theorem centered_derivative (hq : 0 < q) (hr : 0 < r) (y : ℝ) :
    HasFDerivWithinAt (centered q r y) (innerSL ℝ (score q r y)) space 0 := by
  rw [hasFDerivWithinAt_iff_isLittleO, Asymptotics.isLittleO_iff]
  intro ε he
  let M := major q y + ∫ x, major q x ∂μ
  have ht : Tendsto (fun z : V ↦ ‖z‖ * M) (𝓝[space] 0) (𝓝 0) := by
    simpa using ((continuous_norm.tendsto (0 : V)).mul_const M).mono_left
      (nhdsWithin_le_nhds (s := space))
  filter_upwards [ht.eventually (gt_mem_nhds he), self_mem_nhdsWithin,
    mem_nhdsWithin_of_mem_nhds (Metric.ball_mem_nhds (0 : V) one_pos)] with h hε hu hh
  have hd : ‖h‖ ≤ 1 := (show ‖h‖ < 1 by simpa [Metric.mem_ball] using hh).le
  have hi := norm_integral_le_of_norm_le ((major_int hq hr).const_mul (‖h‖^2))
    (ae_of_all _ fun x ↦ show ‖rem q x h‖ ≤ ‖h‖^2 * major q x by
      rw [Real.norm_eq_abs]; exact rem_bound q x hu hd)
  rw [integral_const_mul, Real.norm_eq_abs] at hi
  simp only [centered_zero, sub_zero, innerSL_apply_apply, centered_eq hq hr hu hd,
    add_sub_cancel_left, Real.norm_eq_abs]
  refine (abs_sub _ _).trans ((add_le_add (rem_bound q y hu hd) hi).trans ?_)
  calc
    _ = (‖h‖ * M) * ‖h‖ := by unfold M; ring
    _ ≤ _ := mul_le_mul_of_nonneg_right (le_of_lt hε) (norm_nonneg _)

theorem centered_joint (hq : 0 < q) (hr : 0 < r) :
    Measurable (fun p : ℝ × V ↦ centered q r p.1 p.2) := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  exact (change_meas q).sub ((change_meas q).stronglyMeasurable.integral_prod_left'
    («μ» := μ) |>.measurable |>.comp measurable_snd)

theorem ell_joint (hq : 0 < q) (hr : 0 < r) :
    Measurable (fun p : ℝ × V ↦ ell q r p.1 p.2) := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  have hc := centered_joint hq hr
  exact hc.sub (hc.exp.stronglyMeasurable.integral_prod_left'
    («μ» := μ) |>.measurable |>.log |>.comp measurable_snd)

theorem partition_expansion (hq : 0 < q) (hr : 0 < r) (hn : q ≠ 1) :
    ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ h ∈ space, ‖h‖ < δ →
      |partition q r h - ⟪J h,h⟫ / 2| ≤ ε * ‖h‖^2 := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  obtain ⟨c, hc, ρ, hp, hs, hb⟩ := envelope hq hr
  let B := fun y ↦ c * (1 + |log y| + y ^ 2)
  have hB : Integrable B μ := by
    have hlog := GenBetaGammaScore.integrable_abs_log_pow hq hr 1
    simp only [pow_one] at hlog
    exact (((integrable_const _).add hlog).add
      (GenBetaGammaScore.integrable_pow hq hr 2)).const_mul _
  have H := scoreMoments hq hr hn
  refine Chaining.centered_log_normalizer space (centered q r) (score q r) J hp
    (centered_zero q r) (fun h ↦ (centered_joint hq hr).comp
      (measurable_id.prodMk (measurable_const (a := h))))
    (ae_of_all _ (centered_derivative hq hr)) H.measurable_score B _
    (fun y ↦ by unfold B; positivity) hB hs (fun h hu hh y ↦ (hb h hu hh y).1)
    (GenBetaGammaTilt.tilted hq hr c) ?_ ?_ H.square_integrable ?_
  · intro h hu hh y
    have h₁ := mul_le_mul_of_nonneg_right (exp_le_exp.mpr (hb h hu hh y).2) (sq_nonneg (B y))
    change _ ≤ _ * (B y)^2
    linarith [mul_nonneg (exp_pos (centered q r y h)).le (sq_nonneg (B y))]
  · intro h hu hh
    have hi : Integrable (fun y ↦ centered q r y h) μ :=
      (hB.mul_const ‖h‖).mono' ((centered_joint hq hr).comp
        (measurable_id.prodMk (measurable_const (a := h)))).aestronglyMeasurable
        (ae_of_all _ fun y ↦ by rw [Real.norm_eq_abs]; exact (hb h hu hh y).1)
    have hi' : Integrable (fun y ↦ changeRaw q y h) μ := by
      simpa only [centered, Pi.add_def, sub_add_cancel] using
        hi.add (integrable_const (∫ y, changeRaw q y h ∂μ))
    rw [show (fun y ↦ centered q r y h) =
      (fun y ↦ changeRaw q y h - ∫ x, changeRaw q x h ∂μ) from rfl,
      integral_sub hi' (integrable_const _)]
    simp
  intro h
  have hi := H.square_integrable h
  rw [← H.variance h, ← covariance_self hi.aemeasurable,
    covariance_eq_sub hi hi, H.centered h]
  simp [Pi.mul_apply, pow_two]

end
end Asymptotics.GenBetaGamma
end
