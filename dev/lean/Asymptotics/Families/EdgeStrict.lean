module

public import Asymptotics.Families.EdgeCompactRadial

set_option linter.style.header false

/-! # Strict comparison for the softened likelihood

The half mixture prevents a trial density from making the log ratio
infinite below. Its tangent upper bound is strict wherever the trial
and the reference density differ, including outside the half-line
support where the reference has zero mass.

## Deviations

The strict gap is pointwise in the trial law. The separate envelope
requires an upper bound on the trial density.
-/

@[expose] public section

open MeasureTheory Set Real

namespace Asymptotics.ThinEdge

noncomputable def mixLog (q L : ℝ → ℝ) (c x : ℝ) :=
  log ((1 + q x / halfDensity L c x) / 2)

variable {L φ q : ℝ → ℝ} {c : ℝ}

private theorem mixLog_lower (h : RadialLoss L φ c) (hq : ∀ x, 0 ≤ q x) (x : ℝ) :
    -log 2 ≤ mixLog q L c x := by
  have hp : 0 < halfDensity L c x := mul_pos h.peak (exp_pos _)
  rw [← log_inv, mixLog, ← one_div]
  exact log_le_log (by norm_num) (by linarith [div_nonneg (hq x) hp.le])

theorem RadialLoss.mixLog_bound (h : RadialLoss L φ c) {M : ℝ}
    (hq : ∀ x, 0 ≤ q x) (hM : ∀ x, q x ≤ M) :
    ∀ᵐ x ∂halfLaw L c, |mixLog q L c x| ≤ log 2 + M / c + φ x := by
  have hp : ∀ᵐ x ∂halfLaw L c, 0 < x :=
    (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)
  filter_upwards [hp] with x hx
  have hc := h.peak
  have hφ := h.nonneg hx.le
  have hq0 := hq x
  have hM0 := hq0.trans (hM x)
  have hl := log_nonneg (by norm_num : (1 : ℝ) ≤ 2)
  apply abs_le.mpr
  refine ⟨by linarith [mixLog_lower h hq x, div_nonneg hM0 hc.le], ?_⟩
  rw [mixLog, h.density, exp_neg, ← div_div, div_inv_eq_mul]
  calc
    _ ≤ log ((1 + M / c) * exp (φ x)) := by
      apply log_le_log (by positivity)
      have hle := mul_le_mul_of_nonneg_right (div_le_div_of_nonneg_right (hM x) hc.le)
        (exp_pos (φ x)).le
      linarith [one_le_exp_iff.mpr hφ, mul_nonneg (div_nonneg hM0 hc.le) (exp_pos (φ x)).le]
    _ ≤ _ := by
      rw [log_mul (by positivity) (exp_pos _).ne', log_exp]
      linarith [log_le_sub_one_of_pos (show 0 < 1 + M / c by positivity)]

private theorem strict_tangent {p d y : ℝ} (hd : 0 < d) (hp : p = 0 ∨ p = d)
    (hy : 0 ≤ y) :
    p * log ((1 + y / d) / 2) ≤ (y - p) / 2 ∧
      (p * log ((1 + y / d) / 2) = (y - p) / 2 → y = p) := by
  rcases hp with rfl | rfl
  · rw [zero_mul]
    exact ⟨by linarith, fun h ↦ by linarith⟩
  have hx : 0 < (1 + y / p) / 2 := by positivity
  have he : p * ((1 + y / p) / 2 - 1) = (y - p) / 2 := by field_simp; ring
  refine ⟨(mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos hx) hd.le).trans_eq he, ?_⟩
  intro heq
  by_contra hne
  have hn : (1 + y / p) / 2 ≠ 1 := fun h ↦ hne
    ((div_eq_one_iff_eq hd.ne').mp (by linarith))
  exact (mul_lt_mul_of_pos_left (log_lt_sub_one_of_pos hx hn) hd).ne (heq.trans he.symm)

theorem RadialLoss.strict_mix (h : RadialLoss L φ c)
    (hq : ∀ x, 0 ≤ q x) (hi : Integrable q) (hu : (∫ x, q x) = 1)
    (hne : ¬ q =ᵐ[volume] (fun x ↦ if 0 < x then halfDensity L c x else 0)) :
    (∫ x, mixLog q L c x ∂halfLaw L c) < 0 := by
  have hd : Measurable (halfDensity L c) := by
    rw [funext h.density]
    exact (continuous_const.mul (Real.continuous_exp.comp h.cont.neg)).measurable
  have hd0 (x : ℝ) : 0 < halfDensity L c x := mul_pos h.peak (exp_pos _)
  let p := (Ioi (0 : ℝ)).indicator (halfDensity L c)
  have hp (x : ℝ) : p x = 0 ∨ p x = halfDensity L c x := by
    by_cases hx : x ∈ Ioi (0 : ℝ)
    · exact Or.inr (indicator_of_mem hx _)
    · exact Or.inl (indicator_of_notMem hx _)
  have he (f : ℝ → ℝ) : (∫ x, f x ∂halfLaw L c) = ∫ x, p x * f x := by
    rw [halfLaw, integral_withDensity_eq_integral_toReal_smul hd.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [smul_eq_mul, ENNReal.toReal_ofReal (hd0 _).le]
    rw [← integral_indicator measurableSet_Ioi]
    simp only [p, indicator_mul_left]
  have hmass : (∫ x, p x) = 1 := by
    have := h.probability
    simpa using (he (fun _ ↦ 1)).symm
  have hip := Integrable.of_integral_ne_zero (hmass.trans_ne one_ne_zero)
  let f (x : ℝ) := p x * mixLog q L c x
  let g (x : ℝ) := (q x - p x) / 2
  have hig : Integrable g := (hi.sub hip).div_const _
  have hfg : f ≤ᵐ[volume] g :=
    ae_of_all _ fun x ↦ (strict_tangent (hd0 x) (hp x) (hq x)).1
  have hif : Integrable f := by
    have hm : AEMeasurable (mixLog q L c) volume := by
      have hqm := hi.aemeasurable
      unfold mixLog
      fun_prop
    refine integrable_of_le_of_le (hip.aemeasurable.mul hm).aestronglyMeasurable
      ?_ hfg (hip.mul_const (-log 2)) hig
    refine ae_of_all _ fun x ↦ mul_le_mul_of_nonneg_left (mixLog_lower h hq x) ?_
    rcases hp x with hx | hx
    · exact hx.ge
    · exact (hd0 x).le.trans_eq hx.symm
  have hzero : (∫ x, g x) = 0 := by
    unfold g
    rw [integral_div, integral_sub hi hip, hu, hmass, sub_self, zero_div]
  rw [he, ← hzero]
  apply lt_of_le_of_ne (integral_mono_ae hif hig hfg)
  intro heq
  apply hne
  filter_upwards [(integral_eq_iff_of_ae_le hif hig hfg).mp heq] with x hx
  exact (strict_tangent (hd0 x) (hp x) (hq x)).2 hx

end Asymptotics.ThinEdge

end
