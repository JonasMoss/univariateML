module

public import Asymptotics.Families.WeibullClanLargeShape
public import Asymptotics.Families.WeibullClanCompactKL
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.ExpWeibull
open WeibullClan

theorem logcdfZ_atTop : Tendsto logcdfZ atTop (𝓝 0) := by
  have h := tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp tendsto_exp_atTop)
  have h' := h.const_sub 1
  simp only [sub_zero] at h'
  have h'' := (continuousAt_log one_ne_zero).tendsto.comp h'
  change Tendsto (fun z : ℝ ↦ log (1-exp (-exp z))) atTop (𝓝 0)
  simpa [Function.comp_def] using h''

theorem right_logcdf_tendsto {p : Param} (hp : p∈WeibullClan.chartDomain) :
    Tendsto (fun y : ℝ ↦ logcdfZ (p.1*(y-p.2.1))) atTop (𝓝 0) :=
  logcdfZ_atTop.comp ((tendsto_atTop_add_const_right atTop (-p.2.1) tendsto_id).const_mul_atTop hp.1) |>.congr
    (fun y ↦ by simp [Function.comp_def,sub_eq_add_neg])

theorem right_scaled_limit {p : Param} (hp : p∈WeibullClan.chartDomain) :
    Tendsto (fun y : ℝ ↦ logChartDensity y p/exp (p.1*y)) atTop
      (𝓝 (-exp (-p.1*p.2.1))) := by
  have he : Tendsto (fun y : ℝ ↦ exp (p.1*y)) atTop atTop :=
    tendsto_exp_atTop.comp (tendsto_id.const_mul_atTop hp.1)
  have h0 := he.const_div_atTop (log p.1+log p.2.2-p.1*p.2.1)
  have h1 : Tendsto (fun y : ℝ ↦ y/exp (p.1*y)) atTop (𝓝 0) := by
    have H := tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero 1 p.1 hp.1
    refine H.congr (fun y ↦ ?_)
    rw [rpow_one,show -p.1*y=-(p.1*y) by ring,exp_neg,div_eq_mul_inv]
  have h2 := (right_logcdf_tendsto hp).div_atTop he
  have H := ((h0.add (h1.const_mul p.1)).sub_const (exp (-p.1*p.2.1))).add
    (h2.const_mul (p.2.2-1))
  simp only [mul_zero,add_zero,zero_sub] at H
  refine H.congr (fun y ↦ ?_)
  unfold logChartDensity residueZ
  rw [show p.1*(y-p.2.1)=p.1*y+ -p.1*p.2.1 by ring,exp_add]
  rw [← show p.1*(y-p.2.1)=p.1*y+ -p.1*p.2.1 by ring]
  field_simp [exp_ne_zero]
  <;> ring

private theorem faster_rate_zero {p : Param} (hp : p∈WeibullClan.chartDomain)
    {b : ℝ} (hb : p.1<b) :
    Tendsto (fun y : ℝ ↦ logChartDensity y p/exp (b*y)) atTop (𝓝 0) := by
  have H := tendsto_exp_atBot.comp (tendsto_id.const_mul_atTop_of_neg (sub_neg.mpr hb))
  have H' := (right_scaled_limit hp).mul H
  simp only [mul_zero] at H'
  refine H'.congr (fun y ↦ ?_)
  simp only [Function.comp_apply,id_eq]
  rw [show (p.1-b)*y=p.1*y-b*y by ring,exp_sub]
  field_simp [exp_ne_zero]

/-- Exponentiated Weibull is identifiable in its full interior chart:
the right tail determines shape and scale before the exponent. -/
theorem chart_identifiable {p q : Param} (hp : p∈WeibullClan.chartDomain)
    (hq : q∈WeibullClan.chartDomain) (he : ∀ y,logChartDensity y p=logChartDensity y q) : p=q := by
  have hb : p.1=q.1 := by
    by_contra! h
    rcases lt_or_gt_of_ne h with h|h
    · have H := (faster_rate_zero hp h).congr (fun y ↦ by rw [he y])
      have hz := tendsto_nhds_unique H (right_scaled_limit hq)
      linarith [exp_pos (-q.1*q.2.1)]
    · have H := (faster_rate_zero hq h).congr (fun y ↦ by rw [← he y])
      have hz := tendsto_nhds_unique H (right_scaled_limit hp)
      linarith [exp_pos (-p.1*p.2.1)]
  have hμ : p.2.1=q.2.1 := by
    have H := (right_scaled_limit hp).congr (fun y ↦ by rw [he y,hb])
    have hz := tendsto_nhds_unique H (right_scaled_limit hq)
    have h := exp_injective (neg_injective hz)
    rw [← hb] at h
    exact mul_left_cancel₀ (neg_ne_zero.mpr hp.1.ne') h
  have hdiff (y : ℝ) :
      log p.2.2-log q.2.2+(p.2.2-q.2.2)*logcdfZ (p.1*(y-p.2.1))=0 := by
    have H := he y
    unfold logChartDensity at H
    rw [← hb,← hμ] at H
    linarith
  have H := ((right_logcdf_tendsto hp).const_mul (p.2.2-q.2.2)).const_add
    (log p.2.2-log q.2.2)
  simp only [mul_zero,add_zero] at H
  have H' := H.congr hdiff
  have hlog := tendsto_nhds_unique H' tendsto_const_nhds
  have hC : p.2.2=q.2.2 := by
    have h := congrArg exp (sub_eq_zero.mp hlog)
    rwa [exp_log hp.2,exp_log hq.2] at h
  exact Prod.ext hb (Prod.ext hμ hC)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Compact Wald separation on every fixed compact interior EW chart. -/
theorem compact_separation {p : Param} (hp : p∈WeibullClan.chartDomain)
    (s : IIDSample P (logChartLaw p)) (K : Set Param) (hK : IsCompact K)
    (hD : K⊆WeibullClan.chartDomain) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s logChartDensity p) (K∩{q | ε≤dist q p}) δ := by
  let ν := logChartLaw p
  letI : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (logChartDensity x p)))) := logChartLaw_probability hp.1 hp.2
  obtain ⟨B,hB⟩ := hK.bddAbove_image (f:=fun q : Param ↦ q.1*q.2.2)
    (by fun_prop : Continuous fun q : Param ↦ q.1*q.2.2).continuousOn
  have hupper (y : ℝ) (q : Param) (hq : q∈K) : logChartDensity y q≤log (max 1 B) := by
    have h := logChartDensity_upper (hD hq).2 y
    rw [← log_mul (hD hq).1.ne' (hD hq).2.ne'] at h
    exact h.trans (log_le_log (mul_pos (hD hq).1 (hD hq).2)
      ((hB ⟨q,hq,rfl⟩).trans (le_max_right _ _)))
  let A := K∩{q | ε≤dist q p}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hAn : p∉A := by simp [A,hε.not_ge]
  exact compact_log_excludes hp s hD hA inter_subset_left hAn
    (fun q _ ↦ logChartDensity_continuous q) expweibull_chart_continuousOn
    (fun q hq ↦ logChartDensity_integrable hq.1 hq.2)
    (fun q hq ↦ logChartDensity_integral hq.1 hq.2)
    (fun q hq hn ↦ by by_contra! h; exact hn (chart_identifiable hq hp (fun y ↦ (h y).symm)))
    (expweibull_truth_log_integrable hp) (integrable_const (log (max 1 B))) hupper

end Asymptotics.ExpWeibull
end
