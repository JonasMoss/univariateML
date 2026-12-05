module

public import Asymptotics.Families.L2NormalizedMean
public import Asymptotics.Families.CuspCriticalRateTools
import all Asymptotics.Families.CuspCriticalRateTools

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Cusp
open Asymptotics.Singular.SkewNormal (expQuotient expQuotient_continuousAt expQuotient_identity)

/-- A uniformly small normalized log contrast has a negative mean of at
least a fixed multiple of its second moment. -/
theorem small_contrast_mean {X : Type*} [MeasurableSpace X]
    {ν : Measure X} [IsProbabilityMeasure ν] :
    ∃ e>0, ∀ D : X → ℝ, MemLp D 2 ν → (∀ x, |D x|<e) →
      (∫ x,exp (D x) ∂ν)=1 →
      (∫ x,D x ∂ν)≤ -(1/4)*(∫ x,(D x)^2 ∂ν) := by
  have h := expQuotient_continuousAt
  obtain ⟨e,he,heq⟩ := Metric.continuousAt_iff.mp h (1/4) (by norm_num)
  refine ⟨e,he,fun D hD hs hn ↦ ?_⟩
  have hi : Integrable (fun x ↦ exp (D x)) ν :=
    Integrable.of_integral_ne_zero (hn.trans_ne one_ne_zero)
  have hpoint (x : X) : (1/4)*(D x)^2 ≤ exp (D x)-1-D x := by
    have hE : |expQuotient (D x)-1/2|<1/4 := by
      have hh := heq (show dist (D x) 0 < e by simpa [Real.dist_eq] using hs x)
      simpa [expQuotient,Real.dist_eq] using hh
    have hQ : 1/4≤expQuotient (D x) := by linarith [(abs_lt.mp hE).1]
    rw [← expQuotient_identity]
    exact mul_le_mul_of_nonneg_right hQ (sq_nonneg _)
  have hDi := hD.integrable (by norm_num)
  have hh := integral_mono (hD.integrable_sq.const_mul (1/4:ℝ))
    ((hi.sub (integrable_const _)).sub hDi) hpoint
  change (∫ x,(1/4:ℝ)*(D x)^2 ∂ν) ≤ ∫ x,exp (D x)-1-D x ∂ν at hh
  have hInt : (∫ x,exp (D x)-1-D x ∂ν) =
      (∫ x,exp (D x)-1 ∂ν)-(∫ x,D x ∂ν) := by
    simpa only [Pi.sub_apply] using integral_sub (hi.sub (integrable_const _)) hDi
  rw [integral_const_mul,hInt,integral_sub hi (integrable_const _),hn,integral_const] at hh
  simp only [probReal_univ,one_smul,sub_self,zero_sub] at hh
  linarith

/-- Normalization of a log-density contrast under the true density. -/
theorem exp_contrast_normalized {ℓ k : ℝ → ℝ} (hm : Measurable ℓ)
    (hki : (∫ x,exp (k x))=1) :
    (∫ x,exp (k x-ℓ x) ∂(volume.withDensity (fun x ↦ ENNReal.ofReal (exp (ℓ x)))))=1 := by
  rw [integral_withDensity_eq_integral_toReal_smul (show Measurable (fun x ↦ exp (ℓ x)) from
    continuous_exp.measurable.comp hm).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul,← exp_add]
  simp [hki]

/-- A small enough radius turns the positive-window lower bound into
a constant multiple of the critical gauge. -/
theorem log_window_dominates_gauge {d : ℝ} (hd : 0<d) :
    ∃ δ>0, δ≤min d (1/2) ∧ ∀ h>0, h≤δ →
      criticalGauge h ≤ 2*h^2*log (d/h) := by
  let δ := min (min d (1/2)) (exp (2*log d-1))
  have hδ : 0<δ := lt_min (lt_min hd (by norm_num)) (exp_pos _)
  refine ⟨δ,hδ,min_le_left _ _,?_⟩
  intro h hh hhd
  have hlog := log_le_log hh (hhd.trans (min_le_right _ _))
  rw [log_exp] at hlog
  unfold criticalGauge
  rw [log_div hd.ne' hh.ne']
  nlinarith [mul_le_mul_of_nonneg_left hlog (sq_nonneg h)]

end Asymptotics.Cusp
end
