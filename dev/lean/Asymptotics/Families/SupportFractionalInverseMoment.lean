module

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory Real
open scoped ENNReal

namespace Asymptotics.SupportFractionalInverseMoment

open Edge
variable {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}

/-- Real-order inverse moments exist strictly below the edge exponent,
including when no positive integer inverse moment exists. -/
theorem integrable_rpow_neg (h : EdgeLaw ν c α) {p : ℝ→ℝ}
    (hp : EdgeDensity ν c α p) {q : ℝ} (hq : 0≤q) (hqα : q<α) :
    Integrable (fun x ↦ x^(-q)) ν := by
  obtain ⟨δ,hδ,hm,hbound⟩ := density_envelope h hp
  have hpmeas := hp.measurable
  have hc : 0≤2*c*α := by positivity [h.coefficient_pos,h.exponent_pos]
  have hi : IntegrableOn (fun x : ℝ ↦ x^(-q)) (Ioc 0 δ) ν := by
    rw [IntegrableOn,hm,integrable_withDensity_iff_integrable_smul'
      (by fun_prop) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp_rw [ENNReal.toReal_ofReal (hp.nonnegative _),smul_eq_mul]
    apply (((intervalIntegral.intervalIntegrable_rpow' (show -1<α-1-q by linarith)
      (a:=0) (b:=δ)).1.const_mul (2*c*α)).mono (by fun_prop))
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
    rw [Real.norm_of_nonneg (mul_nonneg (hp.nonnegative _) (Real.rpow_nonneg hx.1.le _)),
      Real.norm_of_nonneg (mul_nonneg hc (Real.rpow_nonneg hx.1.le _))]
    rw [show α-1-q=α-1+(-q) by ring,Real.rpow_add hx.1,← mul_assoc]
    exact mul_le_mul_of_nonneg_right (hbound x hx) (Real.rpow_nonneg hx.1.le _)
  have hj : IntegrableOn (fun x : ℝ ↦ x^(-q)) (Ioi δ) ν := by
    refine ⟨(by fun_prop : Measurable (fun x : ℝ ↦ x^(-q))).aestronglyMeasurable,
      HasFiniteIntegral.of_bounded (C:=δ^(-q)) ?_⟩
    filter_upwards [ae_restrict_mem (μ:=ν) measurableSet_Ioi] with x hx
    rw [Real.norm_of_nonneg (Real.rpow_nonneg (hδ.trans hx).le _)]
    exact Real.rpow_le_rpow_of_nonpos hδ hx.le (neg_nonpos.mpr hq)
  have hall : IntegrableOn (fun x : ℝ ↦ x^(-q)) (Ioi 0) ν := by
    rw [← Ioc_union_Ioi_eq_Ioi hδ.le]
    exact hi.union hj
  rwa [IntegrableOn,Measure.restrict_eq_self_of_ae_mem h.distance_pos] at hall

end Asymptotics.SupportFractionalInverseMoment
