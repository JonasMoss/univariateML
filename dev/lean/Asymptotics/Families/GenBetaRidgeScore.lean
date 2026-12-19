module

public import Asymptotics.Families.GenBetaRidgeBasic
import all Asymptotics.Families.Gamma
import Asymptotics.Families.BetaPrimeLocal
public import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false

/-! # Exact moments of the ridge score

Tilting by the logarithmic kernel changes just the upper beta shape.
The resulting partition function gives both moments without estimates
at the singular end of the support.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory TauCeti.Probability

namespace Asymptotics.GenBetaRidge
open GenBetaSuperunitShape GenBetaPowerLocal
noncomputable section
variable {a t : ℝ}

theorem kernel_tilt (ha : 0 < a) (ht : 0 < 1 + t) :
    Integrable (fun y ↦ exp (t * kernel (a*y))) (expMeasure 1) ∧
      mgf (fun y ↦ kernel (a*y)) (expMeasure 1) t = exp (-partition (1/a) (1+t)) := by
  let v : V := WithLp.toLp 2 ![a,1/a,1+t]
  have hp : 0 < 1/a := by positivity
  have hv : v ∈ positiveDomain := ⟨ha, hp, ht⟩
  obtain ⟨hi, hm⟩ := physical_integrable hv
  have he : (fun y ↦ exp (-partition (1/a) (1+t)) * exp (physicalLog v y)) =ᵐ[
      volume.restrict (Ioi (0 : ℝ))] (fun y ↦ exp (-y) * exp (t * kernel (a*y))) := by
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with y hy
    rw [physicalLog_eq v hy, ← exp_add, ← exp_add]
    change exp (-partition (1/a) (1+t) + (log a - UnivariateML.Beta.logBeta (1/a,1+t)
      - a * (1/a) * y + (1+t-1) * kernel (a*y))) = _
    rw [BetaPrime.logBeta_eq hp ht, partition, add_comm 1 (1/a), Gamma_add_one hp.ne',
      log_mul hp.ne' (Gamma_pos_of_pos hp).ne', add_comm (1/a) (1+t), mul_one_div_cancel ha.ne',
      one_div, log_inv]
    ring_nf
  rw [integrable_expMeasure_iff_integrableOn_Ioi one_pos, mgf,
    integral_expMeasure_eq_integral_Ioi one_pos]
  simp only [one_mul, smul_eq_mul]
  refine ⟨(hi.const_mul _).congr he, ?_⟩
  rw [integral_congr_ae he.symm, integral_const_mul, hm, mul_one]

theorem kernel_exp_interior (ha : 0 < a) :
    0 ∈ interior (integrableExpSet (fun y ↦ kernel (a*y)) (expMeasure 1)) := by
  apply mem_interior_iff_mem_nhds.mpr
  filter_upwards [lt_mem_nhds (show (-1 : ℝ) < 0 by norm_num)] with t ht
  exact (kernel_tilt ha (by linarith : 0 < 1 + t)).1

private theorem kernel_deriv (ha : 0 < a) :
    deriv (cgf (fun y ↦ kernel (a*y)) (expMeasure 1)) =ᶠ[𝓝 0]
      (fun t ↦ psi (1+t) - psi (1+t+1/a)) := by
  have hq : ∀ᶠ t : ℝ in 𝓝 0, 0 < 1 + t := by
    filter_upwards [lt_mem_nhds (show (-1 : ℝ) < 0 by norm_num)] with t ht
    linarith
  have hh : cgf (fun y ↦ kernel (a*y)) (expMeasure 1) =ᶠ[𝓝 0]
      (fun t ↦ log (Real.Gamma (1+t)) - log (Real.Gamma (1+t+1/a)) +
        log (Real.Gamma (1+1/a))) := by
    filter_upwards [hq] with t ht
    rw [cgf, (kernel_tilt ha ht).2, log_exp, partition]
    ring
  refine hh.deriv.trans ?_
  filter_upwards [hq] with t ht
  have hd {x : ℝ} (hx : 0 < x) : HasDerivAt (log ∘ Real.Gamma) (psi x) x :=
    (Gamma.analyticAt_logGamma hx).differentiableAt.hasDerivAt
  have h1 := (hasDerivAt_id' t).const_add 1
  have h2 := h1.add_const (1/a)
  have hj := ((hd ht).comp t h1).sub
    ((hd (add_pos ht (one_div_pos.mpr ha))).comp t h2)
  simpa [Function.comp_def] using (hj.add_const (log (Real.Gamma (1+1/a)))).deriv

theorem kernel_mean (ha : 0 < a) :
    (∫ y, kernel (a*y) ∂expMeasure 1) = -center (1/a) := by
  let _ := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have he := (kernel_deriv ha).eq_of_nhds
  rw [deriv_cgf_zero (kernel_exp_interior ha)] at he
  simpa [center] using he

theorem kernel_memLp (ha : 0 < a) :
    MemLp (fun y ↦ kernel (a*y) + center (1/a)) 2 (expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  exact (memLp_of_mem_interior_integrableExpSet (kernel_exp_interior ha) 2).add (memLp_const _)

theorem kernel_integrable (ha : 0 < a) :
    Integrable (fun y ↦ kernel (a*y) + center (1/a)) (expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  exact (kernel_memLp ha).integrable (by norm_num)

theorem kernel_centered (ha : 0 < a) :
    (∫ y, (kernel (a*y) + center (1/a)) ∂expMeasure 1) = 0 := by
  let _ := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have hm := memLp_of_mem_interior_integrableExpSet (kernel_exp_interior ha) 2
  rw [integral_add (hm.integrable (by norm_num)) (integrable_const _), kernel_mean ha]
  simp

theorem kernel_second (ha : 0 < a) :
    (∫ y, (kernel (a*y) + center (1/a)) ^ 2 ∂expMeasure 1) =
      deriv psi 1 - deriv psi (1+1/a) := by
  let _ := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have hd {x : ℝ} (hx : 0 < x) : HasDerivAt psi (deriv psi x) x :=
    (Gamma.analyticAt_logGamma hx).deriv.differentiableAt.hasDerivAt
  have h1 := (hasDerivAt_id' (0:ℝ)).const_add 1
  have h2 := h1.add_const (1/a)
  have hj := ((hd (by norm_num : (0 : ℝ) < 1 + 0)).comp 0 h1).sub
    ((hd (by positivity : 0 < 1+0+1/a)).comp 0 h2)
  have hvar := iteratedDeriv_two_cgf_eq_integral (kernel_exp_interior ha)
  rw [iteratedDeriv_succ, iteratedDeriv_one, (kernel_deriv ha).deriv_eq,
    deriv_cgf_zero (kernel_exp_interior ha), kernel_mean ha] at hvar
  simpa [Function.comp_def, Measure.real] using hvar.symm.trans hj.deriv

end
end Asymptotics.GenBetaRidge
end
