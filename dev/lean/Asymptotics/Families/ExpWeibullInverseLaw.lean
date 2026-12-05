module

public import Asymptotics.Families.ExpWeibullCompact
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory Real
open scoped ENNReal

namespace Asymptotics.ExpWeibull

/-- Reflected Gumbel log-data family in (shape, log-scale). -/
@[expose] def inverseDomain : Set (ℝ × ℝ) := {q | 0<q.1}
@[expose] noncomputable def inverseLog (y : ℝ) (q : ℝ × ℝ) : ℝ :=
  log q.1+q.1*(q.2-y)-exp (q.1*(q.2-y))

theorem inverseLog_continuous (q : ℝ × ℝ) : Continuous (fun y ↦ inverseLog y q) := by
  unfold inverseLog
  fun_prop

theorem inverseLog_continuousOn (y : ℝ) : ContinuousOn (inverseLog y) inverseDomain := by
  intro q hq
  apply ContinuousAt.continuousWithinAt
  have hk : q.1≠0 := (show 0<q.1 from hq).ne'
  unfold inverseLog
  fun_prop (disch := assumption)

theorem inverseLog_concave (q : ℝ × ℝ) : ConcaveOn ℝ univ (fun y ↦ inverseLog y q) := by
  refine ⟨convex_univ,?_⟩
  intro x _ y _ a b ha hb hab
  have H := convexOn_exp.2 (mem_univ (q.1*(q.2-x))) (mem_univ (q.1*(q.2-y))) ha hb hab
  simp only [smul_eq_mul] at H ⊢
  unfold inverseLog
  rw [show q.1*(q.2-(a*x+b*y))=a*(q.1*(q.2-x))+b*(q.1*(q.2-y)) by
    nlinarith [congrArg (fun t : ℝ ↦ t*q.1*q.2) hab]]
  nlinarith only [H,congrArg (fun t : ℝ ↦ t*log q.1) hab]

theorem inverseLog_integral {q : ℝ × ℝ} (hq : q∈inverseDomain) :
    (∫ y,exp (inverseLog y q))=1 := by
  have hk : 0<q.1 := hq
  have H : (∫ t in Ioi (0:ℝ), exp (-t))=1 := by rw [integral_exp_neg_Ioi]; norm_num
  have H' : (∫ y,exp y*exp (-exp y))=1 := by
    simpa [smul_eq_mul,H] using integral_comp_exp (fun t : ℝ ↦ exp (-t))
  let g (t : ℝ) := exp t*exp (-exp t)
  have hshift : (∫ y,g (q.1*q.2+y))=1 := by
    rw [show (fun y ↦ g (q.1*q.2+y))=(fun y ↦ g (y+q.1*q.2)) by funext; congr 1; ring,
      integral_add_right_eq_self g]
    exact H'
  have he := Measure.integral_comp_mul_left (fun y ↦ g (q.1*q.2+y)) (-q.1)
  have he' : (∫ y,g (q.1*q.2+(-q.1)*y))=q.1⁻¹ := by
    simpa [abs_of_pos (inv_pos.mpr hk),hshift,smul_eq_mul] using he
  have hpoint (y : ℝ) : exp (inverseLog y q)=q.1*g (q.1*q.2+(-q.1)*y) := by
    unfold inverseLog g
    rw [exp_sub,exp_add,exp_log hk,
      show q.1*(q.2-y)=q.1*q.2+(-q.1)*y by ring,exp_neg,div_eq_mul_inv]
    ring
  simp_rw [hpoint,integral_const_mul,he',mul_inv_cancel₀ hk.ne']

theorem inverseLog_integrable {q : ℝ × ℝ} (hq : q∈inverseDomain) :
    Integrable (fun y ↦ exp (inverseLog y q)) :=
  Integrable.of_integral_ne_zero (by rw [inverseLog_integral hq]; norm_num)

theorem inverseLog_upper {q : ℝ × ℝ} (hq : q∈inverseDomain) (y : ℝ) :
    inverseLog y q≤log q.1-q.1*|y-q.2|/2 := by
  have hk : 0<q.1 := hq
  unfold inverseLog
  rw [show q.1*|y-q.2|=|q.1*(q.2-y)| by rw [abs_mul,abs_of_pos hk,abs_sub_comm]]
  let z := q.1*(q.2-y)
  change log q.1+z-exp z≤log q.1-|z|/2
  by_cases h : z≤0
  · rw [abs_of_nonpos h]
    linarith [exp_pos z]
  · have h' : 0≤z := le_of_not_ge h
    rw [abs_of_nonneg h']
    nlinarith [quadratic_le_exp_of_nonneg h',sq_nonneg (z-1/2)]

/-- EW and inverse Weibull are distinct by the right-tail growth:
the former has a nonzero exponential-scale limit, the latter zero. -/
theorem inverseLog_ne_truth {p : Param} (hp : p∈WeibullClan.chartDomain)
    {q : ℝ × ℝ} (hq : q∈inverseDomain) :
    ∃ y,logChartDensity y p≠inverseLog y q := by
  by_contra! h
  have hk : 0<q.1 := hq
  have he : Tendsto (fun y : ℝ ↦ exp (p.1*y)) atTop atTop :=
    tendsto_exp_atTop.comp (tendsto_id.const_mul_atTop hp.1)
  have h0 := he.const_div_atTop (log q.1+q.1*q.2)
  have h1 : Tendsto (fun y : ℝ ↦ y/exp (p.1*y)) atTop (𝓝 0) := by
    have H := tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero 1 p.1 hp.1
    refine H.congr (fun y ↦ ?_)
    rw [rpow_one,show -p.1*y=-(p.1*y) by ring,exp_neg,div_eq_mul_inv]
  have h2 : Tendsto (fun y : ℝ ↦ exp (q.1*(q.2-y))) atTop (𝓝 0) := by
    have H := tendsto_exp_atBot.comp (tendsto_id.const_mul_atTop_of_neg (neg_lt_zero.mpr hk))
    have H' := H.const_mul (exp (q.1*q.2))
    simp only [mul_zero] at H'
    refine H'.congr (fun y ↦ ?_)
    simp [Function.comp_def,← exp_add]
    congr 1
    ring
  have H := (h0.sub (h1.const_mul q.1)).sub (h2.div_atTop he)
  simp only [mul_zero,sub_zero] at H
  have H' : Tendsto (fun y ↦ inverseLog y q/exp (p.1*y)) atTop (𝓝 0) := by
    refine H.congr (fun y ↦ ?_)
    unfold inverseLog
    ring
  have HH := (right_scaled_limit hp).congr (fun y ↦ by rw [h y])
  have hz := tendsto_nhds_unique HH H'
  linarith [exp_pos (-p.1*p.2.1)]

end Asymptotics.ExpWeibull
end
