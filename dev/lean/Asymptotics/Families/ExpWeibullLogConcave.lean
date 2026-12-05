module

public import Asymptotics.Families.WeibullClanLaw
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false
public section
open Set Filter Topology Real MeasureTheory
open scoped ENNReal

namespace Asymptotics.ExpWeibull

@[expose] noncomputable def logcdfZ (z : ℝ) : ℝ :=
  log (1-exp (-exp z))

@[expose] noncomputable def residueZ (z : ℝ) : ℝ :=
  z-exp z-logcdfZ z

private theorem cdf_pos (z : ℝ) : 0<1-exp (-exp z) :=
  sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (exp_pos z)))

private theorem logcdfZ_derivative (z : ℝ) :
    HasDerivAt logcdfZ (exp z/(exp (exp z)-1)) z := by
  have h := ((((hasDerivAt_exp z).neg.exp).const_sub 1).log (cdf_pos z).ne')
  unfold logcdfZ
  convert h using 1
  simp only [Pi.neg_apply]
  rw [exp_neg]
  have hp : exp (exp z)≠0 := (exp_pos _).ne'
  have hn : exp (exp z)-1≠0 := (sub_pos.mpr (one_lt_exp_iff.mpr (exp_pos _))).ne'
  field_simp [hp,hn]
  <;> ring

private theorem residueZ_derivative (z : ℝ) :
    HasDerivAt residueZ (1-exp z/(1-exp (-exp z))) z := by
  unfold residueZ
  have h := ((hasDerivAt_id z).sub (hasDerivAt_exp z)).sub (logcdfZ_derivative z)
  convert h using 1
  · rfl
  rw [exp_neg]
  have hp : exp (exp z)≠0 := (exp_pos _).ne'
  have hn : exp (exp z)-1≠0 := (sub_pos.mpr (one_lt_exp_iff.mpr (exp_pos _))).ne'
  field_simp [hp,hn]
  <;> ring

private theorem rate_antitone :
    AntitoneOn (fun t : ℝ ↦ t/(exp t-1)) (Ioi 0) := by
  have hd (t : ℝ) (ht : t∈Ioi (0:ℝ)) :
      HasDerivAt (fun t : ℝ ↦ t/(exp t-1))
        ((exp t-1-t*exp t)/(exp t-1)^2) t := by
    have h := ((hasDerivAt_id t).div ((hasDerivAt_exp t).sub_const 1)
      (sub_pos.mpr (one_lt_exp_iff.mpr ht)).ne')
    convert h using 1
    · rfl
    · simp
  apply antitoneOn_of_deriv_nonpos (convex_Ioi _)
    (fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt)
    ?_ ?_
  · intro t ht
    rw [interior_Ioi] at ht
    exact (hd t ht).differentiableAt.differentiableWithinAt
  · intro t ht
    rw [interior_Ioi] at ht
    rw [(hd t ht).deriv]
    apply div_nonpos_of_nonpos_of_nonneg _ (sq_nonneg _)
    have h := mul_le_mul_of_nonneg_right (add_one_le_exp (-t)) (exp_pos t).le
    rw [← exp_add,neg_add_cancel,exp_zero] at h
    nlinarith

private theorem correction_monotone :
    MonotoneOn (fun t : ℝ ↦ t/(1-exp (-t))) (Ioi 0) := by
  have hd (t : ℝ) (ht : t∈Ioi (0:ℝ)) :
      HasDerivAt (fun t : ℝ ↦ t/(1-exp (-t)))
        ((1-exp (-t)-t*exp (-t))/(1-exp (-t))^2) t := by
    have hp : 0<1-exp (-t) := sub_pos.mpr (exp_lt_one_iff.mpr (neg_lt_zero.mpr ht))
    have h := ((hasDerivAt_id t).div (((hasDerivAt_id t).neg.exp).const_sub 1) hp.ne')
    convert h using 1
    · rfl
    · simp [Pi.neg_apply] <;> ring
  apply monotoneOn_of_deriv_nonneg (convex_Ioi _)
    (fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt)
    ?_ ?_
  · intro t ht
    rw [interior_Ioi] at ht
    exact (hd t ht).differentiableAt.differentiableWithinAt
  · intro t ht
    rw [interior_Ioi] at ht
    rw [(hd t ht).deriv]
    apply div_nonneg _ (sq_nonneg _)
    have h := mul_le_mul_of_nonneg_right (add_one_le_exp t) (exp_pos (-t)).le
    rw [← exp_add,add_neg_cancel,exp_zero] at h
    nlinarith

theorem logcdfZ_concave : ConcaveOn ℝ univ logcdfZ := by
  apply Antitone.concaveOn_univ_of_deriv (fun z ↦ (logcdfZ_derivative z).differentiableAt)
  intro x y hxy
  rw [(logcdfZ_derivative x).deriv,(logcdfZ_derivative y).deriv]
  exact rate_antitone (exp_pos _) (exp_pos _) (exp_le_exp.mpr hxy)

theorem residueZ_concave : ConcaveOn ℝ univ residueZ := by
  apply Antitone.concaveOn_univ_of_deriv (fun z ↦ (residueZ_derivative z).differentiableAt)
  intro x y hxy
  rw [(residueZ_derivative x).deriv,(residueZ_derivative y).deriv]
  exact sub_le_sub_left (correction_monotone (exp_pos _) (exp_pos _) (exp_le_exp.mpr hxy)) 1

/-- Log-density of log X, in shape, log-scale and exponent coordinates. -/
@[expose] noncomputable def logChartDensity (y : ℝ) (p : Param) : ℝ :=
  log p.1+log p.2.2+residueZ (p.1*(y-p.2.1))+p.2.2*logcdfZ (p.1*(y-p.2.1))

theorem logChartDensity_concave {p : Param} (hc : 0≤p.2.2) :
    ConcaveOn ℝ univ (fun y ↦ logChartDensity y p) := by
  have H : ConcaveOn ℝ univ (fun z ↦ log p.1+log p.2.2+residueZ z+p.2.2*logcdfZ z) := by
    have h := (concaveOn_const (c:=log p.1+log p.2.2) convex_univ).add
      (residueZ_concave.add (logcdfZ_concave.smul hc))
    convert h using 1
    funext z
    simp [Pi.add_apply,Pi.smul_apply,smul_eq_mul]
    ring
  refine ⟨convex_univ,?_⟩
  intro x _ y _ a b ha hb hab
  have h := H.2 (mem_univ (p.1*(x-p.2.1))) (mem_univ (p.1*(y-p.2.1))) ha hb hab
  simp only [smul_eq_mul] at h ⊢
  unfold logChartDensity
  rw [show p.1*(a*x+b*y-p.2.1)=a*(p.1*(x-p.2.1))+b*(p.1*(y-p.2.1)) by
    nlinarith [congrArg (fun t : ℝ ↦ t*p.1*p.2.1) hab]]
  exact h

theorem logChartDensity_physical {p : Param} (hp : p∈domain) (y : ℝ) :
    logChartDensity y (p.1,log p.2.1,p.2.2)=logDensity (exp y) p+y := by
  rw [logDensity_eq hp (exp_pos _),log_div (exp_pos _).ne' hp.2.1.ne',log_exp]
  unfold logChartDensity residueZ logcdfZ
  dsimp only
  rw [mul_comm (y-log p.2.1) p.1]
  ring

theorem logChartDensity_continuous (p : Param) : Continuous (fun y ↦ logChartDensity y p) := by
  unfold logChartDensity residueZ logcdfZ
  have h (z : ℝ) : 1-exp (-exp (p.1*(z-p.2.1)))≠0 := (cdf_pos _).ne'
  fun_prop (disch := exact h _)

/-- The log-data density is normalized by the exponential substitution. -/
theorem logChartDensity_integral {p : Param} (hb : 0<p.1) (hc : 0<p.2.2) :
    (∫ y, exp (logChartDensity y p))=1 := by
  let q : Param := (p.1,exp p.2.1,p.2.2)
  have hq : q∈domain := ⟨hb,exp_pos _,hc⟩
  have h := integral_comp_exp (fun x : ℝ ↦ exp (logDensity x q))
  have he (y : ℝ) : logChartDensity y p=logDensity (exp y) q+y := by
    have H := logChartDensity_physical hq y
    simp only [q,log_exp] at H
    exact H
  simp_rw [he,exp_add,mul_comm (exp (logDensity _ q))] 
  simpa only [smul_eq_mul,density_integral hq] using h

theorem logChartDensity_integrable {p : Param} (hb : 0<p.1) (hc : 0<p.2.2) :
    Integrable (fun y ↦ exp (logChartDensity y p)) :=
  Integrable.of_integral_ne_zero (by rw [logChartDensity_integral hb hc]; norm_num)

@[expose] noncomputable def logChartLaw (p : Param) : Measure ℝ :=
  volume.withDensity (fun y ↦ ENNReal.ofReal (exp (logChartDensity y p)))

theorem logChartLaw_probability {p : Param} (hb : 0<p.1) (hc : 0<p.2.2) :
    IsProbabilityMeasure (logChartLaw p) := by
  constructor
  rw [logChartLaw,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (logChartDensity_integrable hb hc)
      (ae_of_all _ fun _ ↦ (exp_pos _).le),
    logChartDensity_integral hb hc,ENNReal.ofReal_one]

theorem logChartDensity_upper {p : Param} (hc : 0<p.2.2) (y : ℝ) :
    logChartDensity y p≤log p.1+log p.2.2 := by
  let z := p.1*(y-p.2.1)
  have hL : logcdfZ z≤0 := log_nonpos (cdf_pos z).le (by linarith [exp_pos (-exp z)])
  have h : exp z * exp (-exp z)≤1-exp (-exp z) := by
    have H := mul_le_mul_of_nonneg_right (add_one_le_exp (exp z)) (exp_pos (-exp z)).le
    rw [add_mul,one_mul,← exp_add (exp z) (-exp z),add_neg_cancel,exp_zero] at H
    linarith
  have hR : residueZ z≤0 := by
    have H := log_le_log (mul_pos (exp_pos z) (exp_pos (-exp z))) h
    rw [log_mul (exp_pos _).ne' (exp_pos _).ne',log_exp,log_exp] at H
    unfold residueZ logcdfZ
    linarith
  change log p.1+log p.2.2+residueZ z+p.2.2*logcdfZ z≤_
  linarith [mul_nonpos_of_nonneg_of_nonpos hc.le hL]

theorem logChartDensity_exp_upper {p : Param} (hb : 0<p.1) (hc : 0<p.2.2) (y : ℝ) :
    exp (logChartDensity y p)≤p.1*p.2.2 := by
  have h := exp_le_exp.mpr (logChartDensity_upper hc y)
  rwa [exp_add,exp_log hb,exp_log hc] at h

end Asymptotics.ExpWeibull
end
