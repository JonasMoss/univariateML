module

public import Asymptotics.Families.WeibullClanLaw
public import UnivariateML.Family.PGWEnvelope
import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false
public section
open Set Filter Topology Real MeasureTheory
open scoped ENNReal

namespace Asymptotics.PGW
open UnivariateML.PGWEnvelope (softplus logistic loss)

private theorem softplus_pos (z : ℝ) : 0<softplus z :=
  log_pos (by linarith [exp_pos z])

private theorem logistic_pos (z : ℝ) : 0<logistic z := by
  unfold logistic
  positivity

private theorem softplus_derivative (z : ℝ) : HasDerivAt softplus (logistic z) z := by
  unfold softplus logistic
  simpa using ((hasDerivAt_exp z).const_add 1).log (by positivity : 1+exp z≠0)

private theorem softplus_mono : Monotone softplus := by
  intro x y h
  unfold softplus
  exact log_le_log (by positivity) (by linarith [exp_le_exp.mpr h])

private theorem logistic_mono : Monotone logistic := by
  intro x y h
  unfold logistic
  apply (div_le_div_iff₀ (by positivity) (by positivity)).mpr
  nlinarith [exp_le_exp.mpr h]

@[expose] noncomputable def logCore (c z : ℝ) : ℝ :=
  z-softplus z+loss (c*softplus z)

theorem logCore_derivative (c z : ℝ) :
    HasDerivAt (logCore c)
      (1-logistic z + c*logistic z*(1-exp (c*softplus z))) z := by
  unfold logCore loss
  have h := (softplus_derivative z).const_mul c
  convert (((hasDerivAt_id z).sub (softplus_derivative z)).add
    ((h.add_const 1).sub h.exp)) using 1
  · funext x
    simp [Pi.add_apply,Pi.sub_apply,id_eq]
  · ring

theorem logCore_concave {c : ℝ} (hc : 0≤c) : ConcaveOn ℝ univ (logCore c) := by
  apply Antitone.concaveOn_univ_of_deriv (fun z ↦ (logCore_derivative c z).differentiableAt)
  intro x y hxy
  rw [(logCore_derivative c x).deriv,(logCore_derivative c y).deriv]
  have hL := logistic_mono hxy
  have hE := exp_le_exp.mpr (mul_le_mul_of_nonneg_left (softplus_mono hxy) hc)
  have hEx : 1≤exp (c*softplus x) := one_le_exp_iff.mpr (mul_nonneg hc (softplus_pos _).le)
  have hP := mul_le_mul (mul_le_mul_of_nonneg_left hL hc)
    (sub_le_sub_right hE 1) (sub_nonneg.mpr hEx) (mul_nonneg hc (logistic_pos _).le)
  nlinarith only [hP,hL]

/-- Log-density of log X in shape, log-scale and exponent coordinates. -/
@[expose] noncomputable def logChartDensity (y : ℝ) (p : Param) : ℝ :=
  log p.1+log p.2.2+logCore p.2.2 (p.1*(y-p.2.1))

theorem logChartDensity_concave {p : Param} (hc : 0≤p.2.2) :
    ConcaveOn ℝ univ (fun y ↦ logChartDensity y p) := by
  have H := (concaveOn_const (c:=log p.1+log p.2.2) convex_univ).add (logCore_concave hc)
  refine ⟨convex_univ,?_⟩
  intro x _ y _ a b ha hb hab
  have h := H.2 (mem_univ (p.1*(x-p.2.1))) (mem_univ (p.1*(y-p.2.1))) ha hb hab
  simp only [smul_eq_mul,Pi.add_apply] at h ⊢
  unfold logChartDensity
  rw [show p.1*(a*x+b*y-p.2.1)=a*(p.1*(x-p.2.1))+b*(p.1*(y-p.2.1)) by
    nlinarith [congrArg (fun t : ℝ ↦ t*p.1*p.2.1) hab]]
  exact h

theorem logChartDensity_physical {p : Param} (hp : p∈domain) (y : ℝ) :
    logChartDensity y (p.1,log p.2.1,p.2.2)=logDensity (exp y) p+y := by
  rw [logDensity_eq hp (exp_pos _),log_div (exp_pos _).ne' hp.2.1.ne',log_exp]
  unfold logChartDensity logCore softplus loss
  dsimp only
  rw [mul_comm (y-log p.2.1) p.1,
    mul_comm (log (1+exp (p.1*(y-log p.2.1)))) p.2.2]
  ring

theorem logChartDensity_continuous (p : Param) : Continuous (fun y ↦ logChartDensity y p) := by
  unfold logChartDensity logCore loss softplus
  have h (z : ℝ) : 1+exp (p.1*(z-p.2.1))≠0 := by positivity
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
  have h : z≤softplus z := by
    conv_lhs => rw [← log_exp z]
    exact log_le_log (exp_pos z) (by linarith)
  have hl : loss (p.2.2*softplus z)≤0 := by
    unfold loss
    linarith [add_one_le_exp (p.2.2*softplus z)]
  change log p.1+log p.2.2+logCore p.2.2 z≤_
  unfold logCore
  linarith

theorem logChartDensity_exp_upper {p : Param} (hb : 0<p.1) (hc : 0<p.2.2) (y : ℝ) :
    exp (logChartDensity y p)≤p.1*p.2.2 := by
  have h := exp_le_exp.mpr (logChartDensity_upper hc y)
  rwa [exp_add,exp_log hb,exp_log hc] at h

end Asymptotics.PGW
end
