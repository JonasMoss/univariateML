module

public import Asymptotics.Families.PGWClosedChartConfine
import Mathlib.Analysis.Calculus.DSlope

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory Real
open scoped ENNReal

namespace Asymptotics.PGW
open UnivariateML.PGWEnvelope (logSlope loss)

local notation "D" => UnivariateML.PGWEnvelope.chartDomain

@[expose] noncomputable def closedLog (y : ℝ) (p : Param) : ℝ :=
  let t := p.2.1*exp (p.1*y)
  log (p.1*t/(1+p.2.2*t))+loss (t*logSlope (p.2.2*t))

theorem closedLog_eq_single (y : ℝ) (p : Param) :
    closedLog y p=UnivariateML.PGWEnvelope.chart (fun _ : Fin 1 ↦ y) p := by
  simp [closedLog,UnivariateML.PGWEnvelope.chart]

theorem closedLog_continuousOn (y : ℝ) : ContinuousOn (closedLog y) D := by
  intro p hp
  have h := UnivariateML.PGWEnvelope.analytic_chart (fun _ : Fin 1 ↦ y) hp
  exact (h.continuousAt.congr (Eventually.of_forall fun q ↦ (closedLog_eq_single y q).symm)).continuousWithinAt

theorem closedChart_mem {p : Param} (hp : p∈WeibullClan.chartDomain) :
    closedChart p∈D :=
  ⟨hp.1,mul_pos hp.2 (exp_pos _),(inv_pos.mpr hp.2).le⟩

theorem closedLog_chart {p : Param} (hp : p∈WeibullClan.chartDomain) (y : ℝ) :
    closedLog y (closedChart p)=logChartDensity y p := by
  rw [closedLog_eq_single,closedChart,UnivariateML.PGWEnvelope.chart_physical _ hp.1 hp.2,
    ← WeibullClan.pgw_log_sum hp]
  simp

@[expose] noncomputable def closedBack (p : Param) : Param :=
  (p.1,-log (p.2.2*p.2.1)/p.1,(p.2.2)⁻¹)

theorem closedBack_mem {p : Param} (hp : p∈D) (hh : 0<p.2.2) :
    closedBack p∈WeibullClan.chartDomain :=
  ⟨hp.1,inv_pos.mpr hh⟩

theorem closedBack_chart {p : Param} (hp : p∈WeibullClan.chartDomain) :
    closedBack (closedChart p)=p := by
  have hb := hp.1.ne'
  have hc := hp.2.ne'
  unfold closedBack closedChart
  simp only [Prod.mk.injEq, true_and, inv_inv]
  rw [← mul_assoc,inv_mul_cancel₀ hc,one_mul,log_exp]
  rw [show -(-p.1*p.2.1)/p.1=p.2.1 by field_simp <;> ring]

theorem closedLog_back {p : Param} (hp : p∈D) (hh : 0<p.2.2) (y : ℝ) :
    closedLog y p=logChartDensity y (closedBack p) := by
  rw [closedLog_eq_single]
  have H := UnivariateML.PGWEnvelope.chart_surjective (fun _ : Fin 1 ↦ y) hp.1 hp.2.1 hh
  rw [H]
  have h := WeibullClan.pgw_log_sum (closedBack_mem hp hh) (fun _ : Fin 1 ↦ y)
  simpa [closedBack] using h.symm

theorem closedLog_zero {p : Param} (hh : p.2.2=0) (hp : p∈D) (y : ℝ) :
    closedLog y p=log p.1+log p.2.1+p.1*y+loss (p.2.1*exp (p.1*y)) := by
  have hb : 0<p.1 := hp.1
  have hr : 0<p.2.1 := hp.2.1
  simp [closedLog,hh,logSlope,log_mul hb.ne' (mul_pos hr (exp_pos _)).ne',
    log_mul hr.ne' (exp_pos _).ne']
  ring

theorem closedLog_continuous {p : Param} (hp : p∈D) : Continuous (fun y ↦ closedLog y p) := by
  by_cases h : p.2.2=0
  · simp_rw [closedLog_zero h hp,loss]
    fun_prop
  · have hh : 0<p.2.2 := lt_of_le_of_ne hp.2.2 (Ne.symm h)
    simp_rw [closedLog_back hp hh]
    exact logChartDensity_continuous _

/-- The closed Gompertz face remains a probability density on log data. -/
theorem closedLog_integral {p : Param} (hp : p∈D) : (∫ y,exp (closedLog y p))=1 := by
  by_cases h : p.2.2=0
  · let b := p.1
    let r := p.2.1
    have hb : 0<b := hp.1
    have hr : 0<r := hp.2.1
    let H (t : ℝ) := 1-exp (1-exp t)
    have Hder (t : ℝ) : HasDerivAt H (exp (loss t)) t := by
      unfold H loss
      have h := (((hasDerivAt_exp t).const_sub 1).exp).const_sub 1
      convert h using 1
      rw [show t+1-exp t=t+(1-exp t) by ring,exp_add]
      ring
    have Hlim : Tendsto H atTop (𝓝 1) := by
      have hh : Tendsto (fun t : ℝ ↦ 1-exp t) atTop atBot := by
        simpa [sub_eq_add_neg] using tendsto_atBot_add_const_left atTop (1:ℝ)
          (tendsto_neg_atTop_atBot.comp tendsto_exp_atTop)
      have h := tendsto_exp_atBot.comp hh
      simpa [H] using h.const_sub 1
    have Hint : (∫ t in Ioi (0:ℝ), exp (loss t))=1 := by
      have H0 : H 0=0 := by simp [H]
      simpa [H0] using integral_Ioi_of_hasDerivAt_of_nonneg
        (a:=0) (Hder 0).continuousAt.continuousWithinAt
        (fun x _ ↦ Hder x) (fun x _ ↦ (exp_pos _).le) Hlim
    have he (y : ℝ) : exp (closedLog y p)=b*(r*exp (b*y))*exp (loss (r*exp (b*y))) := by
      rw [closedLog_zero h hp,exp_add,exp_add,exp_add,exp_log hb,exp_log hr]
      ring
    simp_rw [he]
    have H : (∫ y, exp y * exp (loss (exp y)))=1 := by
      simpa [smul_eq_mul,Hint] using integral_comp_exp (fun t ↦ exp (loss t))
    have e : (∫ y, exp (y+log r)*exp (loss (exp (y+log r)) )) = 1 := by
      rw [integral_add_right_eq_self (μ:=volume) (fun y : ℝ ↦ exp y*exp (loss (exp y))) (log r)]
      exact H
    have E := Measure.integral_comp_mul_left (fun y ↦ exp (y+log r)*exp (loss (exp (y+log r)))) b
    -- linear change of variables
    have hE : (∫ y, exp (b*y+log r)*exp (loss (exp (b*y+log r)) ))=b⁻¹ := by
      simpa [abs_of_pos (inv_pos.mpr hb),e,smul_eq_mul] using E
    rw [show (fun y ↦ b*(r*exp (b*y))*exp (loss (r*exp (b*y)))) =
      (fun y ↦ b*(exp (b*y+log r)*exp (loss (exp (b*y+log r))))) by
      funext y; rw [exp_add,exp_log hr]; ring,integral_const_mul,hE,mul_inv_cancel₀ hb.ne']
  · have hh : 0<p.2.2 := lt_of_le_of_ne hp.2.2 (Ne.symm h)
    simp_rw [closedLog_back hp hh]
    exact logChartDensity_integral hp.1 (inv_pos.mpr hh)

theorem closedLog_integrable {p : Param} (hp : p∈D) : Integrable (fun y ↦ exp (closedLog y p)) :=
  Integrable.of_integral_ne_zero (by rw [closedLog_integral hp]; norm_num)

private theorem logSlope_analytic_zero : AnalyticAt ℝ logSlope (0:ℝ) := by
  have h : AnalyticAt ℝ (fun t : ℝ ↦ log (1+t)) 0 :=
    (analyticAt_const.add analyticAt_id).log (by norm_num)
  have hd : HasDerivAt (fun t : ℝ ↦ log (1+t)) 1 0 := by
    simpa using ((hasDerivAt_id (0:ℝ)).const_add 1).log (by norm_num)
  have he : logSlope = dslope (fun t : ℝ ↦ log (1+t)) 0 := by
    funext t
    by_cases ht : t=0
    · subst t; simp [logSlope,dslope_same,hd.deriv]
    · rw [logSlope,ite_eq_right ht,dslope_of_ne _ ht,slope_def_field]
      simp
  rw [he]
  exact h.dslope 0

@[expose] noncomputable def leftCore (h t : ℝ) : ℝ :=
  -log (1+h*t)+loss (t*logSlope (h*t))

theorem leftCore_zero (h : ℝ) : leftCore h 0=0 := by simp [leftCore,loss]

theorem leftCore_derivative (h : ℝ) : HasDerivAt (leftCore h) (-h) 0 := by
  let u (t : ℝ) := t*logSlope (h*t)
  have hu : HasDerivAt u 1 0 := by
    have h0 : HasDerivAt logSlope (deriv logSlope 0) (h*id 0) := by
      simpa using logSlope_analytic_zero.differentiableAt.hasDerivAt
    have H := h0.comp (0:ℝ) ((hasDerivAt_id (0:ℝ)).const_mul h)
    have H' := ((hasDerivAt_id (0:ℝ)).mul H)
    convert H' using 1
    · rfl
    · simp [logSlope]
  have hu0 : u 0=0 := by simp [u]
  have hl := (((hasDerivAt_id (0:ℝ)).const_mul h).const_add 1).log (by simp)
  unfold leftCore loss
  have H := hl.neg.add ((hu.add_const 1).sub hu.exp)
  convert H using 1
  · funext t; simp [u,Pi.add_apply,Pi.sub_apply]
  · simp [u,logSlope]

theorem closedLog_left {p : Param} (hp : p∈D) (y : ℝ) :
    closedLog y p=log (p.1*p.2.1)+p.1*y+leftCore p.2.2 (p.2.1*exp (p.1*y)) := by
  have ht : 0<p.2.1*exp (p.1*y) := mul_pos hp.2.1 (exp_pos _)
  have hd : 0<1+p.2.2*(p.2.1*exp (p.1*y)) := by
    linarith [mul_nonneg hp.2.2 ht.le]
  unfold closedLog leftCore
  dsimp only
  rw [log_div (mul_pos hp.1 ht).ne' hd.ne',
    show p.1*(p.2.1*exp (p.1*y))=(p.1*p.2.1)*exp (p.1*y) by ring,
    log_mul (mul_pos hp.1 hp.2.1).ne' (exp_pos _).ne',log_exp]
  ring

theorem closedLog_left_limit {p : Param} (hp : p∈D) :
    Tendsto (fun y ↦ closedLog y p-p.1*y) atBot (𝓝 (log (p.1*p.2.1))) := by
  have ht : Tendsto (fun y : ℝ ↦ p.2.1*exp (p.1*y)) atBot (𝓝 0) := by
    simpa using (tendsto_exp_atBot.comp (tendsto_id.const_mul_atBot hp.1)).const_mul p.2.1
  have H := (leftCore_derivative p.2.2).continuousAt.tendsto.comp ht
  rw [leftCore_zero] at H
  have H' := H.const_add (log (p.1*p.2.1))
  simp only [add_zero] at H'
  refine H'.congr (fun y ↦ ?_)
  rw [closedLog_left hp]
  simp only [Function.comp_apply]
  ring

/-- The closed chart is identifiable, including the h=0 Gompertz face.
The left log-density slope identifies b, its intercept identifies r,
and the first residual derivative at zero identifies h. -/
theorem closedLog_identifiable {p q : Param} (hp : p∈D) (hq : q∈D)
    (he : ∀ y,closedLog y p=closedLog y q) : p=q := by
  have hP := closedLog_left_limit hp
  have hQ := closedLog_left_limit hq
  have H := hP.sub hQ
  have H' : Tendsto (fun y : ℝ ↦ (q.1-p.1)*y) atBot
      (𝓝 (log (p.1*p.2.1)-log (q.1*q.2.1))) := by
    refine H.congr (fun y ↦ ?_)
    rw [he y]
    ring
  have hb : p.1=q.1 := by
    by_contra! h
    rcases lt_or_gt_of_ne h with h|h
    · exact (not_tendsto_atBot_of_tendsto_nhds H') (tendsto_id.const_mul_atBot (sub_pos.mpr h))
    · exact (not_tendsto_atTop_of_tendsto_nhds H') (tendsto_id.const_mul_atBot_of_neg (sub_neg.mpr h))
  have hr : p.2.1=q.2.1 := by
    have Hq : Tendsto (fun y ↦ closedLog y p-p.1*y) atBot (𝓝 (log (q.1*q.2.1))) := by
      refine hQ.congr (fun y ↦ ?_)
      rw [he y,hb]
    have hl := tendsto_nhds_unique hP Hq
    have hprod := congrArg exp hl
    rw [exp_log (mul_pos hp.1 hp.2.1),exp_log (mul_pos hq.1 hq.2.1),← hb] at hprod
    exact mul_left_cancel₀ hp.1.ne' hprod
  have hcore (t : ℝ) (ht : 0<t) : leftCore p.2.2 t=leftCore q.2.2 t := by
    let y := log (t/p.2.1)/p.1
    have hty : p.2.1*exp (p.1*y)=t := by
      unfold y
      rw [show p.1*(log (t/p.2.1)/p.1)=log (t/p.2.1) by field_simp [hp.1.ne'],
        exp_log (div_pos ht hp.2.1)]
      field_simp [hp.2.1.ne']
    have H := he y
    rw [closedLog_left hp,closedLog_left hq,← hb,← hr,hty] at H
    linarith
  have hdp := (leftCore_derivative p.2.2).tendsto_slope_zero_right
  have hdq := (leftCore_derivative q.2.2).tendsto_slope_zero_right
  have heq : (fun t : ℝ ↦ t⁻¹ • (leftCore p.2.2 (0+t)-leftCore p.2.2 0)) =ᶠ[𝓝[>] (0:ℝ)]
      (fun t : ℝ ↦ t⁻¹ • (leftCore q.2.2 (0+t)-leftCore q.2.2 0)) := by
    filter_upwards [self_mem_nhdsWithin] with t ht
    simp only [zero_add,leftCore_zero,sub_zero,hcore t ht]
  have hh := tendsto_nhds_unique hdp (hdq.congr' heq.symm)
  exact Prod.ext hb (Prod.ext hr (neg_injective hh))

end Asymptotics.PGW
end
