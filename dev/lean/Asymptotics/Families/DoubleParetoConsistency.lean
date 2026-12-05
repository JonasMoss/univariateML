module

public import Asymptotics.Families.SgedKernelConsistency
public import Asymptotics.Families.DoubleParetoHeld
public import Asymptotics.Inference.Variance

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.DoubleParetoMoving

/-- Log-observation model in rate, rate, log-kink coordinates. -/
abbrev Parameter := ℝ × ℝ × ℝ
def domain : Set Parameter := {p | 0<p.1 ∧ 0<p.2.1}
noncomputable def rates (p : Parameter) : DoubleParetoHeld.Parameter :=
  WithLp.toLp 2 ![p.1,p.2.1]
noncomputable def logDensity (x : ℝ) (p : Parameter) :=
  DoubleParetoHeld.logDensity (x-p.2.2) (rates p)
noncomputable def law (p : Parameter) :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (exp (logDensity x p)))

/-- The fitted asymmetric Laplace kernel has fixed power one. -/
noncomputable def chart (p : Parameter) : SgedKernel.Parameter :=
  (1,p.2.2,p.1⁻¹,p.2.1⁻¹)

noncomputable def report (q : SgedKernel.Parameter) : Parameter :=
  (q.2.2.1⁻¹,q.2.2.2⁻¹,q.2.1)

theorem report_chart (p : Parameter) : report (chart p)=p := by
  simp [report,chart]

theorem chart_domain {p : Parameter} (hp : p∈domain) : chart p∈SgedKernel.domain :=
  ⟨le_rfl,inv_pos.mpr hp.1,inv_pos.mpr hp.2⟩

theorem chart_measurable : Measurable chart := by unfold chart; fun_prop

theorem report_continuousAt {p : Parameter} (hp : p∈domain) :
    ContinuousAt report (chart p) := by
  have h1 : (chart p).2.2.1 ≠ 0 := inv_ne_zero hp.1.ne'
  have h2 : (chart p).2.2.2 ≠ 0 := inv_ne_zero hp.2.ne'
  exact (((continuous_fst.comp (continuous_snd.comp continuous_snd)).continuousAt.inv₀ h1)).prodMk
    (((continuous_snd.comp (continuous_snd.comp continuous_snd)).continuousAt.inv₀ h2).prodMk
      (continuous_fst.comp continuous_snd).continuousAt)

theorem logDensity_eq {p : Parameter} (hp : p∈domain) (x : ℝ) :
    logDensity x p=SgedKernel.logDensity x (chart p) := by
  have ha := hp.1
  have hb := hp.2
  have hsum : 0<p.1+p.2.1 := add_pos ha hb
  have h : p.1⁻¹+p.2.1⁻¹=(p.1*p.2.1/(p.1+p.2.1))⁻¹ := by field_simp; ring
  unfold logDensity DoubleParetoHeld.logDensity UnivariateML.DoublePareto.objective
    SgedKernel.logDensity SgedKernel.loss SgedKernel.width chart rates
  change log (p.1*p.2.1/(p.1+p.2.1))-p.1*max (-(x-p.2.2)) 0-p.2.1*max (x-p.2.2) 0 =
    -log (p.1⁻¹+p.2.1⁻¹)-log (Gamma (1+1/1))-
      ((max (p.2.2-x) 0/p.1⁻¹)^ (1:ℝ)+(max (x-p.2.2) 0/p.2.1⁻¹)^ (1:ℝ))
  rw [h,log_inv,neg_neg,neg_sub]
  norm_num [Gamma_nat_eq_factorial,div_inv_eq_mul]
  ring

theorem law_eq {p : Parameter} (hp : p∈domain) : law p=SgedKernel.law (chart p) := by
  unfold law SgedKernel.law SgedKernel.density
  simp_rw [logDensity_eq hp]

theorem probability {p : Parameter} (hp : p∈domain) : IsProbabilityMeasure (law p) := by
  rw [law_eq hp]
  exact SgedKernel.probability (chart_domain hp)

/-- All moving-kink rate regimes inherit the kernel confinement and compact
Wald separation. A fit need only compete with the true point in its own
held subset of the domain. -/
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p∈domain) (sample : IIDSample P (law p))
    {D : Set Parameter} (hD : D⊆domain) (hpD : p∈D)
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity D m) :
    Consistent P m.estimate p := by
  let s : IIDSample P (SgedKernel.law (chart p)) :=
    ⟨sample.obs,sample.independent,fun i ↦ law_eq hp ▸ sample.law i⟩
  let mq : EstimatorSequence Ω SgedKernel.Parameter :=
    ⟨fun n ↦ chart ∘ m.estimate n,fun n ↦ chart_measurable.comp (m.measurable_estimate n)⟩
  have hfit : Tendsto (fun n ↦ P {ω | ¬ (mq.estimate n ω∈SgedKernel.domain ∧
      meanGap s SgedKernel.logDensity (chart p) n ω (mq.estimate n ω)≤0)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw hgood
    apply hw
    refine ⟨chart_domain (hD hgood.1),?_⟩
    have h := hgood.2 hpD
    change sampleLogLikelihood sample logDensity n ω p ≤
      sampleLogLikelihood sample logDensity n ω (m.estimate n ω) at h
    have hEq (q : Parameter) (hq : q∈domain) :
        sampleLogLikelihood sample logDensity n ω q =
          sampleLogLikelihood s SgedKernel.logDensity n ω (chart q) := by
      exact Finset.sum_congr rfl fun i _ ↦ logDensity_eq hq _
    rw [hEq p hp,hEq _ (hD hgood.1)] at h
    apply sub_nonpos.mpr
    exact mul_le_mul_of_nonneg_left h (by positivity : 0≤(n:ℝ)⁻¹)
  have hc := SgedKernel.consistent_near_maximizers (chart_domain hp) s mq
    (slack := fun _ _ ↦ 0) (by
      rw [tendstoInMeasure_iff_dist]
      intro ε hε
      simp [not_le.mpr hε]) hfit
  have h := consistent_map hc (report_continuousAt hp)
  simpa [Consistent,mq,Function.comp_def,report_chart] using h

end Asymptotics.DoubleParetoMoving
end
