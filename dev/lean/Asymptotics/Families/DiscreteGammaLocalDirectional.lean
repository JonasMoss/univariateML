module

public import Asymptotics.Families.DiscreteGammaMomentContinuity
public import Asymptotics.Families.DiscreteGammaCurvatureBound
public import Asymptotics.Families.DiscreteGammaDirectionScore
public import Asymptotics.Families.DiscreteGammaSeparation
import all Asymptotics.Families.DiscreteGammaDirectional
import all Asymptotics.Families.Gamma
import all Asymptotics.Families.DiscreteGammaRegular
import all UnivariateML.Family.AllFreeDGamma

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.DiscreteGamma

open UnivariateML.Discrete3DGamma

@[expose] noncomputable def directionalH (k : ℕ) (q h : Param) : ℝ :=
  iteratedDeriv 2 (fun t : ℝ ↦ jointLog k (q+t • h)) 0

theorem directionalH_eq {p h : Param} (hp : p ∈ jointDomain) (k : ℕ) :
    directionalH k p h =
      (∫ x in physicalCell k,(Asymptotics.Gamma.directionStatistic h x)^2
        ∂gammaMeasure p.1 p.2)/cellProb p.1 p.2 k -
      ((∫ x in physicalCell k,Asymptotics.Gamma.directionStatistic h x
        ∂gammaMeasure p.1 p.2)/cellProb p.1 p.2 k)^2 -
      Var[Asymptotics.Gamma.directionStatistic h;gammaMeasure p.1 p.2] := by
  let ν := gammaMeasure p.1 p.2
  let ρ := ν.restrict (physicalCell k)
  let T := Asymptotics.Gamma.directionStatistic h
  let m := (∫ x,T x ∂ρ)/ρ.real univ
  let := isProbabilityMeasure_gammaMeasure hp.1 hp.2
  have hi := (Asymptotics.Gamma.directional_partition_moments hp h).1
  have hmass : ρ.real univ=cellProb p.1 p.2 k := by
    unfold ρ
    rw [measureReal_def,Measure.restrict_apply MeasurableSet.univ,univ_inter,physicalCell_mass hp,
      ENNReal.toReal_ofReal (UnivariateML.AllFreeDGamma.cell_positive hp.1 hp.2 k).le]
  have hpos : 0<ρ.real univ := hmass.symm ▸ UnivariateML.AllFreeDGamma.cell_positive hp.1 hp.2 k
  have H := (cell_directional_moments (p:=p) (h:=h) hp k).2
  change directionalH k p h=(∫ x,(T x-m)^2 ∂ρ)/ρ.real univ-Var[T;ν] at H
  rw [H]
  have heq : (fun x ↦ (T x-m)^2)=fun x ↦ T x^2-(2*m)*T x+m^2 := by funext x; ring
  have hA : (∫ x,T x^2-(2*m)*T x+m^2 ∂ρ)=
      (∫ x,T x^2-(2*m)*T x ∂ρ)+∫ _ : ℝ,m^2 ∂ρ :=
    integral_add (μ:=ρ) (hi.integrable_sq.sub ((hi.integrable (by norm_num)).const_mul _)).integrableOn
      (integrable_const _)
  have hB : (∫ x,T x^2-(2*m)*T x ∂ρ)=
      (∫ x,T x^2 ∂ρ)-(∫ x,(2*m)*T x ∂ρ) :=
    integral_sub (μ:=ρ) hi.integrable_sq.integrableOn ((hi.integrable (by norm_num)).const_mul _).integrableOn
  rw [heq,hA,hB,integral_const_mul,integral_const,smul_eq_mul]
  change _ = (∫ x,T x^2 ∂ρ)/cellProb p.1 p.2 k-((∫ x,T x ∂ρ)/cellProb p.1 p.2 k)^2-Var[T;ν]
  rw [← hmass]
  unfold m
  field_simp [hpos.ne']
  ring

theorem directionalVariance_continuousAt {p h : Param} (hp : p ∈ jointDomain) :
    ContinuousAt (fun v : Param × Param ↦
      Var[Asymptotics.Gamma.directionStatistic v.2;gammaMeasure v.1.1 v.1.2]) (p,h) := by
  have H := directional_raw_joint_continuousAt (p:=p) (h:=h) hp MeasurableSet.univ
  simp only [Measure.restrict_univ] at H
  have hc := H.2.sub (H.1.pow 2)
  apply hc.congr_of_eventuallyEq
  have ho : IsOpen jointDomain := isOpen_Ioi.prod isOpen_Ioi
  filter_upwards [continuous_fst.continuousAt (ho.mem_nhds hp)] with v hv
  let := isProbabilityMeasure_gammaMeasure hv.1 hv.2
  have hi := (Asymptotics.Gamma.directional_partition_moments hv v.2).1
  rw [variance_eq_sub hi]
  rfl

/-- The directional Hessian is jointly continuous on the physical interior.
This is stronger than mere linewise twice differentiability. -/
theorem directionalH_continuousAt {p h : Param} (hp : p ∈ jointDomain) (k : ℕ) :
    ContinuousAt (fun v : Param × Param ↦ directionalH k v.1 v.2) (p,h) := by
  have H := directional_raw_joint_continuousAt (p:=p) (h:=h) hp
    (show MeasurableSet (physicalCell k) from measurableSet_Ioc)
  have hmass : ContinuousAt (fun v : Param × Param ↦ cellProb v.1.1 v.1.2 k) (p,h) := by
    have h0 := jointLog_continuousOn k
    have ho : IsOpen jointDomain := isOpen_Ioi.prod isOpen_Ioi
    have h1 : ContinuousAt (fun q : Param ↦ Real.exp (jointLog k q)) p :=
      Real.continuous_exp.continuousAt.comp (h0.continuousAt (ho.mem_nhds hp))
    have h2 : ContinuousAt (fun q : Param ↦ cellProb q.1 q.2 k) p := by
      apply h1.congr_of_eventuallyEq
      filter_upwards [ho.mem_nhds hp] with q hq
      exact (Real.exp_log (UnivariateML.AllFreeDGamma.cell_positive hq.1 hq.2 k)).symm
    exact ContinuousAt.comp (g:=fun q : Param ↦ cellProb q.1 q.2 k) (f:=Prod.fst)
      h2 (continuous_fst.continuousAt (x:=(p,h)))
  have hnon : cellProb p.1 p.2 k ≠ 0 := (UnivariateML.AllFreeDGamma.cell_positive hp.1 hp.2 k).ne'
  have hC := (H.2.div hmass hnon).sub ((H.1.div hmass hnon).pow 2)
  have hV := directionalVariance_continuousAt (h:=h) hp
  apply (hC.sub hV).congr_of_eventuallyEq
  have ho : IsOpen jointDomain := isOpen_Ioi.prod isOpen_Ioi
  filter_upwards [continuous_fst.continuousAt (ho.mem_nhds hp)] with v hv
  exact directionalH_eq hv k

/-- Directional Hessian scales quadratically with the parameter direction. -/
theorem directionalH_smul {p h : Param} (hp : p ∈ jointDomain) (k : ℕ) (c : ℝ) :
    directionalH k p (c • h)=c^2*directionalH k p h := by
  have he : Asymptotics.Gamma.directionStatistic (c • h) =
      fun x ↦ c*Asymptotics.Gamma.directionStatistic h x := by
    funext x
    unfold Asymptotics.Gamma.directionStatistic
    simp [smul_eq_mul]
    ring
  rw [directionalH_eq hp k,directionalH_eq hp k,he]
  simp only [mul_pow,integral_const_mul,variance_const_mul]
  ring

/-- Analyticity along all parameter lines, at each interior point.
The cell cgf provides the local analytic representation even at count zero. -/
theorem jointLog_line_analyticAt {p h : Param} (hp : p ∈ jointDomain) (k : ℕ) :
    AnalyticAt ℝ (fun t : ℝ ↦ jointLog k (p+t • h)) 0 := by
  have hi := cell_exp_interior (p:=p) (h:=h) hp k
  have hc := cell_cgf_eventuallyEq (p:=p) (h:=h) hp k
  have ha := Asymptotics.Gamma.analyticAt_partition_line (p:=p) (h:=h)
    (t:=0) (by simpa only [zero_smul,add_zero] using (show p ∈ UnivariateML.Gamma.domain from hp))
  have hA := (analyticAt_cgf hi).sub (ha.sub
    (analyticAt_const (v:=Asymptotics.Gamma.logPartition p)))
  apply hA.congr
  filter_upwards [hc] with t ht
  change cgf (Asymptotics.Gamma.directionStatistic h) ((gammaMeasure p.1 p.2).restrict (physicalCell k)) t-(Asymptotics.Gamma.logPartition (p+t • h)-Asymptotics.Gamma.logPartition p)=jointLog k (p+t • h)
  linarith

theorem jointLog_line_analyticAt_of_mem {p h : Param} {t : ℝ}
    (ht : p+t • h ∈ jointDomain) (k : ℕ) :
    AnalyticAt ℝ (fun u : ℝ ↦ jointLog k (p+u • h)) t := by
  have hA := jointLog_line_analyticAt (p:=p+t • h) (h:=h) ht k
  have he : (fun u : ℝ ↦ jointLog k (p+u • h)) =
      fun u ↦ jointLog k ((p+t • h)+(u-t) • h) := by
    funext u
    rw [sub_smul]
    congr 1
    abel
  rw [he]
  exact hA.comp_of_eq (g:=fun u : ℝ ↦ jointLog k ((p+t • h)+u • h))
    (f:=fun u ↦ u-t) (analyticAt_id.sub analyticAt_const) (sub_self t)

/-- First derivative of a translated line is its physical directional score. -/
theorem line_derivative_eq {p h : Param} {t : ℝ} (_ht : p+t • h ∈ jointDomain) (k : ℕ) :
    deriv (fun u : ℝ ↦ jointLog k (p+u • h)) t =
      deriv (fun u : ℝ ↦ jointLog k ((p+t • h)+u • h)) 0 := by
  have he : (fun u : ℝ ↦ jointLog k ((p+t • h)+u • h)) =
      fun u ↦ jointLog k (p+(t+u) • h) := by
    funext u
    rw [add_smul,add_assoc]
  rw [he,deriv_comp_const_add (f:=fun u : ℝ ↦ jointLog k (p+u • h)),add_zero]

theorem line_second_eq {p h : Param} {t : ℝ} (k : ℕ) :
    iteratedDeriv 2 (fun u : ℝ ↦ jointLog k (p+u • h)) t =
      directionalH k (p+t • h) h := by
  have he : (fun u : ℝ ↦ jointLog k ((p+t • h)+u • h)) =
      fun u ↦ jointLog k (p+(t+u) • h) := by
    funext u
    rw [add_smul,add_assoc]
  rw [directionalH,he,iteratedDeriv_comp_const_add (f:=fun u : ℝ ↦ jointLog k (p+u • h))]
  simp

end Asymptotics.DiscreteGamma

end
