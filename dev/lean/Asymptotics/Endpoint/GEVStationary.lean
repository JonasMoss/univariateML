module

public import Asymptotics.Endpoint.GEVCross
public import Asymptotics.Endpoint.GEVLimit

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Threshold.JumpJoint
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.MeasureTheory.Measure.Real
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Asymptotics.LogLocScale.Weibull
import all Asymptotics.LogLocScale.Weibull
import all Asymptotics.LocScale.Gumbel
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.JoinsGEV
import all UnivariateML.Family.EVGEV

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Logscale chart and its exact inverse on the negative-shape interior. -/
@[expose] noncomputable def logChart (p : Param) : Param :=
  ((chart p).1,Real.log (chart p).2.1,(chart p).2.2)

@[expose] noncomputable def logUnchart (q : Param) : Param :=
  unchart (q.1,Real.exp q.2.1,q.2.2)

theorem unchart_chart {p : Param} (h : p.2.2 ≠ 0) : unchart (chart p) = p := by
  rcases p with ⟨μ,σ,ξ⟩
  simp only [chart,unchart] at *
  congr 1 <;> field_simp <;> ring

theorem logUnchart_logChart {p : Param} (hs : 0 < p.2.1) (hξ : p.2.2 < 0) :
    logUnchart (logChart p) = p := by
  unfold logUnchart logChart
  simp only
  have hscale : 0 < (chart p).2.1 := div_pos_of_neg_of_neg (neg_neg_of_pos hs) hξ
  rw [Real.exp_log hscale]
  exact unchart_chart hξ.ne

theorem logUnchart_mem {q : Param} (hβ : 1 < q.2.2) : logUnchart q ∈ fitDomain := by
  refine ⟨div_pos (Real.exp_pos _) (by linarith),?_ ,?_⟩
  · change -1 ≤ -1/q.2.2
    apply (le_div_iff₀ (by linarith : 0 < q.2.2)).mpr
    linarith
  · change -1/q.2.2 ≤ 1
    apply (div_le_iff₀ (by linarith : 0 < q.2.2)).mpr
    linarith

theorem logUnchart_density {d : ℝ} {q : Param} (hβ : 1 < q.2.2) :
    density d (logUnchart q) = distanceDensity (Real.exp q.2.1) q.2.2 (q.1+d) := by
  by_cases hf : 0 < q.1+d
  · exact density_chart (Real.exp_pos _) hβ hf
  · have hβ0 : q.2.2 ≠ 0 := by linarith
    have hb : 1 + (-1/q.2.2)*((-d-(q.1-Real.exp q.2.1))/(Real.exp q.2.1/q.2.2)) =
        (Real.exp q.2.1)⁻¹*(q.1+d) := by
      field_simp [hβ0,Real.exp_ne_zero]
      ring
    unfold logUnchart density unchart distanceDensity
    dsimp only
    rw [ite_eq_right (show -1/q.2.2 ≠ 0 by positivity),hb,ite_eq_right (not_lt.mpr
      (mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr (Real.exp_pos _).le) (le_of_not_gt hf))),
      ite_eq_right (show ¬(-1/q.2.2 = -1 ∧ (Real.exp q.2.1)⁻¹*(q.1+d)=0) from by
        intro h
        have hh := (div_eq_iff hβ0).mp h.1
        linarith),ite_eq_right hf]

theorem localLog_eq_log_density {d : ℝ} {q : Param} (hβ : 1 < q.2.2) (hf : 0 < q.1+d) :
    localLog d q = Real.log (density d (logUnchart q)) := by
  rw [logUnchart_density hβ, log_distanceDensity (Real.exp_pos _) hβ hf]
  rfl

theorem local_density_pos {d : ℝ} {q : Param} (hβ : 1 < q.2.2) (hf : 0 < q.1+d) :
    0 < density d (logUnchart q) := by
  rw [logUnchart_density hβ,distanceDensity,ite_eq_left hf]
  unfold coefficient
  positivity

/-- The true likelihood is strictly positive, so any exact global fit in
the negative-shape interior must be feasible. -/
theorem global_fit_feasible {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    {n : ℕ} (d : ℕ → ℝ) (hd : ∀ i < n, 0 < d i) (p : Param)
    (hp : p ∈ fitDomain) (hξ : p.2.2 < 0) (hβ : 1 < (logChart p).2.2)
    (hm : IsMaxOn (fitLikelihood (fun i : Fin n ↦ d i)) fitDomain p) :
    ∀ i < n, 0 < (logChart p).1+d i := by
  have htruth : 0 < fitLikelihood (fun i : Fin n ↦ d i) (unchart (0,a,α)) := by
    refine Finset.prod_pos fun i _ ↦ ?_
    rw [density_chart ha hα (by simpa using hd i i.isLt),zero_add,distanceDensity,ite_eq_left (hd i i.isLt)]
    unfold coefficient
    exact mul_pos (mul_pos (mul_pos (Real.rpow_pos_of_pos (inv_pos.mpr ha) _) (by linarith)) (Real.rpow_pos_of_pos (hd i i.isLt) _)) (Real.exp_pos _)
  have hpos := htruth.trans_le (hm (truth_mem ha hα))
  intro i hi
  by_contra! hf
  have hzero : density (d i) p = 0 := by
    rw [← logUnchart_logChart hp.1 hξ,logUnchart_density hβ,distanceDensity,ite_eq_right (not_lt.mpr hf)]
  exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ (⟨i,hi⟩ : Fin n)) hzero)

/-- Log likelihood comparison with every feasible interior-chart point. -/
theorem global_fit_log_compare {n : ℕ} (d : ℕ → ℝ) (p q : Param)
    (hp : p ∈ fitDomain) (hξ : p.2.2 < 0) (hβp : 1 < (logChart p).2.2)
    (hfp : ∀ i < n, 0 < (logChart p).1+d i)
    (hβq : 1 < q.2.2) (hfq : ∀ i < n, 0 < q.1+d i)
    (hm : IsMaxOn (fitLikelihood (fun i : Fin n ↦ d i)) fitDomain p) :
    (∑ i ∈ Finset.range n,localLog (d i) q) ≤ ∑ i ∈ Finset.range n,localLog (d i) (logChart p) := by
  have he : logUnchart (logChart p) = p := logUnchart_logChart hp.1 hξ
  have hp' (i : Fin n) : 0 < density (d i) p := he ▸ local_density_pos hβp (hfp i i.isLt)
  have hq' (i : Fin n) : 0 < density (d i) (logUnchart q) := local_density_pos hβq (hfq i i.isLt)
  have h := Real.strictMonoOn_log.monotoneOn (Finset.prod_pos fun i _ ↦ hq' i)
    (Finset.prod_pos fun i _ ↦ hp' i) (hm (logUnchart_mem hβq))
  unfold fitLikelihood at h
  rw [Real.log_prod (fun i _ ↦ (hq' i).ne'),Real.log_prod (fun i _ ↦ (hp' i).ne')] at h
  rw [← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
  simp_rw [localLog_eq_log_density hβq (hfq _ (Fin.isLt _)),localLog_eq_log_density hβp (hfp _ (Fin.isLt _)),he]
  exact h

/-- Exact endpoint oracle has positive shifted distances and vanishing score. -/
theorem endpoint_oracle_stationary {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    {n : ℕ} (hn : 0 < n) (d : ℕ → ℝ) (hd : ∀ i < n, 0 < d i)
    {b : ℝ} (hb : IsMaxOn (fun e ↦ ∏ i : Fin n,distanceDensity a α (e+d i)) univ b) :
    (∀ i < n, 0 < b+d i) ∧
      (∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,Real.log a,α)) = 0 := by
  let F : Set ℝ := {e | ∀ i : Fin n, 0 < e+d i}
  have hFopen : IsOpen F := by
    rw [show F = ⋂ i : Fin n, {e : ℝ | 0 < e+d i} by ext e; simp [F]]
    exact isOpen_iInter_of_finite fun i ↦ isOpen_lt continuous_const (continuous_id.add continuous_const)
  have hp (e : ℝ) (he : e ∈ F) (i : Fin n) : 0 < distanceDensity a α (e+d i) := by
    rw [distanceDensity,ite_eq_left (he i)]
    unfold coefficient
    exact mul_pos (mul_pos (mul_pos (Real.rpow_pos_of_pos (inv_pos.mpr ha) _) (by linarith))
      (Real.rpow_pos_of_pos (he i) _)) (Real.exp_pos _)
  have h0 : (0:ℝ) ∈ F := fun i ↦ by simpa using hd i i.isLt
  have hpos := (Finset.prod_pos fun i _ ↦ hp 0 h0 i).trans_le (hb (mem_univ 0))
  have hfb : b ∈ F := by
    intro i
    by_contra! h
    have hh : distanceDensity a α (b+d i) = 0 := by simp [distanceDensity,not_lt.mpr h]
    exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hh)
  refine ⟨fun i hi ↦ hfb ⟨i,hi⟩,?_⟩
  let q : Param := (b,Real.log a,α)
  let p : Param := (1,0,0)
  let L (t : ℝ) := ∑ i : Fin n,localLog (d i) (b+t,Real.log a,α)
  have hloc : IsLocalMax L 0 := by
    have hnear : ∀ᶠ t : ℝ in 𝓝 0, b+t ∈ F :=
      (continuous_const.add continuous_id).continuousAt.eventually (by simpa using hFopen.mem_nhds hfb)
    filter_upwards [hnear] with t ht
    have h := Real.strictMonoOn_log.monotoneOn (Finset.prod_pos fun i _ ↦ hp (b+t) ht i)
      (Finset.prod_pos fun i _ ↦ hp b hfb i) (hb (mem_univ (b+t)))
    rw [Real.log_prod (fun i _ ↦ (hp (b+t) ht i).ne'),Real.log_prod (fun i _ ↦ (hp b hfb i).ne')] at h
    simp only [L,localLog,Real.exp_log ha,add_zero]
    simpa only [log_distanceDensity ha hα (ht _),log_distanceDensity ha hα (hfb _)] using h
  have hder : HasDerivAt L (∑ i : Fin n,lineScore (d i) q p 0) 0 := by
    apply HasDerivAt.fun_sum
    intro i _
    have h := lineScore_deriv (d:=d i) (q:=q) (p:=p) (t:=0)
      (by simpa [q,p] using hfb i) (by simp [q,p]; linarith)
    simpa only [q,p,Prod.fst,Prod.snd,mul_one,mul_zero,add_zero] using h
  have hz := hloc.hasDerivAt_eq_zero hder
  have heq (i : Fin n) : lineScore (d i) q p 0 = endpointScoreLog (d i) q := by
    rw [lineScore_zero]
    simp [p,nuisanceScoreLog]
  simp_rw [heq] at hz
  rw [← Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ endpointScoreLog (d i) q)]
  exact hz

/-- Exact nuisance oracle (when interior) has zero score in every nuisance direction. -/
theorem nuisance_oracle_stationary {n : ℕ} (d : ℕ → ℝ) (hd : ∀ i < n, 0 < d i)
    {v : ℝ × ℝ} (hv1 : 0 < v.1) (hv2 : 1 < v.2)
    (hv : IsMaxOn (fun p : ℝ × ℝ ↦ ∏ i : Fin n,distanceDensity p.1 p.2 (d i))
      {p | 0 < p.1 ∧ 1 ≤ p.2} v) (y z : ℝ) :
    ∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (0,Real.log v.1,v.2) y z = 0 := by
  let q : Param := (0,Real.log v.1,v.2)
  let p : Param := (0,y,z)
  let L (t : ℝ) := ∑ i : Fin n,localLog (d i) (0,Real.log v.1+t*y,v.2+t*z)
  have hnear : ∀ᶠ t : ℝ in 𝓝 0, 1 < v.2+t*z := by
    have hc : ContinuousAt (fun t : ℝ ↦ v.2+t*z) 0 := by fun_prop
    apply hc.eventually
    exact Ioi_mem_nhds (show 1 < v.2+0*z by simpa using hv2)
  have hpos {a β : ℝ} (ha : 0 < a) (hβ : 1 < β) (i : Fin n) : 0 < distanceDensity a β (d i) := by
    rw [distanceDensity,ite_eq_left (hd i i.isLt)]
    unfold coefficient
    exact mul_pos (mul_pos (mul_pos (Real.rpow_pos_of_pos (inv_pos.mpr ha) _) (by linarith))
      (Real.rpow_pos_of_pos (hd i i.isLt) _)) (Real.exp_pos _)
  have hloc : IsLocalMax L 0 := by
    filter_upwards [hnear] with t ht
    let a := Real.exp (Real.log v.1+t*y)
    let β := v.2+t*z
    have ha : 0 < a := Real.exp_pos _
    have hβ : 1 < β := ht
    have h := Real.strictMonoOn_log.monotoneOn
      (Finset.prod_pos fun i _ ↦ hpos ha hβ i)
      (Finset.prod_pos fun i _ ↦ hpos hv1 hv2 i)
      (hv (a:=(a,β)) ⟨ha,hβ.le⟩)
    rw [Real.log_prod (fun i _ ↦ (hpos ha hβ i).ne'),Real.log_prod (fun i _ ↦ (hpos hv1 hv2 i).ne')] at h
    have he {a β : ℝ} (ha : 0 < a) (hβ : 1 < β) (i : Fin n) :
        Real.log (distanceDensity a β (d i)) = endpointLog (d i) (0,a,β) := by
      simpa only [zero_add] using log_distanceDensity (e:=0) (d:=d i) ha hβ (by simpa using hd i i.isLt)
    simp_rw [he ha hβ,he hv1 hv2] at h
    simpa only [L,localLog,zero_mul,add_zero,Real.exp_log hv1,a,β] using h
  have hder : HasDerivAt L (∑ i : Fin n,lineScore (d i) q p 0) 0 := by
    apply HasDerivAt.fun_sum
    intro i _
    have h := lineScore_deriv (d:=d i) (q:=q) (p:=p) (t:=0)
      (by simpa [q,p] using hd i i.isLt) (by simp [q,p]; linarith)
    simpa only [q,p,Prod.fst,Prod.snd,mul_zero,add_zero] using h
  have hz := hloc.hasDerivAt_eq_zero hder
  have heq (i : Fin n) : lineScore (d i) q p 0 = nuisanceScoreLog (d i) q y z := by
    rw [lineScore_zero]
    simp [p]
  simp_rw [heq] at hz
  rw [← Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ nuisanceScoreLog (d i) q y z)]
  exact hz


end Asymptotics.Endpoint.GEV

end
