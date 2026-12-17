module

public import Asymptotics.Families.NIGSideBase
public import Asymptotics.Families.NIGScore
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Analysis.Calculus.FDeriv.CompCLM
import Mathlib.Analysis.InnerProductSpace.Dual
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

/-!
# Regular score on the positive skew-Cauchy side

At fixed side coordinates the score differs by a constant vector from the
pullback of the score at a symmetric interior NIG law. This gives full rank
without assuming any moments for the data.

## Deviations

Only derivatives tangent to the side occur here. No differentiability in
the gap is asserted.
-/

set_option linter.style.header false

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace
open UnivariateML.NIG2Escape UnivariateML.NIGExponent UnivariateML.NIGCollapse
open UnivariateML.NIGBessel
open UnivariateML.NIG3BesselAnalytic

namespace Asymptotics.NIGSide

open NIGDistinctEscape (besselRatio log_scaled_deriv nigLog)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

noncomputable def Y (x : ℝ) (p : V) := x-p 2
noncomputable def Q (x : ℝ) (p : V) := q (p 1) (Y x p)

theorem alpha_pos {p : V} (hp : p ∈ domain) : 0<p 0 := hp.1
theorem delta_pos {p : V} (hp : p ∈ domain) : 0<p 1 := hp.2
theorem Q_pos {p : V} (hp : p ∈ domain) (x : ℝ) : 0<Q x p := by
  unfold Q q
  have hd := delta_pos hp
  positivity

noncomputable def reportedLog (x : ℝ) (p : V) := nigLog x (point p 0)

noncomputable def coreSlope (x : ℝ) (p : V) :=
  p 0*(besselRatio (p 0*Q x p)-1)-2/Q x p

noncomputable def reportedScore (x : ℝ) (p : V) : V :=
  WithLp.toLp 2 ![
    Y x p-Q x p+Q x p*besselRatio (p 0*Q x p),
    1/p 1+p 1/Q x p*coreSlope x p,
    -(Y x p/Q x p)*coreSlope x p-p 0]

theorem reportedLog_formula {p : V} (hp : p ∈ domain) (x : ℝ) :
    reportedLog x p=log (p 1)-log π-2*log (Q x p)+log (scaled (p 0*Q x p))-
      p 0*Q x p+p 0*Y x p := by
  have hQ := Q_pos hp x
  have hd := delta_pos hp
  have ha := alpha_pos hp
  have hs := zero_lt_one.trans_le (scaled_small_bounds (mul_pos ha hQ).le).1
  change log (density (p 0+0) (p 0) (p 1) (Y x p))=_
  rw [add_zero]
  unfold density prefactor exponent
  simp only [sub_self,sqrt_zero,mul_zero,sub_zero]
  change log (p 1*scaled (p 0*Q x p)/(π*(Q x p)^2)*exp (-(p 0*Q x p-p 0*Y x p)))=_
  rw [log_mul (by positivity) (exp_pos _).ne',log_exp,
    log_div (by positivity : p 1*scaled (p 0*Q x p)≠0) (by positivity : π*(Q x p)^2≠0),
    log_mul hd.ne' hs.ne',log_mul pi_ne_zero (pow_ne_zero _ hQ.ne'),log_pow]
  ring

theorem reportedLog_deriv {p : V} (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (reportedLog x) (innerSL ℝ (reportedScore x p)) p := by
  have ha := alpha_pos hp
  have hd := delta_pos hp
  have hQ := Q_pos hp x
  have h0 := (pr 0).hasFDerivAt (x:=p)
  have h1 := (pr 1).hasFDerivAt (x:=p)
  have h2 := (pr 2).hasFDerivAt (x:=p)
  have hY := h2.const_sub x
  have hQ' := ((h1.pow 2).add (hY.pow 2)).sqrt (show (p 1)^2+(x-p 2)^2≠0 by positivity)
  have hZ := h0.mul hQ'
  have hB := (log_scaled_deriv (mul_pos ha hQ)).comp_hasFDerivAt p hZ
  have H := ((((((h1.log hd.ne').sub_const (log π)).sub
    ((hQ'.log hQ.ne').const_mul 2)).add hB).sub hZ).add (h0.mul hY))
  have he : reportedLog x =ᶠ[𝓝 p] fun p ↦ log (p 1)-log π-2*log (Q x p)+log (scaled (p 0*Q x p))-
      p 0*Q x p+p 0*Y x p := by
    filter_upwards [domain_open.mem_nhds hp] with w hw
    exact reportedLog_formula hw x
  refine (H.congr_of_eventuallyEq he).congr_fderiv ?_
  ext v
  simp [reportedScore,coreSlope,PiLp.inner_apply,Fin.sum_univ_three,Q,Y,q]
  field_simp [hd.ne',show √((p 1)^2+(x-p 2)^2)≠0 from hQ.ne']
  ring

/-- The radial terms can be tested at the symmetric interior law with the
same shape and scale. The two additional terms in the score are constant
in the data after duplicating the first direction. -/
theorem reportedScore_independent {p : V} (hp : p ∈ domain) (v : V)
    (h : ∃ c : ℝ, ∀ x, ⟪reportedScore x p, v⟫_ℝ = c) : v = 0 := by
  obtain ⟨c,hc⟩ := h
  let r : NIGDistinctEscape.V := WithLp.toLp 2 ![p 0,0,p 1,p 2]
  let w : NIGDistinctEscape.V := WithLp.toLp 2 ![v 0,v 0,v 1,v 2]
  have hr : r∈NIGDistinctEscape.regularDomain :=
    ⟨hp.2,show |(0:ℝ)|<p 0 by simpa using alpha_pos hp⟩
  have hw : w=0 := by
    apply NIGDistinctEscape.reportedScore_independent hr
    refine ⟨c+v 0*(p 1*p 0/NIGDistinctEscape.G r)+v 1*NIGDistinctEscape.G r+v 2*p 0,?_⟩
    intro x
    rw [← hc x]
    simp [NIGDistinctEscape.reportedScore,reportedScore,PiLp.inner_apply,
      Fin.sum_univ_three,Fin.sum_univ_four,NIGDistinctEscape.coreSlope,
      NIGDistinctEscape.Q,NIGDistinctEscape.Y,Q,Y,coreSlope,r,w]
    ring
  ext i
  fin_cases i
  · exact congrArg (fun u : NIGDistinctEscape.V ↦ u 0) hw
  · exact congrArg (fun u : NIGDistinctEscape.V ↦ u 2) hw
  · exact congrArg (fun u : NIGDistinctEscape.V ↦ u 3) hw

abbrev W := V × ℝ
local notation "inl" => ContinuousLinearMap.inl ℝ V ℝ

def jointDomain : Set W := Prod.fst ⁻¹' domain
theorem jointDomain_open : IsOpen jointDomain := domain_open.preimage continuous_fst
noncomputable def jointLog (w : W) := reportedLog w.2 w.1

private theorem sqrt_analyticAt {x : ℝ} (hx : 0 < x) : AnalyticAt ℝ sqrt x := by
  have h := ((analyticAt_log hx).fun_mul (analyticAt_const (v := (1/2:ℝ)))).rexp'
  apply h.congr
  filter_upwards [Ioi_mem_nhds hx] with t ht
  rw [sqrt_eq_rpow, rpow_def_of_pos ht]

theorem jointLog_smooth : ContDiffOn ℝ 2 jointLog jointDomain := by
  suffices h : AnalyticOnNhd ℝ jointLog jointDomain from
    h.contDiffOn jointDomain_open.uniqueDiffOn
  intro v hv
  have ha := alpha_pos (p:=v.1) hv
  have hd := delta_pos (p:=v.1) hv
  have hc (i : Fin 3) : AnalyticAt ℝ (fun z : W ↦ z.1 i) v :=
    ((pr i).comp (ContinuousLinearMap.fst ℝ V ℝ)).analyticAt v
  have hy : AnalyticAt ℝ (fun z : W ↦ Y z.2 z.1) v :=
    analyticAt_snd.fun_sub (hc 2)
  have hQ : AnalyticAt ℝ (fun z : W ↦ Q z.2 z.1) v :=
    (sqrt_analyticAt (by positivity : 0 < (v.1 1)^2+(v.2-v.1 2)^2)).fun_comp (x := v)
      (((hc 1).fun_pow 2).fun_add (hy.fun_pow 2))
  have hQp := Q_pos (p:=v.1) hv v.2
  have hz := mul_pos ha hQp
  have hS := (scaled_analyticAt hz).fun_comp (x := v) ((hc 0).fun_mul hQ)
  have hs := zero_lt_one.trans_le (scaled_small_bounds hz.le).1
  have h := ((((((analyticAt_log hd).fun_comp (x := v) (hc 1)).fun_sub
    (analyticAt_const (v := log π))).fun_sub ((analyticAt_const (v := (2:ℝ))).fun_mul
    ((analyticAt_log hQp).fun_comp (x := v) hQ))).fun_add
    ((analyticAt_log hs).fun_comp (x := v) hS)).fun_sub ((hc 0).fun_mul hQ)).fun_add
    ((hc 0).fun_mul hy)
  apply h.congr
  filter_upwards [jointDomain_open.mem_nhds hv] with w hw
  exact (reportedLog_formula (p:=w.1) hw w.2).symm

noncomputable def jointGradient (w : W) : V :=
  (InnerProductSpace.toDual ℝ V).symm ((fderiv ℝ jointLog w).comp inl)

noncomputable def jointHessian (w : W) : V →L[ℝ] V :=
  (fderiv ℝ jointGradient w).comp inl

theorem jointGradient_smooth : ContDiffOn ℝ 1 jointGradient jointDomain := by
  have hd : ContDiffOn ℝ 1 (fderiv ℝ jointLog) jointDomain :=
    jointLog_smooth.fderiv_of_isOpen jointDomain_open (by norm_num)
  exact (InnerProductSpace.toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.comp_contDiffOn
    (hd.clm_comp contDiffOn_const)

theorem jointHessian_continuous : ContinuousOn jointHessian jointDomain :=
  (jointGradient_smooth.continuousOn_fderiv_of_isOpen jointDomain_open (by norm_num)).clm_comp
    continuousOn_const

theorem jointGradient_eq {p : V} (hp : p ∈ domain) (x : ℝ) :
    jointGradient (p,x)=reportedScore x p := by
  have hmem : (p,x)∈jointDomain := hp
  have hf : HasFDerivAt (fun q : V ↦ (q,x)) inl p :=
    (hasFDerivAt_id p).prodMk (hasFDerivAt_const x p)
  have h := ((jointLog_smooth.differentiableOn (by norm_num) _ hmem).differentiableAt
    (jointDomain_open.mem_nhds hmem)).hasFDerivAt.comp p hf
  have he := h.unique (reportedLog_deriv hp x)
  apply (InnerProductSpace.toDual ℝ V).injective
  change (InnerProductSpace.toDual ℝ V) ((InnerProductSpace.toDual ℝ V).symm
    ((fderiv ℝ jointLog (p,x)).comp inl))=_
  rw [LinearIsometryEquiv.apply_symm_apply]
  exact he

theorem reportedScore_deriv {p : V} (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (reportedScore x) (jointHessian (p,x)) p := by
  have hmem : (p,x)∈jointDomain := hp
  have hf : HasFDerivAt (fun q : V ↦ (q,x)) inl p :=
    (hasFDerivAt_id p).prodMk (hasFDerivAt_const x p)
  have h := ((jointGradient_smooth.differentiableOn (by norm_num) _ hmem).differentiableAt
    (jointDomain_open.mem_nhds hmem)).hasFDerivAt.comp p hf
  apply h.congr_of_eventuallyEq
  filter_upwards [domain_open.mem_nhds hp] with q hq
  exact (jointGradient_eq hq x).symm

noncomputable def score (x : ℝ) (p : V) : V := by
  classical
  exact if p ∈ domain then reportedScore x p else 0

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V := by
  classical
  exact if p ∈ domain then jointHessian (p,x) else 0

theorem log_continuous_data (p : V) : Continuous (fun x ↦ logDensity x p) := by
  by_cases hp : p ∈ domain
  · simpa only [logDensity,ite_eq_left hp,reportedLog,jointLog,Function.comp_def,id_eq] using
      (jointLog_smooth.continuousOn.comp_continuous
        (continuous_const.prodMk continuous_id) (fun x ↦ (show (p,x)∈jointDomain from hp)))
  · simpa [logDensity,hp] using (continuous_const : Continuous (fun _ : ℝ ↦ (0:ℝ)))

theorem score_continuous_data (p : V) : Continuous (fun x ↦ score x p) := by
  by_cases hp : p ∈ domain
  · have H := jointGradient_smooth.continuousOn.comp_continuous
        (continuous_const.prodMk continuous_id) (fun x ↦ (show (p,x)∈jointDomain from hp))
    exact H.congr (fun x ↦ by
      simpa only [score,ite_eq_left hp,Function.comp_def,id_eq] using jointGradient_eq hp x)
  · simpa [score,hp] using (continuous_const : Continuous (fun _ : ℝ ↦ (0:V)))

theorem hessian_continuous_data (p : V) : Continuous (fun x ↦ hessian x p) := by
  by_cases hp : p ∈ domain
  · simpa only [hessian,ite_eq_left hp,Function.comp_def,id_eq] using
      (jointHessian_continuous.comp_continuous
        (continuous_const.prodMk continuous_id) (fun x ↦ (show (p,x)∈jointDomain from hp)))
  · simpa [hessian,hp] using (continuous_const : Continuous (fun _ : ℝ ↦ (0:V→L[ℝ] V)))

theorem hessian_continuous_param (x : ℝ) : ContinuousOn (hessian x) domain := by
  have H := jointHessian_continuous.comp (s:=domain)
    (continuous_id.prodMk continuous_const).continuousOn
    (fun p hp ↦ (show (p,x)∈jointDomain from hp))
  exact H.congr fun p hp ↦ by simp [hessian,hp]

theorem logDensity_deriv {p : V} (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (logDensity x) (innerSL ℝ (score x p)) p := by
  rw [score,ite_eq_left hp]
  apply (reportedLog_deriv hp x).congr_of_eventuallyEq
  filter_upwards [domain_open.mem_nhds hp] with q hq
  simp [logDensity,hq,reportedLog]

theorem score_deriv {p : V} (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (score x) (hessian x p) p := by
  rw [hessian,ite_eq_left hp]
  apply (reportedScore_deriv hp x).congr_of_eventuallyEq
  filter_upwards [domain_open.mem_nhds hp] with q hq
  simp [score,hq]

theorem logDensity_continuousOn (x : ℝ) : ContinuousOn (logDensity x) domain :=
  fun _ hp ↦ (logDensity_deriv hp x).continuousAt.continuousWithinAt

end Asymptotics.NIGSide
