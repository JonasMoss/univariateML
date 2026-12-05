module

public import Asymptotics.Families.ExpWeibullInverseLaw
public import Asymptotics.Families.GammaRatioSeam
public import Asymptotics.LocScale.Gumbel
import all Asymptotics.Special.Binet
import all Asymptotics.Families.ExpWeibullLogConcave
public import Mathlib.Analysis.SpecialFunctions.SmoothTransition
import Mathlib.Analysis.Calculus.ContDiff.WithLp
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal InnerProductSpace ContDiff Matrix

namespace Asymptotics.ExpWeibullInverseFace
noncomputable section
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

/-- The reciprocal log-exponent chart, finite at the inverse-Weibull face. -/
def domain : Set V := {p | 0<p 0 ∧ 0≤p 2}
def truth (k m : ℝ) : V := !₂[k,m,0]
def phase (y : ℝ) (p : V) := p 0*(y-p 1)
def expQ (x : ℝ) := dslope exp 0 x

theorem expQ_zero : expQ 0=1 := by rw [expQ,dslope_same,Real.deriv_exp,exp_zero]

theorem expQ_identity {x : ℝ} (hx : x≠0) : expQ x=(exp x-1)/x := by
  rw [expQ,dslope_of_ne _ hx,slope_def_field]
  simp

theorem expQ_analytic (x : ℝ) : AnalyticAt ℝ expQ x := (analyticAt_rexp (x:=x)).dslope 0

theorem expQ_first : HasDerivAt expQ (1/2) 0 := by
  have h := (Binet.exp_series.dslope_fslope).hasDerivAt
  apply h.congr_deriv
  change (NormedSpace.expSeries ℝ ℝ).fslope.coeff 1=_
  rw [FormalMultilinearSeries.coeff_fslope]
  change (NormedSpace.expSeries ℝ ℝ 2 fun _ ↦ 1)=_
  rw [NormedSpace.expSeries_apply_eq_div]
  norm_num

def w (y : ℝ) (p : V) := phase y p * expQ (p 2*phase y p)
def rho (t : ℝ) := expNegInvGlue t
def u (y : ℝ) (p : V) := rho (p 2)*exp (-w y p)

/-- No divergent quantities occur in the seam objective: the flat
factor exp(-1/t) is multiplied by an analytic log quotient. -/
def extLog (y : ℝ) (p : V) :=
  log (p 0)+p 2*phase y p-w y p-
    (1-rho (p 2))*exp (-w y p)*Binet.logQuot (-u y p)

def toChart (p : V) : ExpWeibull.Param :=
  (p 0*p 2,p 1-log ((p 2)⁻¹)/(p 0*p 2),exp (p 2)⁻¹)

theorem toChart_mem {p : V} (hp : p∈domain) (ht : 0<p 2) :
    toChart p∈WeibullClan.chartDomain := ⟨mul_pos hp.1 ht,exp_pos _⟩

theorem w_zero {p : V} (ht : p 2=0) (y : ℝ) : w y p=phase y p := by
  simp [w,ht,expQ_zero]

theorem w_pos_formula {p : V} (ht : 0<p 2) (y : ℝ) :
    w y p=((exp (p 2*phase y p))-1)/p 2 := by
  by_cases h : phase y p=0
  · simp [w,h]
  · rw [w,expQ_identity (mul_ne_zero ht.ne' h)]
    field_simp
    try ring

theorem u_lt_one (y : ℝ) (p : V) : u y p<1 := by
  by_cases ht : 0<p 2
  · have he : u y p=exp (-(exp (p 2*phase y p)/(p 2))) := by
      rw [u,rho,expNegInvGlue,if_neg ht.not_ge,w_pos_formula ht,← exp_add]
      congr 1
      ring
    rw [he]
    exact exp_lt_one_iff.mpr (neg_neg_of_pos (div_pos (exp_pos _) ht))
  · simp [u,rho,expNegInvGlue.zero_of_nonpos (le_of_not_gt ht)]

theorem extLog_face {p : V} (ht : p 2=0) (y : ℝ) :
    extLog y p=ExpWeibull.inverseLog y (p 0,p 1) := by
  have hw := w_zero ht y
  unfold extLog u rho ExpWeibull.inverseLog
  rw [ht,expNegInvGlue.zero,hw]
  simp [Binet.logQuot_zero,phase]
  ring

theorem extLog_interior {p : V} (hp : p∈domain) (ht : 0<p 2) (y : ℝ) :
    extLog y p=ExpWeibull.logChartDensity y (toChart p) := by
  have hk := hp.1
  let z := phase y p
  let t := p 2
  have ht0 : t≠0 := ht.ne'
  have harg : (toChart p).1*(y-(toChart p).2.1)=log t⁻¹+t*z := by
    unfold toChart
    change p 0*t*(y-(p 1-log t⁻¹/(p 0*t)))=_
    dsimp [z,phase]
    field_simp [hk.ne',ht0]
    ring
  have htime : exp (log t⁻¹+t*z)=exp (t*z)/t := by
    rw [exp_add,exp_log (inv_pos.mpr ht)]
    ring
  have hu : u y p=exp (-(exp (t*z)/t)) := by
    rw [u,rho,expNegInvGlue,if_neg ht.not_ge,w_pos_formula ht,← exp_add]
    congr 1
    ring
  have hu0 : u y p≠0 := hu ▸ exp_ne_zero _
  have hrho : rho t=exp (-t⁻¹) := by simp [rho,expNegInvGlue,show ¬t≤0 from ht.not_ge]
  have hprod : exp (-w y p)=exp t⁻¹*u y p := by
    rw [hu,← exp_add,w_pos_formula ht]
    congr 1
    ring
  unfold extLog ExpWeibull.logChartDensity ExpWeibull.residueZ ExpWeibull.logcdfZ
  rw [harg,htime,Binet.logQuot_formula (neg_ne_zero.mpr hu0)]
  change log (p 0)+t*z-w y p-(1-rho t)*exp (-w y p)*(log (1 + -u y p)/(-u y p)) =
    log (p 0*t)+log (exp t⁻¹)+(log t⁻¹+t*z-exp (t*z)/t-log (1-exp (-(exp (t*z)/t))))+
      exp t⁻¹*log (1-exp (-(exp (t*z)/t)))
  rw [← hu,log_mul hk.ne' ht.ne',log_exp,log_inv,← sub_eq_add_neg,hprod,hrho]
  have he : (1-exp (-t⁻¹))*exp t⁻¹=exp t⁻¹-1 := by
    rw [sub_mul,one_mul,← exp_add,neg_add_cancel,exp_zero]
  rw [← mul_assoc,he]
  have hfactor : (exp t⁻¹-1)*u y p*(log (1-u y p)/(-u y p))=-(exp t⁻¹-1)*log (1-u y p) := by
    field_simp [hu0]
  rw [hfactor,w_pos_formula ht]
  change log (p 0)+t*z-(exp (t*z)-1)/t-(-(exp t⁻¹-1)*log (1-u y p)) =
    log (p 0)+log t+t⁻¹+(-log t+t*z-exp (t*z)/t-log (1-u y p))+
      exp t⁻¹*log (1-u y p)
  ring

theorem phase_smooth (y : ℝ) : ContDiff ℝ 2 (phase y) := by
  have hc (i : Fin 3) : ContDiff ℝ 2 (fun p : V ↦ p i) := (pr i).contDiff
  unfold phase
  fun_prop

theorem w_smooth (y : ℝ) : ContDiff ℝ 2 (w y) := by
  have h : ContDiff ℝ 2 expQ := contDiff_iff_contDiffAt.mpr fun x ↦ (expQ_analytic x).contDiffAt
  exact (phase_smooth y).mul (h.comp ((pr 2).contDiff.mul (phase_smooth y)))

theorem u_smooth (y : ℝ) : ContDiff ℝ 2 (u y) :=
  (expNegInvGlue.contDiff.comp (pr 2).contDiff).mul (w_smooth y).neg.exp

theorem extLog_smooth {p : V} (hp : 0<p 0) (y : ℝ) : ContDiffAt ℝ 2 (extLog y) p := by
  have hcoord (i : Fin 3) : ContDiffAt ℝ 2 (fun p : V ↦ p i) p := (pr i).contDiff.contDiffAt
  have hρ : ContDiffAt ℝ 2 (fun p : V ↦ rho (p 2)) p :=
    (expNegInvGlue.contDiff.comp (pr 2).contDiff).contDiffAt
  have hq := (Binet.logQuot_analytic (by linarith [u_lt_one y p] : -1 < -u y p)).contDiffAt (n:=2)
  have hQ := hq.comp p (u_smooth y).contDiffAt.neg
  unfold extLog
  exact (((hcoord 0).log hp.ne').add ((hcoord 2).mul (phase_smooth y).contDiffAt)).sub
    (w_smooth y).contDiffAt |>.sub ((contDiffAt_const.sub hρ).mul
      (w_smooth y).contDiffAt.neg.exp |>.mul hQ)

theorem rho_zero : rho 0=0 := expNegInvGlue.zero

theorem rho_first : HasDerivAt rho 0 0 := by
  unfold rho
  simpa [rho,expNegInvGlue.zero] using
    (expNegInvGlue.hasDerivAt_polynomial_eval_inv_mul (1:Polynomial ℝ) (0:ℝ))

def faceScore (k m y : ℝ) : V :=
  let z := k*(y-m)
  !₂[k⁻¹+(exp (-z)-1)*(y-m),k*(1-exp (-z)),z+(exp (-z)-1)*z^2/2]

theorem phase_deriv (k m y : ℝ) :
    HasFDerivAt (phase y) ((y-m) • pr 0-k • pr 1) (truth k m) := by
  have h := (pr 0).hasFDerivAt (x:=truth k m) |>.mul
    (((pr 1).hasFDerivAt (x:=truth k m)).const_sub y)
  apply h.congr_fderiv
  ext v
  simp [truth]
  ring

theorem w_deriv (k m y : ℝ) :
    HasFDerivAt (w y)
      ((y-m) • pr 0-k • pr 1+((k*(y-m))^2/2) • pr 2) (truth k m) := by
  let p := truth k m
  let z := k*(y-m)
  have hz := phase_deriv k m y
  have ht := ((pr 2).hasFDerivAt (x:=p)).mul hz
  have harg : p 2*phase y p=0 := by change 0*phase y p=0; simp
  have hQ : HasDerivAt expQ (1/2) (p 2*phase y p) := harg ▸ expQ_first
  have h := hz.mul (hQ.comp_hasFDerivAt p ht)
  unfold w
  apply h.congr_fderiv
  ext v
  simp only [ContinuousLinearMap.add_apply,ContinuousLinearMap.sub_apply,
    ContinuousLinearMap.smul_apply,PiLp.proj_apply,smul_eq_mul,Function.comp_apply]
  symm
  change (y-m)*v 0-k*v 1+z^2/2*v 2=
    z*((1/2)*(0*((y-m)*v 0-k*v 1)+z*v 2))+expQ (0*z)*((y-m)*v 0-k*v 1)
  simp only [zero_mul,zero_add,expQ_zero,one_mul]
  ring

theorem extLog_deriv_truth {k : ℝ} (hk : 0<k) (m y : ℝ) :
    HasFDerivAt (extLog y) (innerSL ℝ (faceScore k m y)) (truth k m) := by
  let p := truth k m
  let z := k*(y-m)
  let W := (y-m) • pr 0-k • pr 1+(z^2/2) • pr 2
  have hz := phase_deriv k m y
  have hw := w_deriv k m y
  have hρ : HasFDerivAt (fun q : V ↦ rho (q 2)) (0:V→L[ℝ]ℝ) p := by
    have h0 : HasDerivAt rho 0 ((pr 2) p) := rho_first
    have h := h0.comp_hasFDerivAt p ((pr 2).hasFDerivAt (x:=p))
    change HasFDerivAt (rho ∘ (pr 2)) (0:V→L[ℝ]ℝ) p
    simpa only [zero_smul] using h
  have hu : HasFDerivAt (u y) (0:V→L[ℝ]ℝ) p := by
    have h := hρ.mul hw.neg.exp
    apply h.congr_fderiv
    simp [p,truth,rho_zero]
  have hQ : HasFDerivAt (fun q : V ↦ Binet.logQuot (-u y q)) (0:V→L[ℝ]ℝ) p := by
    have he : -u y p=0 := by simp [u,p,truth,rho_zero]
    have h : HasDerivAt Binet.logQuot (-1/2) (-u y p) := he ▸ Binet.logQuot_first
    change HasFDerivAt (Binet.logQuot ∘ (-u y)) (0:V→L[ℝ]ℝ) p
    simpa only [neg_zero,smul_zero] using h.comp_hasFDerivAt p hu.neg
  have hlog := (pr 0).hasFDerivAt (x:=p) |>.log (show p 0≠0 from hk.ne')
  have hT := (pr 2).hasFDerivAt (x:=p) |>.mul hz
  have h := ((hlog.add hT).sub hw).sub (((hρ.const_sub 1).mul hw.neg.exp).mul hQ)
  apply h.congr_fderiv
  ext v
  have hp0 : p 0=k := rfl
  have hp1 : p 1=m := rfl
  have hp2 : p 2=0 := rfl
  have hwp : w y p=z := by rw [w_zero hp2]; rfl
  have hup : u y p=0 := by rw [u,hp2,rho_zero,zero_mul]
  simp only [ContinuousLinearMap.add_apply,ContinuousLinearMap.sub_apply,ContinuousLinearMap.neg_apply,
    ContinuousLinearMap.smul_apply,ContinuousLinearMap.zero_apply,smul_eq_mul,PiLp.proj_apply,
    hp0,hp1,hp2,hwp,hup,rho_zero,sub_zero,Binet.logQuot_zero,zero_mul,mul_zero,mul_one,
    one_mul,zero_add,add_zero,neg_zero,exp_zero]
  simp only [show w y (truth k m)=z from hwp,show phase y p=z from rfl,show phase y (truth k m)=z from rfl]
  simp [faceScore,PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply,z]
  all_goals try rw [w_zero (p:=truth k m) rfl y]
  all_goals try simp [phase,truth]
  <;> ring

theorem physical_covers {q : ExpWeibull.Param} (hq : q∈WeibullClan.chartDomain)
    (hc : 1<q.2.2) :
    ∃ p∈domain,0<p 2 ∧ toChart p=q := by
  let L := log q.2.2
  have hL : 0<L := log_pos hc
  let p : V := !₂[q.1*L,q.2.1+log L/q.1,L⁻¹]
  refine ⟨p,⟨mul_pos hq.1 hL,(inv_pos.mpr hL).le⟩,inv_pos.mpr hL,?_⟩
  unfold toChart
  change (q.1*L*L⁻¹,q.2.1+log L/q.1-log (L⁻¹)⁻¹/(q.1*L*L⁻¹),exp (L⁻¹)⁻¹)=q
  rw [mul_inv_cancel_right₀ hL.ne',inv_inv]
  simp [L,exp_log hq.2]

theorem extLog_integral {p : V} (hp : p∈domain) : (∫ y,exp (extLog y p))=1 := by
  rcases hp.2.lt_or_eq with ht|ht
  · simp_rw [extLog_interior hp ht]
    exact ExpWeibull.logChartDensity_integral (toChart_mem hp ht).1 (toChart_mem hp ht).2
  · simp_rw [extLog_face ht.symm]
    exact ExpWeibull.inverseLog_integral hp.1

theorem extLog_integrable {p : V} (hp : p∈domain) : Integrable (fun y ↦ exp (extLog y p)) :=
  Integrable.of_integral_ne_zero (by rw [extLog_integral hp]; norm_num)

def law (p : V) : Measure ℝ := volume.withDensity (fun y ↦ ENNReal.ofReal (exp (extLog y p)))

theorem law_probability {p : V} (hp : p∈domain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (extLog_integrable hp) (ae_of_all _ fun _ ↦ (exp_pos _).le),
    extLog_integral hp,ENNReal.ofReal_one]

theorem extLog_continuous_y (p : V) : Continuous (fun y ↦ extLog y p) := by
  have hz : Continuous (fun y : ℝ ↦ phase y p) := by unfold phase; fun_prop
  have hW : Continuous (fun y : ℝ ↦ w y p) :=
    hz.mul ((continuous_iff_continuousAt.mpr fun x ↦ (expQ_analytic x).continuousAt).comp (continuous_const.mul hz))
  have hu : Continuous (fun y ↦ u y p) := continuous_const.mul (Real.continuous_exp.comp hW.neg)
  have hQ : Continuous (fun y ↦ Binet.logQuot (-u y p)) := by
    apply continuous_iff_continuousAt.mpr
    intro y
    exact (Binet.logQuot_analytic (by linarith [u_lt_one y p] : -1 < -u y p)).continuousAt.comp (f:=fun x : ℝ ↦ -u x p)
      (hu.continuousAt.neg)
  unfold extLog
  exact ((continuous_const.add (continuous_const.mul hz)).sub hW).sub
    ((continuous_const.mul (Real.continuous_exp.comp hW.neg)).mul hQ)

theorem faceScore_continuous (k m : ℝ) : Continuous (faceScore k m) := by
  unfold faceScore
  change Continuous (fun y ↦ !₂[k⁻¹+(exp (-(k*(y-m)))-1)*(y-m),k*(1-exp (-(k*(y-m)))),
    k*(y-m)+(exp (-(k*(y-m)))-1)*(k*(y-m))^2/2])
  fun_prop

theorem faceScore_projection {k m : ℝ} (hk : 0<k) (z : ℝ) (v : V) :
    ⟪faceScore k m (m+z/k),v⟫_ℝ =
      (k⁻¹+(exp (-z)-1)*z/k)*v 0+k*(1-exp (-z))*v 1+
      (z+(exp (-z)-1)*z^2/2)*v 2 := by
  have h : k*(m+z/k-m)=z := by field_simp; ring
  have he : m+z/k-m=z/k := by ring
  simp only [faceScore,PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply]
  rw [h,he]
  simp
  ring <;> simp

theorem faceScore_projection_const {k m : ℝ} (hk : 0<k) {v : V} {c : ℝ}
    (h : ∀ y : ℝ,⟪faceScore k m y,v⟫_ℝ=c) : v=0 := by
  let f (z : ℝ) := ⟪faceScore k m (m+z/k),v⟫_ℝ
  have he (z : ℝ) : f z=c := h _
  have hex : Tendsto (fun z : ℝ ↦ exp (-z)) atTop (𝓝 0) :=
    tendsto_exp_atBot.comp tendsto_neg_atTop_atBot
  have hinv := tendsto_inv_atTop_zero (𝕜:=ℝ)
  have h2 : Tendsto (fun z : ℝ ↦ f z/z^2) atTop (𝓝 ((-1/2)*v 2)) := by
    have hlim := (((hinv.pow 2).const_mul (k⁻¹)).add
      ((hex.sub_const 1).mul hinv |>.div_const k)).mul_const (v 0) |>.add
      (((tendsto_const_nhds (x:=(1:ℝ))).sub hex).mul (hinv.pow 2) |>.const_mul k |>.mul_const (v 1)) |>.add
      ((hinv.add ((hex.sub_const 1).div_const 2)).mul_const (v 2))
    refine (show Tendsto (fun z : ℝ ↦
      (k⁻¹*z⁻¹^2+(exp (-z)-1)*z⁻¹/k)*v 0+
        k*((1-exp (-z))*z⁻¹^2)*v 1+(z⁻¹+(exp (-z)-1)/2)*v 2)
      atTop (𝓝 ((-1/2)*v 2)) by simpa using hlim).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℝ)] with z hz
    dsimp [f]
    rw [faceScore_projection hk]
    field_simp [hz.ne',hk.ne'] <;> ring
  have hzero : Tendsto (fun z : ℝ ↦ f z/z^2) atTop (𝓝 0) := by
    simp_rw [he]
    simpa [div_eq_mul_inv,inv_pow] using (hinv.pow 2).const_mul c
  have hv2 : v 2=0 := by linarith [tendsto_nhds_unique h2 hzero]
  have h1 : Tendsto (fun z : ℝ ↦ f z/z) atTop (𝓝 (-(k⁻¹*v 0))) := by
    have hlim := ((hinv.const_mul (k⁻¹)).add ((hex.sub_const 1).div_const k)).mul_const (v 0) |>.add
      (((tendsto_const_nhds (x:=(1:ℝ))).sub hex).mul hinv |>.const_mul k |>.mul_const (v 1))
    refine (show Tendsto (fun z : ℝ ↦ (k⁻¹*z⁻¹+(exp (-z)-1)/k)*v 0+
      k*((1-exp (-z))*z⁻¹)*v 1) atTop (𝓝 (-(k⁻¹*v 0))) by simpa [div_eq_mul_inv] using hlim).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℝ)] with z hz
    dsimp [f]
    rw [faceScore_projection hk,hv2,mul_zero,add_zero]
    field_simp [hz.ne',hk.ne'] <;> ring
  have hzero1 : Tendsto (fun z : ℝ ↦ f z/z) atTop (𝓝 0) := by
    simp_rw [he]
    simpa [div_eq_mul_inv] using hinv.const_mul c
  have hv0 : v 0=0 := by
    have h := tendsto_nhds_unique h1 hzero1
    exact (mul_eq_zero.mp (neg_eq_zero.mp h)).resolve_left (inv_ne_zero hk.ne')
  have h0 := he 0
  have h1' := he 1
  dsimp [f] at h0 h1'
  rw [faceScore_projection hk, hv0,hv2] at h0 h1'
  norm_num at h0
  have hc : c=0 := h0.symm
  rw [hc] at h1'
  simp only [mul_zero,zero_add,add_zero] at h1'
  have hh : 0<k*(1-exp (-(1:ℝ))) :=
    mul_pos hk (sub_pos.mpr (exp_lt_one_iff.mpr (by norm_num)))
  have hv1 : v 1=0 := (mul_eq_zero.mp h1').resolve_left hh.ne'
  ext i
  fin_cases i <;> assumption

theorem law_locScale {k : ℝ} (hk : 0<k) (m : ℝ) :
    law (truth k m)=LocScale.law Gumbel.loss !₂[m,k⁻¹] := by
  unfold law LocScale.law
  congr 1
  funext y
  rw [extLog_face rfl]
  unfold ExpWeibull.inverseLog LocScale.logDensity Gumbel.loss
  change ENNReal.ofReal (exp (log k+k*(m-y)-exp (k*(m-y)))) =
    ENNReal.ofReal (exp (-log k⁻¹-((y-m)/k⁻¹+exp (-((y-m)/k⁻¹)))))
  rw [log_inv,neg_neg,div_inv_eq_mul,show (y-m)*k=-(k*(m-y)) by ring,neg_neg]
  congr 2
  ring

theorem moment_memLp {k : ℝ} (hk : 0<k) (m : ℝ) (j : ℕ) {r : ℝ} (hr : 0≤r) :
    MemLp (fun y : ℝ ↦ (k*(y-m))^j*exp (-(r*(k*(y-m))))) 2 (law (truth k m)) := by
  rw [law_locScale hk]
  have hF : Continuous (fun y : ℝ ↦ (k*(y-m))^j*exp (-(r*(k*(y-m))))) := by fun_prop
  apply (memLp_two_iff_integrable_sq hF.aestronglyMeasurable).mpr
  have hi := Gumbel.integrable_weight (j*2) (r:=2*r) (by positivity)
  let F (z : ℝ) := (z^j*exp (-(r*z)))^2
  have hF' : Integrable (fun z ↦ LocScale.baseDensity Gumbel.loss z*F z) := by
    convert hi using 1
    funext z
    unfold F
    rw [mul_pow,← pow_mul,← exp_nat_mul]
    have he : |z|^(j*2)=z^(j*2) := by rw [pow_mul,pow_mul,← abs_pow,sq_abs]
    rw [he]
    norm_num
    ring
  have h := LocScale.integrable_standardized_of_weighted
    (p:=(!₂[m,k⁻¹]:EuclideanSpace ℝ (Fin 2))) (inv_pos.mpr hk) Gumbel.contDiff_loss.continuous hF'
  convert h using 1
  funext y
  change ((k*(y-m))^j*exp (-(r*(k*(y-m)))))^2=F ((y-m)/k⁻¹)
  rw [div_inv_eq_mul,mul_comm (y-m) k]

theorem truth_mem {k : ℝ} (hk : 0<k) (m : ℝ) : truth k m∈domain := ⟨hk,le_rfl⟩

theorem faceScore_memLp {k : ℝ} (hk : 0<k) (m : ℝ) (i : Fin 3) :
    MemLp (fun y ↦ faceScore k m y i) 2 (law (truth k m)) := by
  letI := law_probability (truth_mem hk m)
  let z (y : ℝ) := k*(y-m)
  have hz : MemLp z 2 (law (truth k m)) := by
    simpa [z] using moment_memLp hk m 1 (r:=0) le_rfl
  have hz2 : MemLp (fun y ↦ z y^2) 2 (law (truth k m)) := by
    simpa [z] using moment_memLp hk m 2 (r:=0) le_rfl
  have he : MemLp (fun y ↦ exp (-z y)) 2 (law (truth k m)) := by
    simpa [z] using moment_memLp hk m 0 (r:=1) zero_le_one
  have hze : MemLp (fun y ↦ z y*exp (-z y)) 2 (law (truth k m)) := by
    simpa [z] using moment_memLp hk m 1 (r:=1) zero_le_one
  have hz2e : MemLp (fun y ↦ z y^2*exp (-z y)) 2 (law (truth k m)) := by
    simpa [z] using moment_memLp hk m 2 (r:=1) zero_le_one
  fin_cases i
  · convert (memLp_const k⁻¹).add ((hze.sub hz).const_mul k⁻¹) using 1
    funext y
    simp [faceScore,z]
    field_simp [hk.ne']
  · convert ((memLp_const 1).sub he).const_mul k using 1
    funext y
    simp [faceScore,z]
  · convert hz.add ((hz2e.sub hz2).const_mul (1/2)) using 1
    funext y
    simp [faceScore,z]
    ring

theorem score_projection_memLp {k : ℝ} (hk : 0<k) (m : ℝ) (v : V) :
    MemLp (fun y ↦ ⟪faceScore k m y,v⟫_ℝ) 2 (law (truth k m)) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (faceScore_memLp hk m i).mul_const (v i)

def information (k m : ℝ) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ ProbabilityTheory.covariance (fun y ↦ faceScore k m y i) (fun y ↦ faceScore k m y j) (law (truth k m))

theorem score_variance {k : ℝ} (hk : 0<k) (m : ℝ) (v : V) :
    Var[fun y ↦ ⟪faceScore k m y,v⟫_ℝ;law (truth k m)] =
      ⟪Matrix.toEuclideanCLM (𝕜:=ℝ) (information k m) v,v⟫_ℝ := by
  letI := law_probability (truth_mem hk m)
  have h := faceScore_memLp hk m
  rw [← covariance_self (score_projection_memLp hk m v).aemeasurable,
    real_inner_comm v (Matrix.toEuclideanCLM (𝕜:=ℝ) (information k m) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {k : ℝ} (hk : 0<k) (m : ℝ) : (information k m).PosDef := by
  letI := law_probability (truth_mem hk m)
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0<Var[fun y ↦ ⟪faceScore k m y,v⟫_ℝ;law (truth k m)] by
    rw [score_variance hk m v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hk m v) hzero
  have hac : volume ≪ law (truth k m) := by
    unfold law
    apply withDensity_absolutelyContinuous' ((Real.continuous_exp.comp (extLog_continuous_y (truth k m))).measurable.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun y ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne'
  have heq : (fun y ↦ ⟪faceScore k m y,v⟫_ℝ) =ᵐ[volume.restrict (univ:Set ℝ)]
      (fun _ ↦ ∫ y,⟪faceScore k m y,v⟫_ℝ ∂law (truth k m)) := by
    simpa using hac.ae_eq hae
  have he := Measure.eqOn_open_of_ae_eq heq isOpen_univ
    ((faceScore_continuous k m).inner continuous_const).continuousOn continuous_const.continuousOn
  exact hx (congrArg WithLp.ofLp (faceScore_projection_const hk (fun y ↦ he (mem_univ y))))

def base (z : ℝ) := LocScale.baseDensity Gumbel.loss z

theorem base_deriv (z : ℝ) : HasDerivAt base (-(1-exp (-z))*base z) z := by
  have h := (((hasDerivAt_id z).add (hasDerivAt_id z).neg.exp).neg.exp)
  convert h using 1
  · rfl
  · unfold base LocScale.baseDensity Gumbel.loss
    simp [Pi.add_apply, Pi.neg_apply]
    ring

theorem weighted_monomial (j : ℕ) {r : ℝ} (hr : 0≤r) :
    Integrable (fun z : ℝ ↦ base z*z^j*exp (-(r*z))) := by
  have h := Gumbel.integrable_weight j hr
  apply h.mono' (by unfold base LocScale.baseDensity Gumbel.loss; fun_prop) (ae_of_all _ fun z ↦ ?_)
  unfold base LocScale.baseDensity Gumbel.loss
  rw [Real.norm_eq_abs,abs_mul,abs_mul,abs_of_pos (exp_pos _),abs_of_pos (exp_pos _),abs_pow]
  ring_nf
  exact le_rfl

theorem weighted_poly_quad (a b c : ℝ) {r : ℝ} (hr : 0≤r) :
    Integrable (fun z : ℝ ↦ base z*(a*z^2+b*z+c)*exp (-(r*z))) := by
  have h := (((weighted_monomial 2 hr).const_mul a).add ((weighted_monomial 1 hr).const_mul b)).add
    ((weighted_monomial 0 hr).const_mul c)
  convert h using 1
  funext z
  simp only [Pi.add_apply,Pi.smul_apply,smul_eq_mul,pow_one,pow_zero]
  ring

def transport (k : ℝ) (v : V) (z : ℝ) := v 2/2*z^2+(v 0/k)*z-k*v 1
def transportD (k : ℝ) (v : V) (z : ℝ) := v 2*z+v 0/k

theorem transport_deriv (k : ℝ) (v : V) (z : ℝ) :
    HasDerivAt (transport k v) (transportD k v z) z := by
  have h := ((((hasDerivAt_id z).pow 2).const_mul (v 2/2)).add ((hasDerivAt_id z).const_mul (v 0/k))).sub_const (k*v 1)
  convert h using 1
  · rfl
  · unfold transportD
    simp
    ring

theorem transport_score {k m : ℝ} (hk : 0<k) (v : V) (z : ℝ) :
    ⟪faceScore k m (m+z/k),v⟫_ℝ=transportD k v z-(1-exp (-z))*transport k v z := by
  rw [faceScore_projection hk]
  unfold transport transportD
  field_simp [hk.ne']
  ring

theorem weighted_transport (k : ℝ) (v : V) {r : ℝ} (hr : 0≤r) :
    Integrable (fun z ↦ base z*transport k v z*exp (-(r*z))) := by
  unfold transport
  convert weighted_poly_quad (v 2/2) (v 0/k) (-(k*v 1)) hr using 1

theorem weighted_transportD (k : ℝ) (v : V) :
    Integrable (fun z ↦ base z*transportD k v z) := by
  unfold transportD
  simpa using weighted_poly_quad 0 (v 2) (v 0/k) (r:=0) le_rfl

theorem weighted_transport_zero (k : ℝ) (v : V) :
    (∫ z,base z*(transportD k v z-(1-exp (-z))*transport k v z))=0 := by
  have hA : Integrable (fun z ↦ base z*transport k v z) := by
    simpa using weighted_transport k v (r:=0) le_rfl
  have hE : Integrable (fun z ↦ base z*transport k v z*exp (-z)) := by
    simpa using weighted_transport k v (r:=1) zero_le_one
  have hI : Integrable (fun z ↦ base z*(transportD k v z-(1-exp (-z))*transport k v z)) := by
    convert ((weighted_transportD k v).sub hA).add hE using 1
    funext z
    simp
    ring
  have hd (z : ℝ) : HasDerivAt (fun z ↦ base z*transport k v z)
      (base z*(transportD k v z-(1-exp (-z))*transport k v z)) z := by
    convert (base_deriv z).mul (transport_deriv k v z) using 1
    ring
  exact integral_eq_zero_of_hasDerivAt_of_integrable hd hI hA

theorem score_centered {k : ℝ} (hk : 0<k) (m : ℝ) (v : V) :
    (∫ y,⟪faceScore k m y,v⟫_ℝ ∂law (truth k m))=0 := by
  rw [law_locScale hk,LocScale.integral_observation (p:=(!₂[m,k⁻¹]:EuclideanSpace ℝ (Fin 2)))
    (inv_pos.mpr hk) Gumbel.contDiff_loss.continuous]
  have he (z : ℝ) : (m+k⁻¹*z)=m+z/k := by ring
  change (∫ z, base z * ⟪faceScore k m (m+k⁻¹*z),v⟫_ℝ) = 0
  simp_rw [he,transport_score hk]
  exact weighted_transport_zero k v

theorem scoreMoments {k : ℝ} (hk : 0<k) (m : ℝ) :
    ScoreMoments (law (truth k m)) (faceScore k m) (information k m) :=
  ⟨information_posDef hk m,(faceScore_continuous k m).measurable,score_projection_memLp hk m,
    score_centered hk m,score_variance hk m⟩

end
end Asymptotics.ExpWeibullInverseFace
end
