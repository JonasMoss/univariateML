module

public import Asymptotics.Edge.CriticalCurvature
public import Asymptotics.Families.TukeyCriticalLocation
import all Asymptotics.Families.TukeyCriticalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.Calculus.ContDiff.RCLike

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular
open Asymptotics.Endpoint

noncomputable def pairRadius (q : ℝ×ℝ) := 1+(q.1+q.2)/2
noncomputable def pairCenter (q : ℝ×ℝ) := 1+(q.2-q.1)/2
noncomputable def pairParam (q : ℝ×ℝ) : V := WithLp.toLp 2 ![pairCenter q,pairRadius q/2,1/2]
noncomputable def pairRadicand (q : ℝ×ℝ) (x : ℝ) := 2*(pairRadius q)^2-(x-pairCenter q)^2

theorem pairParam_cap {q : ℝ×ℝ} (hr : 0<pairRadius q) : pairParam q∈boundedCap (1/2) :=
  ⟨⟨by change 0<pairRadius q/2; positivity,by norm_num [pairParam]⟩,le_rfl⟩

theorem pairParam_image {q : ℝ×ℝ} (hr : 0<pairRadius q) :
    physical (pairParam q) '' Ioo 0 1 = Ioo (-q.1) (2+q.2) := by
  rw [physical_image_positive (p:=pairParam q) (by change 0<pairRadius q/2; positivity) (by norm_num [pairParam])]
  change Ioo (pairCenter q-pairRadius q/2/(1/2)) (pairCenter q+pairRadius q/2/(1/2))=_
  unfold pairCenter pairRadius
  ring_nf

theorem pairDensity_exact {q : ℝ×ℝ} (hr : 0<pairRadius q) {x : ℝ}
    (hx : x∈Ioo (-q.1) (2+q.2)) :
    density x (pairParam q)=criticalCore ((x-pairCenter q)/pairRadius q)/pairRadius q := by
  have h := hx
  rw [←pairParam_image hr] at h
  obtain ⟨u,hu,he⟩ := h
  have hh : physical (criticalRadiusParam (pairRadius q)) u=x-pairCenter q+1 := by
    change 1+(pairRadius q/2)*UnivariateML.TLHeldScale.Q (1/2) u=x-pairCenter q+1
    change pairCenter q+(pairRadius q/2)*UnivariateML.TLHeldScale.Q (1/2) u=x at he
    linarith only [he]
  have hx' : |x-pairCenter q+1-1|<pairRadius q := by
    apply abs_lt.mpr
    unfold pairCenter pairRadius
    constructor <;> linarith [hx.1,hx.2]
  have H := density_on_graph_wide (criticalRadius_cap hr).1 hu
  rw [hh,criticalDensity_exact hr hx'] at H
  have H' := density_on_graph_wide (pairParam_cap hr).1 hu
  rw [he] at H'
  change density x (pairParam q)=UnivariateML.LocScaleTukeyLambda.weight (1/2) u/(pairRadius q/2) at H'
  change criticalCore ((x-pairCenter q+1-1)/pairRadius q)/pairRadius q =
    UnivariateML.LocScaleTukeyLambda.weight (1/2) u/(pairRadius q/2) at H
  rw [add_sub_cancel_right] at H
  exact H'.trans H.symm

theorem pairDensity_pos {q : ℝ×ℝ} (hr : 0<pairRadius q) {x : ℝ}
    (hx : x∈Ioo (-q.1) (2+q.2)) : 0<density x (pairParam q) := by
  rw [pairDensity_exact hr hx]
  apply div_pos _ hr
  apply criticalCore_pos
  rw [abs_div,abs_of_pos hr,div_lt_one hr]
  apply abs_lt.mpr
  unfold pairRadius pairCenter
  constructor <;> linarith [hx.1,hx.2]

noncomputable def pairRemL (q : ℝ×ℝ) (x : ℝ) :=
  -(pairRadius q)⁻¹-(2*pairRadius q-(x-pairCenter q))/(2*pairRadicand q x)

noncomputable def pairRemR (q : ℝ×ℝ) (x : ℝ) :=
  -(pairRadius q)⁻¹-(2*pairRadius q+(x-pairCenter q))/(2*pairRadicand q x)

noncomputable def pairScoreL (q : ℝ×ℝ) (x : ℝ) := (x+q.1)⁻¹+pairRemL q x
noncomputable def pairScoreR (q : ℝ×ℝ) (x : ℝ) := (2+q.2-x)⁻¹+pairRemR q x

theorem pairLog_exact {q : ℝ×ℝ} (hr : 0<pairRadius q) {x : ℝ}
    (hx : x∈Ioo (-q.1) (2+q.2)) :
    log (density x (pairParam q)) =
      log (x+q.1)+log (2+q.2-x)-2*log (pairRadius q)-(1/2)*log (pairRadicand q x) := by
  let r := pairRadius q
  let z := x-pairCenter q
  have hL : 0<x+q.1 := by linarith [hx.1]
  have hR : 0<2+q.2-x := by linarith [hx.2]
  have he : r^2-z^2=(x+q.1)*(2+q.2-x) := by unfold r z pairRadius pairCenter; ring
  have hD : 0<pairRadicand q x := by
    change 0<2*r^2-z^2
    rw [show 2*r^2-z^2=r^2+(r^2-z^2) by ring,he]
    positivity
  rw [pairDensity_exact hr hx]
  unfold criticalCore
  change log ((1-(z/r)^2)/sqrt (2-(z/r)^2)/r)=_
  have hh1 : 1-(z/r)^2=(x+q.1)*(2+q.2-x)/r^2 := by
    rw [←he]
    have hr0 : r≠0 := hr.ne'
    field_simp [hr0] <;> ring
  have hh2 : 2-(z/r)^2=pairRadicand q x/r^2 := by
    unfold pairRadicand
    change _=(2*r^2-z^2)/r^2
    have hr0 : r≠0 := hr.ne'
    field_simp [hr0] <;> ring
  rw [hh1,hh2,sqrt_div hD.le,sqrt_sq hr.le]
  have hh : (x+q.1)*(2+q.2-x)/r^2/(sqrt (pairRadicand q x)/r)/r =
      (x+q.1)*(2+q.2-x)/r^2/sqrt (pairRadicand q x) := by
    field_simp [hr.ne',(sqrt_pos.mpr hD).ne']
  rw [hh,log_div (by positivity) (sqrt_pos.mpr hD).ne',
    log_div (mul_pos hL hR).ne' (pow_ne_zero _ hr.ne'),log_mul hL.ne' hR.ne',log_pow,log_sqrt hD.le]
  ring

theorem pairScoreL_deriv {q : ℝ×ℝ} (hr : 0<pairRadius q) {x : ℝ}
    (hx : x∈Ioo (-q.1) (2+q.2)) :
    HasDerivAt (fun u ↦ log (density x (pairParam (u,q.2)))) (pairScoreL q x) q.1 := by
  let rr (u : ℝ) := pairRadius (u,q.2)
  let zz (u : ℝ) := x-pairCenter (u,q.2)
  have hrr : HasDerivAt rr (1/2) q.1 := by
    unfold rr pairRadius
    convert (((hasDerivAt_id q.1).add_const q.2).div_const 2).const_add 1 using 1 <;> norm_num
  have hzz : HasDerivAt zz (1/2) q.1 := by
    unfold zz pairCenter
    convert ((((hasDerivAt_id q.1).const_sub q.2).div_const 2).const_add 1).const_sub x using 1 <;> norm_num
  have hL : 0<x+q.1 := by linarith [hx.1]
  have hD : 0<pairRadicand q x := by
    unfold pairRadicand
    have he : pairRadius q^2-(x-pairCenter q)^2=(x+q.1)*(2+q.2-x) := by unfold pairRadius pairCenter; ring
    nlinarith [mul_pos hL (show 0<2+q.2-x by linarith [hx.2])]
  have h := ((((hasDerivAt_id q.1).const_add x).log hL.ne').add_const (log (2+q.2-x))).sub
    ((hrr.log hr.ne').const_mul 2) |>.sub (((((hrr.pow 2).const_mul 2).sub (hzz.pow 2)).log hD.ne').const_mul (1/2))
  have he : (fun u ↦ log (density x (pairParam (u,q.2)))) =ᶠ[𝓝 q.1]
      fun u ↦ log (x+u)+log (2+q.2-x)-2*log (rr u)-(1/2)*log (2*(rr u)^2-(zz u)^2) := by
    have hcont : Continuous rr := by unfold rr pairRadius; fun_prop
    filter_upwards [hcont.continuousAt.tendsto.eventually (Ioi_mem_nhds hr),Ioi_mem_nhds (show -x<q.1 by linarith [hx.1])] with u hu hu'
    exact pairLog_exact hu ⟨by linarith only [show -x<u from hu'],hx.2⟩
  apply HasDerivAt.congr_of_eventuallyEq _ he
  convert h using 1
  · rfl
  · unfold pairScoreL pairRemL pairRadicand
    dsimp [rr,zz]
    simp only [id_eq,Pi.pow_apply,Nat.reduceSub,pow_one,Nat.cast_ofNat]
    field_simp [hL.ne',hr.ne',hD.ne']
    ring

theorem pairRadius_swap (q : ℝ×ℝ) : pairRadius (q.2,q.1)=pairRadius q := by unfold pairRadius; ring
theorem pairCenter_swap (q : ℝ×ℝ) : pairCenter (q.2,q.1)=2-pairCenter q := by unfold pairCenter; ring
theorem pairDensity_reflect {q : ℝ×ℝ} (hr : 0<pairRadius q) {x : ℝ}
    (hx : x∈Ioo (-q.1) (2+q.2)) : density (2-x) (pairParam (q.2,q.1))=density x (pairParam q) := by
  rw [pairDensity_exact (by rwa [pairRadius_swap]) (show 2-x∈Ioo (-q.2) (2+q.1) from
    ⟨by linarith [hx.2],by linarith [hx.1]⟩),pairDensity_exact hr hx,pairRadius_swap,pairCenter_swap]
  unfold criticalCore
  rw [show 2-x-(2-pairCenter q)= -(x-pairCenter q) by ring,neg_div,neg_sq]
theorem pairScore_reflect (q : ℝ×ℝ) (x : ℝ) :
    pairScoreL (q.2,q.1) (2-x)=pairScoreR q x := by
  unfold pairScoreL pairRemL pairScoreR pairRemR
  unfold pairRadicand
  rw [pairRadius_swap,pairCenter_swap,show 2-x-(2-pairCenter q)= -(x-pairCenter q) by ring,neg_sq]
  congr 1 <;> ring_nf
theorem pairScoreR_deriv {q : ℝ×ℝ} (hr : 0<pairRadius q) {x : ℝ}
    (hx : x∈Ioo (-q.1) (2+q.2)) :
    HasDerivAt (fun v ↦ log (density x (pairParam (q.1,v)))) (pairScoreR q x) q.2 := by
  have h := pairScoreL_deriv (q:=(q.2,q.1)) (by rwa [pairRadius_swap])
    (x:=2-x) ⟨by linarith [hx.2],by linarith [hx.1]⟩
  rw [pairScore_reflect] at h
  apply h.congr_of_eventuallyEq
  have hcont : Continuous (fun t : ℝ ↦ pairRadius (q.1,t)) := by unfold pairRadius; fun_prop
  filter_upwards [hcont.continuousAt.tendsto.eventually (Ioi_mem_nhds hr),Ioi_mem_nhds (show x-2<q.2 by linarith [hx.2])] with t ht ht'
  rw [pairDensity_reflect ht ⟨hx.1,by linarith only [show x-2<t from ht']⟩]


noncomputable def pairBox : Set (ℝ×ℝ) := Icc (-1/16:ℝ) (1/16) ×ˢ Icc (-1/16:ℝ) (1/16)

theorem pairBox_radicand {q : ℝ×ℝ} (hq : q∈pairBox) {x : ℝ} (hx : x∈Icc (0:ℝ) 2) :
    0<pairRadius q ∧ 0<pairRadicand q x := by
  have hq1 := hq.1
  have hq2 := hq.2
  have hr : 15/16≤pairRadius q := by unfold pairRadius; linarith [hq1.1,hq2.1]
  have hz : |x-pairCenter q|≤17/16 := by
    apply abs_le.mpr
    unfold pairCenter
    exact ⟨by linarith [hx.1,hq1.1,hq2.2],by linarith [hx.2,hq1.2,hq2.1]⟩
  have hr2 : (15/16:ℝ)^2≤pairRadius q^2 := sq_le_sq' (by linarith) hr
  have hz2 : (x-pairCenter q)^2≤(17/16:ℝ)^2 := by
    rw [←sq_abs]
    exact pow_le_pow_left₀ (abs_nonneg _) hz 2
  exact ⟨by linarith,by unfold pairRadicand; nlinarith⟩

theorem pairRemL_lipschitz :
    ∃ C≥0,∀ q∈pairBox,∀ p∈pairBox,∀ x∈Icc (0:ℝ) 2,
      |pairRemL q x-pairRemL p x|≤C*‖q-p‖ := by
  let K := pairBox ×ˢ Icc (0:ℝ) 2
  have hc : Convex ℝ K := (convex_Icc _ _ |>.prod (convex_Icc _ _)).prod (convex_Icc _ _)
  have hk : IsCompact K := (isCompact_Icc.prod isCompact_Icc).prod isCompact_Icc
  have h : ContDiffOn ℝ 1 (fun z : (ℝ×ℝ)×ℝ ↦ pairRemL z.1 z.2) K := by
    unfold pairRemL pairRadicand pairRadius pairCenter
    refine ((ContDiffOn.inv (by fun_prop) (fun z hz ↦ ?_)).neg.sub
      (ContDiffOn.div (by fun_prop) (by fun_prop) (fun z hz ↦ ?_)))
    · exact (pairBox_radicand hz.1 hz.2).1.ne'
    · exact mul_ne_zero (by norm_num) (pairBox_radicand hz.1 hz.2).2.ne'
  obtain ⟨C,hC⟩ := h.exists_lipschitzOnWith one_ne_zero hc hk
  refine ⟨C,C.coe_nonneg,?_⟩
  intro q hq p hp x hx
  have hh := hC.dist_le_mul (q,x) (show (q,x)∈K from ⟨hq,hx⟩) (p,x) (show (p,x)∈K from ⟨hp,hx⟩)
  change dist (pairRemL q x) (pairRemL p x)≤(C:ℝ)*dist (q,x) (p,x) at hh
  rw [Real.dist_eq,Prod.dist_eq,dist_self,max_eq_left dist_nonneg,dist_eq_norm] at hh
  exact hh

theorem pairRemR_reflect (q : ℝ×ℝ) (x : ℝ) :
    pairRemR q x=pairRemL (q.2,q.1) (2-x) := by
  unfold pairRemL pairRemR pairRadicand
  rw [pairRadius_swap,pairCenter_swap,show 2-x-(2-pairCenter q)= -(x-pairCenter q) by ring,neg_sq]
  ring

theorem pairRem_lipschitz :
    ∃ C≥0,∀ q∈pairBox,∀ p∈pairBox,∀ x∈Icc (0:ℝ) 2,
      |pairRemL q x-pairRemL p x|≤C*‖q-p‖ ∧
      |pairRemR q x-pairRemR p x|≤C*‖q-p‖ := by
  obtain ⟨C,hC,hLip⟩ := pairRemL_lipschitz
  refine ⟨C,hC,fun q hq p hp x hx ↦ ⟨hLip q hq p hp x hx,?_⟩⟩
  rw [pairRemR_reflect,pairRemR_reflect]
  have hh := hLip (q.2,q.1) ⟨hq.2,hq.1⟩ (p.2,p.1) ⟨hp.2,hp.1⟩ (2-x)
    ⟨by linarith [hx.2],by linarith [hx.1]⟩
  have he : ‖(q.2,q.1)-(p.2,p.1)‖=‖q-p‖ := by
    simp [Prod.norm_def,max_comm]
  rwa [he] at hh

theorem pairRemL_memLp :
    MemLp (pairRemL (0,0)) 2 (law (subuniformParam (1/2))) := by
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  have hc : ContinuousOn (pairRemL (0,0)) (Icc (0:ℝ) 2) := by
    unfold pairRemL
    apply ContinuousOn.sub (by fun_prop)
    apply ContinuousOn.div
    · fun_prop
    · unfold pairRadicand; fun_prop
    · intro x hx
      exact mul_ne_zero (by norm_num) (pairBox_radicand (q:=(0,0)) (by norm_num [pairBox]) hx).2.ne'
  obtain ⟨C,hC⟩ := isCompact_Icc.exists_bound_of_continuousOn hc
  have hm : Measurable (pairRemL (0,0)) := by unfold pairRemL pairRadicand; fun_prop
  exact MemLp.of_bound hm.aestronglyMeasurable C ((subuniform_support (by norm_num : (0:ℝ)<1/2) (by norm_num)).mono
    fun x hx ↦ hC x (Ioo_subset_Icc_self hx))

theorem pairRemR_memLp :
    MemLp (pairRemR (0,0)) 2 (law (subuniformParam (1/2))) := by
  let ν := law (subuniformParam (1/2))
  have he : ν.map (fun x : ℝ ↦ 2-x)=ν := subuniform_reflect_law (by norm_num) (by norm_num)
  have hm : Measurable (pairRemL (0,0)) := by unfold pairRemL pairRadicand; fun_prop
  have h : MemLp (pairRemL (0,0)) 2 (ν.map (fun x : ℝ ↦ 2-x)) := he.symm ▸ pairRemL_memLp
  have H : MemLp (pairRemL (0,0) ∘ fun x : ℝ ↦ 2-x) 2 ν := h.comp_of_map (by fun_prop)
  exact H.ae_eq (ae_of_all _ fun x ↦ (pairRemR_reflect (0,0) x).symm)

theorem pairScore_sum_truth {x : ℝ} (hx : x∈Ioo (0:ℝ) 2) :
    pairScoreL (0,0) x+pairScoreR (0,0) x=
      (nearestEdge x)⁻¹+criticalRadiusRem 1 (nearestEdge x) := by
  have h := criticalRadius_score_decomp (r:=1) one_pos (x:=x)
    (abs_lt.mpr ⟨by linarith [hx.1],by linarith [hx.2]⟩)
  simp only [div_one,add_sub_cancel_right] at h
  rw [←h]
  have hL : 0<x := hx.1
  have hR : 0<2-x := by linarith [hx.2]
  have hD : 0<2-(x-1)^2 := by nlinarith [mul_pos hL hR]
  have hA : 0<1-(x-1)^2 := by nlinarith [mul_pos hL hR]
  unfold pairScoreL pairRemL pairScoreR pairRemR pairRadicand pairRadius pairCenter criticalRadiusLogScore
  norm_num
  field_simp [hL.ne',hR.ne',hD.ne',hA.ne']
  ring

theorem pairRem_center :
    let ν := law (subuniformParam (1/2))
    (∫ x,pairRemL (0,0) x ∂ν)= -(∫ x,x⁻¹ ∂ν) ∧
    (∫ x,pairRemR (0,0) x ∂ν)= -(∫ x,x⁻¹ ∂ν) := by
  let ν := law (subuniformParam (1/2))
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  have he := subuniform_edge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have he' : Edge.EdgeLaw ν 1 2 ∧ Edge.EdgeDensity ν 1 2 (fun d ↦ density d (subuniformParam (1/2))) := by norm_num at he; exact he
  have hi : Integrable (fun x : ℝ ↦ x⁻¹) ν := by
    simpa only [pow_one] using Edge.inverse_moment_integrable he'.1 he'.2 1 (by norm_num)
  have hr : ν.map (fun x : ℝ ↦ 2-x)=ν := subuniform_reflect_law (by norm_num) (by norm_num)
  have hj : Integrable (fun x : ℝ ↦ (2-x)⁻¹) ν := by
    have hh : Integrable (fun x : ℝ ↦ x⁻¹) (ν.map (fun x : ℝ ↦ 2-x)) := hr.symm ▸ hi
    exact (integrable_map_measure (by fun_prop) (by fun_prop : Measurable (fun x : ℝ ↦ 2-x)).aemeasurable).mp hh
  have hmean := criticalFolded_mean
  dsimp only at hmean
  have heq := integral_map (μ:=ν) nearestEdge_measurable.aemeasurable
    (show Measurable (fun d : ℝ ↦ d⁻¹+criticalRadiusRem 1 d) by unfold criticalRadiusRem; fun_prop).aestronglyMeasurable
  rw [hmean] at heq
  have hs : (∫ x,pairScoreL (0,0) x+pairScoreR (0,0) x ∂ν)=0 := by
    rw [integral_congr_ae ((subuniform_support (by norm_num : (0:ℝ)<1/2) (by norm_num)).mono
      fun x hx ↦ pairScore_sum_truth hx)]
    exact heq.symm
  have hL : Integrable (pairScoreL (0,0)) ν := by
    apply (hi.add (pairRemL_memLp.integrable one_le_two)).congr
    exact ae_of_all _ fun x ↦ by simp [pairScoreL,Pi.add_apply]
  have hR : Integrable (pairScoreR (0,0)) ν := by
    apply (hj.add (pairRemR_memLp.integrable one_le_two)).congr
    exact ae_of_all _ fun x ↦ by simp [pairScoreR,Pi.add_apply]
  rw [integral_add hL hR] at hs
  have hRmean := integral_map (μ:=ν) (show Measurable (fun x : ℝ ↦ 2-x) by fun_prop).aemeasurable (show Measurable (pairScoreL (0,0)) by unfold pairScoreL pairRemL pairRadicand; fun_prop).aestronglyMeasurable
  rw [hr] at hRmean
  have hEq : (fun x ↦ pairScoreL (0,0) (2-x))=pairScoreR (0,0) := by funext x; exact pairScore_reflect (0,0) x
  rw [hEq] at hRmean
  have hLzero : (∫ x,pairScoreL (0,0) x ∂ν)=0 := by linarith
  have hRzero : (∫ x,pairScoreR (0,0) x ∂ν)=0 := by linarith
  have hinv := integral_map (μ:=ν) (show Measurable (fun x : ℝ ↦ 2-x) by fun_prop).aemeasurable (show Measurable (fun x : ℝ ↦ x⁻¹) by fun_prop).aestronglyMeasurable
  rw [hr] at hinv
  simp only [pairScoreL,add_zero] at hLzero
  simp only [pairScoreR,add_zero] at hRzero
  rw [integral_add hi (pairRemL_memLp.integrable one_le_two)] at hLzero
  rw [integral_add hj (pairRemR_memLp.integrable one_le_two),←hinv] at hRzero
  exact ⟨by linarith,by linarith⟩


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def CriticalPairFits (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω (ℝ×ℝ)) : Prop :=
    ∀ n>0,∀ᵐ ω ∂P,0<pairRadius (m.estimate n ω) ∧ ∀ q : ℝ×ℝ,0<pairRadius q →
      (∏ i : Fin n,density (s.obs i ω) (pairParam q))≤
      ∏ i : Fin n,density (s.obs i ω) (pairParam (m.estimate n ω))

theorem pairParam_truth : pairParam (0,0)=subuniformParam (1/2) := by
  apply PiLp.ext
  intro i
  fin_cases i <;> norm_num [pairParam,pairCenter,pairRadius,subuniformParam]

theorem pairParam_continuous : Continuous pairParam := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp [pairParam,pairCenter,pairRadius] <;> fun_prop

theorem criticalPair_fit_root (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : CriticalPairFits s m) {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, let q := m.estimate n ω
      0<pairRadius q ∧ (∀ i : Fin n,s.obs i ω∈Ioo (-q.1) (2+q.2)) ∧
      (∑ i : Fin n,pairScoreL q (s.obs i ω))=0 ∧ (∑ i : Fin n,pairScoreR q (s.obs i ω))=0 := by
  filter_upwards [hm n hn,criticalRadius_sample_support s] with ω hfit hw
  let b := m.estimate n ω
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have hb : 0<pairRadius b := hfit.1
  have h0 : 0<pairRadius (0,0) := by norm_num [pairRadius]
  have htruth : 0<∏ i : Fin n,density (x i) (pairParam (0,0)) :=
    Finset.prod_pos fun i _ ↦ pairDensity_pos h0 (by simpa using hw i)
  have hB : 0<∏ i : Fin n,density (x i) (pairParam b) := htruth.trans_le (hfit.2 (0,0) h0)
  have hfeas (i : Fin n) : x i∈Ioo (-b.1) (2+b.2) := by
    by_contra hi
    have hz : density (x i) (pairParam b)=0 :=
      boundedCap_density_off_image (by norm_num : (1/2:ℝ)<1) (pairParam_cap hb)
        (by rwa [pairParam_image hb])
    exact hB.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
  have hL : HasDerivAt (fun u ↦ ∑ i : Fin n,log (density (x i) (pairParam (u,b.2))))
      (∑ i : Fin n,pairScoreL b (x i)) b.1 :=
    HasDerivAt.fun_sum fun i _ ↦ pairScoreL_deriv hb (hfeas i)
  have hR : HasDerivAt (fun v ↦ ∑ i : Fin n,log (density (x i) (pairParam (b.1,v))))
      (∑ i : Fin n,pairScoreR b (x i)) b.2 :=
    HasDerivAt.fun_sum fun i _ ↦ pairScoreR_deriv hb (hfeas i)
  have hmax (q : ℝ×ℝ) (hq : 0<pairRadius q) (h : ∀ i : Fin n,x i∈Ioo (-q.1) (2+q.2)) :
      (∑ i : Fin n,log (density (x i) (pairParam q)))≤
        ∑ i : Fin n,log (density (x i) (pairParam b)) := by
    rw [←log_prod (fun i _ ↦ (pairDensity_pos hq (h i)).ne'),
      ←log_prod (fun i _ ↦ (pairDensity_pos hb (hfeas i)).ne')]
    exact Real.log_le_log (Finset.prod_pos fun i _ ↦ pairDensity_pos hq (h i)) (hfit.2 q hq)
  have hLmax : IsLocalMax (fun u ↦ ∑ i : Fin n,log (density (x i) (pairParam (u,b.2)))) b.1 := by
    have hcont : Continuous (fun u : ℝ ↦ pairRadius (u,b.2)) := by unfold pairRadius; fun_prop
    have hnear : ∀ᶠ u in 𝓝 b.1,∀ i : Fin n, -x i<u := eventually_all.mpr fun i ↦
      Ioi_mem_nhds (by linarith [(hfeas i).1])
    filter_upwards [hnear,hcont.continuousAt.tendsto.eventually (Ioi_mem_nhds hb)] with u hu hr
    exact hmax (u,b.2) hr fun i ↦ ⟨by linarith [hu i],(hfeas i).2⟩
  have hRmax : IsLocalMax (fun v ↦ ∑ i : Fin n,log (density (x i) (pairParam (b.1,v)))) b.2 := by
    have hcont : Continuous (fun v : ℝ ↦ pairRadius (b.1,v)) := by unfold pairRadius; fun_prop
    have hnear : ∀ᶠ v in 𝓝 b.2,∀ i : Fin n,x i-2<v := eventually_all.mpr fun i ↦
      Ioi_mem_nhds (by linarith [(hfeas i).2])
    filter_upwards [hnear,hcont.continuousAt.tendsto.eventually (Ioi_mem_nhds hb)] with v hv hr
    exact hmax (b.1,v) hr fun i ↦ ⟨(hfeas i).1,by linarith [hv i]⟩
  exact ⟨hb,hfeas,hLmax.hasDerivAt_eq_zero hL,hRmax.hasDerivAt_eq_zero hR⟩

theorem pairFit_consistent (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : CriticalPairFits s m) :
    Consistent P m.estimate (0,0) := by
  let p := subuniformParam (1/2)
  let M : EstimatorSequence Ω V :=
    ⟨fun n ω ↦ pairParam (m.estimate n ω),fun n ↦ pairParam_continuous.measurable.comp (m.measurable_estimate n)⟩
  have hp : p∈fitDomain := by norm_num [p,subuniformParam,fitDomain]
  have hcomp : BoundedTruthCompetitive s M := by
    unfold BoundedTruthCompetitive
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    symm
    have hNull : ∀ᵐ ω ∂P,M.estimate n ω∈fitDomain ∧
      (∑ i∈Finset.range n,logE (s.obs i ω) p)≤
        ∑ i∈Finset.range n,logE (s.obs i ω) (M.estimate n ω) := by
      filter_upwards [hm n hn,criticalPair_fit_root s m hm hn,criticalRadius_sample_support s] with ω hfit hroot hw
      let q := m.estimate n ω
      have hdom : pairParam q∈fitDomain := ⟨by change 0<pairRadius q/2; positivity [hfit.1],by norm_num [pairParam]⟩
      refine ⟨hdom,?_⟩
      have h0 : 0<pairRadius (0,0) := by norm_num [pairRadius]
      have htruth (i : Fin n) : 0<density (s.obs i ω) p := by
        rw [←show density (s.obs i ω) (pairParam (0,0))=density (s.obs i ω) p from congrArg (density (s.obs i ω)) pairParam_truth]
        exact pairDensity_pos h0 (by simpa using hw i)
      have hq (i : Fin n) : 0<density (s.obs i ω) (M.estimate n ω) :=
        pairDensity_pos hfit.1 (hroot.2.1 i)
      have ht (i : ℕ) (hi : i∈Finset.range n) : logE (s.obs i ω) p= (log (density (s.obs i ω) p):EReal) := by
        rw [logE,if_neg (htruth ⟨i,Finset.mem_range.mp hi⟩).ne']
      have hf (i : ℕ) (hi : i∈Finset.range n) : logE (s.obs i ω) (M.estimate n ω)=
          (log (density (s.obs i ω) (M.estimate n ω)):EReal) := by
        rw [logE,if_neg (hq ⟨i,Finset.mem_range.mp hi⟩).ne']
      rw [Finset.sum_congr rfl ht,Finset.sum_congr rfl hf,←coe_sum_ereal,←coe_sum_ereal]
      exact EReal.coe_le_coe_iff.mpr (by
        rw [←Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ log (density (s.obs i ω) p)),
          ←Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ log (density (s.obs i ω) (M.estimate n ω))),
          ←log_prod (fun i _ ↦ (htruth i).ne'),←log_prod (fun i _ ↦ (hq i).ne')]
        apply Real.log_le_log (Finset.prod_pos fun i _ ↦ htruth i)
        have he : (∏ i : Fin n,density (s.obs i ω) (pairParam (0,0)))=∏ i : Fin n,density (s.obs i ω) p :=
          Finset.prod_congr rfl fun i _ ↦ congrArg (density (s.obs i ω)) pairParam_truth
        rw [←he]
        exact hfit.2 (0,0) h0)
    exact ae_iff.mp hNull
  have hcons := boundedTruth_consistency hp (by norm_num [p,subuniformParam]) (by norm_num [p,subuniformParam]) s M hcomp
  let T (p : V) : ℝ×ℝ := (2*p 1-p 0,p 0+2*p 1-2)
  have hT : Continuous T := by
    have h1 : Continuous (fun p : V ↦ p 1) := PiLp.continuous_apply 2 _ 1
    have h0 : Continuous (fun p : V ↦ p 0) := PiLp.continuous_apply 2 _ 0
    unfold T
    exact ((h1.const_mul 2).sub h0).prodMk ((h0.add (h1.const_mul 2)).sub continuous_const)
  have hTp : T p=(0,0) := by norm_num [T,p,subuniformParam]
  have hTM (q : ℝ×ℝ) : T (pairParam q)=q := by
    apply Prod.ext <;> change _ = _ <;> simp [T,pairParam,pairRadius,pairCenter] <;> ring
  rw [Consistent,tendstoInMeasure_iff_norm] at hcons ⊢
  intro ε hε
  obtain ⟨δ,hδ,hsub⟩ := Metric.continuousAt_iff.mp (hT.continuousAt (x:=p)) ε hε
  have H := hcons δ hδ
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro ω hw
  by_contra! hh
  have hd : dist (M.estimate n ω) p<δ := by rw [dist_eq_norm]; exact lt_of_not_ge hh
  have h := hsub hd
  rw [hTp,show T (M.estimate n ω)=m.estimate n ω from hTM _] at h
  rw [dist_eq_norm] at h
  exact not_lt_of_ge hw h


/-- Exact inverse contrast, with two lower bounds on disjoint pieces of
the outward displacement. Inward displacement only increases the
absolute contrast. -/
theorem inverse_chord_lower {d a t δ : ℝ} (hd : 0<d) (ha : 0<d+a)
    (ht : 0≤t) (htd : t≤d) (hta : t≤ |a|) (had : |a|≤δ) :
    t/2*(d⁻¹)^2+(|a|-t)/(d+δ)^2≤ |(d+a)⁻¹-d⁻¹| := by
  let M := |a|
  have hM : 0≤M := abs_nonneg _
  have hD : 0<d+δ := by linarith
  have hMp : 0<d+M := by positivity
  have htP : 0<d+t := by positivity
  have hA : 0<d*(d+a) := mul_pos hd ha
  have hE : (d+a)⁻¹-d⁻¹= -a/(d*(d+a)) := by field_simp [hd.ne',ha.ne']; ring
  rw [hE,abs_div,abs_neg,abs_of_pos hA]
  change t/2*(d⁻¹)^2+(M-t)/(d+δ)^2≤M/(d*(d+a))
  have h1 : M/(d*(d+M))≤M/(d*(d+a)) := by
    apply div_le_div_of_nonneg_left hM hA
    exact mul_le_mul_of_nonneg_left (by linarith [le_abs_self a]) hd.le
  have hsplit : M/(d*(d+M))=t/(d*(d+t))+(M-t)/((d+t)*(d+M)) := by
    field_simp [hd.ne',hMp.ne',htP.ne']
    ring
  have htBound : t/2*(d⁻¹)^2≤t/(d*(d+t)) := by
    have hh : d*(d+t)≤2*d^2 := by nlinarith [mul_le_mul_of_nonneg_left htd hd.le]
    have h := div_le_div_of_nonneg_left ht (mul_pos hd htP) hh
    refine le_trans ?_ h
    rw [show t/2*(d⁻¹)^2=t/(2*d^2) by ring]
  have hrest : (M-t)/(d+δ)^2≤(M-t)/((d+t)*(d+M)) := by
    apply div_le_div_of_nonneg_left (sub_nonneg.mpr hta) (mul_pos htP hMp)
    rw [pow_two]
    exact mul_le_mul (by linarith [hta.trans had]) (by linarith [had]) hMp.le hD.le
  apply le_trans _ h1
  rw [hsplit]
  exact add_le_add htBound hrest

/-- The fixed-width preliminary box can be made small enough to dominate
any bounded smooth score curvature. This uses the divergent critical
inverse-square moment, not an assumed local Hessian. -/
theorem pair_preliminary_curvature (s : IIDSample P (law (subuniformParam (1/2)))) (C : ℝ) (hC : 0≤C) :
    ∃ δ>0,δ≤1/16 ∧
      (∀ᵐ ω ∂P, ∀ᶠ (n : ℕ) in atTop,
        C*(n:ℝ)≤∑ i∈Finset.range n,(s.obs i ω+δ)⁻¹^2 ∧
        C*(n:ℝ)≤∑ i∈Finset.range n,(2-s.obs i ω+δ)⁻¹^2) := by
  let ν := law (subuniformParam (1/2))
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  have he := subuniform_edge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have he' : Edge.EdgeLaw ν 1 2 ∧ Edge.EdgeDensity ν 1 2 (fun d ↦ density d (subuniformParam (1/2))) := by norm_num at he; exact he
  have h := Edge.Gaussian.critical_second_limit he'.1 he'.2
  obtain ⟨k,hk,hlog⟩ := ((h.eventually (Ioi_mem_nhds (show (1/2:ℝ)<1 by norm_num))).and
    ((tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).eventually (eventually_gt_atTop (8*(C+1))))).exists
  let δ := min (1/16:ℝ) (criticalCutoff k)
  have hδ : 0<δ := lt_min (by norm_num) (criticalCutoff_pos k)
  refine ⟨δ,hδ,min_le_left _ _,?_⟩
  let f (x : ℝ) := (tailInverse (criticalCutoff k) x)^2
  have hmean : 4*C<∫ x,f x ∂ν := by
    have hp : (1/2:ℝ)<(∫ x,f x ∂ν)/log k := hk
    have hlogbig : 8*(C+1)<log k := hlog
    have hlog' : 0<log k := by linarith
    have hh := (lt_div_iff₀ hlog').mp hp
    linarith
  have hf : Measurable f := (measurable_tailInverse _).pow_const _
  have hi : Integrable f ν := (memLp_two_iff_integrable_sq (measurable_tailInverse _).aestronglyMeasurable).mp
    (tailInverse_memLp (criticalCutoff_pos k) ν)
  let R := radiusReflectedSample s
  filter_upwards [s.empiricalMean_tendsto_ae hf hi,R.empiricalMean_tendsto_ae hf hi,criticalRadius_sample_support s] with ω hL hR hw
  have hpoint (x : ℝ) (hx : 0<x) : f x≤4*(x+δ)⁻¹^2 := by
    by_cases h : x∈Ioi (criticalCutoff k)
    · unfold f tailInverse
      rw [indicator_of_mem h]
      have hδx : δ≤x := (min_le_right _ _).trans h.le
      have hh : x+δ≤2*x := by linarith
      have hp : 0<x+δ := by positivity
      have hInv : x⁻¹≤2*(x+δ)⁻¹ := by
        rw [←div_eq_mul_inv]
        apply (le_div_iff₀ hp).mpr
        calc
          x⁻¹*(x+δ)≤x⁻¹*(2*x) := mul_le_mul_of_nonneg_left hh (inv_nonneg.mpr hx.le)
          _=2 := by field_simp
      nlinarith [pow_le_pow_left₀ (inv_nonneg.mpr hx.le) hInv 2]
    · unfold f tailInverse
      rw [indicator_of_notMem h,zero_pow (by norm_num : (2:ℕ)≠0)]
      positivity
  filter_upwards [hL.eventually (Ioi_mem_nhds hmean),hR.eventually (Ioi_mem_nhds hmean),
    eventually_gt_atTop (0:ℕ)] with n hLn hRn hn
  have hn0 : 0<(n:ℝ) := by positivity
  have hb (X : ℕ→ℝ) (hX : ∀ i,0<X i)
      (h : 4*C<(n:ℝ)⁻¹*(∑ i∈Finset.range n,f (X i))) :
      C*(n:ℝ)≤∑ i∈Finset.range n,(X i+δ)⁻¹^2 := by
    have hsum := Finset.sum_le_sum (s:=Finset.range n) fun i _ ↦ hpoint (X i) (hX i)
    rw [←Finset.mul_sum] at hsum
    rw [←div_eq_inv_mul] at h
    have hh := (lt_div_iff₀ hn0).mp h
    linarith
  exact ⟨hb (fun i ↦ s.obs i ω) (fun i ↦ (hw i).1) hLn,
    hb (fun i ↦ 2-s.obs i ω) (fun i ↦ by linarith [(hw i).2]) hRn⟩

/-- A stationarity equation and a bounded smooth perturbation force
critical rate localization whenever the coordinate of largest error
has sufficient inverse-square curvature. -/
theorem pair_root_critical_bound {n : ℕ} (x : Fin n→ℝ) (q : ℝ×ℝ)
    {C δ t r B : ℝ} (hC : 0≤C) (hδ : δ≤1/16) (ht : 0<t) (hr : 0<r)
    (hqt : ‖q‖≤δ) (hx : ∀ i,x i∈Ioo (0:ℝ) 2)
    (hqf : ∀ i,x i∈Ioo (-q.1) (2+q.2))
    (hL : ∑ i,pairScoreL q (x i)=0) (hR : ∑ i,pairScoreR q (x i)=0)
    (hLip : ∀ p∈pairBox,∀ p'∈pairBox,∀ x∈Icc (0:ℝ) 2,
      |pairRemL p x-pairRemL p' x|≤C*‖p-p'‖ ∧
      |pairRemR p x-pairRemR p' x|≤C*‖p-p'‖)
    (hclear : ∀ i,t≤x i ∧ t≤2-x i)
    (hcurvL : C*(n:ℝ)≤∑ i,(x i+δ)⁻¹^2)
    (hcurvR : C*(n:ℝ)≤∑ i,(2-x i+δ)⁻¹^2)
    (hvarL : r^2/2≤∑ i,(x i)⁻¹^2)
    (hvarR : r^2/2≤∑ i,(2-x i)⁻¹^2)
    (hscoreL : |∑ i,pairScoreL (0,0) (x i)|≤B*r)
    (hscoreR : |∑ i,pairScoreR (0,0) (x i)|≤B*r)
    (hsmall : C*(n:ℝ)≤r^2/8) (hM : B*r<t*(r^2/8)) :
    ‖q‖<t := by
  let M := ‖q‖
  have hBox : q∈pairBox := by
    have h1 : |q.1|≤δ := (by simpa only [Real.norm_eq_abs] using norm_fst_le q : |q.1|≤‖q‖).trans hqt
    have h2 : |q.2|≤δ := (by simpa only [Real.norm_eq_abs] using norm_snd_le q : |q.2|≤‖q‖).trans hqt
    constructor
    · change -1/16≤q.1 ∧ q.1≤1/16
      rw [neg_div]
      exact abs_le.mp (h1.trans hδ)
    · change -1/16≤q.2 ∧ q.2≤1/16
      rw [neg_div]
      exact abs_le.mp (h2.trans hδ)
  have h0 : ((0,0) : ℝ×ℝ)∈pairBox := by norm_num [pairBox]
  by_contra! htM
  have hgen (d : Fin n→ℝ) (a : ℝ) (R R0 : Fin n→ℝ)
      (haM : |a|=M) (hd : ∀ i,0<d i) (hda : ∀ i,0<d i+a)
      (hcl : ∀ i,t≤d i)
      (hcurv : C*(n:ℝ)≤∑ i,(d i+δ)⁻¹^2)
      (hvar : r^2/2≤∑ i,(d i)⁻¹^2)
      (hroot : ∑ i,((d i+a)⁻¹+R i)=0)
      (hscore : |∑ i,((d i)⁻¹+R0 i)|≤B*r)
      (hrem : ∀ i,|R i-R0 i|≤C*M) : False := by
    have hch (i : Fin n) := inverse_chord_lower (δ:=δ) (t:=t) (hd i) (hda i) ht.le (hcl i)
      (by rw [haM]; exact htM) (by rw [haM]; exact hqt)
    have hsum := Finset.sum_le_sum (s:=Finset.univ) fun i _ ↦ hch i
    simp only [Finset.sum_add_distrib,←Finset.mul_sum,haM] at hsum
    have hnon : ∀ i : Fin n,0<d i+δ := fun i ↦ by linarith [hd i,haM,hqt,abs_nonneg a]
    have hcurv' : C*(n:ℝ)≤∑ i : Fin n,1/(d i+δ)^2 := by
      simpa [inv_pow,one_div] using hcurv
    have hsum' : t/2*(∑ i,(d i)⁻¹^2)+(M-t)*(C*(n:ℝ))≤∑ i,|(d i+a)⁻¹-(d i)⁻¹| := by
      have hh : (∑ i : Fin n,(M-t)/(d i+δ)^2)=(M-t)*∑ i,1/(d i+δ)^2 := by
        rw [Finset.mul_sum]
        apply Finset.sum_congr rfl
        intro i _
        ring
      rw [hh] at hsum
      exact (add_le_add le_rfl (mul_le_mul_of_nonneg_left hcurv' (sub_nonneg.mpr htM))).trans hsum
    have hsame : (∑ i : Fin n,|(d i+a)⁻¹-(d i)⁻¹|)=
        |∑ i : Fin n,((d i+a)⁻¹-(d i)⁻¹)| := by
      rcases le_total 0 a with ha|ha
      · have hh (i : Fin n) : (d i+a)⁻¹-(d i)⁻¹≤0 :=
          sub_nonpos.mpr ((inv_le_inv₀ (hda i) (hd i)).mpr (by linarith))
        rw [abs_of_nonpos (Finset.sum_nonpos fun i _ ↦ hh i),←Finset.sum_neg_distrib]
        exact Finset.sum_congr rfl fun i _ ↦ abs_of_nonpos (hh i)
      · have hh (i : Fin n) : 0≤(d i+a)⁻¹-(d i)⁻¹ :=
          sub_nonneg.mpr ((inv_le_inv₀ (hd i) (hda i)).mpr (by linarith))
        rw [abs_of_nonneg (Finset.sum_nonneg fun i _ ↦ hh i)]
        exact Finset.sum_congr rfl fun i _ ↦ abs_of_nonneg (hh i)
    have heq : (∑ i : Fin n,((d i+a)⁻¹-(d i)⁻¹))=
        -(∑ i : Fin n,((d i)⁻¹+R0 i))-(∑ i : Fin n,(R i-R0 i)) := by
      rw [Finset.sum_add_distrib] at hroot
      simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib]
      linarith only [hroot]
    have hrem' : |∑ i : Fin n,(R i-R0 i)|≤C*(n:ℝ)*M := by
      apply (Finset.abs_sum_le_sum_abs _ _).trans
      calc
        _ ≤ ∑ i : Fin n,C*M := Finset.sum_le_sum fun i _ ↦ hrem i
        _ = _ := by simp; ring
    rw [hsame,heq] at hsum'
    have hsc : |-(∑ i : Fin n,((d i)⁻¹+R0 i))|≤B*r := by rw [abs_neg]; exact hscore
    have hu := (abs_sub (-(∑ i : Fin n,((d i)⁻¹+R0 i))) (∑ i : Fin n,(R i-R0 i))).trans (add_le_add hsc hrem')
    have hh := hsum'.trans hu
    have hvar' := mul_le_mul_of_nonneg_left hvar (div_nonneg ht.le (by norm_num : (0:ℝ)≤2))
    have hsm := mul_le_mul_of_nonneg_left hsmall ht.le
    nlinarith only [hh,hvar',hsm,hM]
  rcases le_total |q.1| |q.2| with h|h
  · have hqM : |q.2|=M := by simp [M,Prod.norm_def,Real.norm_eq_abs,max_eq_right h]
    exact hgen (fun i ↦ 2-x i) q.2 (fun i ↦ pairRemR q (x i)) (fun i ↦ pairRemR (0,0) (x i))
      hqM (fun i ↦ by linarith [(hx i).2]) (fun i ↦ by linarith [(hqf i).2])
      (fun i ↦ (hclear i).2) hcurvR hvarR
      (by simpa [pairScoreR,show ∀ i,2-x i+q.2=2+q.2-x i from fun _ ↦ by ring] using hR)
      (by simpa [pairScoreR] using hscoreR)
      (fun i ↦ by simpa [M,show ((0,0):ℝ×ℝ)=0 from rfl] using (hLip q hBox (0,0) h0 (x i) (Ioo_subset_Icc_self (hx i))).2)
  · have hqM : |q.1|=M := by simp [M,Prod.norm_def,Real.norm_eq_abs,max_eq_left h]
    exact hgen x q.1 (fun i ↦ pairRemL q (x i)) (fun i ↦ pairRemL (0,0) (x i))
      hqM (fun i ↦ (hx i).1) (fun i ↦ by linarith [(hqf i).1])
      (fun i ↦ (hclear i).1) hcurvL hvarL
      (by simpa [pairScoreL] using hL) (by simpa [pairScoreL] using hscoreL)
      (fun i ↦ by simpa [M,show ((0,0):ℝ×ℝ)=0 from rfl] using (hLip q hBox (0,0) h0 (x i) (Ioo_subset_Icc_self (hx i))).1)


theorem pair_zero_of_coords {A B : ℕ→Ω→ℝ}
    (hA : TendstoInMeasure P A atTop (fun _ ↦ 0))
    (hB : TendstoInMeasure P B atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ (A n ω,B n ω)) atTop (fun _ ↦ (0,0)) := by
  rw [tendstoInMeasure_iff_norm] at *
  intro ε hε
  have h := (hA ε hε).add (hB ε hε)
  rw [add_zero] at h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le)
  intro n
  apply (measure_union_le (μ:=P) {ω | ε≤‖A n ω-0‖} {ω | ε≤‖B n ω-0‖}).trans'
  apply measure_mono
  intro ω hw
  change ε≤‖(A n ω,B n ω)-(0,0)‖ at hw
  rw [show (A n ω,B n ω)-(0,0)=(A n ω,B n ω) by ext <;> simp,Prod.norm_def] at hw
  rcases le_max_iff.mp hw with h|h
  · exact Or.inl (by simpa using h)
  · exact Or.inr (by simpa using h)

noncomputable def pairTruthScore (s : IIDSample P (law (subuniformParam (1/2)))) (n : ℕ) (ω : Ω) : ℝ×ℝ :=
    ((∑ i∈Finset.range n,pairScoreL (0,0) (s.obs i ω))/criticalRate n,
     (∑ i∈Finset.range n,pairScoreR (0,0) (s.obs i ω))/criticalRate n)

theorem pairTruthScore_limit (s : IIDSample P (law (subuniformParam (1/2)))) :
    TendstoInDistribution (pairTruthScore s) atTop id (fun _ ↦ P)
      ((gaussianReal 0 1).prod (gaussianReal 0 1)) := by
  let ν := law (subuniformParam (1/2))
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  have h := subuniform_critical_two_edge_score s
  apply limit_of_sub_tendstoInMeasure h
  · intro n
    unfold pairTruthScore pairScoreL pairScoreR pairRemL pairRemR pairRadicand
    have hi i := (s.law i).aemeasurable
    fun_prop
  · have hmL : Measurable (pairRemL (0,0)) := by unfold pairRemL pairRadicand; fun_prop
    have hmR : Measurable (pairRemR (0,0)) := by unfold pairRemR pairRadicand; fun_prop
    have hL := Edge.Gaussian.remainder_sum_negligible s hmL pairRemL_memLp
    have hR := Edge.Gaussian.remainder_sum_negligible s hmR pairRemR_memLp
    have h := pair_zero_of_coords hL hR
    apply h.congr_left
    intro n
    exact ae_of_all _ fun ω ↦ by
      apply Prod.ext
      · change _/criticalRate n = (pairTruthScore s n ω).1-_
        unfold pairTruthScore pairScoreL Edge.score
        simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,Finset.sum_add_distrib,
          ←Finset.mul_sum,pairRem_center.1]
        ring
      · change _/criticalRate n = (pairTruthScore s n ω).2-_
        unfold pairTruthScore pairScoreR Edge.score
        simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,Finset.sum_add_distrib,
          ←Finset.mul_sum,pairRem_center.2]
        have he (i : ℕ) : 2+0-s.obs i ω=2-s.obs i ω := by ring
        ring

theorem critical_n_div_rate_sq :
    Tendsto (fun n : ℕ ↦ (n:ℝ)/(criticalRate n)^2) atTop (𝓝 0) := by
  have h := (tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).inv_tendsto_atTop
  apply (show Tendsto (fun n : ℕ ↦ (log n)⁻¹) atTop (𝓝 0) from h).congr'
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hn' : (1:ℝ)<n := by exact_mod_cast hn
  have hln := log_pos hn'
  have hn0 : 0<(n:ℝ) := by positivity
  unfold criticalRate
  rw [sq_sqrt (mul_nonneg hn0.le hln.le)]
  field_simp [hn0.ne',hln.ne']

theorem pair_bad_union {A B : ℕ→Set Ω}
    (hA : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0))
    (hB : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (A n∪B n)) atTop (𝓝 0) := by
  have h := hA.add hB
  rw [add_zero] at h
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le) (fun _ ↦ measure_union_le _ _)

theorem pair_bad_real_to_enn {A : ℕ→Set Ω}
    (h : Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) := by
  have hh := ENNReal.tendsto_ofReal h
  rw [ENNReal.ofReal_zero] at hh
  exact hh.congr fun n ↦ ENNReal.ofReal_toReal (measure_ne_top _ _)

/-- Localization of the actual two-endpoint MLE at the critical rate.
The comparison uses the full stationary equations, consistency, and
divergent critical curvature on a fixed small box. -/
theorem criticalPair_tight (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : CriticalPairFits s m) :
    BoundedInProbability P (fun n ω ↦ criticalRate n • m.estimate n ω) := by
  let ν := law (subuniformParam (1/2))
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  have he := subuniform_edge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have he' : Edge.EdgeLaw ν 1 2 ∧ Edge.EdgeDensity ν 1 2 (fun d ↦ density d (subuniformParam (1/2))) := by norm_num at he; exact he
  let R := radiusReflectedSample s
  let r := criticalRate
  obtain ⟨C,hC,hLip⟩ := pairRem_lipschitz
  obtain ⟨δ,hδ,hδsmall,hCurv⟩ := pair_preliminary_curvature s C hC
  let F n := {ω | δ≤‖m.estimate n ω‖}
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := by
    have h := pairFit_consistent s m hm
    rw [Consistent,tendstoInMeasure_iff_norm] at h
    simpa [F,show ((0,0):ℝ×ℝ)=0 from rfl] using h δ hδ
  let A (n : ℕ) := {ω | C*(n:ℝ)≤∑ i∈Finset.range n,(s.obs i ω+δ)⁻¹^2 ∧
    C*(n:ℝ)≤∑ i∈Finset.range n,(2-s.obs i ω+δ)⁻¹^2}
  have hAm (n : ℕ) : NullMeasurableSet (A n) P := by
    have hi i := (s.law i).aemeasurable
    change NullMeasurableSet ({ω | C*(n:ℝ)≤∑ i∈Finset.range n,(s.obs i ω+δ)⁻¹^2} ∩
      {ω | C*(n:ℝ)≤∑ i∈Finset.range n,(2-s.obs i ω+δ)⁻¹^2}) P
    exact (nullMeasurableSet_le aemeasurable_const (by fun_prop)).inter (nullMeasurableSet_le aemeasurable_const (by fun_prop))
  have hA : Tendsto (fun n ↦ P (A n)ᶜ) atTop (𝓝 0) := by
    -- Null-measurable events may be replaced by measurable representatives.
    let B (n : ℕ) := toMeasurable P (A n)
    have hB (n : ℕ) : MeasurableSet (B n) := measurableSet_toMeasurable _ _
    have hEq (n : ℕ) : A n=ᵐ[P]B n := (hAm n).toMeasurable_ae_eq.symm
    have he := ae_all_iff.mpr hEq
    have hh : ∀ᵐ ω ∂P,∀ᶠ n in atTop,ω∈B n := by
      filter_upwards [hCurv,he] with ω h1 h2
      filter_upwards [h1] with n hn
      exact (h2 n).mp hn
    exact (tendsto_measure_compl_of_ae_eventually hB hh).congr fun n ↦
      measure_congr (hEq n).compl.symm
  let L n := {ω | 1/2≤ |(∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(r n)^2-1|}
  let J n := {ω | 1/2≤ |(∑ i∈Finset.range n,(R.obs i ω)⁻¹^2)/(r n)^2-1|}
  have hL : Tendsto (fun n ↦ P (L n)) atTop (𝓝 0) := by
    have h := tendstoInMeasure_iff_norm.mp (Edge.Gaussian.critical_square_lln he'.1 he'.2 s) (1/2) (by norm_num)
    simpa [L,r,Real.norm_eq_abs] using h
  have hJ : Tendsto (fun n ↦ P (J n)) atTop (𝓝 0) := by
    have h := tendstoInMeasure_iff_norm.mp (Edge.Gaussian.critical_square_lln he'.1 he'.2 R) (1/2) (by norm_num)
    simpa [J,r,Real.norm_eq_abs] using h
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨B,hB,hBt⟩ := (boundedInProbability_of_limit (pairTruthScore_limit s)) (η/2) hη2
  let K := 8*(B+1)
  have hK : 0<K := by dsimp [K]; positivity
  let D n := {ω | ∃ i : Fin n,s.obs i ω≤K/r n}
  let E n := {ω | ∃ i : Fin n,R.obs i ω≤K/r n}
  have hD := pair_bad_real_to_enn (Edge.Gaussian.critical_clearance he'.1 s K hK)
  have hE := pair_bad_real_to_enn (Edge.Gaussian.critical_clearance he'.1 R K hK)
  let Bad n := ((((F n∪(A n)ᶜ)∪L n)∪J n)∪D n)∪E n
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    pair_bad_union (pair_bad_union (pair_bad_union (pair_bad_union (pair_bad_union hF hA) hL) hJ) hD) hE
  have hsmall := critical_n_div_rate_sq.const_mul C
  rw [mul_zero] at hsmall
  have hsmall := hsmall.eventually (Iio_mem_nhds (show (0:ℝ)<1/8 by norm_num))
  refine ⟨K,hK.le,?_⟩
  filter_upwards [hBt,hBad.eventually (Iio_mem_nhds hη2),hsmall,
    criticalRate_atTop.eventually (eventually_gt_atTop 0),eventually_gt_atTop (0:ℕ)] with n hT hBad' hs hr hn
  have hr' : 0<r n := hr
  have hsmall' : C*(n:ℝ)≤(r n)^2/8 := by
    have h : C*((n:ℝ)/(r n)^2)<1/8 := by simpa [r] using hs
    rw [←mul_div_assoc] at h
    have hh := (div_lt_iff₀ (sq_pos_of_pos hr')).mp h
    linarith
  let T := {ω | B<‖pairTruthScore s n ω‖}
  have hsub : ∀ᵐ ω ∂P,ω∈{ω | K<‖r n • m.estimate n ω‖}→ω∈T∪Bad n := by
    filter_upwards [criticalPair_fit_root s m hm hn,criticalRadius_sample_support s] with ω hroot hw
    intro hbig
    by_contra hnot
    have hgood : ω∉Bad n := fun hb ↦ hnot (Or.inr hb)
    have hT' : ‖pairTruthScore s n ω‖≤B := le_of_not_gt fun h ↦ hnot (Or.inl h)
    have hqq : ‖m.estimate n ω‖≤δ := le_of_lt (lt_of_not_ge fun h ↦ hgood (Or.inl (Or.inl (Or.inl (Or.inl (Or.inl h))))))
    have hA' : ω∈A n := by
      by_contra hh
      exact hgood (Or.inl (Or.inl (Or.inl (Or.inl (Or.inr hh)))))
    have hL' : ω∉L n := fun h ↦ hgood (Or.inl (Or.inl (Or.inl (Or.inr h))))
    have hJ' : ω∉J n := fun h ↦ hgood (Or.inl (Or.inl (Or.inr h)))
    have hD' : ω∉D n := fun h ↦ hgood (Or.inl (Or.inr h))
    have hE' : ω∉E n := fun h ↦ hgood (Or.inr h)
    have hvarL : (r n)^2/2≤∑ i∈Finset.range n,(s.obs i ω)⁻¹^2 := by
      change ¬ 1/2≤ |(∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(r n)^2-1| at hL'
      have hh := abs_lt.mp (lt_of_not_ge hL')
      have hp : (1/2:ℝ)<(∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(r n)^2 := by linarith [hh.1]
      have ht := (lt_div_iff₀ (sq_pos_of_pos hr')).mp hp
      linarith
    have hvarR : (r n)^2/2≤∑ i∈Finset.range n,(R.obs i ω)⁻¹^2 := by
      change ¬ 1/2≤ |(∑ i∈Finset.range n,(R.obs i ω)⁻¹^2)/(r n)^2-1| at hJ'
      have hh := abs_lt.mp (lt_of_not_ge hJ')
      have hp : (1/2:ℝ)<(∑ i∈Finset.range n,(R.obs i ω)⁻¹^2)/(r n)^2 := by linarith [hh.1]
      have ht := (lt_div_iff₀ (sq_pos_of_pos hr')).mp hp
      linarith
    have hscoreL : |∑ i∈Finset.range n,pairScoreL (0,0) (s.obs i ω)|≤B*r n := by
      have h := (norm_fst_le (pairTruthScore s n ω)).trans hT'
      change ‖(∑ i∈Finset.range n,pairScoreL (0,0) (s.obs i ω))/r n‖≤B at h
      rw [Real.norm_eq_abs,abs_div,abs_of_pos hr'] at h
      exact (div_le_iff₀ hr').mp h
    have hscoreR : |∑ i∈Finset.range n,pairScoreR (0,0) (s.obs i ω)|≤B*r n := by
      have h := (norm_snd_le (pairTruthScore s n ω)).trans hT'
      change ‖(∑ i∈Finset.range n,pairScoreR (0,0) (s.obs i ω))/r n‖≤B at h
      rw [Real.norm_eq_abs,abs_div,abs_of_pos hr'] at h
      exact (div_le_iff₀ hr').mp h
    have ht := pair_root_critical_bound (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω) hC hδsmall
      (div_pos hK hr') hr' hqq (fun i ↦ hw i) hroot.2.1 hroot.2.2.1 hroot.2.2.2 hLip
      (fun i ↦ ⟨(lt_of_not_ge fun h ↦ hD' ⟨i,h⟩).le,(lt_of_not_ge fun h ↦ hE' ⟨i,h⟩).le⟩)
      (by rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i ω+δ)⁻¹^2)]; exact hA'.1)
      (by rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (2-s.obs i ω+δ)⁻¹^2)]; exact hA'.2)
      (by rwa [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i ω)⁻¹^2)])
      (by rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (2-s.obs i ω)⁻¹^2)]; exact hvarR)
      (by rwa [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ pairScoreL (0,0) (s.obs i ω))])
      (by rwa [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ pairScoreR (0,0) (s.obs i ω))])
      hsmall' (by
        have he : K/r n*((r n)^2/8)=K*r n/8 := by field_simp [hr'.ne'] <;> ring
        rw [he]
        dsimp [K]
        nlinarith [hr'])
    have hbig' : K<‖r n • m.estimate n ω‖ := hbig
    rw [norm_smul,Real.norm_of_nonneg hr'.le] at hbig'
    have hh := (lt_div_iff₀ hr').mp ht
    nlinarith
  exact ((measure_mono_ae hsub).trans (measure_union_le _ _)).trans_lt (by
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hT hBad')


/-- Uniform relative clearance permits reciprocal-chord linearization
of both full stationary equations. -/
theorem pair_root_linearization {n : ℕ} (x : Fin n→ℝ) (q : ℝ×ℝ)
    {C K ρ r : ℝ} (hC : 0≤C) (hK : 0≤K) (hρ : 0≤ρ) (hρ2 : ρ≤1/2) (hr : 0<r)
    (hq : q∈pairBox) (hqt : ‖q‖≤K/r) (hx : ∀ i,x i∈Ioo (0:ℝ) 2)
    (hqf : ∀ i,x i∈Ioo (-q.1) (2+q.2))
    (hL : ∑ i,pairScoreL q (x i)=0) (hR : ∑ i,pairScoreR q (x i)=0)
    (hLip : ∀ p∈pairBox,∀ p'∈pairBox,∀ x∈Icc (0:ℝ) 2,
      |pairRemL p x-pairRemL p' x|≤C*‖p-p'‖ ∧
      |pairRemR p x-pairRemR p' x|≤C*‖p-p'‖)
    (hclear : ∀ i,K/r≤ρ*x i ∧ K/r≤ρ*(2-x i))
    (hvarL : |(∑ i,(x i)⁻¹^2)/r^2-1|≤ρ)
    (hvarR : |(∑ i,(2-x i)⁻¹^2)/r^2-1|≤ρ) :
    ‖r • q-((∑ i,pairScoreL (0,0) (x i))/r,(∑ i,pairScoreR (0,0) (x i))/r)‖≤
      K*(ρ+2*ρ*(1+ρ))+C*K*((n:ℝ)/r^2) := by
  have h0 : ((0,0):ℝ×ℝ)∈pairBox := by norm_num [pairBox]
  have hgen (d : Fin n→ℝ) (a : ℝ) (rem rem0 : Fin n→ℝ)
      (ha : |a|≤K/r) (hd : ∀ i,0<d i) (hda : ∀ i,0<d i+a)
      (hcl : ∀ i,K/r≤ρ*d i)
      (hvar : |(∑ i,(d i)⁻¹^2)/r^2-1|≤ρ)
      (hs : ∑ i,((d i+a)⁻¹+rem i)=0)
      (hrem : ∀ i,|rem i-rem0 i|≤C*K/r) :
      |r*a-(∑ i,((d i)⁻¹+rem0 i))/r|≤K*(ρ+2*ρ*(1+ρ))+C*K*((n:ℝ)/r^2) := by
    let A := (∑ i : Fin n,(d i)⁻¹^2)/r^2
    let B := (∑ i : Fin n,(d i*(d i+a))⁻¹)/r^2
    have hAB : |B-A|≤2*ρ*A := by
      unfold B A
      rw [←sub_div,abs_div,abs_of_nonneg (sq_nonneg r),←Finset.sum_sub_distrib]
      apply (div_le_div_of_nonneg_right (Finset.abs_sum_le_sum_abs _ _) (sq_nonneg r)).trans
      have hh := Finset.sum_le_sum (s:=Finset.univ) fun i _ ↦ Edge.Gaussian.shift_error (hd i) hρ hρ2
        (ha.trans (hcl i))
      rw [←Finset.mul_sum] at hh
      exact (div_le_div_of_nonneg_right hh (sq_nonneg r)).trans_eq (by ring)
    have hA : |A-1|≤ρ := hvar
    have hAhi : A≤1+ρ := by linarith [(abs_le.mp hA).2]
    have hB : |1-B|≤ρ+2*ρ*(1+ρ) := by
      rw [abs_sub_comm]
      have h := abs_add_le (B-A) (A-1)
      rw [sub_add_sub_cancel] at h
      exact h.trans (by
        have hh := mul_le_mul_of_nonneg_left hAhi (by positivity : 0≤2*ρ)
        linarith)
    let T := ∑ i : Fin n,((d i)⁻¹+rem0 i)
    let D := ∑ i : Fin n,(rem i-rem0 i)
    have he : T-a*(∑ i : Fin n,(d i*(d i+a))⁻¹)+D=0 := by
      unfold T D
      rw [Finset.mul_sum,←Finset.sum_sub_distrib,←Finset.sum_add_distrib]
      have hh : (∑ i : Fin n,((d i)⁻¹+rem0 i-a*(d i*(d i+a))⁻¹+(rem i-rem0 i)))=
          ∑ i : Fin n,((d i+a)⁻¹+rem i) := by
        apply Finset.sum_congr rfl
        intro i _
        field_simp [(hd i).ne',(hda i).ne']
        ring
      rw [hh,hs]
    have heq : r*a-T/r=r*a*(1-B)+D/r := by
      unfold B
      field_simp [hr.ne']
      simp only [one_div]
      linear_combination -he
    have hD : |D/r|≤C*K*((n:ℝ)/r^2) := by
      unfold D
      rw [abs_div,abs_of_pos hr]
      apply (div_le_div_of_nonneg_right (Finset.abs_sum_le_sum_abs _ _) hr.le).trans
      have hh := Finset.sum_le_sum (s:=Finset.univ) fun i _ ↦ hrem i
      apply (div_le_div_of_nonneg_right hh hr.le).trans_eq
      simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
      ring
    have hRa : |r*a|≤K := by
      rw [abs_mul,abs_of_pos hr]
      have h := (le_div_iff₀ hr).mp ha
      linarith [show |a| * r=r*|a| by ring]
    change |r*a-T/r|≤_
    rw [heq]
    apply (abs_add_le _ _).trans
    rw [abs_mul]
    exact add_le_add (mul_le_mul hRa hB (abs_nonneg _) hK) hD
  have h1 : |q.1|≤K/r := (by simpa only [Real.norm_eq_abs] using norm_fst_le q : |q.1|≤‖q‖).trans hqt
  have h2 : |q.2|≤K/r := (by simpa only [Real.norm_eq_abs] using norm_snd_le q : |q.2|≤‖q‖).trans hqt
  have hrem (i : Fin n) :
      |pairRemL q (x i)-pairRemL (0,0) (x i)|≤C*K/r ∧
      |pairRemR q (x i)-pairRemR (0,0) (x i)|≤C*K/r := by
    have h := hLip q hq (0,0) h0 (x i) (Ioo_subset_Icc_self (hx i))
    have hh : C*‖q-(0,0)‖≤C*K/r := by
      rw [show ((0,0):ℝ×ℝ)=0 from rfl,sub_zero,mul_div_assoc]
      exact mul_le_mul_of_nonneg_left hqt hC
    exact ⟨h.1.trans hh,h.2.trans hh⟩
  have hL' := hgen x q.1 (fun i ↦ pairRemL q (x i)) (fun i ↦ pairRemL (0,0) (x i)) h1
    (fun i ↦ (hx i).1) (fun i ↦ by linarith [(hqf i).1]) (fun i ↦ (hclear i).1) hvarL
    (by simpa [pairScoreL] using hL) (fun i ↦ (hrem i).1)
  have hR' := hgen (fun i ↦ 2-x i) q.2 (fun i ↦ pairRemR q (x i)) (fun i ↦ pairRemR (0,0) (x i)) h2
    (fun i ↦ by linarith [(hx i).2]) (fun i ↦ by linarith [(hqf i).2]) (fun i ↦ (hclear i).2) hvarR
    (by simpa [pairScoreR,show ∀ i,2-x i+q.2=2+q.2-x i from fun _ ↦ by ring] using hR) (fun i ↦ (hrem i).2)
  rw [Prod.norm_def]
  apply max_le
  · change ‖r*q.1-(∑ i,pairScoreL (0,0) (x i))/r‖≤_
    rw [Real.norm_eq_abs]
    simpa [pairScoreL] using hL'
  · change ‖r*q.2-(∑ i,pairScoreR (0,0) (x i))/r‖≤_
    rw [Real.norm_eq_abs]
    simpa [pairScoreR] using hR'

theorem criticalPair_linearization (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : CriticalPairFits s m) :
    TendstoInMeasure P (fun n ω ↦ criticalRate n • m.estimate n ω-pairTruthScore s n ω)
      atTop (fun _ ↦ (0,0)) := by
  let ν := law (subuniformParam (1/2))
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  have he := subuniform_edge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have he' : Edge.EdgeLaw ν 1 2 ∧ Edge.EdgeDensity ν 1 2 (fun d ↦ density d (subuniformParam (1/2))) := by norm_num at he; exact he
  let R := radiusReflectedSample s
  let r := criticalRate
  obtain ⟨C,hC,hLip⟩ := pairRem_lipschitz
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.mpr ⟨fun η hη ↦ (not_lt_of_ge bot_le hη).elim,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨K0,hK0,hKt⟩ := criticalPair_tight s m hm (η/2) hη2
  let K := K0+1
  have hK : 0<K := by dsimp [K]; positivity
  let ρ := min (1/2:ℝ) (ε/(16*(K+1)))
  have hρ : 0<ρ := lt_min (by norm_num) (div_pos hε (by positivity))
  have hρ2 : ρ≤1/2 := min_le_left _ _
  have hsmall : K*(ρ+2*ρ*(1+ρ))≤ε/4 := by
    have hρ' := (le_div_iff₀ (show 0<16*(K+1) by positivity)).mp (min_le_right (1/2:ℝ) (ε/(16*(K+1))))
    have h := mul_le_mul_of_nonneg_left hρ2 (mul_nonneg (by norm_num : (0:ℝ)≤2) hρ.le)
    have h' : ρ+2*ρ*(1+ρ)≤4*ρ := by nlinarith
    have hh := mul_le_mul_of_nonneg_left h' hK.le
    nlinarith
  let L n := {ω | ρ≤ |(∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(r n)^2-1|}
  let J n := {ω | ρ≤ |(∑ i∈Finset.range n,(R.obs i ω)⁻¹^2)/(r n)^2-1|}
  have hL : Tendsto (fun n ↦ P (L n)) atTop (𝓝 0) := by
    simpa [L,r,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (Edge.Gaussian.critical_square_lln he'.1 he'.2 s) ρ hρ)
  have hJ : Tendsto (fun n ↦ P (J n)) atTop (𝓝 0) := by
    simpa [J,r,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (Edge.Gaussian.critical_square_lln he'.1 he'.2 R) ρ hρ)
  let D n := {ω | ∃ i : Fin n,s.obs i ω≤(K/ρ)/r n}
  let E n := {ω | ∃ i : Fin n,R.obs i ω≤(K/ρ)/r n}
  have hD := pair_bad_real_to_enn (Edge.Gaussian.critical_clearance he'.1 s (K/ρ) (div_pos hK hρ))
  have hE := pair_bad_real_to_enn (Edge.Gaussian.critical_clearance he'.1 R (K/ρ) (div_pos hK hρ))
  let Bad n := ((L n∪J n)∪D n)∪E n
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) := pair_bad_union (pair_bad_union (pair_bad_union hL hJ) hD) hE
  have hdet := critical_n_div_rate_sq.const_mul (C*K)
  rw [mul_zero] at hdet
  filter_upwards [hKt,hBad.eventually (Iio_mem_nhds hη2),hdet.eventually (Iio_mem_nhds (show 0<ε/2 by positivity)),
    criticalRate_atTop.eventually (eventually_gt_atTop (16*K)),eventually_gt_atTop (0:ℕ)] with n hT hBad' hdet' hr hn
  have hr' : 0<r n := by change 16*K<r n at hr; linarith
  let T := {ω | K0<‖r n • m.estimate n ω‖}
  have hsub : ∀ᵐ ω ∂P,ω∈{ω | ε≤‖r n • m.estimate n ω-pairTruthScore s n ω-(0,0)‖}→ω∈T∪Bad n := by
    filter_upwards [criticalPair_fit_root s m hm hn,criticalRadius_sample_support s] with ω hroot hw
    intro hbig
    by_contra hnot
    have hgood : ω∉Bad n := fun hb ↦ hnot (Or.inr hb)
    have ht : ‖r n • m.estimate n ω‖≤K0 := le_of_not_gt fun h ↦ hnot (Or.inl h)
    rw [norm_smul,Real.norm_of_nonneg hr'.le] at ht
    have hq : ‖m.estimate n ω‖≤K/r n := (le_div_iff₀ hr').mpr (by dsimp [K]; linarith [show ‖m.estimate n ω‖*r n=r n*‖m.estimate n ω‖ by ring])
    have hδ : K/r n≤1/16 := (div_le_iff₀ hr').mpr (by linarith)
    let q := m.estimate n ω
    have hBox : q∈pairBox := by
      have h1 : |q.1|≤1/16 := ((by simpa only [Real.norm_eq_abs] using norm_fst_le q : |q.1|≤‖q‖).trans hq).trans hδ
      have h2 : |q.2|≤1/16 := ((by simpa only [Real.norm_eq_abs] using norm_snd_le q : |q.2|≤‖q‖).trans hq).trans hδ
      constructor
      · change -1/16≤q.1 ∧ q.1≤1/16
        rw [neg_div]; exact abs_le.mp h1
      · change -1/16≤q.2 ∧ q.2≤1/16
        rw [neg_div]; exact abs_le.mp h2
    have hL' : ω∉L n := fun h ↦ hgood (Or.inl (Or.inl (Or.inl h)))
    have hJ' : ω∉J n := fun h ↦ hgood (Or.inl (Or.inl (Or.inr h)))
    have hD' : ω∉D n := fun h ↦ hgood (Or.inl (Or.inr h))
    have hE' : ω∉E n := fun h ↦ hgood (Or.inr h)
    have hvarL : |(∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(r n)^2-1|≤ρ :=
      (lt_of_not_ge (show ¬ρ≤ |(∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(r n)^2-1| from hL')).le
    have hvarR : |(∑ i∈Finset.range n,(R.obs i ω)⁻¹^2)/(r n)^2-1|≤ρ :=
      (lt_of_not_ge (show ¬ρ≤ |(∑ i∈Finset.range n,(R.obs i ω)⁻¹^2)/(r n)^2-1| from hJ')).le
    have hclear (i : Fin n) : K/r n≤ρ*s.obs i ω ∧ K/r n≤ρ*(2-s.obs i ω) := by
      have h1 : (K/ρ)/r n<s.obs i ω := lt_of_not_ge fun h ↦ hD' ⟨i,h⟩
      have h2 : (K/ρ)/r n<2-s.obs i ω := lt_of_not_ge fun h ↦ hE' ⟨i,h⟩
      have he : (K/ρ)/r n=(K/r n)/ρ := by ring
      rw [he] at h1 h2
      exact ⟨(div_lt_iff₀ hρ).mp h1 |>.le.trans_eq (by ring),
        (div_lt_iff₀ hρ).mp h2 |>.le.trans_eq (by ring)⟩
    have h := pair_root_linearization (fun i : Fin n ↦ s.obs i ω) q hC hK.le hρ.le hρ2 hr'
      hBox hq (fun i ↦ hw i) hroot.2.1 hroot.2.2.1 hroot.2.2.2 hLip hclear
      (by rwa [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i ω)⁻¹^2)])
      (by rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (2-s.obs i ω)⁻¹^2)]; exact hvarR)
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ pairScoreL (0,0) (s.obs i ω)),
      Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ pairScoreR (0,0) (s.obs i ω))] at h
    change ‖r n • m.estimate n ω-pairTruthScore s n ω‖≤_ at h
    change ε≤‖r n • m.estimate n ω-pairTruthScore s n ω-(0,0)‖ at hbig
    rw [show ((0,0):ℝ×ℝ)=0 from rfl,sub_zero] at hbig
    have hdet'' : C*K*((n:ℝ)/(r n)^2)<ε/2 := hdet'
    linarith
  exact ((measure_mono_ae hsub).trans (measure_union_le _ _)).trans_lt (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hT hBad')

/-- The actual joint held-shape endpoint estimator at the critical
shape. Two independent standard normals in outward endpoint units. -/
theorem criticalPair_fit_limit (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : CriticalPairFits s m) :
    TendstoInDistribution (fun n ω ↦ criticalRate n • m.estimate n ω)
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod (gaussianReal 0 1)) := by
  exact limit_of_sub_tendstoInMeasure (pairTruthScore_limit s)
    (fun n ↦ show AEMeasurable (fun ω ↦ criticalRate n • m.estimate n ω) P from
      ((m.measurable_estimate n).const_smul (criticalRate n)).aemeasurable)
    (criticalPair_linearization s m hm)


/-- Reported location and scale are the linear image of the two
outward endpoint errors. The true normalized coordinates are (1,1/2). -/
theorem criticalPair_reported_limit (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : CriticalPairFits s m) :
    TendstoInDistribution (fun n ω ↦
      (criticalRate n*(pairCenter (m.estimate n ω)-1),
       criticalRate n*(pairRadius (m.estimate n ω)/2-1/2)))
      atTop (fun z : ℝ×ℝ ↦ ((z.2-z.1)/2,(z.1+z.2)/4)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (gaussianReal 0 1)) := by
  let g : ℝ×ℝ→ℝ×ℝ := fun z ↦ ((z.2-z.1)/2,(z.1+z.2)/4)
  have hg : Continuous g := by unfold g; fun_prop
  have H := (criticalPair_fit_limit s m hm).continuous_comp hg
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun ω ↦ by
    apply Prod.ext
    · change (criticalRate n*(m.estimate n ω).2-criticalRate n*(m.estimate n ω).1)/2=
        criticalRate n*(pairCenter (m.estimate n ω)-1)
      unfold pairCenter
      ring
    · change (criticalRate n*(m.estimate n ω).1+criticalRate n*(m.estimate n ω).2)/4=
        criticalRate n*(pairRadius (m.estimate n ω)/2-1/2)
      unfold pairRadius
      ring

end Asymptotics.TukeyLambdaRegular
end
