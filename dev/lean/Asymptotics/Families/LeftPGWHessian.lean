module

public import Asymptotics.Families.LeftPGWScore
public import Asymptotics.Families.PGWLocalDerivatives
public import Asymptotics.Families.FaceHessianCommon
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal InnerProductSpace Matrix
namespace Asymptotics.LeftPGWHessian
open Binet

noncomputable def N (x : ℝ) := log (1+x)-x/(1+x)
noncomputable def M (x : ℝ) := 2*N x-x^2/(1+x)^2

theorem N_deriv {x : ℝ} (hx : 0≤x) :
    HasDerivAt N (x/(1+x)^2) x := by
  have h : 1+x≠0 := by linarith
  unfold N
  convert (((hasDerivAt_id x).const_add 1).log h).sub
    ((hasDerivAt_id x).div ((hasDerivAt_id x).const_add 1) h) using 1
  · rfl
  · simp [id]
    field_simp
    ring

theorem M_deriv {x : ℝ} (hx : 0≤x) :
    HasDerivAt M (2*x^2/(1+x)^3) x := by
  have h : 1+x≠0 := by linarith
  unfold M
  convert ((N_deriv hx).const_mul 2).sub
    (((hasDerivAt_id x).pow 2).div (((hasDerivAt_id x).const_add 1).pow 2)
      (pow_ne_zero 2 h)) using 1
  · rfl
  · simp [id]
    field_simp
    ring

theorem N_bounds {x : ℝ} (hx : 0≤x) : 0≤N x ∧ N x≤x^2/2 := by
  have hc : ContinuousOn N (Ici 0) := fun x hx ↦ (N_deriv hx).continuousAt.continuousWithinAt
  have hm : MonotoneOn N (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici 0) hc
    · intro x hx
      rw [interior_Ici] at hx
      exact (N_deriv (le_of_lt hx)).differentiableAt.differentiableWithinAt
    intro x hx
    rw [interior_Ici] at hx
    rw [(N_deriv (le_of_lt hx)).deriv]
    exact div_nonneg hx.le (sq_nonneg _)
  have hm' : MonotoneOn (fun x : ℝ ↦ x^2/2-N x) (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici 0) (((continuous_id.pow 2).div_const 2).continuousOn.sub hc)
    · intro x hx
      rw [interior_Ici] at hx
      exact ((((hasDerivAt_id x).pow 2).div_const 2).sub (N_deriv (le_of_lt hx))).differentiableAt.differentiableWithinAt
    intro x hx
    rw [interior_Ici] at hx
    rw [((((hasDerivAt_id x).pow 2).div_const 2).sub (N_deriv (le_of_lt hx))).deriv]
    simp only [id]
    have hh : 0<(1+x)^2 := pow_pos (by linarith [hx.le]) _
    have hb : x/(1+x)^2≤x := (div_le_iff₀ hh).mpr (by nlinarith [mul_nonneg hx.le (sq_nonneg x),sq_nonneg x])
    linarith
  have h0 : N 0=0 := by simp [N]
  have h1 := hm (show 0∈Ici (0:ℝ) by simp) hx hx
  have h2 := hm' (show 0∈Ici (0:ℝ) by simp) hx hx
  simp only [h0,zero_pow (by decide : 2≠0),zero_div,sub_zero] at h1 h2
  exact ⟨h1,by linarith⟩

theorem M_bounds {x : ℝ} (hx : 0≤x) : 0≤M x ∧ M x≤2*x^3/3 := by
  have hc : ContinuousOn M (Ici 0) := fun x hx ↦ (M_deriv hx).continuousAt.continuousWithinAt
  have hm : MonotoneOn M (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici 0) hc
    · intro x hx
      rw [interior_Ici] at hx
      exact (M_deriv (le_of_lt hx)).differentiableAt.differentiableWithinAt
    intro x hx
    rw [interior_Ici] at hx
    rw [(M_deriv (le_of_lt hx)).deriv]
    exact div_nonneg (by positivity) (pow_nonneg (by linarith [hx.le]) _)
  have hm' : MonotoneOn (fun x : ℝ ↦ 2*x^3/3-M x) (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici 0)
      ((((continuous_id.pow 3).const_mul 2).div_const 3).continuousOn.sub hc)
    · intro x hx
      rw [interior_Ici] at hx
      exact (((((hasDerivAt_id x).pow 3).const_mul 2).div_const 3).sub (M_deriv (le_of_lt hx))).differentiableAt.differentiableWithinAt
    intro x hx
    rw [interior_Ici] at hx
    rw [(((((hasDerivAt_id x).pow 3).const_mul 2).div_const 3).sub (M_deriv (le_of_lt hx))).deriv]
    simp only [id]
    have hh : 0<(1+x)^3 := pow_pos (by linarith [hx.le]) _
    have hge : 1≤(1+x)^3 := one_le_pow₀ (by linarith [hx.le])
    have hb : 2*x^2/(1+x)^3≤2*x^2 := (div_le_iff₀ hh).mpr
      (le_mul_of_one_le_right (by positivity) hge)
    linarith
  have h0 : M 0=0 := by simp [M,N]
  have h1 := hm (show 0∈Ici (0:ℝ) by simp) hx hx
  have h2 := hm' (show 0∈Ici (0:ℝ) by simp) hx hx
  simp only [h0,zero_pow (by decide : 3≠0),mul_zero,zero_div,sub_zero] at h1 h2
  exact ⟨h1,by linarith⟩

theorem quotient_deriv {x : ℝ} (hx : 0<x) :
    HasDerivAt logQuot (-N x/x^2) x := by
  have hp : 1+x≠0 := by linarith
  have h := (((hasDerivAt_id x).const_add 1).log hp).div (hasDerivAt_id x) hx.ne'
  apply (h.congr_of_eventuallyEq ?_).congr_deriv
  · unfold N
    simp only [id]
    field_simp
    ring
  · filter_upwards [Ioi_mem_nhds hx] with z hz
    exact logQuot_formula (ne_of_gt hz)

theorem quotient_second {x : ℝ} (hx : 0<x) :
    HasDerivAt (deriv logQuot) (M x/x^3) x := by
  have h := (N_deriv hx.le).neg.div ((hasDerivAt_id x).pow 2) (pow_ne_zero 2 hx.ne')
  apply (h.congr_of_eventuallyEq ?_).congr_deriv
  · simp [id,M]
    field_simp [show 1+x≠0 by linarith]
    ring
  · filter_upwards [Ioi_mem_nhds hx] with z hz
    exact (quotient_deriv hz).deriv

/-- Global bounds on the first two quotient derivatives, including the
face. These do not require a bounded observation or bounded h*t. -/
theorem quotient_bounds {x : ℝ} (hx : 0≤x) :
    -1/2≤deriv logQuot x ∧ deriv logQuot x≤0 ∧
      0≤deriv (deriv logQuot) x ∧ deriv (deriv logQuot) x≤2/3 := by
  rcases hx.eq_or_lt with h|h
  · rw [← h,logQuot_first.deriv,logQuot_second.deriv]
    norm_num
  rw [(quotient_deriv h).deriv,(quotient_second h).deriv]
  obtain ⟨hn,hN⟩ := N_bounds h.le
  obtain ⟨hm,hM⟩ := M_bounds h.le
  refine ⟨(le_div_iff₀ (by positivity)).mpr (by linarith),div_nonpos_of_nonpos_of_nonneg (by linarith) (by positivity),
    div_nonneg hm (by positivity),(div_le_iff₀ (by positivity)).mpr (by linarith)⟩

#print axioms quotient_bounds

theorem quotient_value_bounds {x : ℝ} (hx : 0≤x) : 0≤logQuot x ∧ logQuot x≤1 := by
  rcases hx.eq_or_lt with h|h
  · simp [← h,logQuot_zero]
  rw [logQuot_formula h.ne']
  exact ⟨div_nonneg (log_nonneg (by linarith)) h.le,(div_le_one h).mpr (by linarith [log_le_sub_one_of_pos (show 0<1+x by linarith)])⟩

theorem quotient_identity {x : ℝ} (hx : 0≤x) :
    logQuot x+x*deriv logQuot x=(1+x)⁻¹ := by
  rcases hx.eq_or_lt with h|h
  · simp [← h,logQuot_zero]
  rw [logQuot_formula h.ne',(quotient_deriv h).deriv]
  unfold N
  field_simp
  ring

theorem quotient_identity_second {x : ℝ} (hx : 0≤x) :
    2*deriv logQuot x+x*deriv (deriv logQuot) x= -1/(1+x)^2 := by
  rcases hx.eq_or_lt with h|h
  · rw [← h,logQuot_first.deriv,logQuot_second.deriv]
    norm_num
  rw [(quotient_deriv h).deriv,(quotient_second h).deriv]
  unfold M
  field_simp [show 1+x≠0 by linarith]
  ring

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "R1" => InnerProductSpace.rankOne ℝ
open PGW (e inner_e pr_eq)

def domain : Set V := {p | 0<p 0 ∧ 0≤p 2}
def truth : V := WithLp.toLp 2 ![1,0,0]

noncomputable def z (y : ℝ) (p : V) := p 1+p 0*y
noncomputable def zDir (y : ℝ) : V := y • e 0+e 1
noncomputable def t (y : ℝ) (p : V) := exp (z y p)
noncomputable def x (y : ℝ) (p : V) := p 2*t y p
noncomputable def H (y : ℝ) (p : V) := t y p*logQuot (x y p)
noncomputable def L (y : ℝ) (p : V) := log (p 0)+z y p+(1-p 2)*H y p+1-exp (H y p)

noncomputable def hd (y : ℝ) (p : V) := t y p/(1+x y p)
noncomputable def he (y : ℝ) (p : V) := (t y p)^2*deriv logQuot (x y p)
noncomputable def haa (y : ℝ) (p : V) := t y p/(1+x y p)^2
noncomputable def hab (y : ℝ) (p : V) := -(t y p)^2/(1+x y p)^2
noncomputable def hbb (y : ℝ) (p : V) := (t y p)^3*deriv (deriv logQuot) (x y p)
noncomputable def Hgrad (y : ℝ) (p : V) := hd y p • zDir y+he y p • e 2
noncomputable def HessH (y : ℝ) (p : V) : V →L[ℝ] V :=
  haa y p • R1 (zDir y) (zDir y)+hab y p • (R1 (zDir y) (e 2)+R1 (e 2) (zDir y))+
    hbb y p • R1 (e 2) (e 2)
noncomputable def score (y : ℝ) (p : V) :=
  (p 0)⁻¹ • e 0+zDir y+(1-p 2-exp (H y p)) • Hgrad y p-H y p • e 2
noncomputable def hessian (y : ℝ) (p : V) : V →L[ℝ] V :=
  -(p 0)⁻¹^2 • R1 (e 0) (e 0)+(1-p 2-exp (H y p)) • HessH y p-
    exp (H y p) • R1 (Hgrad y p) (Hgrad y p)-
    (R1 (Hgrad y p) (e 2)+R1 (e 2) (Hgrad y p))

theorem t_pos (y : ℝ) (p : V) : 0<t y p := exp_pos _
theorem x_nonneg {p : V} (hp : p∈domain) (y : ℝ) : 0≤x y p := mul_nonneg hp.2 (t_pos _ _).le

theorem closed_eq {p : V} (hp : p∈domain) (y : ℝ) :
    L y p=PGW.closedLog y (p 0,exp (p 1),p 2) := by
  have ht := t_pos y p
  have hx := x_nonneg hp y
  have hb := hp.1
  have hu : 0<1+x y p := by linarith
  have hq : UnivariateML.PGWEnvelope.logSlope (x y p)=logQuot (x y p) := by
    by_cases h : x y p=0
    · simp [h,UnivariateML.PGWEnvelope.logSlope,logQuot_zero]
    · rw [UnivariateML.PGWEnvelope.logSlope,if_neg h,logQuot_formula h]
  have hlog : log (1+x y p)=p 2*H y p := by
    unfold H
    rw [← mul_assoc]
    change log (1+x y p)=x y p*logQuot (x y p)
    by_cases hz : x y p=0
    · simp [hz]
    · rw [logQuot_formula hz]
      field_simp
  have ht' : exp (p 1)*exp (p 0*y)=t y p := by rw [t,z,exp_add]
  unfold L PGW.closedLog
  dsimp only
  rw [ht',show p 2*t y p=x y p from rfl,hq,log_div (mul_pos hb ht).ne' hu.ne',
    log_mul hb.ne' ht.ne',hlog,show log (t y p)=z y p from log_exp _]
  unfold H UnivariateML.PGWEnvelope.loss
  ring

theorem z_deriv (y : ℝ) (p : V) :
    HasFDerivAt (z y) (innerSL ℝ (zDir y)) p := by
  have h := (pr 1).hasFDerivAt (x:=p) |>.add ((pr 0).hasFDerivAt.mul_const y)
  apply h.congr_fderiv
  ext v
  simp [zDir,inner_add_left,inner_smul_left,inner_e,smul_eq_mul]
  ring

theorem t_deriv (y : ℝ) (p : V) :
    HasFDerivAt (t y) (t y p • innerSL ℝ (zDir y)) p := (z_deriv y p).exp

theorem x_deriv (y : ℝ) (p : V) :
    HasFDerivAt (x y) (t y p • innerSL ℝ (e 2)+x y p • innerSL ℝ (zDir y)) p := by
  have h := (pr 2).hasFDerivAt (x:=p) |>.mul (t_deriv y p)
  apply h.congr_fderiv
  ext v
  simp [x,inner_e,smul_eq_mul]
  ring

theorem H_deriv (y : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (H y) (innerSL ℝ (Hgrad y p)) p := by
  have hx := x_nonneg hp y
  have hQ := (logQuot_analytic (show -1<x y p by linarith)).differentiableAt.hasDerivAt
  have h := (t_deriv y p).mul (hQ.comp_hasFDerivAt p (x_deriv y p))
  apply h.congr_fderiv
  have heq := quotient_identity hx
  ext v
  simp [Hgrad,hd,he,inner_add_left,inner_smul_left,smul_eq_mul,div_eq_mul_inv]
  linear_combination (t y p*⟪zDir y,v⟫_ℝ)*heq

theorem hd_deriv (y : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (hd y) (haa y p • innerSL ℝ (zDir y)+hab y p • innerSL ℝ (e 2)) p := by
  have hx := x_nonneg hp y
  have hi := (hasDerivAt_inv (by linarith : 1+x y p≠0)).comp_hasFDerivAt p ((x_deriv y p).const_add 1)
  have h := (t_deriv y p).mul hi
  apply h.congr_fderiv
  ext v
  simp [haa,hab,smul_eq_mul]
  field_simp [show 1+x y p≠0 by linarith]
  ring

theorem he_deriv (y : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (he y) (hab y p • innerSL ℝ (zDir y)+hbb y p • innerSL ℝ (e 2)) p := by
  have hx := x_nonneg hp y
  have hQ := ((logQuot_analytic (show -1<x y p by linarith)).deriv.differentiableAt.hasDerivAt)
  have h := ((t_deriv y p).pow 2).mul (hQ.comp_hasFDerivAt p (x_deriv y p))
  apply h.congr_fderiv
  ext v
  simp [hab,hbb,smul_eq_mul]
  have H := quotient_identity_second hx
  simp only [div_eq_mul_inv,neg_mul,one_mul] at H
  linear_combination ((t y p)^2*⟪zDir y,v⟫_ℝ)*H

theorem Hgrad_deriv (y : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (Hgrad y) (HessH y p) p := by
  have h := ((hd_deriv y hp).smul_const (zDir y)).add ((he_deriv y hp).smul_const (e 2))
  apply h.congr_fderiv
  ext v
  simp [HessH,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,smul_smul,smul_add,add_smul]
  abel

theorem L_deriv (y : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (L y) (innerSL ℝ (score y p)) p := by
  have h := ((((pr 0).hasFDerivAt (x:=p)).log hp.1.ne').add (z_deriv y p)).add
    (((pr 2).hasFDerivAt (x:=p)).const_sub 1 |>.mul (H_deriv y hp))
  have h' := (h.add_const 1).sub (H_deriv y hp).exp
  apply h'.congr_fderiv
  ext v
  simp [score,inner_add_left,inner_sub_left,inner_smul_left,inner_e,smul_eq_mul]
  ring

theorem score_deriv (y : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (score y) (hessian y p) p := by
  have h0 := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p ((pr 0).hasFDerivAt (x:=p))
  have h1 := (((pr 2).hasFDerivAt (x:=p)).const_sub 1).sub (H_deriv y hp).exp
  have h := (((h0.smul_const (e 0)).add_const (zDir y)).add
    (h1.smul (Hgrad_deriv y hp))).sub ((H_deriv y hp).smul_const (e 2))
  apply h.congr_fderiv
  ext v
  simp [hessian,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,smul_smul,smul_add,
    add_smul,sub_smul,neg_smul,inner_e,pr_eq,div_eq_mul_inv,inv_pow]
  abel

#print axioms score_deriv

theorem H_bounds (y : ℝ) {p : V} (hp : p∈domain) :
    0≤H y p ∧ H y p≤t y p := by
  obtain ⟨hl,hu⟩ := quotient_value_bounds (x_nonneg hp y)
  unfold H
  exact ⟨mul_nonneg (t_pos _ _).le hl,mul_le_of_le_one_right (t_pos _ _).le hu⟩

theorem coefficients_bound (y : ℝ) {p : V} (hp : p∈domain) :
    |hd y p|≤t y p ∧ |he y p|≤(t y p)^2 ∧ |haa y p|≤t y p ∧
      |hab y p|≤(t y p)^2 ∧ |hbb y p|≤(t y p)^3 := by
  have ht := t_pos y p
  have hx := x_nonneg hp y
  have hden : 1≤1+x y p := by linarith
  have hden2 : 1≤(1+x y p)^2 := one_le_pow₀ hden
  have H := quotient_bounds hx
  unfold hd he haa hab hbb
  rw [abs_div,abs_of_pos ht,abs_of_nonneg (by linarith : 0≤1+x y p),
    abs_mul,abs_of_nonneg (sq_nonneg (t y p)),
    abs_of_nonpos H.2.1,abs_div,abs_of_pos ht,abs_of_nonneg (sq_nonneg (1+x y p)),
    abs_div,abs_neg,abs_of_nonneg (sq_nonneg (t y p)),abs_of_nonneg (sq_nonneg (1+x y p)),
    abs_mul,abs_of_pos (pow_pos ht 3),abs_of_nonneg H.2.2.1]
  refine ⟨div_le_self ht.le hden,mul_le_of_le_one_right (sq_nonneg _) (by linarith),
    div_le_self ht.le hden2,div_le_self (sq_nonneg _) hden2,
    mul_le_of_le_one_right (pow_nonneg ht.le _) (by linarith [H.2.2.2])⟩

theorem norm_e (i : Fin 3) : ‖e i‖=1 := by simp [e,PiLp.norm_single]

theorem zDir_bound (y : ℝ) : ‖zDir y‖≤1+|y| := by
  unfold zDir
  refine (norm_add_le _ _).trans ?_
  rw [norm_smul,norm_e,norm_e,Real.norm_eq_abs]
  linarith

theorem Hgrad_bound (y : ℝ) {p : V} (hp : p∈domain) :
    ‖Hgrad y p‖≤(1+|y|)*(1+t y p)^2 := by
  obtain ⟨hd',he',_,_,_⟩ := coefficients_bound y hp
  have ht := t_pos y p
  unfold Hgrad
  refine (norm_add_le _ _).trans ?_
  rw [norm_smul,norm_smul,norm_e,Real.norm_eq_abs,Real.norm_eq_abs]
  have h := mul_le_mul hd' (zDir_bound y) (norm_nonneg _) ht.le
  have h' : t y p*(1+|y|)+(t y p)^2≤(1+|y|)*(1+t y p)^2 := by
    nlinarith only [ht,abs_nonneg y,mul_nonneg ht.le (abs_nonneg y),
      mul_nonneg (sq_nonneg (t y p)) (abs_nonneg y)]
  nlinarith only [h,he',h']

theorem HessH_bound (y : ℝ) {p : V} (hp : p∈domain) :
    ‖HessH y p‖≤(1+|y|)^2*(1+t y p)^3 := by
  obtain ⟨_,_,ha,hb,hc⟩ := coefficients_bound y hp
  have ht := t_pos y p
  let l := 1+|y|
  have hl : 1≤l := by unfold l; linarith [abs_nonneg y]
  have hl0 : 0≤l := by linarith
  have hz := zDir_bound y
  have h1 : ‖haa y p • R1 (zDir y) (zDir y)‖≤t y p*l^2 := by
    rw [norm_smul,Real.norm_eq_abs,InnerProductSpace.norm_rankOne,← pow_two]
    exact mul_le_mul ha (pow_le_pow_left₀ (norm_nonneg _) hz 2) (by positivity) ht.le
  have h2 : ‖hab y p • (R1 (zDir y) (e 2)+R1 (e 2) (zDir y))‖≤(t y p)^2*(2*l) := by
    rw [norm_smul,Real.norm_eq_abs]
    apply mul_le_mul hb _ (norm_nonneg _) (sq_nonneg _)
    apply (norm_add_le _ _).trans
    rw [InnerProductSpace.norm_rankOne,InnerProductSpace.norm_rankOne,norm_e]
    linarith
  have h3 : ‖hbb y p • R1 (e 2) (e 2)‖≤(t y p)^3 := by
    rw [norm_smul,Real.norm_eq_abs,InnerProductSpace.norm_rankOne,norm_e,one_mul,mul_one]
    exact hc
  unfold HessH
  refine (norm_add_le_of_le (norm_add_le_of_le h1 h2) h3).trans ?_
  change _≤l^2*(1+t y p)^3
  have hll : l≤l^2 := by nlinarith [mul_nonneg hl0 (sub_nonneg.mpr hl)]
  have hl1 : 1≤l^2 := one_le_pow₀ hl
  nlinarith only [mul_le_mul_of_nonneg_left hll (show 0≤(t y p)^2 by positivity),
    mul_le_mul_of_nonneg_left hl1 (show 0≤(t y p)^3 by positivity),
    mul_nonneg (sq_nonneg l) (pow_nonneg ht.le 2),mul_nonneg (sq_nonneg l) ht.le,sq_nonneg l]

/-- All feasible Hessian entries are bounded by a single polynomial
in the observation and t times exp(t), even when h*t is arbitrarily
large. In particular no local restriction on h*t is assumed. -/
theorem hessian_bound (y : ℝ) {p : V} (hp : p∈domain)
    (hb : 1/2≤p 0) (hh : p 2≤1) :
    ‖hessian y p‖≤10*(1+|y|)^2*(1+t y p)^4*exp (t y p) := by
  let l := 1+|y|
  let T := 1+t y p
  let G := exp (t y p)
  have ht := t_pos y p
  have hl : 1≤l := by unfold l; linarith [abs_nonneg y]
  have hT : 1≤T := by unfold T; linarith
  have hG : 1≤G := one_le_exp_iff.mpr ht.le
  have hs : |1-p 2-exp (H y p)|≤G := by
    have hpos := one_le_exp_iff.mpr (H_bounds y hp).1
    rw [abs_of_nonpos (by linarith [hp.2,hpos] : 1-p 2-exp (H y p)≤0)]
    linarith [exp_le_exp.mpr (H_bounds y hp).2]
  have h0 : ‖-(p 0)⁻¹^2 • R1 (e 0) (e 0)‖≤4 := by
    rw [norm_smul,Real.norm_eq_abs,abs_neg,abs_of_nonneg (sq_nonneg _),InnerProductSpace.norm_rankOne,norm_e,one_mul,mul_one]
    have h := (inv_le_inv₀ hp.1 (show 0<(1/2:ℝ) by norm_num)).mpr hb
    have h' : (p 0)⁻¹≤2 := by norm_num at h; exact h
    exact (pow_le_pow_left₀ (inv_nonneg.mpr hp.1.le) h' 2).trans_eq (by norm_num)
  have h1 : ‖(1-p 2-exp (H y p)) • HessH y p‖≤G*l^2*T^3 := by
    rw [norm_smul,Real.norm_eq_abs,mul_assoc]
    exact mul_le_mul hs (HessH_bound y hp) (norm_nonneg _) (by positivity)
  have h2 : ‖exp (H y p) • R1 (Hgrad y p) (Hgrad y p)‖≤G*(l*T^2)^2 := by
    rw [norm_smul,Real.norm_of_nonneg (exp_pos _).le,InnerProductSpace.norm_rankOne,← pow_two]
    exact mul_le_mul (exp_le_exp.mpr (H_bounds y hp).2)
      (pow_le_pow_left₀ (norm_nonneg _) (Hgrad_bound y hp) 2) (by positivity) (by positivity)
  have h3 : ‖R1 (Hgrad y p) (e 2)+R1 (e 2) (Hgrad y p)‖≤2*(l*T^2) := by
    refine (norm_add_le _ _).trans ?_
    rw [InnerProductSpace.norm_rankOne,InnerProductSpace.norm_rankOne,norm_e,one_mul,mul_one]
    linarith [Hgrad_bound y hp]
  unfold hessian
  rw [show -(p 0)⁻¹^2 • R1 (e 0) (e 0)+(1-p 2-exp (H y p)) • HessH y p-
      exp (H y p) • R1 (Hgrad y p) (Hgrad y p)-
      (R1 (Hgrad y p) (e 2)+R1 (e 2) (Hgrad y p)) =
    -(p 0)⁻¹^2 • R1 (e 0) (e 0)+(1-p 2-exp (H y p)) • HessH y p+
      -(exp (H y p) • R1 (Hgrad y p) (Hgrad y p))+
      -(R1 (Hgrad y p) (e 2)+R1 (e 2) (Hgrad y p)) by abel]
  have h2'  : ‖-(exp (H y p) • R1 (Hgrad y p) (Hgrad y p))‖≤G*(l*T^2)^2 := by simpa only [norm_neg] using h2
  have h3' : ‖-(R1 (Hgrad y p) (e 2)+R1 (e 2) (Hgrad y p))‖≤2*(l*T^2) := by simpa only [norm_neg] using h3
  refine (norm_add_le_of_le (norm_add_le_of_le (norm_add_le_of_le h0 h1) h2') h3').trans ?_
  change _≤10*l^2*T^4*G
  have hl2 : 1≤l^2 := one_le_pow₀ hl
  have hT2 : 1≤T^2 := one_le_pow₀ hT
  have hT3 : 1≤T^3 := one_le_pow₀ hT
  have hT4 : 1≤T^4 := one_le_pow₀ hT
  have H1 : 1≤l^2*T^4*G := one_le_mul_of_one_le_of_one_le (one_le_mul_of_one_le_of_one_le hl2 hT4) hG
  have H2 : G*l^2*T^3≤l^2*T^4*G := by
    have H : T^3≤T^4 := pow_le_pow_right₀ hT (by norm_num)
    calc
      _ = l^2*T^3*G := by ring
      _ ≤ _ := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left H (sq_nonneg l)) (show 0≤G by linarith)
  have H3 : G*(l*T^2)^2=l^2*T^4*G := by ring
  have H4 : l*T^2≤l^2*T^4*G := by
    have hl' : l≤l^2 := by nlinarith [mul_nonneg (show 0≤l by linarith) (sub_nonneg.mpr hl)]
    have hT' : T^2≤T^4 := pow_le_pow_right₀ hT (by norm_num)
    exact (mul_le_mul hl' hT' (by positivity) (by positivity)).trans
      (le_mul_of_one_le_right (by positivity) hG)
  linarith only [H1,H2,H3,H4]

#print axioms hessian_bound

noncomputable def envelope (y : ℝ) := 10*(1+|y|)^2*exp (5*exp (1+2*max y 0))

theorem envelope_bound (y : ℝ) {p : V} (hp : p∈domain)
    (hb : 1/2≤p 0) (hb' : p 0≤2) (hr : p 1≤1) (hh : p 2≤1) :
    ‖hessian y p‖≤envelope y := by
  have ht : t y p≤exp (1+2*max y 0) := by
    unfold t z
    apply exp_le_exp.mpr
    by_cases hy : 0≤y
    · rw [max_eq_left hy]
      linarith [mul_le_mul_of_nonneg_right hb' hy]
    · rw [max_eq_right (le_of_not_ge hy)]
      nlinarith only [mul_nonpos_of_nonneg_of_nonpos hp.1.le (le_of_not_ge hy),hr]
  have hpow : (1+t y p)^4≤exp (4*t y p) := by
    rw [show (4:ℝ)*t y p=(↑(4:ℕ):ℝ)*t y p from rfl,exp_nat_mul]
    exact pow_le_pow_left₀ (by positivity [t_pos y p]) (by simpa [add_comm] using add_one_le_exp (t y p)) 4
  calc
    _ ≤ 10*(1+|y|)^2*(1+t y p)^4*exp (t y p) := hessian_bound y hp hb hh
    _ ≤ 10*(1+|y|)^2*exp (4*t y p)*exp (t y p) := by gcongr
    _ = 10*(1+|y|)^2*exp (5*t y p) := by rw [mul_assoc,← exp_add]; congr 2; ring
    _ ≤ envelope y := by unfold envelope; gcongr

/-- The scale of the dominating Hessian is integrable at the true
Gompertz face despite its double exponential in the positive log tail. -/
theorem envelope_integrable : Integrable envelope (PGWGompertzFaceConfine.law (1,1,0)) := by
  have hp : (1,1,0)∈UnivariateML.PGWEnvelope.chartDomain := by
    change 0<(1:ℝ) ∧ 0<(1:ℝ) ∧ 0≤(0:ℝ); norm_num
  rw [PGWGompertzFaceConfine.law,integrable_withDensity_iff_integrable_smul'
    (PGW.closedLog_continuous hp).measurable.exp.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]
  rw [← integrableOn_univ,← Iic_union_Ioi (a:=(0:ℝ)),integrableOn_union]
  have hm : Measurable (fun y ↦ exp (PGW.closedLog y (1,1,0))*envelope y) :=
    ((PGW.closedLog_continuous hp).measurable.exp).mul (by unfold envelope; fun_prop)
  constructor
  · refine ((integrableOn_exp_mul_Iic (show 0<(1/2:ℝ) by norm_num) 0).const_mul
      (80*exp (1/2+5*exp 1))).mono' hm.aestronglyMeasurable ?_
    filter_upwards [ae_restrict_mem measurableSet_Iic] with y (hy : y≤0)
    have hL : PGW.closedLog y (1,1,0)≤y := by
      rw [LeftPGWScore.standard_log]
      linarith [add_one_le_exp (exp y)]
    have hPoly : (1+|y|)^2≤8*exp ((1+|y|)/2) := by
      have H := quadratic_le_exp_of_nonneg (show 0≤(1+|y|)/2 by positivity)
      nlinarith only [H,show 0≤(1+|y|)/2 by positivity]
    rw [Real.norm_of_nonneg (show 0≤exp (PGW.closedLog y (1,1,0))*envelope y by unfold envelope; positivity)]
    unfold envelope
    rw [max_eq_right hy]
    norm_num only [mul_zero,add_zero]
    calc
      _ ≤ exp y*(10*(8*exp ((1+|y|)/2))*exp (5*exp 1)) := by gcongr
      _ = _ := by
        rw [abs_of_nonpos hy]
        calc
          _ = 80*exp (y+(1+-y)/2+5*exp 1) := by rw [exp_add,exp_add]; ring
          _ = _ := by rw [mul_assoc,← exp_add]; congr 2; ring
  · let C := 5*exp 1+5
    have hc : 0<C := by unfold C; positivity
    obtain ⟨T,hT⟩ := eventually_atTop.mp ((tendsto_exp_div_pow_atTop 2).eventually (eventually_ge_atTop C))
    let B := max 1 T
    have hB : 0<B := one_pos.trans_le (le_max_left _ _)
    have hbound (t : ℝ) (ht : 0<t) : C*t^2-C*B^2≤exp t := by
      by_cases h : B≤t
      · have H := hT t ((le_max_right _ _).trans h)
        have H' : C*t^2≤exp t := (le_div_iff₀ (sq_pos_of_pos ht)).mp H
        exact (sub_le_self _ (by positivity)).trans H'
      · have H : t^2≤B^2 := pow_le_pow_left₀ ht.le (le_of_not_ge h) 2
        exact (sub_nonpos.mpr (mul_le_mul_of_nonneg_left H hc.le)).trans (exp_pos _).le
    refine ((integrableOn_exp_mul_Ioi (show (-1:ℝ)<0 by norm_num) 0).const_mul
      (10*exp (1+C*B^2))).mono' hm.aestronglyMeasurable ?_
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with y (hy : 0<y)
    have hTy : y≤exp y := by linarith [add_one_le_exp y]
    have ht : 1≤exp y := one_le_exp_iff.mpr hy.le
    have hE := hbound (exp y) (exp_pos y)
    have hG : exp (1+2*y)=exp 1*(exp y)^2 := by rw [exp_add,show 2*y=y+y by ring,exp_add,← pow_two]
    have hPoly : (1+|y|)^2≤exp (2*y) := by
      rw [abs_of_pos hy,show 2*y=y+y by ring,exp_add,← pow_two]
      exact pow_le_pow_left₀ (by linarith) (by simpa [add_comm] using add_one_le_exp y) 2
    have hLog : PGW.closedLog y (1,1,0)+2*y+5*exp (1+2*y)≤1+C*B^2-y := by
      rw [LeftPGWScore.standard_log,hG]
      have H : exp y≤(exp y)^2 := by nlinarith [mul_nonneg (exp_pos y).le (sub_nonneg.mpr ht)]
      unfold C at hE ⊢
      nlinarith only [hE,hTy,H]
    rw [Real.norm_of_nonneg (show 0≤exp (PGW.closedLog y (1,1,0))*envelope y by unfold envelope; positivity)]
    unfold envelope
    rw [max_eq_left hy.le]
    calc
      _ ≤ exp (PGW.closedLog y (1,1,0))*(10*exp (2*y)*exp (5*exp (1+2*y))) := by gcongr
      _ = 10*exp (PGW.closedLog y (1,1,0)+2*y+5*exp (1+2*y))  := by rw [exp_add (PGW.closedLog y (1,1,0)+2*y),exp_add (PGW.closedLog y (1,1,0))]; ring
      _ ≤ 10*exp (1+C*B^2-y) := mul_le_mul_of_nonneg_left (exp_le_exp.mpr hLog) (by norm_num)
      _ = _ := by rw [sub_eq_add_neg,exp_add]; ring

#print axioms envelope_integrable
end Asymptotics.LeftPGWHessian
