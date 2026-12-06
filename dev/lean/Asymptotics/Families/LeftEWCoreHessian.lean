module

public import Asymptotics.Families.LeftEWFlatCorrection
public import Asymptotics.Families.LeftEWExpQuotient
public import Asymptotics.Families.FaceHessianCommon
public import Asymptotics.Families.PGWLocalDerivatives

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open scoped InnerProductSpace
namespace Asymptotics.LeftEWCoreHessian
open ExpWeibullInverseFace LeftEWFlatCorrection LeftEWExpQuotient
open PGW (e inner_e pr_eq)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "R1" => InnerProductSpace.rankOne ℝ

noncomputable def zGrad (y : ℝ) (p : V) : V := (y-p 1) • e 0-p 0 • e 1
noncomputable def zHess : V→L[ℝ]V := -(R1 (e 0) (e 1)+R1 (e 1) (e 0))
noncomputable def x (y : ℝ) (p : V) := p 2*phase y p
noncomputable def wGrad (y : ℝ) (p : V) : V :=
  exp (x y p) • zGrad y p+((phase y p)^2*deriv expQ (x y p)) • e 2
noncomputable def wHess (y : ℝ) (p : V) : V→L[ℝ]V :=
  exp (x y p) • zHess+
  (p 2*exp (x y p)) • R1 (zGrad y p) (zGrad y p)+
  (phase y p*exp (x y p)) • (R1 (zGrad y p) (e 2)+R1 (e 2) (zGrad y p))+
  ((phase y p)^3*deriv (deriv expQ) (x y p)) • R1 (e 2) (e 2)

noncomputable def score (y : ℝ) (p : V) : V :=
  (p 0)⁻¹ • e 0+p 2 • zGrad y p+phase y p • e 2+
  (exp (-w y p)-1) • wGrad y p

noncomputable def hessian (y : ℝ) (p : V) : V→L[ℝ]V :=
  -(p 0)⁻¹^2 • R1 (e 0) (e 0)+p 2 • zHess+
  (R1 (zGrad y p) (e 2)+R1 (e 2) (zGrad y p))+
  (exp (-w y p)-1) • wHess y p-
  exp (-w y p) • R1 (wGrad y p) (wGrad y p)

theorem z_deriv (y : ℝ) (p : V) :
    HasFDerivAt (phase y) (innerSL ℝ (zGrad y p)) p := by
  have h := (pr 0).hasFDerivAt (x:=p) |>.mul (((pr 1).hasFDerivAt (x:=p)).const_sub y)
  apply h.congr_fderiv
  ext v
  simp [zGrad,inner_sub_left,inner_smul_left,inner_e,smul_eq_mul]
  ring

theorem zGrad_deriv (y : ℝ) (p : V) : HasFDerivAt (zGrad y) zHess p := by
  have h := (((pr 1).hasFDerivAt (x:=p)).const_sub y).smul_const (e 0) |>.sub
    ((pr 0).hasFDerivAt.smul_const (e 1))
  apply h.congr_fderiv
  ext v
  simp [zHess,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,
    inner_e,pr_eq,neg_smul]
  abel

theorem x_deriv (y : ℝ) (p : V) : HasFDerivAt (x y)
    (phase y p • innerSL ℝ (e 2)+p 2 • innerSL ℝ (zGrad y p)) p := by
  have h := (pr 2).hasFDerivAt (x:=p) |>.mul (z_deriv y p)
  apply h.congr_fderiv
  ext v
  simp [inner_e,smul_eq_mul]
  ring

theorem w_deriv_all (y : ℝ) (p : V) :
    HasFDerivAt (w y) (innerSL ℝ (wGrad y p)) p := by
  have hq := (expQ_analytic (x y p)).differentiableAt.hasDerivAt
  have h := (z_deriv y p).mul (hq.comp_hasFDerivAt p (x_deriv y p))
  apply h.congr_fderiv
  ext v
  simp [wGrad,inner_add_left,inner_smul_left,inner_e,smul_eq_mul]
  have he := quotient_identity (x y p)
  unfold x at he ⊢
  linear_combination ⟪zGrad y p,v⟫_ℝ * he

theorem wSecondCoeff_deriv (y : ℝ) (p : V) :
    HasFDerivAt (fun q ↦ (phase y q)^2*deriv expQ (x y q))
      ((phase y p*exp (x y p)) • innerSL ℝ (zGrad y p)+
      ((phase y p)^3*deriv (deriv expQ) (x y p)) • innerSL ℝ (e 2)) p := by
  have hq := ((expQ_analytic (x y p)).deriv.differentiableAt.hasDerivAt)
  have h := ((z_deriv y p).pow 2).mul (hq.comp_hasFDerivAt p (x_deriv y p))
  apply h.congr_fderiv
  ext v
  simp [inner_e,smul_eq_mul]
  have he := quotient_identity_second (x y p)
  unfold x at he ⊢
  linear_combination (phase y p*⟪zGrad y p,v⟫_ℝ)*he

theorem wGrad_deriv (y : ℝ) (p : V) :
    HasFDerivAt (wGrad y) (wHess y p) p := by
  have h := ((x_deriv y p).exp.smul (zGrad_deriv y p)).add
    ((wSecondCoeff_deriv y p).smul_const (e 2))
  apply h.congr_fderiv
  ext v
  simp [wHess,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,
    smul_smul,smul_add,add_smul,mul_comm]
  abel

theorem core_deriv (y : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (coreLog y) (innerSL ℝ (score y p)) p := by
  have h := (((pr 0).hasFDerivAt (x:=p)).log hp.1.ne').add
    ((pr 2).hasFDerivAt.mul (z_deriv y p))
  have H := (h.sub (w_deriv_all y p)).sub ((w_deriv_all y p).neg.exp)
  apply H.congr_fderiv
  ext v
  simp [score,inner_add_left,inner_smul_left,inner_e,smul_eq_mul]
  ring

theorem score_deriv (y : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (score y) (hessian y p) p := by
  have h0 := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p ((pr 0).hasFDerivAt (x:=p))
  have h1 := (pr 2).hasFDerivAt (x:=p) |>.smul (zGrad_deriv y p)
  have h2 := (z_deriv y p).smul_const (e 2)
  have h3 := ((w_deriv_all y p).neg.exp.sub_const 1).smul (wGrad_deriv y p)
  have h := (((h0.smul_const (e 0)).add h1).add h2).add h3
  apply h.congr_fderiv
  ext v
  simp [hessian,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,
    smul_smul,smul_add,add_smul,sub_smul,neg_smul,inner_e,pr_eq,div_eq_mul_inv,inv_pow]
  abel

#print axioms score_deriv
end Asymptotics.LeftEWCoreHessian
