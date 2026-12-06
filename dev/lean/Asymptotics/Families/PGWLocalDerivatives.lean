module

public import Asymptotics.Families.PGWReportedConsistency
public import Asymptotics.Families.LocalDensity
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory RealInnerProductSpace Real
open scoped InnerProductSpace Matrix

namespace Asymptotics.PGW
open UnivariateML.PGWEnvelope (softplus logistic loss)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "R1" => InnerProductSpace.rankOne ℝ

@[expose] def physicalV (p : V) : Param := (p 0,p 1,p 2)
@[expose] def vectorDomain : Set V := {p | 0<p 0 ∧ 0<p 1 ∧ 0<p 2}
@[expose] noncomputable def L (y : ℝ) (p : V) : ℝ := logChartDensity y (logParam (physicalV p))
@[expose] noncomputable def e (i : Fin 3) : V := EuclideanSpace.single i 1
theorem inner_e (i : Fin 3) (v : V) : ⟪e i,v⟫_ℝ=v i := by simp [e,EuclideanSpace.inner_single_left]
theorem pr_eq (i : Fin 3) : pr i=innerSL ℝ (e i) := by ext v; exact (inner_e i v).symm

@[expose] noncomputable def z (y : ℝ) (p : V) := p 0*(y-log (p 1))
@[expose] noncomputable def zDir (y : ℝ) (p : V) : V :=
  (y-log (p 1)) • e 0-(p 0/p 1) • e 1
@[expose] noncomputable def zHess (p : V) : V →L[ℝ] V :=
  -(p 1)⁻¹ • (R1 (e 0) (e 1)+R1 (e 1) (e 0))+
    (p 0/(p 1)^2) • R1 (e 1) (e 1)

@[expose] noncomputable def A (c z : ℝ) := 1-logistic z+c*logistic z*(1-exp (c*softplus z))
@[expose] noncomputable def B (c z : ℝ) := softplus z*(1-exp (c*softplus z))
@[expose] noncomputable def AA (c z : ℝ) :=
  -logistic z*(1-logistic z)+c*logistic z*(1-logistic z)*(1-exp (c*softplus z))-
    c^2*(logistic z)^2*exp (c*softplus z)
@[expose] noncomputable def AB (c z : ℝ) :=
  logistic z*(1-exp (c*softplus z))-c*logistic z*softplus z*exp (c*softplus z)
@[expose] noncomputable def BB (c z : ℝ) := -(softplus z)^2*exp (c*softplus z)

@[expose] noncomputable def score (y : ℝ) (p : V) : V :=
  (p 0)⁻¹ • e 0+(p 2)⁻¹ • e 2+A (p 2) (z y p) • zDir y p+B (p 2) (z y p) • e 2
@[expose] noncomputable def hessian (y : ℝ) (p : V) : V →L[ℝ] V :=
  -(p 0)⁻¹^2 • R1 (e 0) (e 0) -(p 2)⁻¹^2 • R1 (e 2) (e 2)+
  AA (p 2) (z y p) • R1 (zDir y p) (zDir y p)+
  AB (p 2) (z y p) • (R1 (zDir y p) (e 2)+R1 (e 2) (zDir y p))+
  BB (p 2) (z y p) • R1 (e 2) (e 2)+A (p 2) (z y p) • zHess p

theorem z_deriv (y : ℝ) {p : V} (hp : p∈vectorDomain) :
    HasFDerivAt (z y) (innerSL ℝ (zDir y p)) p := by
  have h := (pr 0).hasFDerivAt.mul (((pr 1).hasFDerivAt (x:=p)).log hp.2.1.ne' |>.const_sub y)
  apply h.congr_fderiv
  ext v
  simp [zDir,innerSL_apply_apply,inner_sub_left,inner_smul_left,inner_e,smul_eq_mul,div_eq_mul_inv]
  ring

theorem zDir_deriv (y : ℝ) {p : V} (hp : p∈vectorDomain) :
    HasFDerivAt (zDir y) (zHess p) p := by
  have h₁ := (((pr 1).hasFDerivAt (x:=p)).log hp.2.1.ne').const_sub y
  have hi := (hasDerivAt_inv hp.2.1.ne').comp_hasFDerivAt p ((pr 1).hasFDerivAt (x:=p))
  have h₂ := ((pr 0).hasFDerivAt (x:=p)).mul hi
  have h := (h₁.smul_const (e 0)).sub (h₂.smul_const (e 1))
  convert h using 1
  · funext q; simp [zDir,div_eq_mul_inv,Function.comp_def,Pi.mul_apply]
  · ext v i
    fin_cases i <;> simp [zHess,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,inner_e,
      smul_smul,smul_add,sub_smul,div_eq_mul_inv,e,EuclideanSpace.inner_single_left,PiLp.single_apply,Function.comp_def]
    all_goals (try field_simp [hp.2.1.ne']) <;> ring

theorem S_deriv (y : ℝ) {p : V} (hp : p∈vectorDomain) :
    HasFDerivAt (fun q ↦ softplus (z y q)) (logistic (z y p) • innerSL ℝ (zDir y p)) p := by
  have h := ((z_deriv y hp).exp.const_add 1).log (by positivity : 1+exp (z y p)≠0)
  apply h.congr_fderiv
  ext v
  simp [logistic,smul_eq_mul,div_eq_mul_inv]
  ring

theorem P_deriv (y : ℝ) {p : V} (hp : p∈vectorDomain) :
    HasFDerivAt (fun q ↦ logistic (z y q))
      ((logistic (z y p)*(1-logistic (z y p))) • innerSL ℝ (zDir y p)) p := by
  have hi := (hasDerivAt_inv (by positivity : 1+exp (z y p)≠0)).comp_hasFDerivAt p
    ((z_deriv y hp).exp.const_add 1)
  have h := (z_deriv y hp).exp.mul hi
  convert h using 1
  · funext q; simp [logistic,div_eq_mul_inv,Function.comp_def,Pi.mul_apply]
  · ext v
    simp [logistic,smul_eq_mul,Function.comp_def]
    field_simp
    <;> ring

theorem A_deriv (y : ℝ) {p : V} (hp : p∈vectorDomain) :
    HasFDerivAt (fun q ↦ A (q 2) (z y q))
      (AA (p 2) (z y p) • innerSL ℝ (zDir y p)+AB (p 2) (z y p) • pr 2) p := by
  have hP := P_deriv y hp
  have hS := S_deriv y hp
  have hC := (pr 2).hasFDerivAt (x:=p)
  have hE := (hC.mul hS).exp
  have h := (hP.const_sub 1).add ((hC.mul hP).mul (hE.const_sub 1))
  apply h.congr_fderiv
  ext v
  simp [AA,AB,smul_eq_mul]
  ring

theorem B_deriv (y : ℝ) {p : V} (hp : p∈vectorDomain) :
    HasFDerivAt (fun q ↦ B (q 2) (z y q))
      (AB (p 2) (z y p) • innerSL ℝ (zDir y p)+BB (p 2) (z y p) • pr 2) p := by
  have hS := S_deriv y hp
  have hE := (((pr 2).hasFDerivAt (x:=p)).mul hS).exp
  have h := hS.mul (hE.const_sub 1)
  apply h.congr_fderiv
  ext v
  simp [AB,BB,smul_eq_mul]
  ring

theorem L_deriv (y : ℝ) {p : V} (hp : p∈vectorDomain) :
    HasFDerivAt (L y) (innerSL ℝ (score y p)) p := by
  have hS := S_deriv y hp
  have hC := (pr 2).hasFDerivAt (x:=p)
  have hu := hC.mul hS
  have h := ((((pr 0).hasFDerivAt (x:=p)).log hp.1.ne').add
    (hC.log hp.2.2.ne')).add (((z_deriv y hp).sub hS).add ((hu.add_const 1).sub hu.exp))
  apply h.congr_fderiv
  ext v
  simp [score,A,B,innerSL_apply_apply,inner_add_left,inner_smul_left,inner_e,smul_eq_mul,div_eq_mul_inv]
  ring

theorem score_deriv (y : ℝ) {p : V} (hp : p∈vectorDomain) :
    HasFDerivAt (score y) (hessian y p) p := by
  have h0 := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p ((pr 0).hasFDerivAt (x:=p))
  have h2 := (hasDerivAt_inv hp.2.2.ne').comp_hasFDerivAt p ((pr 2).hasFDerivAt (x:=p))
  have h := (((h0.smul_const (e 0)).add (h2.smul_const (e 2))).add
    ((A_deriv y hp).smul (zDir_deriv y hp))).add ((B_deriv y hp).smul_const (e 2))
  apply h.congr_fderiv
  ext v
  simp [hessian,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,inner_e,
    ContinuousLinearMap.comp_apply,smul_smul,smul_add,add_smul,sub_smul]
  abel

end Asymptotics.PGW
end
