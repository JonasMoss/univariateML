module

public import Asymptotics.Families.LeftEWCoreHessian
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped InnerProductSpace
namespace Asymptotics.LeftEWCoreMean
open ExpWeibullInverseFace LeftEWCoreHessian LeftEWExpQuotient
open PGW (e inner_e)
local notation "V" => EuclideanSpace ℝ (Fin 3)

theorem expQ_second_zero : deriv (deriv expQ) 0=1/3 := by
  rw [(expQ_second_moment 0).deriv]
  unfold LeftEWExpQuotient.moment
  simp only [zero_mul,exp_zero,mul_one]
  rw [integral_pow]
  norm_num

noncomputable def A (k : ℝ) (v : V) (z : ℝ) := v 0/k*z-k*v 1
noncomputable def U (k : ℝ) (v : V) (z : ℝ) :=
  -2*v 0*v 1+2*z*v 2*A k v z+z^3/3*(v 2)^2
noncomputable def Ud (k : ℝ) (v : V) (z : ℝ) :=
  2*v 2*A k v z+2*z*v 2*(v 0/k)+z^2*(v 2)^2

theorem A_deriv (k : ℝ) (v : V) (z : ℝ) : HasDerivAt (A k v) (v 0/k) z := by
  exact ((hasDerivAt_id z).const_mul (v 0/k)).sub_const (k*v 1) |>.congr_deriv (by simp)

theorem U_deriv (k : ℝ) (v : V) (z : ℝ) : HasDerivAt (U k v) (Ud k v z) z := by
  have h := ((((hasDerivAt_id z).const_mul 2).mul_const (v 2)).mul (A_deriv k v z)).const_add (-2*v 0*v 1)
  have H := h.add ((((hasDerivAt_id z).pow 3).div_const 3).mul_const ((v 2)^2))
  apply H.congr_deriv
  unfold Ud
  norm_num <;> ring

theorem phase_truth {k m : ℝ} (hk : 0<k) (z : ℝ) : phase (m+z/k) (truth k m)=z := by
  change k*(m+z/k-m)=z
  field_simp <;> ring

theorem zGrad_projection {k m : ℝ} (hk : 0<k) (v : V) (z : ℝ) :
    ⟪zGrad (m+z/k) (truth k m),v⟫_ℝ=A k v z := by
  simp [zGrad,inner_e,real_inner_smul_left,inner_sub_left,A,truth]
  ring

theorem wGrad_projection {k m : ℝ} (hk : 0<k) (v : V) (z : ℝ) :
    ⟪wGrad (m+z/k) (truth k m),v⟫_ℝ=transport k v z := by
  unfold wGrad x
  rw [phase_truth hk]
  simp only [inner_add_left,real_inner_smul_left,inner_e,zGrad_projection hk]
  simp [truth,expQ_first.deriv,transport,A]
  ring

theorem wHess_projection {k m : ℝ} (hk : 0<k) (v : V) (z : ℝ) :
    ⟪wHess (m+z/k) (truth k m) v,v⟫_ℝ=U k v z := by
  unfold wHess x
  rw [phase_truth hk]
  simp only [ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,inner_add_left,inner_sub_left,real_inner_smul_left,
    InnerProductSpace.rankOne_apply,zGrad_projection hk,inner_e]
  simp [truth,expQ_second_zero,zHess,inner_e,InnerProductSpace.rankOne_apply,U,inner_add_left,inner_neg_left,real_inner_smul_left]
  ring

theorem score_projection {k m : ℝ} (hk : 0<k) (v : V) (z : ℝ) :
    ⟪score (m+z/k) (truth k m),v⟫_ℝ=⟪faceScore k m (m+z/k),v⟫_ℝ := by
  rw [transport_score hk]
  unfold score
  rw [w_zero (p:=truth k m) rfl,phase_truth hk]
  simp only [inner_add_left,real_inner_smul_left,inner_e,wGrad_projection hk]
  simp [truth,transportD]
  ring

theorem score_truth {k : ℝ} (hk : 0<k) (m y : ℝ) : score y (truth k m)=faceScore k m y := by
  have hy : m+k*(y-m)/k=y := by field_simp; ring
  have h (v : V) := score_projection (m:=m) hk v (k*(y-m))
  simp_rw [hy] at h
  have H := h (score y (truth k m)-faceScore k m y)
  have h0 : ⟪score y (truth k m)-faceScore k m y,score y (truth k m)-faceScore k m y⟫_ℝ=0 := by
    rw [inner_sub_left,H,sub_self]
  exact sub_eq_zero.mp (inner_self_eq_zero.mp h0)

theorem hessian_projection {k m : ℝ} (hk : 0<k) (v : V) (z : ℝ) :
    ⟪hessian (m+z/k) (truth k m) v,v⟫_ℝ=
    -(v 0/k)^2+2*v 2*A k v z+(exp (-z)-1)*U k v z-exp (-z)*(transport k v z)^2 := by
  unfold hessian
  rw [w_zero (p:=truth k m) rfl,phase_truth hk]
  simp only [ContinuousLinearMap.add_apply,ContinuousLinearMap.sub_apply,ContinuousLinearMap.smul_apply,inner_add_left,inner_sub_left,real_inner_smul_left,
    InnerProductSpace.rankOne_apply,zGrad_projection hk,wGrad_projection hk,wHess_projection hk,inner_e]
  simp [truth]
  ring

noncomputable def G (k : ℝ) (v : V) (z : ℝ) :=
  U k v z+(exp (-z)-1)*(transport k v z)^2

noncomputable def Gd (k : ℝ) (v : V) (z : ℝ) :=
  Ud k v z-exp (-z)*(transport k v z)^2+
    (exp (-z)-1)*2*transport k v z*transportD k v z

theorem G_deriv (k : ℝ) (v : V) (z : ℝ) : HasDerivAt (G k v) (Gd k v z) z := by
  have h := (U_deriv k v z).add (((hasDerivAt_id z).neg.exp.sub_const 1).mul
    ((transport_deriv k v z).pow 2))
  apply h.congr_deriv
  unfold Gd
  simp
  ring

theorem second_transport_identity {k m : ℝ} (hk : 0<k) (v : V) (z : ℝ) :
    HasDerivAt (fun z ↦ base z*G k v z)
      (base z*(
        ⟪hessian (m+z/k) (truth k m) v,v⟫_ℝ+⟪faceScore k m (m+z/k),v⟫_ℝ^2)) z := by
  have h := (base_deriv z).mul (G_deriv k v z)
  apply h.congr_deriv
  rw [hessian_projection hk,transport_score hk]
  unfold G Gd Ud transportD transport A U
  ring

theorem weighted_eval (p : Polynomial ℝ) {r : ℝ} (hr : 0≤r) :
    Integrable (fun z ↦ base z*p.eval z*exp (-(r*z))) := by
  induction p using Polynomial.induction_on' with
  | add p q hp hq =>
    convert hp.add hq using 1
    funext z
    simp [Polynomial.eval_add]
    ring
  | monomial j a =>
    convert (weighted_monomial j hr).const_mul a using 1
    funext z
    simp [Polynomial.eval_monomial]
    ring

def PolyFun (f : ℝ→ℝ) : Prop := ∃ p : Polynomial ℝ, ∀ z, f z=p.eval z

theorem poly_const (c : ℝ) : PolyFun (fun _ ↦ c) := ⟨Polynomial.C c,by simp⟩
theorem poly_id : PolyFun (fun z ↦ z) := ⟨Polynomial.X,by simp⟩
theorem poly_add {f g : ℝ→ℝ} (hf : PolyFun f) (hg : PolyFun g) :
    PolyFun (fun z ↦ f z+g z) := by
  obtain ⟨p,hp⟩ := hf
  obtain ⟨q,hq⟩ := hg
  exact ⟨p+q,fun z ↦ by simp [hp,hq]⟩
theorem poly_mul {f g : ℝ→ℝ} (hf : PolyFun f) (hg : PolyFun g) :
    PolyFun (fun z ↦ f z*g z) := by
  obtain ⟨p,hp⟩ := hf
  obtain ⟨q,hq⟩ := hg
  exact ⟨p*q,fun z ↦ by simp [hp,hq]⟩
theorem poly_sub {f g : ℝ→ℝ} (hf : PolyFun f) (hg : PolyFun g) :
    PolyFun (fun z ↦ f z-g z) := by
  obtain ⟨p,hp⟩ := hf
  obtain ⟨q,hq⟩ := hg
  exact ⟨p-q,fun z ↦ by simp [hp,hq]⟩
theorem poly_pow {f : ℝ→ℝ} (hf : PolyFun f) (j : ℕ) :
    PolyFun (fun z ↦ f z^j) := by
  obtain ⟨p,hp⟩ := hf
  exact ⟨p^j,fun z ↦ by simp [hp]⟩
theorem poly_weight {f : ℝ→ℝ} (hf : PolyFun f) {r : ℝ} (hr : 0≤r) :
    Integrable (fun z ↦ base z*f z*exp (-(r*z))) := by
  obtain ⟨p,hp⟩ := hf
  simp_rw [hp]
  exact weighted_eval p hr

theorem poly_A (k : ℝ) (v : V) : PolyFun (A k v) :=
  poly_sub (poly_mul (poly_const _) poly_id) (poly_const _)
theorem poly_T (k : ℝ) (v : V) : PolyFun (transport k v) :=
  poly_sub (poly_add (poly_mul (poly_const _) (poly_pow poly_id 2))
      (poly_mul (poly_const _) poly_id)) (poly_const _)
theorem poly_Td (k : ℝ) (v : V) : PolyFun (transportD k v) :=
  poly_add (poly_mul (poly_const _) poly_id) (poly_const _)
theorem poly_U (k : ℝ) (v : V) : PolyFun (U k v) := by
  unfold U
  have h := poly_add (poly_add (poly_const (-2*v 0*v 1)) (poly_mul
    (poly_mul (poly_mul (poly_const 2) poly_id) (poly_const (v 2))) (poly_A k v)))
    (poly_mul (poly_mul (poly_pow poly_id 3) (poly_const (1/3))) (poly_const ((v 2)^2)))
  convert h using 1
  funext z
  ring
theorem poly_Ud (k : ℝ) (v : V) : PolyFun (Ud k v) :=
  poly_add (poly_add (poly_mul (poly_const _) (poly_A k v))
    (poly_mul (poly_mul (poly_mul (poly_const _) poly_id) (poly_const _)) (poly_const _)))
    (poly_mul (poly_pow poly_id 2) (poly_const _))

theorem weighted_G (k : ℝ) (v : V) : Integrable (fun z ↦ base z*G k v z) := by
  have hU := poly_weight (poly_U k v) (r:=0) le_rfl
  have hT0 := poly_weight (poly_pow (poly_T k v) 2) (r:=0) le_rfl
  have hT1 := poly_weight (poly_pow (poly_T k v) 2) (r:=1) zero_le_one
  convert (hU.add hT1).sub hT0 using 1
  funext z
  simp [G]
  ring

theorem weighted_derivative (k : ℝ) (v : V) :
    Integrable (fun z ↦ (exp (-z)-1)*base z*G k v z+base z*Gd k v z) := by
  have hu0 := poly_weight (poly_U k v) (r:=0) le_rfl
  have hu1 := poly_weight (poly_U k v) (r:=1) zero_le_one
  have hd0 := poly_weight (poly_Ud k v) (r:=0) le_rfl
  have ht0 := poly_weight (poly_pow (poly_T k v) 2) (r:=0) le_rfl
  have ht1 := poly_weight (poly_pow (poly_T k v) 2) (r:=1) zero_le_one
  have ht2 := poly_weight (poly_pow (poly_T k v) 2) (r:=2) (by norm_num)
  have htD0 := poly_weight (poly_mul (poly_T k v) (poly_Td k v)) (r:=0) le_rfl
  have htD1 := poly_weight (poly_mul (poly_T k v) (poly_Td k v)) (r:=1) zero_le_one
  convert (((((((hu1.sub hu0).add hd0).add ht0).add ht2).sub (ht1.const_mul 3)).add
    (htD1.const_mul 2)).sub (htD0.const_mul 2)) using 1
  funext z
  simp only [Pi.add_apply,Pi.sub_apply,Pi.smul_apply,smul_eq_mul,zero_mul,neg_zero,exp_zero,mul_one,one_mul]
  unfold G Gd
  rw [show -(2*z)= (2:ℕ)*(-z) by push_cast; ring,exp_nat_mul]
  ring

theorem weighted_second_zero {k m : ℝ} (hk : 0<k) (v : V) :
    (∫ z,base z*(⟪hessian (m+z/k) (truth k m) v,v⟫_ℝ+
      ⟪faceScore k m (m+z/k),v⟫_ℝ^2))=0 := by
  have he (z : ℝ) : base z*(⟪hessian (m+z/k) (truth k m) v,v⟫_ℝ+
      ⟪faceScore k m (m+z/k),v⟫_ℝ^2)=(exp (-z)-1)*base z*G k v z+base z*Gd k v z := by
    rw [hessian_projection hk,transport_score hk]
    unfold G Gd Ud U A transport transportD
    ring
  apply integral_eq_zero_of_hasDerivAt_of_integrable (second_transport_identity hk v)
  · simp_rw [he]
    exact weighted_derivative k v
  · exact weighted_G k v

#print axioms weighted_second_zero
#print axioms second_transport_identity
end Asymptotics.LeftEWCoreMean
