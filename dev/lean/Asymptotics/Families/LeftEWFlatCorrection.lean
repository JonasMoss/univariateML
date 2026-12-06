module

public import Asymptotics.Families.LeftEWRetention
import all Asymptotics.Special.Binet

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LeftEWFlatCorrection
open ExpWeibullInverseFace
local notation "V" => EuclideanSpace ℝ (Fin 3)

noncomputable def coreLog (y : ℝ) (p : V) :=
    log (p 0)+p 2*phase y p-w y p-exp (-w y p)

theorem core_face {p : V} (ht : p 2=0) (y : ℝ) : extLog y p=coreLog y p := by
  unfold extLog coreLog rho u
  rw [ht,expNegInvGlue.zero]
  simp [rho,Binet.logQuot_zero]

theorem w_ge {p : V} (ht : 0≤p 2) (y : ℝ) : phase y p≤w y p := by
  rcases lt_or_eq_of_le ht with h|h
  · rw [w_pos_formula h]
    exact (le_div_iff₀ h).mpr (by linarith [add_one_le_exp (p 2*phase y p)])
  · rw [w_zero h.symm]

theorem rho_cubic {t : ℝ} (ht : 0<t) : rho t≤6*t^3 := by
  unfold rho expNegInvGlue
  rw [if_neg ht.not_ge,exp_neg]
  have h := pow_div_factorial_le_exp t⁻¹ (inv_nonneg.mpr ht.le) 3
  norm_num at h
  have h' : 1≤exp t⁻¹*(6*t^3) := by
    have H := mul_le_mul_of_nonneg_right h (show 0≤6*t^3 by positivity)
    have he : ((t^3)⁻¹/6)*(6*t^3)=1 := by field_simp [ht.ne']
    rw [he] at H
    exact H
  apply (inv_le_iff_one_le_mul₀ (exp_pos _)).mpr
  linarith

/-- A global bound on the removable log quotient in its negative
argument; no collar u≤1/2 is needed. -/
theorem negative_quotient {s : ℝ} (hs : 0<s) :
    let u := exp (-s)
    0≤Binet.logQuot (-u)-1 ∧ Binet.logQuot (-u)-1≤u*(1+s⁻¹) := by
  intro u
  have hu : 0<u := exp_pos _
  have hu1 : u<1 := exp_lt_one_iff.mpr (neg_neg_of_pos hs)
  have hden : 0<1-u := by linarith
  have h0 := log_le_sub_one_of_pos hden
  have h1 := log_le_sub_one_of_pos (inv_pos.mpr hden)
  rw [log_inv] at h1
  have h1' : -log (1-u)≤u/(1-u) := by
    have he : (1-u)⁻¹-1=u/(1-u) := by field_simp; ring
    rwa [he] at h1
  have hq : Binet.logQuot (-u)=(-log (1-u))/u := by
    rw [Binet.logQuot_formula (neg_ne_zero.mpr hu.ne')]
    ring_nf
  rw [hq]
  have hlo : 1≤-log (1-u)/u := (le_div_iff₀ hu).mpr (by linarith)
  have hhi : -log (1-u)/u≤(1-u)⁻¹ := by
    apply (div_le_iff₀ hu).mpr
    simpa [div_eq_mul_inv,mul_comm] using h1'
  have hden' : s/(1+s)≤1-u := by
    have H := add_one_le_exp s
    have HH := (inv_le_inv₀ (exp_pos s) (show 0<1+s by linarith)).mpr (by linarith [H])
    have hu' : u=(exp s)⁻¹ := exp_neg _
    rw [← hu'] at HH
    have he : s/(1+s)=1-(1+s)⁻¹ := by field_simp; ring
    rw [he]
    linarith
  have hi : (1-u)⁻¹≤1+s⁻¹ := by
    have h := (inv_le_inv₀ hden (by positivity : 0<s/(1+s))).mpr hden'
    rw [inv_div] at h
    rw [add_div,div_self hs.ne',one_div] at h
    linarith
  refine ⟨by linarith,?_⟩
  have h' : (1-u)⁻¹-1=u*(1-u)⁻¹ := by field_simp; ring
  calc
    _ ≤ (1-u)⁻¹-1 := by linarith
    _ = _ := h'
    _ ≤ _ := mul_le_mul_of_nonneg_left hi hu.le

/-- The flat exponent correction is cubically negligible uniformly
in the phase, with only exponential (rather than double-exponential)
growth in the negative observation tail. -/
theorem correction_bound {p : V} (ht : 0<p 2) (y : ℝ) :
    |extLog y p-coreLog y p|≤
      6*(p 2)^3*(exp (-phase y p)+exp (-2*phase y p)*(1+p 2*exp (-(p 2*phase y p)))) := by
  let t := p 2
  let z := phase y p
  let s := exp (t*z)/t
  let R := rho t
  let W := exp (-w y p)
  have ht' : 0<t := ht
  have hs : 0<s := div_pos (exp_pos _) ht'
  have hu : u y p=exp (-s) := by
    unfold u rho expNegInvGlue
    rw [if_neg ht.not_ge,w_pos_formula ht,← exp_add]
    congr 1
    dsimp [s,t,z]
    ring
  have hR : 0≤R := by unfold R rho expNegInvGlue; rw [if_neg ht.not_ge]; positivity
  have hR1 : R≤1 := by unfold R rho expNegInvGlue; rw [if_neg ht.not_ge]; exact exp_le_one_iff.mpr (neg_nonpos.mpr (inv_nonneg.mpr ht.le))
  have hW : 0<W := exp_pos _
  have hWz : W≤exp (-z) := exp_le_exp.mpr (neg_le_neg (w_ge ht.le y))
  have hQ := negative_quotient hs
  have hQ' : 0≤Binet.logQuot (-u y p)-1 ∧ Binet.logQuot (-u y p)-1≤u y p*(1+s⁻¹) := by
    rw [hu]; exact hQ
  have hdiff : extLog y p-coreLog y p=W*(R-(1-R)*(Binet.logQuot (-u y p)-1)) := by
    unfold extLog coreLog W R t
    ring
  rw [hdiff,abs_mul,abs_of_pos hW]
  have hbound : |R-(1-R)*(Binet.logQuot (-u y p)-1)|≤R+u y p*(1+s⁻¹) := by
    apply (abs_sub _ _).trans
    rw [abs_of_nonneg hR,abs_mul,abs_of_nonneg (sub_nonneg.mpr hR1),abs_of_nonneg hQ'.1]
    nlinarith only [hQ'.2,mul_nonneg hR hQ'.1]
  have he : s⁻¹=t*exp (-(t*z)) := by unfold s; rw [inv_div,exp_neg,div_eq_mul_inv]
  change W*|R-(1-R)*(Binet.logQuot (-u y p)-1)|≤_
  have hu' : u y p=R*W := rfl
  rw [hu',he] at hbound
  have H := mul_le_mul_of_nonneg_left hbound hW.le
  have H' : W*(R+R*W*(1+t*exp (-(t*z))))=R*(W+W^2*(1+t*exp (-(t*z)))) := by ring
  rw [H'] at H
  apply H.trans
  have hC := rho_cubic ht
  have hW2 : W^2≤exp (-2*z) := by
    have H := pow_le_pow_left₀ hW.le hWz 2
    rw [show -2*z= (↑(2:ℕ):ℝ)*(-z) by push_cast; ring,exp_nat_mul]
    exact H
  exact mul_le_mul hC (add_le_add hWz (mul_le_mul_of_nonneg_right hW2 (by positivity))) (by positivity) (by positivity)

#print axioms correction_bound
end Asymptotics.LeftEWFlatCorrection
