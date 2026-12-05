module

public import Asymptotics.Families.NIGBoundaryBessel
public import Asymptotics.Special.Binet
import all UnivariateML.Generic.NIGBessel
import all Asymptotics.Families.NIGBoundaryBessel
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Set MeasureTheory
namespace Asymptotics.NIGBoundaryBesselSecond
open UnivariateML.NIGBessel
open Asymptotics.NIGBoundaryBessel

/-- Cubic upper error in the square-root Taylor polynomial for x≥0. -/
theorem sqrt_second_upper {x : ℝ} (hx : 0≤x) :
    sqrt (1+x) ≤ 1+x/2-x^2/8+x^3/16 := by
  let t := sqrt (1+x)-1
  have ht : 0≤t := by
    dsimp [t]
    have h := sqrt_le_sqrt (show 1≤1+x by linarith)
    rw [sqrt_one] at h
    linarith
  have he : x=t^2+2*t := by
    dsimp [t]
    nlinarith only [sq_sqrt (show 0≤1+x by positivity)]
  have h : sqrt (1+x)=1+t := by dsimp [t]; ring
  rw [h,he]
  nlinarith only [pow_nonneg ht 4,pow_nonneg ht 5,pow_nonneg ht 6]

private theorem int_seven_halves :
    IntegrableOn (fun u : ℝ ↦ exp (-u)*(sqrt u*u^3)) (Ioi 0) := by
  apply (GammaIntegral_convergent (show (0:ℝ)<9/2 by norm_num)).congr
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
  rw [sqrt_eq_rpow, show (9:ℝ)/2-1=1/2+3 by norm_num, rpow_add (mem_Ioi.mp hu)]
  norm_num

private theorem gamma_seven_halves :
    ∫ u in Ioi (0:ℝ), exp (-u)*(sqrt u*u^3) = (105/8)*(sqrt π/2) := by
  calc
    _=Gamma (9/2) := by
      rw [Gamma_eq_integral (by norm_num : (0:ℝ)<9/2)]
      apply setIntegral_congr_fun measurableSet_Ioi
      intro u hu
      dsimp only
      rw [sqrt_eq_rpow, show (9:ℝ)/2-1=1/2+3 by norm_num,rpow_add (mem_Ioi.mp hu)]
      norm_num
    _=_ := by
      rw [show (9:ℝ)/2=7/2+1 by norm_num,Gamma_add_one (by norm_num),
        show (7:ℝ)/2=5/2+1 by norm_num,Gamma_add_one (by norm_num),
        show (5:ℝ)/2=3/2+1 by norm_num,Gamma_add_one (by norm_num),
        show (3:ℝ)/2=1/2+1 by norm_num,Gamma_add_one (by norm_num),
        Gamma_one_half_eq]
      ring

/-- Second-order Bessel normalization expansion with uniform cubic
remainder on every positive argument. -/
theorem normalized_second_order {z : ℝ} (hz : 0<z) :
    1+3/(8*z)-15/(128*z^2)≤normalized z ∧
    normalized z≤1+3/(8*z)-15/(128*z^2)+105/(1024*z^3) := by
  refine ⟨(NIGBoundaryBessel.normalized_first_order hz).1,?_⟩
  let C := sqrt (2*z)
  let K := sqrt π/2
  let F (u : ℝ) := exp (-u)*sqrt u
  let G (u : ℝ) := exp (-u)*(sqrt u*u)*(1/(4*z))
  let H (u : ℝ) := exp (-u)*(sqrt u*u^2)*(1/(32*z^2))
  let J (u : ℝ) := exp (-u)*(sqrt u*u^3)*(1/(128*z^3))
  have hC : 0<C := by dsimp [C]; positivity
  have hK : 0<K := by dsimp [K]; positivity
  have hF : IntegrableOn F (Ioi 0) := int_half
  have hG : IntegrableOn G (Ioi 0) := int_three_halves.mul_const _
  have hH : IntegrableOn H (Ioi 0) := int_five_halves.mul_const _
  have hJ : IntegrableOn J (Ioi 0) := int_seven_halves.mul_const _
  have hI := (((hF.add hG).sub hH).add hJ).mul_const C
  have he (u : ℝ) (hu : 0<u) :
      sqrt (u*(u+2*z))=sqrt u*C*sqrt (1+u/(2*z)) := by
    rw [sqrt_mul hu.le,mul_assoc,← sqrt_mul (show 0≤2*z by positivity)]
    congr 1
    field_simp
    rw [add_comm u (2*z)]
  have hup := setIntegral_mono_on (scaled_int hz.le) hI measurableSet_Ioi (fun u hu ↦ by
    have hu' := mem_Ioi.mp hu
    simp only [Pi.add_apply,Pi.sub_apply]
    rw [he u hu']
    have h := sqrt_second_upper (show 0≤u/(2*z) by positivity)
    have hm := mul_le_mul_of_nonneg_left h
      (show 0≤exp (-u)*sqrt u*C by positivity)
    dsimp [F,G,H,J] at *
    convert hm using 1 <;> field_simp <;> ring)
  have hi : (∫ u in Ioi 0,(F u+G u-H u+J u)*C) =
      ((∫ u in Ioi 0,F u)+(∫ u in Ioi 0,G u)-(∫ u in Ioi 0,H u)+
        (∫ u in Ioi 0,J u))*C := by
    rw [integral_mul_const]
    congr 1
    have h := integral_add ((hF.add hG).sub hH) hJ
    have hs := integral_sub (hF.add hG) hH
    simp only [Pi.add_apply,Pi.sub_apply] at h hs
    rw [h,hs,integral_add hF hG]
  change scaled z≤(∫ u in Ioi 0,(F u+G u-H u+J u)*C) at hup
  rw [hi] at hup
  dsimp [F,G,H,J] at hup
  rw [integral_mul_const,integral_mul_const,integral_mul_const,
    gamma_half,gamma_three_halves,gamma_five_halves,gamma_seven_halves] at hup
  change scaled z≤(K+3/2*K*(1/(4*z))-15/4*K*(1/(32*z^2))+
    105/8*K*(1/(128*z^3)))*C at hup
  unfold normalized
  change scaled z/(K*C)≤_
  apply (div_le_iff₀ (mul_pos hK hC)).mpr
  convert hup using 1
  field_simp
  ring

/-- A simple cubic log remainder on the nonnegative unit interval,
using the Binet module's proved real logarithm remainder. -/
theorem log_second_error {x : ℝ} (hx : 0≤x) (hx1 : x≤1) :
    |log (1+x)-(x-x^2/2)|≤x^3 := by
  rcases hx.eq_or_lt with h|h
  · simp [← h]
  have H := Asymptotics.Binet.logQuot_remainder_bound h.le
  rw [Asymptotics.Binet.logQuot_formula h.ne'] at H
  have he : log (1+x)-(x-x^2/2+x^3/3)=
      x*(log (1+x)/x-(1-x/2+x^2/3)) := by
    field_simp
  have hR : |log (1+x)-(x-x^2/2+x^3/3)|≤x^4/4 := by
    rw [he,abs_mul,abs_of_pos h]
    nlinarith only [mul_le_mul_of_nonneg_left H h.le]
  have h4 : x^4≤x^3 := by nlinarith only [mul_nonneg (pow_nonneg h.le 3) (sub_nonneg.mpr hx1)]
  apply abs_le.mpr
  obtain ⟨hl,hu⟩ := abs_le.mp hR
  constructor <;> linarith [pow_nonneg h.le 3]

/-- The crucial cubic log-Bessel remainder. This improves the earlier
quadratic bracket to an error negligible at a root-n local scale
whenever the rescaled argument is uniformly bounded away from zero. -/
theorem log_normalized_second_order {z : ℝ} (hz : 1≤z) :
    |log (normalized z)-(3/(8*z)-3/(16*z^2))|≤1/z^3 := by
  have hz0 : 0<z := by linarith
  let s := z⁻¹
  let x := normalized z-1
  let w := 3*s/8
  let k := 15*s^2/128
  have hs : 0<s := inv_pos.mpr hz0
  have hs1 : s≤1 := inv_le_one_of_one_le₀ hz
  have hw : 0≤w := by dsimp [w]; positivity
  have hx : 0≤x := sub_nonneg.mpr (normalized_bounds hz0).1
  have hfirst := NIGBoundaryBessel.normalized_first_order hz0
  have hsecond := normalized_second_order hz0
  have e1 : 3/(8*z)=w := by dsimp [w,s]; field_simp
  have e2 : 15/(128*z^2)=k := by dsimp [k,s]; field_simp
  have e3 : 105/(1024*z^3)=105*s^3/1024 := by dsimp [s]; field_simp
  rw [e1,e2] at hfirst
  rw [e1,e2,e3] at hsecond
  have hxw : x≤w := by dsimp [x]; linarith [hfirst.2]
  have hxk : w-k≤x := by dsimp [x]; linarith [hfirst.1]
  have hx3 : x≤w-k+105*s^3/1024 := by dsimp [x]; linarith [hsecond.2]
  have hx1 : x≤1 := hxw.trans (by dsimp [w]; linarith)
  have H := log_second_error hx hx1
  have hxsum : 1+x=normalized z := by dsimp [x]; ring
  rw [hxsum] at H
  have hpow : x^3≤w^3 := pow_le_pow_left₀ hx hxw 3
  have hsq : x^2≤w^2 := pow_le_pow_left₀ hx hxw 2
  have hsq2 : w^2-x^2≤2*w*k := by
    have h1 : w-x≤k := by linarith
    have h2 := mul_le_mul h1 (show w+x≤2*w by linarith) (by positivity : 0≤w+x)
      (by dsimp [k]; positivity)
    nlinarith
  have htarget : 3/(8*z)-3/(16*z^2)=w-k-w^2/2 := by
    dsimp [w,k,s]
    field_simp
    ring
  rw [htarget]
  have hscale : 1/z^3=s^3 := by dsimp [s]; field_simp
  rw [hscale]
  obtain ⟨hlo,hup⟩ := abs_le.mp H
  apply abs_le.mpr
  constructor <;> dsimp [w,k] at * <;> nlinarith only [hlo,hup,hpow,hsq,hsq2,hxk,hx3,pow_nonneg hs.le 3]

#print axioms log_second_error
#print axioms log_normalized_second_order
#print axioms sqrt_second_upper
#print axioms normalized_second_order
end Asymptotics.NIGBoundaryBesselSecond
end
