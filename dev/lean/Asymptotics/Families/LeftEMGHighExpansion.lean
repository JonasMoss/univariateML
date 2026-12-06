module
public import Asymptotics.Families.LeftEMGHighPolynomial
public import Asymptotics.Families.LeftEMGMillsHighOrder
public import Asymptotics.Families.LeftEMGNormalConfine
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGHighExpansion
open LeftEMGMillsRefined LeftEMGNormalCubic LeftEMGNormalMgf LeftEMGMillsHighOrder LeftEMGHighPolynomial
open LeftEMGNormalConfine EMGRegular UnivariateML.SkewLSGaussian

theorem inner_remainder {t x : ℝ} (ht : 0<t) (ht1 : t≤1/16) (hx : |t*x|≤1/4) :
    |logDensity x (matched t)-truthLog x-series t x|≤
      (4*mass coeffs+1000000)*t^7*(1+|x|)^13 := by
  let u := t*x+2*t^2
  let r := t^2*(1-t^2)/(den t x)^2
  let B := 1+|x|
  have hB : 1≤B := by unfold B; linarith [abs_nonneg x]
  have hB0 : 0<B := zero_lt_one.trans_le hB
  have ht2 : t^2≤1/256 := by nlinarith [pow_le_pow_left₀ ht.le ht1 2]
  have hS : 1/2≤1-t^2 := by linarith
  have hS0 : 0<1-t^2 := by linarith
  have hu : |u|≤1/2 := by
    unfold u
    apply (abs_add_le ..).trans
    rw [abs_of_nonneg (show 0≤2*t^2 by positivity)]
    linarith
  have hD : 1/2≤den t x := by
    have h := (abs_le.mp hu).2
    unfold u at h
    unfold den
    linarith
  have hD0 : 0<den t x := by linarith
  have htone : t≤1 := by linarith
  have hArg : 4≤arg t x := by
    unfold arg
    have hs : sqrt (1-t^2)≤1 := (sqrt_le_left one_pos.le).mpr (by linarith [sq_nonneg t])
    have hd : 0<t*sqrt (1-t^2) := mul_pos ht (sqrt_pos.mpr hS0)
    apply (le_div_iff₀ hd).mpr
    nlinarith only [mul_le_mul_of_nonneg_left hs ht.le,hD,ht1]
  have hr : 0≤r ∧ r≤4*t^2 := by
    unfold r
    refine ⟨by positivity,?_⟩
    apply (div_le_iff₀ (pow_pos hD0 2)).mpr
    have H := pow_le_pow_left₀ (by norm_num : 0≤(1/2:ℝ)) hD 2
    nlinarith only [mul_le_mul_of_nonneg_left H (show 0≤4*t^2 by positivity),sq_nonneg (t^2)]
  have hM := log_mills_high hArg
  have hrEq : (arg t x)⁻¹^2=r := by unfold arg r; rw [inv_div,div_pow,mul_pow,sq_sqrt hS0.le]
  rw [hrEq,show (arg t x)⁻¹^4=r^2 by rw [← hrEq]; ring,
    show (arg t x)⁻¹^6=r^3 by rw [← hrEq]; ring,show (arg t x)⁻¹^8=r^4 by rw [← hrEq]; ring] at hM
  have hM' : |log (millsRatio (arg t x))-(-r+(5/2)*r^2-(37/3)*r^3)|≤768000*t^8 := by
    apply hM.trans
    have H := pow_le_pow_left₀ hr.1 hr.2 4
    nlinarith only [H]
  have hL1 := abs_log_sub_add_sum_range_le (x:=t^2) (by rw [abs_of_nonneg (sq_nonneg t)]; linarith) 3
  norm_num [Finset.sum_range_succ,abs_of_nonneg (sq_nonneg t)] at hL1
  have hL1' : |log (1-t^2)/2+(t^2+t^4/2+t^6/3)/2|≤t^8 := by
    have he : log (1-t^2)/2+(t^2+t^4/2+t^6/3)/2=
      (t^2+(t^2)^2/2+(t^2)^3/3+log (1-t^2))/2 := by ring
    rw [he,abs_div,abs_of_pos (by norm_num : 0<(2:ℝ))]
    apply (div_le_div_of_nonneg_right hL1 (by norm_num)).trans
    apply (div_le_iff₀ (by norm_num : 0<(2:ℝ))).mpr
    apply (div_le_iff₀ hS0).mpr
    nlinarith only [mul_le_mul_of_nonneg_left hS (show 0≤2*t^8 by positivity)]
  have hL2 := abs_log_sub_add_sum_range_le (x:=u) (hu.trans_lt (by norm_num)) 6
  norm_num [Finset.sum_range_succ] at hL2
  have hL2' : |-log (den t x)-(u+u^2/2+u^3/3+u^4/4+u^5/5+u^6/6)|≤256*t^7*B^7 := by
    have he : den t x=1-u := by unfold den u; ring
    have he' : -log (den t x)-(u+u^2/2+u^3/3+u^4/4+u^5/5+u^6/6)=
      -(u+u^2/2+u^3/3+u^4/4+u^5/5+u^6/6+log (1-u)) := by rw [he]; ring
    rw [he',abs_neg]
    apply hL2.trans
    apply (div_le_iff₀ (show 0<1-|u| by linarith)).mpr
    have hU : |u|≤2*t*B := by
      unfold u B
      apply (abs_add_le ..).trans
      rw [abs_mul,abs_of_pos ht,abs_of_nonneg (show 0≤2*t^2 by positivity)]
      nlinarith [mul_nonneg ht.le (sub_nonneg.mpr htone),mul_nonneg ht.le (abs_nonneg x)]
    have H := pow_le_pow_left₀ (abs_nonneg _) hU 7
    have H' := mul_le_mul_of_nonneg_left (show 1/2≤1-|u| by linarith)
      (show 0≤256*t^7*B^7 by positivity)
    nlinarith only [H,H']
  have hRat := rational_bound ht.le htone hS hD
  have hmass : 0≤mass coeffs := by
    unfold mass
    exact List.sum_nonneg (fun z hz ↦ by obtain ⟨p,hp,rfl⟩ := List.mem_map.mp hz; exact abs_nonneg _)
  have hPow (k : ℕ) (hk : k≤13) : B^k≤B^13 := pow_le_pow_right₀ hB hk
  have ht8 : t^8≤t^7 := by
    rw [pow_succ]
    exact mul_le_of_le_one_right (pow_nonneg ht.le _) htone
  have hB13 : 1≤B^13 := one_le_pow₀ hB
  have hRat' : |rational t x-series t x|≤4*mass coeffs*t^7*B^13 :=
    hRat.trans (mul_le_mul_of_nonneg_left (hPow 11 (by decide)) (by positivity))
  have hL1'' : |log (1-t^2)/2+(t^2+t^4/2+t^6/3)/2|≤t^7*B^13 :=
    hL1'.trans (ht8.trans (le_mul_of_one_le_right (pow_nonneg ht.le _) hB13))
  have hL2'' : |-log (den t x)-(u+u^2/2+u^3/3+u^4/4+u^5/5+u^6/6)|≤256*t^7*B^13 :=
    hL2'.trans (mul_le_mul_of_nonneg_left (hPow 7 (by decide)) (by positivity))
  have hM'' : |log (millsRatio (arg t x))-(-r+(5/2)*r^2-(37/3)*r^3)|≤768000*t^7*B^13 :=
    hM'.trans (mul_le_mul_of_nonneg_left (ht8.trans (le_mul_of_one_le_right (pow_nonneg ht.le _) hB13)) (by norm_num) |>.trans_eq (by ring))
  have hEq : logDensity x (matched t)-truthLog x-series t x=
    (rational t x-series t x)+(log (1-t^2)/2+(t^2+t^4/2+t^6/3)/2)+
      (-log (den t x)-(u+u^2/2+u^3/3+u^4/4+u^5/5+u^6/6))+
      (log (millsRatio (arg t x))-(-r+(5/2)*r^2-(37/3)*r^3)) := by
    rw [exact_split ht (by linarith) x hD0]
    unfold rational truthLog u r
    ring
  rw [hEq]
  apply (abs_add_le ..).trans
  have h := (abs_add_le (rational t x-series t x + (log (1-t^2)/2+(t^2+t^4/2+t^6/3)/2))
      (-log (den t x)-(u+u^2/2+u^3/3+u^4/4+u^5/5+u^6/6))).trans
    (add_le_add ((abs_add_le ..).trans (add_le_add hRat' hL1'')) hL2'')
  change _≤(4*mass coeffs+1000000)*t^7*B^13
  nlinarith only [h,hM'',mul_nonneg (pow_nonneg ht.le 7) (pow_nonneg hB0.le 13)]

#print axioms inner_remainder
end Asymptotics.LeftEMGHighExpansion
