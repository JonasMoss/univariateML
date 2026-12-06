module
public import Asymptotics.Families.LeftEMGHighExpansion
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGGlobalExpansion
open LeftEMGNormalMgf LeftEMGHighPolynomial LeftEMGHighExpansion LeftEMGNormalConfine EMGRegular
open UnivariateML.SkewLSGaussian

theorem polynomial_bound (x : ℝ) :
    |p3 x|≤20*(1+|x|)^6 ∧ |p4 x|≤20*(1+|x|)^6 ∧
      |p5 x|≤20*(1+|x|)^6 ∧ |p6 x|≤20*(1+|x|)^6 := by
  let B := 1+|x|
  have hB : 1≤B := by unfold B; linarith [abs_nonneg x]
  have hi (k : ℕ) (hk : k≤6) : |x^k|≤B^6 := by
    rw [abs_pow]
    exact (pow_le_pow_left₀ (abs_nonneg _) (by unfold B; linarith : |x|≤B) k).trans (pow_le_pow_right₀ hB hk)
  have h0 : 1≤B^6 := one_le_pow₀ hB
  have h3 := (abs_sub (x^3/3) x).trans (show |x^3/3|+|x|≤20*B^6 by
    rw [abs_div,abs_of_pos (by norm_num : 0<(3:ℝ))]
    have H := hi 1 (by decide)
    rw [pow_one] at H
    linarith [hi 3 (by decide)])
  have h4 := (abs_add_le (x^4/4-3*x^2/2) (3/4)).trans (show |x^4/4-3*x^2/2|+|3/4|≤20*B^6 by
    have H := abs_sub (x^4/4) (3*x^2/2)
    rw [abs_div,abs_div,abs_mul,abs_of_pos (by norm_num : 0<(4:ℝ)),abs_of_pos (by norm_num : 0<(2:ℝ)),abs_of_pos (by norm_num : 0<(3:ℝ))] at H
    norm_num
    linarith [hi 4 (by decide),hi 2 (by decide),h0])
  have h5 := (abs_add_le (x^5/5-2*x^3) (3*x)).trans (show |x^5/5-2*x^3|+|3*x|≤20*B^6 by
    have H := abs_sub (x^5/5) (2*x^3)
    rw [abs_div,abs_mul,abs_of_pos (by norm_num : 0<(5:ℝ)),abs_of_pos (by norm_num : 0<(2:ℝ))] at H
    rw [abs_mul,abs_of_pos (by norm_num : 0<(3:ℝ))]
    have H1 := hi 1 (by decide)
    rw [pow_one] at H1
    linarith [hi 5 (by decide),hi 3 (by decide)])
  have h6 := (abs_sub (x^6/6-3*x^4+19*x^2/2) (10/3)).trans (show |x^6/6-3*x^4+19*x^2/2|+|10/3|≤20*B^6 by
    have H := abs_add_le (x^6/6-3*x^4) (19*x^2/2)
    have H' := abs_sub (x^6/6) (3*x^4)
    rw [abs_div,abs_mul,abs_of_pos (by norm_num : 0<(6:ℝ)),abs_of_pos (by norm_num : 0<(3:ℝ))] at H'
    rw [abs_div,abs_mul,abs_of_pos (by norm_num : 0<(2:ℝ)),abs_of_pos (by norm_num : 0<(19:ℝ))] at H
    norm_num
    linarith [hi 6 (by decide),hi 4 (by decide),hi 2 (by decide),h0])
  exact ⟨h3,h4,h5,h6⟩

theorem series_bound {t : ℝ} (ht : 0≤t) (ht1 : t≤1) (x : ℝ) :
    |series t x|≤80*(1+|x|)^6 := by
  have H := polynomial_bound x
  have h (k : ℕ) (p : ℝ) (hp : |p|≤20*(1+|x|)^6) : |t^k*p|≤20*(1+|x|)^6 := by
    rw [abs_mul,abs_of_nonneg (pow_nonneg ht _)]
    exact (mul_le_mul_of_nonneg_right (pow_le_one₀ ht ht1) (abs_nonneg _)).trans (by simpa using hp)
  unfold series
  have h3 := h 3 _ H.1
  have h4 := h 4 _ H.2.1
  have h5 := h 5 _ H.2.2.1
  have h6 := h 6 _ H.2.2.2
  apply (abs_add_le ..).trans
  have H := (abs_add_le (t^3*p3 x+t^4*p4 x) (t^5*p5 x)).trans
    (add_le_add ((abs_add_le ..).trans (add_le_add h3 h4)) h5)
  linarith

theorem rough_density_bound : ∃ C>0,∀ t : ℝ,0<t → t≤1/16 → ∀ x : ℝ,
    |logDensity x (matched t)|≤C*t⁻¹^2*(1+|x|)^2 := by
  let C := 10+|log (φ 0)|+4*RC
  have hRC : 0≤RC := by linarith [RC_spec.1]
  refine ⟨C,by unfold C; positivity,?_⟩
  intro t ht ht1 x
  let T := t⁻¹
  let B := 1+|x|
  let s := sqrt (1-t^2)
  have hT : 1≤T := by unfold T; exact (one_le_inv₀ ht).mpr (by linarith)
  have hT0 : 0<T := zero_lt_one.trans_le hT
  have hB : 1≤B := by unfold B; linarith [abs_nonneg x]
  have hB0 : 0<B := zero_lt_one.trans_le hB
  have hS0 : 0<1-t^2 := by nlinarith [pow_le_pow_left₀ ht.le ht1 2]
  have hs : 0<s := sqrt_pos.mpr hS0
  have hs1 : s≤1 := (sqrt_le_left one_pos.le).mpr (by nlinarith)
  have hs2 : 1/2≤s := (le_sqrt (by norm_num) hS0.le).mpr (by nlinarith [pow_le_pow_left₀ ht.le ht1 2])
  have hsInv : s⁻¹≤2 := by
    have H := (inv_le_inv₀ hs (by norm_num : 0<(1/2:ℝ))).mpr hs2
    norm_num at H ⊢
    exact H
  have hX : |x+t|≤B := (abs_add_le ..).trans (by unfold B; rw [abs_of_pos ht]; linarith)
  let z := (x+t)/s-T*s
  have hz : |z|≤3*T*B := by
    unfold z
    apply (abs_sub _ _).trans
    rw [abs_div,abs_of_pos hs,abs_mul,abs_of_pos hT0,abs_of_pos hs]
    have H := mul_le_mul hX hsInv (inv_nonneg.mpr hs.le) hB0.le
    rw [← div_eq_mul_inv] at H
    have H' := mul_le_mul_of_nonneg_left hs1 hT0.le
    nlinarith only [H,H',mul_le_mul_of_nonneg_left hB hT0.le,mul_le_mul_of_nonneg_right hT hB0.le]
  have hz2 : z^2/2≤(9/2)*T^2*B^2 := by
    have H := pow_le_pow_left₀ (abs_nonneg _) hz 2
    rw [sq_abs] at H
    nlinarith only [H]
  have hTB : 1≤T*B := one_le_mul_of_one_le_of_one_le hT hB
  have hTB2 : 1≤T^2*B^2 := by nlinarith [pow_le_pow_left₀ zero_le_one hTB 2]
  have hTBle : T*B≤T^2*B^2 := by nlinarith [mul_nonneg (show 0≤T*B by positivity) (sub_nonneg.mpr hTB)]
  have hLog : |log T|≤T^2*B^2 := by
    rw [abs_of_nonneg (log_nonneg hT)]
    have H := log_le_sub_one_of_pos hT0
    have h := mul_le_mul_of_nonneg_left hB hT0.le
    linarith
  have hScale : (T*s)^2/2≤(1/2)*T^2*B^2 := by
    have H := pow_le_pow_left₀ (by positivity : 0≤T*s) (mul_le_mul_of_nonneg_left hs1 hT0.le) 2
    have H' := pow_le_pow_left₀ hT0.le (show T≤T*B from le_mul_of_one_le_right hT0.le hB) 2
    nlinarith only [H,H']
  have hLoc : |T*(x+t)|≤T^2*B^2 := by
    rw [abs_mul,abs_of_pos hT0]
    exact (mul_le_mul_of_nonneg_left hX hT0.le).trans hTBle
  have hCDF := log_cdf_bound z
  have hCDF' : |log (Φ z)|≤(|log (φ 0)|+9/2+4*RC)*T^2*B^2 := by
    have H := mul_le_mul_of_nonneg_left hz hRC
    have H' := mul_le_mul_of_nonneg_left hTB2 (abs_nonneg (log (φ 0)))
    have H'' := mul_le_mul_of_nonneg_left hTB2 hRC
    have H''' := mul_le_mul_of_nonneg_left hTBle hRC
    nlinarith only [hCDF,hz2,H,H',H'',H''']
  rw [matched,logDensity_formula (par_mem hs hT0)]
  change |log T+(T*s)^2/2-T*(x- -t)+log (Φ ((x- -t)/s-T*s))|≤C*T^2*B^2
  rw [show x- -t=x+t by ring]
  change |log T+(T*s)^2/2-T*(x+t)+log (Φ z)|≤_
  apply (abs_add_le ..).trans
  have H := (abs_sub (log T+(T*s)^2/2) (T*(x+t))).trans
    (add_le_add (abs_add_le ..) le_rfl)
  rw [abs_of_nonneg (by positivity : 0≤(T*s)^2/2)] at H
  unfold C
  nlinarith only [H,hLog,hScale,hLoc,hCDF',mul_nonneg (sq_nonneg T) (sq_nonneg B)]

theorem truth_bound (x : ℝ) :
    |truthLog x|≤(|log (2*π)|+1)*(1+|x|)^2 := by
  unfold truthLog
  have H := abs_sub (-log (2*π)/2) (x^2/2)
  rw [abs_div,abs_neg,abs_of_pos (by norm_num : 0<(2:ℝ)),abs_of_nonneg (by positivity : 0≤x^2/2)] at H
  apply H.trans
  have hB : 1≤(1+|x|)^2 := by nlinarith [abs_nonneg x]
  have hX : x^2≤(1+|x|)^2 := by nlinarith [abs_nonneg x,sq_abs x]
  nlinarith only [mul_le_mul_of_nonneg_left hB (abs_nonneg (log (2*π))),hX,hB,abs_nonneg (log (2*π))]

/-- A genuinely uniform, integrable seventh-order remainder on all
observations, including the region in which the Mills expansion is
not valid. This is what allows rates to be proved before assuming a
root-n local chart. -/
theorem uniform_expansion : ∃ C>0,∀ t : ℝ,0<t → t≤1/16 → ∀ x : ℝ,
    |logDensity x (matched t)-truthLog x-series t x|≤C*t^7*(1+|x|)^13 := by
  obtain ⟨C,hC,hD⟩ := rough_density_bound
  let K := (16*C+|log (2*π)|+1+80)*4^7+4*mass coeffs+1000000
  have hm : 0≤mass coeffs := by
    unfold mass
    exact List.sum_nonneg (fun z hz ↦ by obtain ⟨p,hp,rfl⟩ := List.mem_map.mp hz; exact abs_nonneg _)
  refine ⟨K,by unfold K; positivity,?_⟩
  intro t ht ht1 x
  by_cases hx : |t*x|≤1/4
  · exact (inner_remainder ht ht1 hx).trans (mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_right (by unfold K; linarith [show 0≤(16*C+|log (2*π)|+1+80)*4^7 by positivity]) (pow_nonneg ht.le 7)) (by positivity))
  · let B := 1+|x|
    have hB : 1≤B := by unfold B; linarith [abs_nonneg x]
    have hB0 : 0<B := zero_lt_one.trans_le hB
    have hX : 1/4<t*|x| := by
      have H := lt_of_not_ge hx
      rw [abs_mul,abs_of_pos ht] at H
      exact H
    have hT : t⁻¹≤4*B := by
      rw [← one_div]
      apply (div_le_iff₀ ht).mpr
      unfold B
      nlinarith
    have hTB : 1/4≤t*B := by unfold B; nlinarith
    have hB6 : B^6≤4^7*t^7*B^13 := by
      have H := pow_le_pow_left₀ (by norm_num : 0≤(1/4:ℝ)) hTB 7
      rw [mul_pow] at H
      have H' := mul_le_mul_of_nonneg_left H (show 0≤(4:ℝ)^7*B^6 by positivity)
      norm_num at H'
      nlinarith only [H']
    have hR : |logDensity x (matched t)|≤16*C*B^6 := by
      have H := hD t ht ht1 x
      have ht2 := pow_le_pow_left₀ (inv_nonneg.mpr ht.le) hT 2
      have H' := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left ht2 hC.le) (sq_nonneg B)
      have HB := pow_le_pow_right₀ hB (show 4≤(6:ℕ) by decide)
      nlinarith only [H,H',mul_le_mul_of_nonneg_left HB (show 0≤16*C by positivity)]
    have hL := (truth_bound x).trans (mul_le_mul_of_nonneg_left (pow_le_pow_right₀ hB (show 2≤(6:ℕ) by decide)) (by positivity))
    have hS := series_bound ht.le (by linarith) x
    have H := (abs_sub (logDensity x (matched t)-truthLog x) (series t x)).trans (add_le_add (abs_sub (logDensity x (matched t)) (truthLog x)) le_rfl)
    have H' : |logDensity x (matched t)-truthLog x-series t x|≤(16*C+|log (2*π)|+1+80)*B^6 := by
      change |logDensity x (matched t)-truthLog x-series t x|≤_
      nlinarith only [H,hR,hL,hS]
    apply H'.trans
    have H'' := mul_le_mul_of_nonneg_left hB6 (show 0≤16*C+|log (2*π)|+1+80 by positivity)
    unfold K
    change _≤( (16*C+|log (2*π)|+1+80)*4^7+4*mass coeffs+1000000)*t^7*B^13
    nlinarith only [H'',mul_nonneg (show 0≤4*mass coeffs+1000000 by positivity) (mul_nonneg (pow_nonneg ht.le 7) (pow_nonneg hB0.le 13))]

#print axioms uniform_expansion
end Asymptotics.LeftEMGGlobalExpansion
