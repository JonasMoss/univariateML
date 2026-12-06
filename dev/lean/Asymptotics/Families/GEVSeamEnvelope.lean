module

public import Asymptotics.Families.GEVSeamHessian

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory Real

namespace Asymptotics.GEVRegular

private theorem polynomial_weight_integrable (N : ℕ) {R : ℝ} (hR : 0≤R) :
    Integrable (fun x : ℝ ↦ (1+|x|)^N*(1+exp (-(R*x)))) Frechet.standardLaw := by
  let ν := Frechet.standardLaw
  let := Frechet.standardLaw_probability
  have h₁ := Frechet.standard_weight_integrable 0 (r:=0) le_rfl
  have h₂ := Frechet.standard_weight_integrable N (r:=0) le_rfl
  have h₃ := Frechet.standard_weight_integrable 0 hR
  have h₄ := Frechet.standard_weight_integrable N hR
  have h₁' : Integrable (fun _ : ℝ ↦ (1:ℝ)) ν := by simpa using h₁
  have h₂' : Integrable (fun x : ℝ ↦ |x|^N) ν := by simpa using h₂
  have h₃' : Integrable (fun x : ℝ ↦ exp (-(R*x))) ν := by simpa using h₃
  apply (((h₁'.add h₂').add h₃').add h₄).const_mul ((2:ℝ)^N) |>.mono'
    (by fun_prop)
  apply ae_of_all
  intro x
  have hT : (1+|x|)^N≤2^N*(1+|x|^N) := by
    by_cases h : |x|≤1
    · have hh := pow_le_pow_left₀ (by positivity : 0≤1+|x|) (show 1+|x|≤2 by linarith) N
      nlinarith [pow_nonneg (abs_nonneg x) N,pow_nonneg (by norm_num : (0:ℝ)≤2) N]
    · have hh := pow_le_pow_left₀ (by positivity : 0≤1+|x|) (show 1+|x|≤2*|x| by linarith) N
      rw [mul_pow] at hh
      nlinarith [pow_nonneg (by norm_num : (0:ℝ)≤2) N]
  rw [norm_of_nonneg (by positivity : 0≤(1+|x|)^N*(1+exp (-(R*x))))]
  have h := mul_le_mul_of_nonneg_right hT (show 0≤1+exp (-(R*x)) by positivity)
  change _≤(2:ℝ)^N*(1+|x|^N+exp (-(R*x))+|x|^N*exp (-(R*x)))
  nlinarith only [h]

set_option maxHeartbeats 1000000 in
/-- A common absolute Hessian envelope across the Gumbel seam on the
centered unit-scale truth. In particular the exponent in the right tail
does not grow when ξ crosses zero. -/
theorem seamHessian_envelope :
    ∃ E : ℝ→ℝ, Integrable E Frechet.standardLaw ∧
      ∀ x : ℝ, ∀ p h : Param, |p.1|≤1 → 1/2≤p.2.1 → p.2.1≤2 → |p.2.2|≤1/2 →
        |h.1|≤1 → |h.2.1|≤1 → |h.2.2|≤1 →
        |seamHessianD (-x) p h|≤E x := by
  obtain ⟨C₀,hC₀,hC⟩ := seamSlope_uniform_bounds
  let C := max 1 C₀
  have hC1 : 1≤C := le_max_left _ _
  have hCpos : 0<C := zero_lt_one.trans_le hC1
  let K := 4+1700+200*C+exp (2*C)*(200*C+(16*C)^2)
  refine ⟨fun x ↦ K*((1+|x|)^4*(1+exp (-(2*C*x)))),
    (polynomial_weight_integrable 4 (show 0≤2*C by positivity)).const_mul K,?_⟩
  intro x p h hμ hσ hσ' hξ hvμ hvσ hvξ
  let T := 1+|x|
  let z := standardized (-x) p
  let w := p.2.2*z
  let Z := zD (-x) p h
  let Z₂ := zDD (-x) p h
  let W := wD (-x) p h
  let W₂ := wDD (-x) p h
  let U := uD (-x) p h
  let U₂ := uDD (-x) p h
  have hT : 1≤T := by dsimp [T]; linarith [abs_nonneg x]
  have hT0 : 0≤T := zero_le_one.trans hT
  have hT2 : T≤T^2 := by nlinarith
  have hT3 : T^2≤T^3 := by nlinarith [mul_le_mul_of_nonneg_right hT (sq_nonneg T)]
  have hT4 : T^3≤T^4 := pow_le_pow_right₀ hT (by norm_num)
  have hσ0 : 0<p.2.1 := by linarith
  have hsI : p.2.1⁻¹≤2 := by
    have H := (inv_le_inv₀ hσ0 (by norm_num : 0<(1/2:ℝ))).mpr hσ
    norm_num at H
    exact H
  have hz : |z|≤2*T := by
    unfold z standardized
    rw [neg_neg,abs_div,abs_of_pos hσ0,div_eq_mul_inv]
    have H := (abs_sub x p.1).trans (add_le_add_right hμ _)
    have H' := mul_le_mul H hsI (inv_nonneg.mpr hσ0.le) (show 0≤|x|+1 by positivity)
    dsimp [T]
    nlinarith
  have hZ : |Z|≤6*T := by
    unfold Z zD
    rw [abs_div,abs_neg,abs_of_pos hσ0,div_eq_mul_inv]
    have H := abs_add_le h.1 (standardized (-x) p*h.2.1)
    rw [abs_mul] at H
    have H' := mul_le_mul hz hvσ (abs_nonneg _) (by positivity : 0≤2*T)
    have hN : |h.1+standardized (-x) p*h.2.1|≤3*T := by linarith
    nlinarith only [mul_le_mul hN hsI (inv_nonneg.mpr hσ0.le) (by positivity : 0≤3*T)]
  have hZ₂ : |Z₂|≤24*T := by
    unfold Z₂ zDD
    rw [abs_div,abs_mul,abs_mul,abs_of_nonpos (by norm_num : (-2:ℝ)≤0),abs_of_pos hσ0,div_eq_mul_inv]
    norm_num
    have H := mul_le_mul hZ hvσ (abs_nonneg _) (by positivity : 0≤6*T)
    have H' := mul_le_mul (mul_le_mul_of_nonneg_left H (by norm_num : (0:ℝ)≤2)) hsI
      (inv_nonneg.mpr hσ0.le) (by positivity : 0≤2*(6*T*1))
    nlinarith only [H']
  have hW : |W|≤5*T := by
    unfold W wD
    have H := abs_add_le (h.2.2*standardized (-x) p) (p.2.2*zD (-x) p h)
    rw [abs_mul,abs_mul] at H
    nlinarith only [H,mul_le_mul hvξ hz (abs_nonneg _) zero_le_one,
      mul_le_mul hξ hZ (abs_nonneg _) (by norm_num : (0:ℝ)≤1/2)]
  have hW₂ : |W₂|≤24*T := by
    unfold W₂ wDD
    have H := abs_add_le (2*h.2.2*zD (-x) p h) (p.2.2*zDD (-x) p h)
    rw [abs_mul,abs_mul,abs_mul,abs_of_nonneg (by norm_num : (0:ℝ)≤2)] at H
    nlinarith only [H,mul_le_mul hvξ hZ (abs_nonneg _) zero_le_one,
      mul_le_mul hξ hZ₂ (abs_nonneg _) (by norm_num : (0:ℝ)≤1/2)]
  obtain ⟨hS,hS',hS''⟩ := hC w
  have hSc : |seamSlope w|≤C := hS.trans (le_max_right _ _)
  have hS'c : |deriv seamSlope w|≤C := hS'.trans (le_max_right _ _)
  have hS''c : |deriv (deriv seamSlope) w|≤C := hS''.trans (le_max_right _ _)
  have hU : |U|≤16*C*T^2 := by
    unfold U uD
    have H := abs_add_le (Z*seamSlope w) (z*deriv seamSlope w*W)
    rw [abs_mul,abs_mul,abs_mul] at H
    have H₁ := mul_le_mul hZ hSc (abs_nonneg _) (by positivity : 0≤6*T)
    have H₂ := mul_le_mul (mul_le_mul hz hS'c (abs_nonneg _) (by positivity : 0≤2*T)) hW
      (abs_nonneg _) (by positivity : 0≤2*T*C)
    nlinarith only [H,H₁,H₂,mul_le_mul_of_nonneg_left hT2 hCpos.le]
  have hU₂ : |U₂|≤200*C*T^3 := by
    unfold U₂ uDD
    have H := abs_add_le (Z₂*seamSlope w+2*Z*deriv seamSlope w*W)
      (z*(deriv (deriv seamSlope) w*W^2+deriv seamSlope w*W₂))
    have H' := abs_add_le (Z₂*seamSlope w) (2*Z*deriv seamSlope w*W)
    have H'' := abs_add_le (deriv (deriv seamSlope) w*W^2) (deriv seamSlope w*W₂)
    rw [abs_mul] at H
    simp only [abs_mul,abs_of_nonneg (by norm_num : (0:ℝ)≤2),abs_of_nonneg (sq_nonneg W)] at H' H''
    have H₁ := mul_le_mul hZ₂ hSc (abs_nonneg _) (by positivity : 0≤24*T)
    have H₂ := mul_le_mul (mul_le_mul (mul_le_mul_of_nonneg_left hZ (by norm_num : (0:ℝ)≤2))
      hS'c (abs_nonneg _) (by positivity : 0≤2*(6*T))) hW (abs_nonneg _) (by positivity : 0≤2*(6*T)*C)
    have hWsq : W^2≤25*T^2 := by
      have h := pow_le_pow_left₀ (abs_nonneg _) hW 2
      rw [sq_abs,mul_pow] at h
      norm_num at h
      exact h
    have H₃ := mul_le_mul hS''c hWsq (sq_nonneg _) hCpos.le
    have H₄ := mul_le_mul hS'c hW₂ (abs_nonneg _) hCpos.le
    have Hsum : |deriv (deriv seamSlope) w*W^2+deriv seamSlope w*W₂|≤49*C*T^2 := by
      nlinarith only [H'',H₃,H₄,mul_le_mul_of_nonneg_left hT2 hCpos.le]
    have H₅ := mul_le_mul hz Hsum (abs_nonneg _) (by positivity : 0≤2*T)
    change |Z₂*seamSlope w+2*Z*deriv seamSlope w*W+
      z*(deriv (deriv seamSlope) w*W^2+deriv seamSlope w*W₂)|≤200*C*T^3
    nlinarith only [H,H',H₁,H₂,H₅,mul_le_mul_of_nonneg_left hT3 hCpos.le,
      mul_le_mul_of_nonneg_left (hT2.trans hT3) hCpos.le,
      show 0≤C*T^3 by positivity]
  have hExp : exp (-u (-x) p)≤exp (2*C)*(1+exp (-(2*C*x))) := by
    have hS0 := seamSlope_pos w
    have hSc' : seamSlope w≤C := (le_abs_self _).trans hSc
    have hP : exp (-u (-x) p)≤exp (2*C*(1+max 0 (-x))) := by
      apply exp_le_exp.mpr
      change -(z*seamSlope w)≤_
      by_cases hz0 : 0≤z
      · have h := mul_nonneg hz0 hS0.le
        have h' : 0≤2*C*(1+max 0 (-x)) := by positivity
        linarith
      · have hz' : -z≤2*(1+max 0 (-x)) := by
          unfold z standardized
          rw [neg_neg,← neg_div]
          apply (div_le_iff₀ hσ0).mpr
          have hm : -x≤max 0 (-x) := le_max_right _ _
          have hpμ : p.1≤1 := (abs_le.mp hμ).2
          have h := mul_le_mul_of_nonneg_right hσ (show 0≤2*(1+max 0 (-x)) by positivity)
          linarith
        nlinarith only [mul_le_mul hz' hSc' hS0.le (by positivity : 0≤2*(1+max 0 (-x)))]
    apply hP.trans
    by_cases hx : 0≤x
    · rw [max_eq_left (neg_nonpos.mpr hx)]
      simp only [add_zero,mul_one]
      nlinarith [mul_nonneg (exp_pos (2*C)).le (exp_pos (-(2*C*x))).le]
    · rw [max_eq_right (by linarith : 0≤ -x),show 2*C*(1+ -x)=2*C+ -(2*C*x) by ring,exp_add]
      nlinarith [exp_nonneg (2*C)]
  have hL : |deriv (deriv seamLogGap) w*W^2+deriv seamLogGap w*W₂|≤1700*T^2 := by
    have H := abs_add_le (deriv (deriv seamLogGap) w*W^2) (deriv seamLogGap w*W₂)
    rw [abs_mul,abs_mul,abs_of_nonneg (sq_nonneg W)] at H
    have hWsq : W^2≤25*T^2 := by
      have h := pow_le_pow_left₀ (abs_nonneg _) hW 2
      rw [sq_abs,mul_pow] at h
      norm_num at h
      exact h
    nlinarith only [H,mul_le_mul (seamLogGap_second_bound w) hWsq (sq_nonneg _) (by norm_num : (0:ℝ)≤64),
      mul_le_mul (seamLogGap_deriv_bound w) hW₂ (abs_nonneg _) (by norm_num : (0:ℝ)≤4),hT2]
  have hs : (h.2.1/p.2.1)^2≤4 := by
    have H : |h.2.1/p.2.1|≤2 := by
      rw [abs_div,abs_of_pos hσ0,div_eq_mul_inv]
      exact (mul_le_mul hvσ hsI (inv_nonneg.mpr hσ0.le) zero_le_one).trans_eq (one_mul _)
    have h := pow_le_pow_left₀ (abs_nonneg _) H 2
    norm_num [sq_abs] at h
    exact h
  have hUsq : U^2≤(16*C)^2*T^4 := by
    have h := pow_le_pow_left₀ (abs_nonneg _) hU 2
    rw [sq_abs,mul_pow,← pow_mul] at h
    exact h
  have hF : |U₂-U^2|≤(200*C+(16*C)^2)*T^4 := by
    have H := abs_sub U₂ (U^2)
    rw [abs_of_nonneg (sq_nonneg U)] at H
    nlinarith only [H,hU₂,hUsq,mul_le_mul_of_nonneg_left hT4 (by positivity : 0≤200*C)]
  have hprod := mul_le_mul hExp hF (abs_nonneg _) (by positivity : 0≤exp (2*C)*(1+exp (-(2*C*x))))
  let A := (h.2.1/p.2.1)^2
  let B := deriv (deriv seamLogGap) w*W^2+deriv seamLogGap w*W₂
  let E := exp (-u (-x) p)*(U₂-U^2)
  have htri := abs_add_le (A-B-U₂) E
  have htri' := abs_sub (A-B) U₂
  have htri'' := abs_sub A B
  rw [abs_of_nonneg (show 0≤A from sq_nonneg _)] at htri''
  unfold E at htri
  rw [abs_mul,abs_of_pos (exp_pos _)] at htri
  have hsum : |A-B-U₂+E|≤A+|B|+|U₂|+exp (-u (-x) p)*|U₂-U^2| := by
    linarith only [htri,htri',htri'']
  change |A-B-U₂+E|≤K*(T^4*(1+exp (-(2*C*x))))
  apply hsum.trans
  have hT4' : 1≤T^4 := one_le_pow₀ hT
  have hP : T^4≤T^4*(1+exp (-(2*C*x))) := by
    simpa only [mul_one] using mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (exp_nonneg (-(2*C*x))) : (1:ℝ)≤1+exp (-(2*C*x))) (pow_nonneg hT0 4)
  unfold K
  nlinarith only [hs,hL,hU₂,hprod,
    mul_le_mul_of_nonneg_left (hT4'.trans hP) (by norm_num : (0:ℝ)≤4),
    mul_le_mul_of_nonneg_left (hT3.trans (hT4.trans hP)) (by norm_num : (0:ℝ)≤1700),
    mul_le_mul_of_nonneg_left (hT4.trans hP) (by positivity : 0≤200*C)]

end Asymptotics.GEVRegular
end
