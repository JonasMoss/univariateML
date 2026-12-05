module

public import Asymptotics.Families.TwoPieceStudentNormalInformation
public import Asymptotics.Families.TwoPieceStudentNormalLocal
public import Asymptotics.Families.TwoPieceStudentNormalEnvelope
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.TwoPieceStudentNormalHessian

open TwoPieceStudentRegular (chartDomain chartLog chartDensity kernel kernel_even sideDensity_eq)
open TwoPieceStudentNormalInformation (kernel_zero_pdf)
local notation "V" => TwoPieceStudentRegular.V

noncomputable def halfMoment (k : ℕ) := ∫ x in Ioi (0:ℝ), kernel 0 x*x^k

theorem moment_integrable (k : ℕ) : Integrable (fun x : ℝ ↦ kernel 0 x*x^k) := by
  have h := Face.StudentT.gaussian_power_integrable k
  rw [gaussianReal_of_var_ne_zero _ (by norm_num : (1:ℝ≥0)≠0),integrable_withDensity_iff_integrable_smul'
    (measurable_gaussianPDF _ _) (ae_of_all _ fun x ↦ gaussianPDF_lt_top)] at h
  simpa [kernel_zero_pdf,gaussianPDF,ENNReal.toReal_ofReal (gaussianPDFReal_nonneg _ _ _),smul_eq_mul] using h

theorem halfMoment_even (k : ℕ) (hk : Even k) :
    halfMoment k=(∫ x : ℝ,x^k ∂gaussianReal 0 1)/2 := by
  let g (x : ℝ) := kernel 0 x*x^k
  have hg : (∫ x,g x)=∫ x : ℝ,x^k ∂gaussianReal 0 1 := by
    rw [integral_gaussianReal_eq_integral_smul (by norm_num : (1:ℝ≥0)≠0)]
    simp_rw [g,kernel_zero_pdf,smul_eq_mul]
  have hge (x : ℝ) : g (-x)=g x := by
    unfold g
    rw [kernel_even,hk.neg_pow]
  have hs := integral_add_compl (s:=Ioi (0:ℝ)) measurableSet_Ioi (moment_integrable k)
  rw [compl_Ioi] at hs
  have he := integral_comp_neg_Ioi 0 g
  simp_rw [hge,neg_zero] at he
  change (∫ x in Ioi (0:ℝ),g x)+(∫ x in Iic (0:ℝ),g x)=∫ x,g x at hs
  change (∫ x in Ioi (0:ℝ),g x)=_
  linarith [hg]

theorem halfMoment_even_values :
    halfMoment 0=1/2 ∧ halfMoment 2=1/2 ∧ halfMoment 4=3/2 ∧
    halfMoment 6=15/2 ∧ halfMoment 8=105/2 := by
  obtain ⟨h2,h4,h6,h8⟩ := Face.StudentT.gaussian_even_moments
  rw [halfMoment_even 0 (by decide),halfMoment_even 2 (by decide),
    halfMoment_even 4 (by decide),halfMoment_even 6 (by decide),
    halfMoment_even 8 (by decide),h2,h4,h6,h8]
  simp

theorem halfMoment_gamma (k : ℕ) :
    halfMoment k=(Real.sqrt (2*π))⁻¹ *
      ((1/2:ℝ)^(-((k:ℝ)+1)/2)*(1/2)*Gamma (((k:ℝ)+1)/2)) := by
  unfold halfMoment
  calc
    _ = ∫ x in Ioi (0:ℝ), (Real.sqrt (2*π))⁻¹ *
          (x^(k:ℝ)*exp (-(1/2:ℝ)*x^(2:ℝ))) := by
      apply setIntegral_congr_fun measurableSet_Ioi
      intro x hx
      dsimp only
      rw [kernel_zero_pdf,gaussianPDFReal]
      simp only [NNReal.coe_one,mul_one,sub_zero,Real.rpow_natCast,Real.rpow_two]
      rw [show -x^2/2=-(1/2:ℝ)*x^2 by ring]
      ring
    _ = _ := by
      rw [integral_const_mul,integral_rpow_mul_exp_neg_mul_rpow (p:=2) (q:=(k:ℝ))
        (b:=1/2) (by norm_num) (by exact lt_of_lt_of_le (by norm_num) (Nat.cast_nonneg k) : (-1:ℝ)<k) (by norm_num)]

theorem halfMoment_odd_values :
    halfMoment 3=2*halfMoment 1 ∧
    halfMoment 5=8*halfMoment 1 ∧ halfMoment 7=48*halfMoment 1 := by
  rw [halfMoment_gamma 1,halfMoment_gamma 3,halfMoment_gamma 5,halfMoment_gamma 7]
  norm_num [Real.Gamma_nat_eq_factorial,Real.rpow_neg,Real.rpow_natCast] <;> ring <;> trivial


open TwoPieceStudentFace (law)

/-- Split a normal-face expectation into two standard positive half-line
integrals, reflecting the left side. -/
theorem integral_sides {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (f : ℝ → ℝ) (L R : ℝ → ℝ) (hf : Integrable f (law p))
    (hL : ∀ x<p 0, f x=L ((x-p 0)/p 1))
    (hR : ∀ x≥p 0, f x=R ((x-p 0)/p 2)) :
    (∫ x,f x ∂law p)=2/(p 1+p 2)*
      (p 1*(∫ z in Ioi (0:ℝ),kernel 0 z*L (-z))+
       p 2*(∫ z in Ioi (0:ℝ),kernel 0 z*R z)) := by
  let g (x : ℝ) := chartDensity x p*f x
  let l (z : ℝ) := kernel 0 z*L z
  let r (z : ℝ) := kernel 0 z*R z
  let F (y : ℝ) := if y<0 then l (y/p 1) else r (y/p 2)
  have hg : Integrable g := (TwoPieceStudentFace.integrable_law_iff hp f).mp hf
  have he (x : ℝ) : g x=2/(p 1+p 2)*F (x-p 0) := by
    unfold g F l r chartDensity chartLog
    by_cases h : x<p 0
    · rw [ite_eq_left h,ite_eq_left (sub_neg.mpr h),sideDensity_eq hp 1 (Or.inl rfl),ht,hL x h]
      ring
    · rw [ite_eq_right h,ite_eq_right (not_lt_of_ge (sub_nonneg.mpr (le_of_not_gt h))),
        sideDensity_eq hp 2 (Or.inr rfl),ht,hR x (le_of_not_gt h)]
      ring
  have hc : 2/(p 1+p 2)≠0 := div_ne_zero (by norm_num) (add_pos hp.1 hp.2.1).ne'
  have hi : Integrable F := by
    have h := hg.const_mul (2/(p 1+p 2))⁻¹
    simp_rw [he,← mul_assoc,inv_mul_cancel₀ hc,one_mul] at h
    have h' := h.comp_add_right (p 0)
    simpa [add_sub_cancel_right] using h'
  have hleft : (∫ y in Iio (0:ℝ),F y)=p 1*(∫ z in Ioi (0:ℝ),kernel 0 z*L (-z)) := by
    rw [setIntegral_congr_fun measurableSet_Iio (fun y hy ↦ by unfold F; rw [ite_eq_left (show y<0 from hy)])]
    rw [← integral_Iic_eq_integral_Iio]
    have he' := integral_comp_neg_Ioi 0 (fun y : ℝ ↦ l (y/p 1))
    simp only [neg_zero] at he'
    rw [← he']
    simp_rw [neg_div,div_eq_mul_inv]
    change (∫ y in Ioi (0:ℝ),l (-(y*(p 1)⁻¹)))=_
    rw [integral_comp_mul_right_Ioi (fun z : ℝ ↦ l (-z)) 0 (inv_pos.mpr hp.1),
      zero_mul,inv_inv,smul_eq_mul]
    simp [l,kernel_even]
  have hright : (∫ y in Ioi (0:ℝ),F y)=p 2*(∫ z in Ioi (0:ℝ),kernel 0 z*R z) := by
    rw [setIntegral_congr_fun measurableSet_Ioi (fun y hy ↦ by unfold F; rw [ite_eq_right (not_lt_of_ge hy.le)])]
    simp_rw [div_eq_mul_inv]
    rw [integral_comp_mul_right_Ioi r 0 (inv_pos.mpr hp.2.1),zero_mul,inv_inv,smul_eq_mul]
  rw [law,integral_withDensity_eq_integral_toReal_smul
    (TwoPieceStudentFace.density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (TwoPieceStudentRegular.chartDensity_pos _ p).le,smul_eq_mul]
  change (∫ x,g x)=_
  simp_rw [he]
  rw [integral_const_mul,integral_sub_right_eq_self F (p 0),
    ← integral_add_compl measurableSet_Iio hi,compl_Iio,integral_Ici_eq_integral_Ioi,hleft,hright]


/-- Side coordinates: location, own width, opposite width, reciprocal df. -/
noncomputable def sideScorePoly (a w z : ℝ) (j : Fin 4) : ℝ :=
  ![z/a,z^2/a-1/w,-1/w,(z^4-2*z^2-1)/4] j

noncomputable def sideHessPoly (a w z : ℝ) (j k : Fin 4) : ℝ :=
  !![-1/a^2,-2*z/a^2,0,(z-z^3)/a;
    -2*z/a^2,-3*z^2/a^2+1/w^2,1/w^2,(z^2-z^4)/a;
    0,1/w^2,1/w^2,0;
    (z-z^3)/a,(z^2-z^4)/a,0,z^4/2-z^6/3] j k

noncomputable def combined (a w z : ℝ) (j k : Fin 4) : ℝ :=
  sideHessPoly a w z j k+sideScorePoly a w z j*sideScorePoly a w z k

/-- Coefficients in ascending powers of the standardized side residual. -/
noncomputable def coefficients (a w : ℝ) (j k : Fin 4) : Fin 9 → ℝ :=
  let c00 : Fin 9 → ℝ := ![-1/a^2,0,1/a^2,0,0,0,0,0,0]
  let c01 : Fin 9 → ℝ := ![0,-1/(a*w)-2/a^2,0,1/a^2,0,0,0,0,0]
  let c02 : Fin 9 → ℝ := ![0,-1/(a*w),0,0,0,0,0,0,0]
  let c03 : Fin 9 → ℝ := ![0,3/(4*a),0,-3/(2*a),0,1/(4*a),0,0,0]
  let c11 : Fin 9 → ℝ := ![2/w^2,0,-2/(a*w)-3/a^2,0,1/a^2,0,0,0,0]
  let c12 : Fin 9 → ℝ := ![2/w^2,0,-1/(a*w),0,0,0,0,0,0]
  let c13 : Fin 9 → ℝ := ![1/(4*w),0,1/(2*w)+3/(4*a),0,-1/(4*w)-3/(2*a),0,1/(4*a),0,0]
  let c22 : Fin 9 → ℝ := ![2/w^2,0,0,0,0,0,0,0,0]
  let c23 : Fin 9 → ℝ := ![1/(4*w),0,1/(2*w),0,-1/(4*w),0,0,0,0]
  let c33 : Fin 9 → ℝ := ![1/16,0,1/4,0,5/8,0,-7/12,0,1/16]
  !![c00,c01,c02,c03;c01,c11,c12,c13;c02,c12,c22,c23;c03,c13,c23,c33] j k

theorem combined_polynomial (a w z : ℝ) (j k : Fin 4) :
    combined a w z j k=∑ n : Fin 9, coefficients a w j k n*z^n.val := by
  fin_cases j <;> fin_cases k <;>
    simp [combined,sideHessPoly,sideScorePoly,coefficients,Fin.sum_univ_succ,div_eq_mul_inv,mul_inv] <;> ring

theorem polynomial_half_integral (c : Fin 9 → ℝ) (s : ℝ) :
    (∫ z in Ioi (0:ℝ), kernel 0 z*(∑ n : Fin 9,c n*(s*z)^n.val)) =
      ∑ n : Fin 9,c n*s^n.val*halfMoment n.val := by
  simp_rw [Finset.mul_sum,mul_pow,show ∀ z : ℝ, ∀ n : Fin 9,
    kernel 0 z*(c n*(s^n.val*z^n.val))=(c n*s^n.val)*(kernel 0 z*z^n.val) by intros; ring]
  rw [integral_finsetSum]
  · apply Finset.sum_congr rfl
    intro n _
    rw [integral_const_mul,halfMoment]
  · intro n _
    exact ((moment_integrable n.val).integrableOn).const_mul _

noncomputable def halfCombined (a w m s : ℝ) (j k : Fin 4) : ℝ :=
  !![0,-s*m/(a*w),-s*m/(a*w),-s*m/(4*a);
    -s*m/(a*w),-1/(a*w)+1/w^2,-1/(2*a*w)+1/w^2,0;
    -s*m/(a*w),-1/(2*a*w)+1/w^2,1/w^2,0;
    -s*m/(4*a),0,0,0] j k

set_option maxHeartbeats 600000 in
theorem combined_half_integral (a w : ℝ) (j k : Fin 4) (s : ℝ) (hs : s=1 ∨ s= -1) :
    (∫ z in Ioi (0:ℝ),kernel 0 z*combined a w (s*z) j k) =
      halfCombined a w (halfMoment 1) s j k := by
  simp_rw [combined_polynomial]
  rw [polynomial_half_integral]
  obtain ⟨h0,h2,h4,h6,h8⟩ := halfMoment_even_values
  obtain ⟨h3,h5,h7⟩ := halfMoment_odd_values
  rcases hs with rfl|rfl <;> fin_cases j <;> fin_cases k <;>
    simp [coefficients,halfCombined,Fin.sum_univ_succ,h0,h2,h3,h4,h5,h6,h7,h8,div_eq_mul_inv,mul_inv] <;> ring


open TwoPieceStudentNormalLocal (sideGrad sideGrad_normal gradient gradient_normal
  sideHessRow sideScaleRow widthRow normalizedRow normalizedRow_apply hessianRow)
open TwoPieceStudentNormalScore (width_mem sideScore)
open TwoPieceStudentNormalInformation (score coord information)

def sideIndex (i j : Fin 4) : Fin 4 := if i=1 then j else ![0,2,1,3] j

noncomputable def basis (k : Fin 4) : V := WithLp.toLp 2 (fun j ↦ if j=k then 1 else 0)

theorem basis_apply (k j : Fin 4) : basis k j=if j=k then 1 else 0 := rfl

theorem score_sidePoly {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) (j : Fin 4) :
    sideGrad i x p j=sideScorePoly (p i) (p 1+p 2) ((x-p 0)/p i) (sideIndex i j) := by
  rw [sideGrad_normal hp ht i hi]
  rcases hi with rfl|rfl <;> fin_cases j <;> simp [sideScore,sideScorePoly,sideIndex,neg_div]

theorem hess_sidePoly {p : V} (hp : p∈chartDomain) (i : Fin 4) (hi : i=1 ∨ i=2)
    (x : ℝ) (j k : Fin 4) :
    sideHessRow p i x j (basis k)=
    sideHessPoly (p i) (p 1+p 2) ((x-p 0)/p i) (sideIndex i j) (sideIndex i k) := by
  rcases hi with rfl|rfl
  · fin_cases j <;> fin_cases k <;>
      simp [sideHessRow,sideScaleRow,widthRow,sideHessPoly,sideIndex,
        normalizedRow_apply (width_mem hp) 1 (Or.inl rfl),
        basis_apply,div_eq_mul_inv,mul_inv,pow_succ,PiLp.proj_apply] <;> ring
  · fin_cases j <;> fin_cases k <;>
      simp [sideHessRow,sideScaleRow,widthRow,sideHessPoly,sideIndex,
        normalizedRow_apply (width_mem hp) 2 (Or.inr rfl),
        basis_apply,div_eq_mul_inv,mul_inv,pow_succ,PiLp.proj_apply] <;> ring


theorem information_entry {p : V} (hp : p∈chartDomain) (ht : p 3=0) (j k : Fin 4) :
    information p j k=∫ x,coord p x j*coord p x k ∂law p := by
  letI := TwoPieceStudentFace.probability hp
  unfold information
  rw [covariance_eq_sub (TwoPieceStudentNormalInformation.coord_memLp hp ht j)
    (TwoPieceStudentNormalInformation.coord_memLp hp ht k),
    TwoPieceStudentNormalInformation.coord_mean hp ht j,
    TwoPieceStudentNormalInformation.coord_mean hp ht k,zero_mul,sub_zero]
  rfl

theorem combined_mean_zero {p : V} (hp : p∈chartDomain) (ht : p 3=0) (j k : Fin 4) :
    (∫ x, hessianRow p x j (basis k)+coord p x j*coord p x k ∂law p)=0 := by
  let f (x : ℝ) := hessianRow p x j (basis k)+coord p x j*coord p x k
  have hf : Integrable f (law p) :=
    (((ContinuousLinearMap.apply ℝ ℝ (basis k)).integrable_comp
      (TwoPieceStudentNormalEnvelope.hessianRow_integrable hp ht j))).add
      ((TwoPieceStudentNormalInformation.coord_memLp hp ht j).integrable_mul
        (TwoPieceStudentNormalInformation.coord_memLp hp ht k))
  let L (z : ℝ) := combined (p 1) (p 1+p 2) z (sideIndex 1 j) (sideIndex 1 k)
  let R (z : ℝ) := combined (p 2) (p 1+p 2) z (sideIndex 2 j) (sideIndex 2 k)
  have hL (x : ℝ) (hx : x<p 0) : f x=L ((x-p 0)/p 1) := by
    unfold f L combined coord score
    rw [← gradient_normal hp ht x,hessianRow,ite_eq_left hx,gradient,ite_eq_left hx,
      hess_sidePoly hp 1 (Or.inl rfl)]
    simp_rw [score_sidePoly hp ht 1 (Or.inl rfl)]
  have hR (x : ℝ) (hx : p 0≤x) : f x=R ((x-p 0)/p 2) := by
    unfold f R combined coord score
    rw [← gradient_normal hp ht x,hessianRow,ite_eq_right (not_lt_of_ge hx),gradient,
      ite_eq_right (not_lt_of_ge hx),hess_sidePoly hp 2 (Or.inr rfl)]
    simp_rw [score_sidePoly hp ht 2 (Or.inr rfl)]
  change (∫ x,f x ∂law p)=0
  rw [integral_sides hp ht f L R hf hL hR]
  have hl : (∫ z in Ioi (0:ℝ),kernel 0 z*L (-z))=
      halfCombined (p 1) (p 1+p 2) (halfMoment 1) (-1) (sideIndex 1 j) (sideIndex 1 k) := by
    simpa [L] using combined_half_integral (p 1) (p 1+p 2) (sideIndex 1 j) (sideIndex 1 k) (-1) (Or.inr rfl)
  have hr : (∫ z in Ioi (0:ℝ),kernel 0 z*R z)=
      halfCombined (p 2) (p 1+p 2) (halfMoment 1) 1 (sideIndex 2 j) (sideIndex 2 k) := by
    simpa [R] using combined_half_integral (p 2) (p 1+p 2) (sideIndex 2 j) (sideIndex 2 k) 1 (Or.inl rfl)
  rw [hl,hr]
  have h1 := hp.1.ne'
  have h2 := hp.2.1.ne'
  have hsum := (add_pos hp.1 hp.2.1).ne'
  fin_cases j <;> fin_cases k <;> simp [halfCombined,sideIndex] <;>
    field_simp [h1,h2,hsum] <;> ring <;> exact Or.inr True.intro

theorem mean_hessian_entry {p : V} (hp : p∈chartDomain) (ht : p 3=0) (j k : Fin 4) :
    (∫ x,hessianRow p x j ∂law p) (basis k)= -information p j k := by
  have h := combined_mean_zero hp ht j k
  have hH : Integrable (fun x ↦ hessianRow p x j (basis k)) (law p) := (ContinuousLinearMap.apply ℝ ℝ (basis k)).integrable_comp
    (TwoPieceStudentNormalEnvelope.hessianRow_integrable hp ht j)
  have hS : Integrable (fun x ↦ coord p x j*coord p x k) (law p) := (TwoPieceStudentNormalInformation.coord_memLp hp ht j).integrable_mul
      (TwoPieceStudentNormalInformation.coord_memLp hp ht k)
  rw [integral_add hH hS,← information_entry hp ht j k] at h
  rw [ContinuousLinearMap.integral_apply (TwoPieceStudentNormalEnvelope.hessianRow_integrable hp ht j)]
  linarith


open Matrix
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ) (n:=Fin 4)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

theorem basis_expansion (v : V) : (∑ k : Fin 4, v k • basis k)=v := by
  ext j
  change pr j (∑ k : Fin 4,v k • basis k)=v j
  rw [map_sum]
  simp [map_smul,basis_apply,smul_eq_mul,Finset.sum_ite_eq']

/-- Bartlett identity at the normal face, proved by direct half-normal
moments rather than by differentiating a two-sided probability density. -/
theorem mean_hessian_row {p : V} (hp : p∈chartDomain) (ht : p 3=0) (j : Fin 4) :
    (∫ x,hessianRow p x j ∂law p)=-(pr j).comp (op (information p)) := by
  ext v
  nth_rw 1 [← basis_expansion v]
  rw [map_sum]
  simp_rw [map_smul,mean_hessian_entry hp ht j]
  simp [ContinuousLinearMap.neg_apply,ContinuousLinearMap.comp_apply,Matrix.ofLp_toEuclideanCLM,
    Matrix.mulVec,dotProduct,smul_eq_mul,Finset.sum_neg_distrib,mul_comm]

end Asymptotics.TwoPieceStudentNormalHessian
