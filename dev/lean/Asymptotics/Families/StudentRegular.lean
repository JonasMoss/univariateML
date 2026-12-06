module

public import Asymptotics.Families.StudentCommon
import all Asymptotics.Families.StudentCommon
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # Local derivative data for finite-variance Student truth -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.StudentCommon

open Real
open Asymptotics.Face.StudentT (logDensity domain)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

def regularDomain : Set V := {p | 0 < p 2 ∧ p 2 < 1/2}

theorem regularDomain_open : IsOpen regularDomain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)).inter
    (isOpen_lt (PiLp.continuous_apply 2 _ 2) continuous_const)

def parameter (p : V) (hp : p ∈ regularDomain) : InteriorPoint V :=
  ⟨regularDomain,regularDomain_open,p,hp⟩

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V := op (hessEntry x p)

private theorem hessian_apply (x : ℝ) (p v : V) (i : Fin 3) :
    hessian x p v i = ∑ j : Fin 3, hessEntry x p i j * v j := by
  change (op (hessEntry x p) v) i = _
  rw [show (op (hessEntry x p) v) i = ((hessEntry x p) *ᵥ v.ofLp) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  rfl

theorem hasFDerivAt_logDensity (x : ℝ) {p : V} (ht : 0 < p 2) :
    HasFDerivAt (logDensity x) (innerSL ℝ (gradient x p)) p := by
  apply (gradient_deriv x ht).congr_fderiv
  ext v
  simp [gradient,PiLp.inner_apply,coord_apply,smul_apply,smul_eq_mul,mul_comm]

theorem hasFDerivAt_gradient (x : ℝ) {p : V} (ht : 0 < p 2) :
    HasFDerivAt (gradient x) (hessian x p) p := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  apply HasFDerivAt.hasFDerivWithinAt
  refine (scoreCoord_deriv x ht i).congr_fderiv ?_
  ext v
  change _ = hessian x p v i
  rw [hessian_apply]
  simp [smul_apply,smul_eq_mul,coord_apply]

theorem hessEntry_continuousAt (x : ℝ) {p : V} (ht : 0 < p 2) (i j : Fin 3) :
    ContinuousAt (fun q ↦ hessEntry x q i j) p := by
  have hN : ContinuousAt (fun q : V ↦ deriv (deriv normalizer) (q 2)) p :=
    (analytic_normalizer ht).deriv.deriv.continuousAt.comp'
      (f := fun q : V ↦ q 2) (PiLp.continuous_apply 2 _ 2).continuousAt
  have hD : denominator x p ≠ 0 := (denominator_pos x ht).ne'
  have hc (k : Fin 3) : ContinuousAt (fun q : V ↦ q k) p :=
    (PiLp.continuous_apply 2 _ k).continuousAt
  have hr : Continuous (residual x) := by unfold residual; fun_prop
  have hden : Continuous (denominator x) := by unfold denominator; fun_prop
  have he : ContinuousAt (fun q ↦ log (denominator x q)) p := hden.continuousAt.log hD
  fin_cases i <;> fin_cases j
  all_goals
    simp [hessEntry,Fin.isValue,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two] <;>
      fun_prop (disch := first | exact ht.ne' | exact hD | exact pow_ne_zero _ hD | positivity)

open scoped Matrix.Norms.Elementwise in
theorem hessian_continuousAt (x : ℝ) {p : V} (ht : 0 < p 2) :
    ContinuousAt (hessian x) p := by
  have hOp : Continuous (op : Matrix (Fin 3) (Fin 3) ℝ → _) :=
    (op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.continuousAt.comp'
  apply continuousAt_pi.mpr
  intro i
  apply continuousAt_pi.mpr
  intro j
  exact hessEntry_continuousAt x ht i j

open scoped Matrix.Norms.Elementwise in
theorem hessian_measurable {p : V} (ht : 0 < p 2) :
    Measurable (fun x ↦ hessian x p) := by
  have hOp : Continuous (op : Matrix (Fin 3) (Fin 3) ℝ → _) :=
    (op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.measurable.comp
  apply measurable_pi_lambda
  intro i
  apply measurable_pi_lambda
  intro j
  fin_cases i <;> fin_cases j
  all_goals
    simp [hessEntry,residual,denominator] <;> fun_prop

private theorem norm_hessian_le (x : ℝ) (p : V) {B : ℝ} (hB : 0 ≤ B)
    (h : ∀ i j, |hessEntry x p i j| ≤ B) : ‖hessian x p‖ ≤ 9*B := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 3) : ‖hessian x p v i‖ ≤ 3*B*‖v‖ := by
    rw [hessian_apply]
    refine (norm_sum_le _ _).trans ?_
    have hh (j : Fin 3) : ‖hessEntry x p i j*v j‖ ≤ B*‖v‖ := by
      rw [norm_mul,Real.norm_eq_abs]
      exact mul_le_mul (h i j) (PiLp.norm_apply_le v j) (norm_nonneg _) hB
    calc
      _ ≤ ∑ _ : Fin 3, B*‖v‖ := Finset.sum_le_sum fun j _ ↦ hh j
      _ = _ := by simp [Finset.sum_const]; ring
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
  have hh (i : Fin 3) : ‖hessian x p v i‖^2 ≤ (3*B*‖v‖)^2 :=
    pow_le_pow_left₀ (norm_nonneg _) (hrow i) _
  nlinarith only [hh 0,hh 1,hh 2,sq_nonneg (B*‖v‖)]

private theorem residual_sq_bound (x : ℝ) (q : V) {R : ℝ} (hR : 0 ≤ R)
    (h0 : |q 0| ≤ R) (h1 : |q 1| ≤ R) :
    (residual x q)^2 ≤ 2*(1+R^2)*exp (2*R)*(1+x^2) := by
  have he : exp (-q 1)^2 ≤ exp (2*R) := by
    rw [pow_two,← exp_add]
    exact exp_le_exp.mpr (by linarith only [(abs_le.mp h1).1])
  have hl : (x-q 0)^2 ≤ 2*(x^2+R^2) := by
    have hq : (q 0)^2 ≤ R^2 := by
      have hh := pow_le_pow_left₀ (abs_nonneg (q 0)) h0 2
      simpa [sq_abs] using hh
    nlinarith only [hq,sq_nonneg (x+q 0)]
  unfold residual
  rw [mul_pow]
  calc
    _ ≤ 2*(x^2+R^2)*exp (2*R) :=
      mul_le_mul hl he (sq_nonneg _) (by positivity)
    _ ≤ _ := by
      have hr : x^2+R^2 ≤ (1+R^2)*(1+x^2) := by
        nlinarith only [mul_nonneg (sq_nonneg R) (sq_nonneg x)]
      calc
        _ = (2*exp (2*R))*(x^2+R^2) := by ring
        _ ≤ (2*exp (2*R))*((1+R^2)*(1+x^2)) :=
          mul_le_mul_of_nonneg_left hr (by positivity)
        _ = _ := by ring

private theorem compact_parameter_bounds {K : Set V} (hK : IsCompact K)
    (hpos : ∀ q ∈ K, 0 < q 2) :
    ∃ R ≥ (0:ℝ), ∃ M ≥ (1:ℝ), ∀ q ∈ K,
      ‖q‖ ≤ R ∧ q 2 ≤ M ∧ (q 2)⁻¹ ≤ M ∧ exp (-q 1) ≤ M ∧
      |deriv (deriv normalizer) (q 2)| ≤ M := by
  have hN : ContinuousOn (fun q : V ↦ deriv (deriv normalizer) (q 2)) K := by
    intro q hq
    exact ((analytic_normalizer (hpos q hq)).deriv.deriv.continuousAt.comp'
      (f := fun q : V ↦ q 2) (PiLp.continuous_apply 2 _ 2).continuousAt).continuousWithinAt
  have hInv : ContinuousOn (fun q : V ↦ (q 2)⁻¹) K :=
    (PiLp.continuous_apply 2 _ 2).continuousOn.inv₀ (fun q hq ↦ (hpos q hq).ne')
  obtain ⟨N,hN'⟩ := (hK.image_of_continuousOn hN).isBounded.exists_norm_le
  obtain ⟨T,hT'⟩ := (hK.image_of_continuousOn hInv).isBounded.exists_norm_le
  obtain ⟨R0,hR0⟩ := hK.isBounded.exists_norm_le
  let R := |R0|
  let M := 1+|N|+|T|+R+exp R
  have hR : 0 ≤ R := abs_nonneg _
  have hM : 1 ≤ M := by dsimp [M]; linarith only [abs_nonneg N,abs_nonneg T,hR,exp_pos R]
  refine ⟨R,hR,M,hM,fun q hq ↦ ?_⟩
  have hnr : ‖q‖ ≤ R := (hR0 q hq).trans (le_abs_self R0)
  have hq1 : |q 1| ≤ R := (PiLp.norm_apply_le q 1).trans hnr
  refine ⟨hnr,?_,?_,?_,?_⟩
  · have hh := (PiLp.norm_apply_le q 2).trans hnr
    rw [Real.norm_eq_abs] at hh
    dsimp [M]
    linarith only [hh,le_abs_self (q 2),abs_nonneg N,abs_nonneg T,exp_pos R]
  · have hh := hT' _ ⟨q,hq,rfl⟩
    rw [Real.norm_eq_abs] at hh
    dsimp [M]
    linarith only [hh,le_abs_self ((q 2)⁻¹),le_abs_self T,abs_nonneg N,exp_pos R,hR]
  · have he := exp_le_exp.mpr (show -q 1 ≤ R by linarith only [(abs_le.mp hq1).1])
    dsimp [M]
    linarith only [he,abs_nonneg N,abs_nonneg T,hR]
  · have hh := hN' _ ⟨q,hq,rfl⟩
    rw [Real.norm_eq_abs] at hh
    dsimp [M]
    linarith only [hh,le_abs_self N,abs_nonneg T,exp_pos R,hR]

/-- Joint Hessian envelope on a compact ball that stays at positive inverse df. -/
theorem compact_hessian_envelope {p : V} (hp : p ∈ regularDomain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ regularDomain ∧
      ∃ C > (0:ℝ), ∀ x q, q ∈ Metric.closedBall p r →
        ‖hessian x q‖ ≤ C*(1+x^2) := by
  obtain ⟨s,hs,hballs⟩ := Metric.mem_nhds_iff.mp (regularDomain_open.mem_nhds hp)
  let r := s/2
  have hr : 0 < r := half_pos hs
  have hball : Metric.closedBall p r ⊆ regularDomain :=
    (Metric.closedBall_subset_ball (by dsimp [r]; linarith)).trans hballs
  let K := Metric.closedBall p r
  have hpos (q : V) (hq : q ∈ K) : 0 < q 2 := (hball hq).1
  obtain ⟨R,hR,M,hM,hbound⟩ :=
    compact_parameter_bounds (K := K) (isCompact_closedBall _ _) hpos
  let Z := 2*(1+R^2)*exp (2*R)
  let C := 9*16*(M+1)^8*(1+Z)
  refine ⟨r,hr,hball,C,by dsimp [C,Z]; positivity,fun x q hq ↦ ?_⟩
  obtain ⟨hn,hqt,hqi,hqe,hqn⟩ := hbound q hq
  have hz := residual_sq_bound x q hR ((PiLp.norm_apply_le q 0).trans hn)
    ((PiLp.norm_apply_le q 1).trans hn)
  have hlin : 1+(residual x q)^2 ≤ (1+Z)*(1+x^2) := by
    change (residual x q)^2 ≤ Z*(1+x^2) at hz
    linarith only [hz,sq_nonneg x]
  refine (norm_hessian_le x q (by positivity) (fun i j ↦
    hessEntry_bound x (hpos q hq) hM hqt hqi hqe hqn i j)).trans ?_
  change 9*(16*(M+1)^8*(1+(residual x q)^2)) ≤ C*(1+x^2)
  calc
    _ = (9*16*(M+1)^8)*(1+(residual x q)^2) := by ring
    _ ≤ (9*16*(M+1)^8)*((1+Z)*(1+x^2)) :=
      mul_le_mul_of_nonneg_left hlin (by positivity)
    _ = C*(1+x^2) := by dsimp [C]; ring

/-- All data of the ordinary Hessian-based local-likelihood structure
are discharged at every finite-variance Student truth in this chart. -/
theorem localLikelihood {p : V} (hp : p ∈ regularDomain) :
    Nonempty (LocalLikelihood (ν := law p) (parameter p hp) logDensity gradient hessian) := by
  obtain ⟨r,hr,hball,C,hC,hbound⟩ := compact_hessian_envelope hp
  letI := law_isProbabilityMeasure (show p ∈ domain from ⟨hp.1.le,by linarith [hp.2]⟩)
  refine ⟨⟨r,hr,hball,fun x q hq ↦ hasFDerivAt_logDensity x (hball hq).1,
    fun x q hq ↦ hasFDerivAt_gradient x (hball hq).1,
    fun x q hq ↦ (hessian_continuousAt x (hball hq).1).continuousWithinAt,
    fun q hq ↦ hessian_measurable (hball hq).1,
    fun x ↦ C*(1+x^2),?_,hbound⟩⟩
  exact ((integrable_const 1).add (square_integrable hp.1 hp.2)).const_mul C

/-- The logarithmic shape score grows at most linearly in the standardized
residual. In particular its square is integrable at finite-variance truth. -/
theorem scoreCoord_bound (x : ℝ) {p : V} (ht : 0 < p 2)
    {K : ℝ} (hK : 1 ≤ K) (htK : p 2 ≤ K) (hti : (p 2)⁻¹ ≤ K)
    (he : exp (-p 1) ≤ K) (hN : |deriv normalizer (p 2)| ≤ K)
    (i : Fin 3) :
    |scoreCoord x p i| ≤ 4*(K+1)^5*(1+|residual x p|) := by
  let z := residual x p
  let D := denominator x p
  let t := p 2
  let A := K+1
  have hA : 1 ≤ A := by dsimp [A]; linarith
  have hA0 : 0 ≤ A := by linarith
  have hD : 0 < D := denominator_pos x ht
  have hD1 : 1 ≤ D := by dsimp [D,denominator]; nlinarith [mul_nonneg ht.le (sq_nonneg z)]
  have hDz : t*z^2 ≤ D := by dsimp [D,denominator,t,z]; linarith
  have hq0 : 0 ≤ z^2/D := div_nonneg (sq_nonneg _) hD.le
  have hq : z^2/D ≤ K := by
    have hh : z^2/D ≤ t⁻¹ := by
      apply (div_le_iff₀ hD).2
      have h := mul_le_mul_of_nonneg_left hDz (inv_nonneg.mpr ht.le)
      rw [← mul_assoc,inv_mul_cancel₀ ht.ne',one_mul] at h
      exact h
    exact hh.trans hti
  have hv : |z/D| ≤ A := by
    have hh : |z| ≤ 1+z^2 := by nlinarith [sq_nonneg (|z|-1),sq_abs z]
    rw [abs_div,abs_of_pos hD]
    have hh' := div_le_div_of_nonneg_right hh hD.le
    rw [add_div,one_div] at hh'
    dsimp [A]
    linarith only [hh',hq,inv_le_one_of_one_le₀ hD1]
  have htA : |1+t| ≤ A := by rw [abs_of_nonneg (by dsimp [t]; linarith)]; dsimp [A,t]; linarith
  have heA : |exp (-p 1)| ≤ A := by rw [abs_of_pos (exp_pos _)]; dsimp [A]; linarith
  have hqA : |z^2/D| ≤ A := by rw [abs_of_nonneg hq0]; dsimp [A]; linarith
  have hiA : |t⁻¹| ≤ A := by rw [abs_of_pos (inv_pos.mpr ht)]; dsimp [A,t]; linarith
  have hlog : |log D| ≤ 2*A*|z| := by
    let a := sqrt t * |z|
    have ha : 0 ≤ a := by dsimp [a]; positivity
    have ht' : sqrt t ≤ A := by
      apply (sq_le_sq₀ (sqrt_nonneg _) hA0).mp
      rw [sq_sqrt ht.le]
      dsimp [A,t]
      nlinarith only [htK,hK]
    have hD' : D = 1+a^2 := by
      dsimp [D,denominator,a,t,z]
      rw [mul_pow,sq_sqrt ht.le,sq_abs]
    have h1 : D ≤ (1+a)^2 := by rw [hD']; nlinarith
    have hl := log_le_log hD h1
    rw [log_pow] at hl
    have hh := log_le_sub_one_of_pos (show 0 < 1+a by linarith)
    rw [abs_of_nonneg (log_nonneg hD1)]
    have hprod := mul_le_mul_of_nonneg_right ht' (abs_nonneg z)
    change a ≤ A*|z| at hprod
    norm_num at hl
    linarith only [hl,hh,hprod]
  have h0 : |(1+t)*exp (-p 1)*(z/D)| ≤ A^3 := by
    rw [abs_mul,abs_mul]
    calc
      _ ≤ A*A*A := by gcongr
      _ = _ := by ring
  have h1 : |-1+(1+t)*(z^2/D)| ≤ 1+A^2 := by
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_neg,abs_one]
    have h := mul_le_mul htA hqA (abs_nonneg _) hA0
    nlinarith only [h]
  have h2 : |deriv normalizer t + log D*t⁻¹^2/2 - (1+t)*t⁻¹*(z^2/D)/2|
      ≤ A+ A^3*|z|+A^3 := by
    have hL : |log D*t⁻¹^2/2| ≤ A^3*|z| := by
      rw [abs_div,abs_mul,abs_pow,abs_of_nonneg (by norm_num : (0:ℝ)≤2)]
      calc
        _ ≤ (2*A*|z|)*A^2/2 := by gcongr
        _ = _ := by ring
    have hQ : |(1+t)*t⁻¹*(z^2/D)/2| ≤ A^3 := by
      rw [abs_div,abs_mul,abs_mul,abs_of_nonneg (by norm_num : (0:ℝ)≤2)]
      calc
        _ ≤ A*A*A/2 := by gcongr
        _ ≤ _ := by linarith [pow_nonneg hA0 3]
    have hh : |deriv normalizer t + log D*t⁻¹^2/2 - (1+t)*t⁻¹*(z^2/D)/2| ≤
        |deriv normalizer t|+|log D*t⁻¹^2/2|+|(1+t)*t⁻¹*(z^2/D)/2| :=
      (abs_sub _ _).trans (add_le_add (abs_add_le _ _) le_rfl)
    have hNA : |deriv normalizer t| ≤ A := by dsimp [A,t]; linarith only [hN]
    linarith only [hh,hNA,hL,hQ]
  have hA3 : A^3 ≤ A^5 := pow_le_pow_right₀ hA (by decide)
  have hA2 : A^2 ≤ A^5 := pow_le_pow_right₀ hA (by decide)
  have hA1 : A ≤ A^5 := by simpa using pow_le_pow_right₀ hA (show 1 ≤ 5 by decide)
  have hAp : 1 ≤ A^5 := one_le_pow₀ hA
  have hfinal : A+A^3*|z|+A^3 ≤ 4*A^5*(1+|z|) := by
    have hmul := mul_le_mul_of_nonneg_right hA3 (abs_nonneg z)
    have hnon := mul_nonneg (pow_nonneg hA0 5) (abs_nonneg z)
    nlinarith only [hA1,hA3,hmul,hnon,pow_nonneg hA0 5]
  fin_cases i
  · change |scoreCoord x p 0| ≤ _
    have heq : scoreCoord x p 0 = (1+t)*exp (-p 1)*(z/D) := by
      simp only [scoreCoord,Matrix.cons_val_zero]; dsimp [z,t,D]; ring
    rw [heq]
    change _ ≤ 4*A^5*(1+|z|)
    have hnon := mul_nonneg (pow_nonneg hA0 5) (abs_nonneg z)
    exact h0.trans (by nlinarith only [hA3,pow_nonneg hA0 5,hnon])
  · change |scoreCoord x p 1| ≤ _
    have heq : scoreCoord x p 1 = -1+(1+t)*(z^2/D) := by
      simp only [scoreCoord,Matrix.cons_val_one,Matrix.head_cons,Matrix.tail_cons,Matrix.cons_val_zero]
      dsimp [z,t,D]; ring
    rw [heq]
    change _ ≤ 4*A^5*(1+|z|)
    have hnon := mul_nonneg (pow_nonneg hA0 5) (abs_nonneg z)
    exact h1.trans (by nlinarith only [hA2,hAp,hnon])
  · change |scoreCoord x p 2| ≤ _
    have heq : scoreCoord x p 2 =
        deriv normalizer t + log D*t⁻¹^2/2 - (1+t)*t⁻¹*(z^2/D)/2 := by
      simp only [scoreCoord,Matrix.cons_val_two,Matrix.head_cons,Matrix.tail_cons]
      dsimp [z,t,D]; ring
    rw [heq]
    exact h2.trans hfinal

/-- The odd rational, even rational, and log shapes are linearly
independent modulo constants. This is the core rank argument. -/
theorem score_shapes_independent {t a b c k : ℝ} (ht : 0 < t)
    (h : ∀ z : ℝ, a*z/(1+t*z^2) + b*z^2/(1+t*z^2) +
      c*log (1+t*z^2) = k) : a = 0 ∧ b = 0 ∧ c = 0 := by
  have hk : k = 0 := by simpa using (h 0).symm
  have hpos (z : ℝ) : 0 < 1+t*z^2 := by positivity
  have hp := h 1
  have hm := h (-1)
  norm_num at hp hm
  have ha : a = 0 := by
    have he : a/(1+t) - (-a)/(1+t) = 0 := by linarith only [hp,hm]
    field_simp [(hpos 1).ne'] at he
    linarith
  have hzero (z : ℝ) : b*z^2/(1+t*z^2)+c*log (1+t*z^2) = 0 := by
    simpa [ha,hk] using h z
  have hder (z : ℝ) :
      2*z*(b+c*t*(1+t*z^2))/(1+t*z^2)^2 = 0 := by
    have hz := (hasDerivAt_id z).pow 2
    have hd := (hz.const_mul t).const_add 1
    have hf := ((hz.const_mul b).fun_div hd (hpos z).ne').add
      ((hd.log (hpos z).ne').const_mul c)
    have he : HasDerivAt (fun z : ℝ ↦ b*z^2/(1+t*z^2)+c*log (1+t*z^2))
        (2*z*(b+c*t*(1+t*z^2))/(1+t*z^2)^2) z := by
      convert hf using 1 <;> first | rfl | (simp only [id,Pi.pow_apply]; field_simp [(hpos z).ne']; ring)
    rw [show (fun z : ℝ ↦ b*z^2/(1+t*z^2)+c*log (1+t*z^2)) = fun _ ↦ 0 from funext hzero] at he
    exact he.unique (hasDerivAt_const z 0)
  have hb1 : b+c*t*(1+t)=0 := by
    have h := hder 1
    norm_num at h
    field_simp [(hpos 1).ne'] at h
    exact h.resolve_right (by linarith)
  have hb2 : b+c*t*(1+4*t)=0 := by
    have h := hder 2
    norm_num at h
    field_simp [(hpos 2).ne'] at h
    have hh := h.resolve_right (by linarith : 1+t*4 ≠ 0)
    linarith only [hh]
  have hc : c = 0 := by
    have hz : c*t*t = 0 := by nlinarith only [hb1,hb2]
    exact (mul_eq_zero.mp ((mul_eq_zero.mp hz).resolve_right ht.ne')).resolve_right ht.ne'
  exact ⟨ha,by rw [hc,zero_mul,zero_mul,add_zero] at hb1; exact hb1,hc⟩

theorem scoreCoord_continuous (p : V) (ht : 0 < p 2) (i : Fin 3) :
    Continuous (fun x ↦ scoreCoord x p i) := by
  have hd : Continuous (fun x ↦ denominator x p) := by unfold denominator residual; fun_prop
  have hr : Continuous (fun x ↦ residual x p) := by unfold residual; fun_prop
  have hdp (x : ℝ) : denominator x p ≠ 0 := (denominator_pos x ht).ne'
  have hl : Continuous (fun x ↦ log (denominator x p)) := hd.log hdp
  fin_cases i <;> simp [scoreCoord] <;> fun_prop (disch := first | exact hdp _ | positivity)

theorem gradient_measurable {p : V} (ht : 0 < p 2) :
    Measurable (fun x ↦ gradient x p) := by
  apply Continuous.measurable
  exact (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp (continuous_pi fun i ↦ scoreCoord_continuous p ht i)

private theorem square_bound_from_residual {S B Z r x : ℝ}
    (h : |S| ≤ B*(1+|r|)) (hr : r^2 ≤ Z*(1+x^2)) :
    S^2 ≤ (B^2*2*(1+Z))*(1+x^2) := by
  have hs : (1+|r|)^2 ≤ 2*(1+r^2) := by
    nlinarith only [sq_nonneg (|r|-1),sq_abs r]
  have hh : 1+r^2 ≤ (1+Z)*(1+x^2) := by linarith only [hr,sq_nonneg x]
  calc
    S^2 = |S|^2 := (sq_abs _).symm
    _ ≤ (B*(1+|r|))^2 := pow_le_pow_left₀ (abs_nonneg _) h 2
    _ = B^2*(1+|r|)^2 := mul_pow _ _ _
    _ ≤ B^2*(2*(1+r^2)) := mul_le_mul_of_nonneg_left hs (sq_nonneg _)
    _ ≤ _ := by
      calc
        _ = (B^2*2)*(1+r^2) := by ring
        _ ≤ (B^2*2)*((1+Z)*(1+x^2)) :=
          mul_le_mul_of_nonneg_left hh (by positivity)
        _ = _ := by ring

theorem scoreCoord_square_integrable {p : V} (hp : p ∈ regularDomain) (i : Fin 3) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  letI := law_isProbabilityMeasure (show p ∈ domain from ⟨hp.1.le,by linarith [hp.2]⟩)
  let R := ‖p‖
  let K := 1+|p 2|+|(p 2)⁻¹|+exp (-p 1)+|deriv normalizer (p 2)|
  have h1 := abs_nonneg (p 2)
  have h2 := abs_nonneg ((p 2)⁻¹)
  have h3 := exp_pos (-p 1)
  have h4 := abs_nonneg (deriv normalizer (p 2))
  have hK : 1 ≤ K := by dsimp [K]; linarith only [h1,h2,h3,h4]
  have htK : p 2 ≤ K := by dsimp [K]; linarith only [le_abs_self (p 2),h2,h3,h4]
  have hti : (p 2)⁻¹ ≤ K := by dsimp [K]; linarith only [h1,le_abs_self ((p 2)⁻¹),h3,h4]
  have he : exp (-p 1) ≤ K := by dsimp [K]; linarith only [h1,h2,h4]
  have hN : |deriv normalizer (p 2)| ≤ K := by dsimp [K]; linarith only [h1,h2,h3]
  let Z := 2*(1+R^2)*exp (2*R)
  let C := (4*(K+1)^5)^2*2*(1+Z)
  have hI : Integrable (fun x : ℝ ↦ C*(1+x^2)) (law p) :=
    ((integrable_const 1).add (square_integrable hp.1 hp.2)).const_mul C
  apply hI.mono' ((scoreCoord_continuous p hp.1 i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  have h := scoreCoord_bound x hp.1 hK htK hti he hN i
  have hz := residual_sq_bound x p (norm_nonneg p)
    (PiLp.norm_apply_le p 0) (PiLp.norm_apply_le p 1)
  change (residual x p)^2 ≤ Z*(1+x^2) at hz
  change ‖(scoreCoord x p i)^2‖ ≤ C*(1+x^2)
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  exact square_bound_from_residual h hz

theorem scoreCoord_memLp {p : V} (hp : p ∈ regularDomain) (i : Fin 3) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous p hp.1 i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

/-- No nonzero linear projection of the interior score is constant. -/
theorem gradient_independent {p : V} (ht : 0 < p 2) {v : V} {k : ℝ}
    (h : ∀ x : ℝ, ⟪gradient x p,v⟫ = k) : v = 0 := by
  let t := p 2
  let e := exp (-p 1)
  have hr (z : ℝ) : residual (p 0+exp (p 1)*z) p = z := by
    unfold residual
    rw [add_sub_cancel_left, mul_comm (exp (p 1)) z, mul_assoc,← exp_add,add_neg_cancel,
      exp_zero,mul_one]
  have hcomb (z : ℝ) :
      (v 0*(1+t)*e)*z/(1+t*z^2) +
      (v 1*(1+t)-v 2*(1+t)/(2*t))*z^2/(1+t*z^2) +
      (v 2/(2*t^2))*log (1+t*z^2) = k+v 1-v 2*deriv normalizer t := by
    have hh := h (p 0+exp (p 1)*z)
    simp only [gradient,PiLp.inner_apply,Fin.sum_univ_three,scoreCoord,
      Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,Matrix.head_cons,Matrix.tail_cons,
      RCLike.inner_apply,conj_trivial] at hh
    -- rewrite the residual and denominator before clearing denominators
    rw [show denominator (p 0+exp (p 1)*z) p = 1+t*z^2 by
      unfold denominator; rw [hr],hr] at hh
    have hden : 0 < 1+t*z^2 := by dsimp [t]; positivity
    change _ = _
    dsimp [t,e] at *
    field_simp [hden.ne',ht.ne'] at hh ⊢
    nlinarith only [hh]
  obtain ⟨h0,h1,h2⟩ := score_shapes_independent ht hcomb
  have hv2 : v 2 = 0 := (div_eq_zero_iff.mp h2).resolve_right (by positivity)
  rw [hv2,zero_mul,zero_div,sub_zero] at h1
  have htp : 0 < 1+t := by dsimp [t]; linarith
  have hv1 : v 1 = 0 := (mul_eq_zero.mp h1).resolve_right htp.ne'
  have hv0 : v 0 = 0 :=
    (mul_eq_zero.mp ((mul_eq_zero.mp h0).resolve_right (exp_pos _).ne')).resolve_right htp.ne'
  apply WithLp.ofLp_injective
  funext i
  fin_cases i <;> assumption

/-- Uniform density domination on a compact interior finite-variance chart.
The dominating kernel has a finite second moment. -/
theorem compact_density_envelope {K : Set V} (hK : IsCompact K)
    (hdom : K ⊆ regularDomain) :
    ∃ a > (3/2:ℝ), ∃ C > (0:ℝ), ∀ x q, q ∈ K →
      density q x ≤ C*(1+x^2)^(-a) := by
  by_cases hKN : K.Nonempty
  · have hpos (q : V) (hq : q ∈ K) : 0 < q 2 := (hdom hq).1
    obtain ⟨R,hR,M,hM,hB⟩ := compact_parameter_bounds hK hpos
    obtain ⟨q₀,hq₀,hmax⟩ := hK.exists_isMaxOn hKN
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousOn
    let T := q₀ 2
    have hT : 0 < T := hpos q₀ hq₀
    have hT2 : T < 1/2 := (hdom hq₀).2
    let a := (T⁻¹+1)/2
    have ha : 3/2 < a := by
      have h := (lt_div_iff₀ hT).mpr (show (2:ℝ)*T < 1 by linarith)
      dsimp [a]; rw [← one_div]; linarith
    let J := 1+2*R^2+2*M*exp (2*R)
    have hJ : 1 ≤ J := by dsimp [J]; nlinarith [mul_nonneg (show 0 ≤ M by linarith) (exp_pos (2*R)).le]
    have hJp : 0 < J := zero_lt_one.trans_le hJ
    obtain ⟨B,hB'⟩ := Face.StudentT.global_logDensity_upper
    let C := exp (B+R)*J^a
    refine ⟨a,ha,C,by dsimp [C]; positivity,fun x q hq ↦ ?_⟩
    obtain ⟨hn,hqt,hqi,hqe,hqn⟩ := hB q hq
    have hq0 : |q 0| ≤ R := (PiLp.norm_apply_le q 0).trans hn
    have hq1 : |q 1| ≤ R := (PiLp.norm_apply_le q 1).trans hn
    have ht := hpos q hq
    have htT : q 2 ≤ T := hmax hq
    have hqp : q ∈ domain := ⟨ht.le,by linarith [(hdom hq).2]⟩
    let D := denominator x q
    have hD : 0 < D := denominator_pos x ht
    have hD1 : 1 ≤ D := by dsimp [D,denominator]; nlinarith [mul_nonneg ht.le (sq_nonneg (residual x q))]
    have hscale : (x-q 0)^2 ≤ M*exp (2*R)*D := by
      have hqscale : 1 ≤ M*q 2 := by
        have hh := mul_le_mul_of_nonneg_right hqi ht.le
        rwa [inv_mul_cancel₀ ht.ne'] at hh
      have he : 1 ≤ exp (2*R)*exp (-q 1)^2 := by
        rw [pow_two,← exp_add,← exp_add,← exp_zero]
        apply exp_le_exp.mpr
        linarith only [(abs_le.mp hq1).2]
      have hprod := one_le_mul_of_one_le_of_one_le hqscale he
      have hh := mul_le_mul_of_nonneg_right hprod (sq_nonneg (x-q 0))
      have hD' : q 2*exp (-q 1)^2*(x-q 0)^2 ≤ D := by
        dsimp [D,denominator,residual]
        ring_nf
        linarith
      have hp' := mul_le_mul_of_nonneg_left hD' (show 0 ≤ M*exp (2*R) by positivity)
      nlinarith only [hh,hp']
    have hq02 : (q 0)^2 ≤ R^2 := by
      simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg (q 0)) hq0 2
    have hx : 1+x^2 ≤ J*D := by
      have hx2 : x^2 ≤ 2*((x-q 0)^2+(q 0)^2) := by nlinarith only [sq_nonneg (x-2*q 0)]
      have h1 := mul_le_mul_of_nonneg_left hD1 (show 0 ≤ 1+2*R^2 by positivity)
      dsimp [J]
      nlinarith only [hx2,hq02,hscale,h1]
    have hpow : D^(-((q 2)⁻¹+1)/2) ≤ J^a*(1+x^2)^(-a) := by
      have hainv : T⁻¹ ≤ (q 2)⁻¹ := (inv_le_inv₀ hT ht).2 htT
      have ha' : a ≤ ((q 2)⁻¹+1)/2 := by dsimp [a]; linarith
      have hfirst : D^(-((q 2)⁻¹+1)/2) ≤ D^(-a) :=
        rpow_le_rpow_of_exponent_le hD1 (by linarith)
      have hquot : (1+x^2)/J ≤ D := (div_le_iff₀ hJp).2 (by linarith only [hx])
      have hsecond : D^(-a) ≤ ((1+x^2)/J)^(-a) :=
        rpow_le_rpow_of_nonpos (by positivity) hquot (by linarith)
      refine hfirst.trans (hsecond.trans_eq ?_)
      rw [div_rpow (by positivity : 0 ≤ 1+x^2) hJp.le, rpow_neg hJp.le,div_eq_mul_inv,inv_inv]
      ring
    have hform : density q x = density q (q 0)*D^(-((q 2)⁻¹+1)/2) := by
      rw [density_eq_kernel ht]
      simp only [sub_self,zero_pow (by decide : 2 ≠ 0),mul_zero,add_zero,one_rpow,mul_one]
      unfold D denominator residual
      ring_nf
    have hpeak : density q (q 0) ≤ exp (B+R) := by
      apply exp_le_exp.mpr
      have h := hB' (q 0) q hqp
      simp only [sub_self,zero_mul,zero_pow (by decide : 2 ≠ 0),zero_div,add_zero,log_one,sub_zero] at h
      linarith only [h,(abs_le.mp hq1).1]
    rw [hform]
    dsimp [C]
    calc
      _ ≤ exp (B+R)*(J^a*(1+x^2)^(-a)) := mul_le_mul hpeak hpow
        (rpow_nonneg hD.le _) (exp_pos _).le
      _ = _ := by ring
  · refine ⟨2,by norm_num,1,one_pos,fun x q hq ↦ ?_⟩
    exact (hKN ⟨q,hq⟩).elim

theorem compact_score_envelope {K : Set V} (hK : IsCompact K) (hdom : K ⊆ regularDomain) :
    ∃ C > (0:ℝ), ∀ x q, q ∈ K → ‖gradient x q‖^2 ≤ C*(1+x^2) := by
  have hpos (q : V) (hq : q ∈ K) : 0 < q 2 := (hdom hq).1
  obtain ⟨R,hR,M,hM,hB⟩ := compact_parameter_bounds hK hpos
  have hN : ContinuousOn (fun q : V ↦ deriv normalizer (q 2)) K := by
    intro q hq
    exact ((analytic_normalizer (hpos q hq)).deriv.continuousAt.comp'
      (f := fun q : V ↦ q 2) (PiLp.continuous_apply 2 _ 2).continuousAt).continuousWithinAt
  obtain ⟨N,hN'⟩ := (hK.image_of_continuousOn hN).isBounded.exists_norm_le
  let A := max M |N|
  have hA : 1 ≤ A := hM.trans (le_max_left _ _)
  let Z := 2*(1+R^2)*exp (2*R)
  let C := (4*(A+1)^5)^2*2*(1+Z)
  have hC : 0 < C := by dsimp [C,Z]; positivity
  refine ⟨3*C,by positivity,fun x q hq ↦ ?_⟩
  obtain ⟨hn,ht,htinv,he,_⟩ := hB q hq
  have hnorm : |deriv normalizer (q 2)| ≤ A := by
    have hh := hN' _ ⟨q,hq,rfl⟩
    rw [Real.norm_eq_abs] at hh
    exact hh.trans ((le_abs_self N).trans (le_max_right _ _))
  have hz := residual_sq_bound x q hR ((PiLp.norm_apply_le q 0).trans hn)
    ((PiLp.norm_apply_le q 1).trans hn)
  change (residual x q)^2 ≤ Z*(1+x^2) at hz
  have hs (i : Fin 3) : (scoreCoord x q i)^2 ≤ C*(1+x^2) :=
    square_bound_from_residual
      (scoreCoord_bound x (hpos q hq) hA (ht.trans (le_max_left _ _))
        (htinv.trans (le_max_left _ _)) (he.trans (le_max_left _ _)) hnorm i) hz
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
  simp only [gradient,Real.norm_eq_abs,sq_abs]
  linarith only [hs 0,hs 1,hs 2]

private theorem weighted_kernel_integrable {a : ℝ} (ha : 3/2 < a) :
    Integrable (fun x : ℝ ↦ (1+x^2)*(1+x^2)^(-a)) := by
  have hi := kernel_integrable_shift (m := 0) (t := 1) (a := a-1)
    (by linarith : 1/2 < a-1) one_pos
  apply hi.congr
  filter_upwards [] with x
  simp only [sub_zero,one_mul]
  calc
    _ = (1+x^2)^(1 + -a) := by congr 1; ring
    _ = (1+x^2)^(1:ℝ)*(1+x^2)^(-a) := rpow_add (by positivity) _ _
    _ = _ := by rw [rpow_one]

private theorem density_deriv (x : ℝ) {p : V} (ht : 0 < p 2) :
    HasFDerivAt (fun q ↦ density q x) (density p x • innerSL ℝ (gradient x p)) p :=
  (hasFDerivAt_logDensity x ht).exp

private noncomputable def scoreDensity (q : V) (x : ℝ) : V :=
  density q x • gradient x q

private noncomputable def scoreDensityDeriv (q : V) (x : ℝ) : V →L[ℝ] V :=
  density q x • (hessian x q + (innerSL ℝ (gradient x q)).smulRight (gradient x q))

private theorem scoreDensity_deriv (x : ℝ) {p : V} (ht : 0 < p 2) :
    HasFDerivAt (fun q ↦ scoreDensity q x) (scoreDensityDeriv p x) p := by
  have h := (density_deriv x ht).smul (hasFDerivAt_gradient x ht)
  refine h.congr_fderiv ?_
  ext v
  simp [scoreDensityDeriv,ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,
    ContinuousLinearMap.smulRight_apply,smul_add,smul_smul,add_comm]

private theorem scoreDensity_measurable {q : V} (ht : 0 < q 2) :
    Measurable (scoreDensity q) :=
  (measurable_density q).smul (gradient_measurable ht)

private theorem scoreDensityDeriv_measurable {q : V} (ht : 0 < q 2) :
    Measurable (scoreDensityDeriv q) := by
  have hg := gradient_measurable ht
  have hh := hessian_measurable ht
  have hinner : Measurable (fun x ↦ innerSL ℝ (gradient x q)) :=
    (innerSL ℝ).continuous.measurable.comp hg
  have hrank : Measurable (fun x ↦ (innerSL ℝ (gradient x q)).smulRight (gradient x q)) := by
    have hc : Continuous (fun x ↦ gradient x q) :=
      (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
        (continuous_pi fun i ↦ scoreCoord_continuous q ht i)
    apply Continuous.measurable
    exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
      ((innerSL ℝ).continuous.comp hc)).clm_apply hc
  exact (measurable_density q).smul (hh.add hrank)

/-- Normalization differentiated under a common compact dominating kernel.
The centered score is a proved identity, not an assumed moment. -/
theorem centered_score {p : V} (hp : p ∈ regularDomain) :
    (∫ x, gradient x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,C₀,hC₀,hH⟩ := compact_hessian_envelope hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope hK hball
  obtain ⟨B,hB,hG⟩ := compact_score_envelope hK hball
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density q x • innerSL ℝ (gradient x q)
  have hfm (q : V) : Measurable (density q) := measurable_density q
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    ((measurable_density p).smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable hp.1))).aestronglyMeasurable
  let E (x : ℝ) := C*(1+B)*((1+x^2)*(1+x^2)^(-a))
  have hEi : Integrable E := (weighted_kernel_integrable ha).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    have hnorm : ‖gradient x q‖ ≤ (1+B)*(1+x^2) := by
      have hh := hG x q hq
      have h := sq_nonneg (‖gradient x q‖-1)
      nlinarith only [hh,h,sq_nonneg x,norm_nonneg (gradient x q)]
    have hinner : ‖innerSL ℝ (gradient x q)‖ = ‖gradient x q‖ := innerSL_apply_norm ℝ _
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ density q x from (exp_pos _).le),hinner]
    calc
      _ ≤ (C*(1+x^2)^(-a))*((1+B)*(1+x^2)) :=
        mul_le_mul (hD x q hq) hnorm (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hF'i : Integrable (F' p) := hEi.mono' hfmi (ae_of_all _ fun x ↦ hbound x p hpK)
  have hpD : p ∈ domain := ⟨hp.1.le,by linarith [hp.2]⟩
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := density) (F' := F') (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Eventually.of_forall fun q ↦ (hfm q).aestronglyMeasurable) (density_integrable hpD)
    hfmi (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ density_deriv x (hball hq).1)
  have heq : (fun q ↦ ∫ x, density q x) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact Face.StudentT.density_integral (show q ∈ domain from ⟨(hball hq).1.le,by linarith [(hball hq).2]⟩)
  have hz := (hder.congr_of_eventuallyEq heq.symm).unique (hasFDerivAt_const 1 p)
  have hweighted : Integrable (scoreDensity p) := by
    apply hEi.mono' (scoreDensity_measurable hp.1).aestronglyMeasurable
    filter_upwards [] with x
    have hh := hbound x p hpK
    change ‖density p x • gradient x p‖ ≤ E x
    rw [norm_smul]
    simpa only [F',norm_smul,innerSL_apply_norm] using hh
  rw [law,integral_withDensity_eq_integral_toReal_smul (measurable_density p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hE' (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
    ENNReal.toReal_ofReal (exp_pos _).le
  simp only [hE']
  have hh := (innerSL ℝ).integral_comp_comm hweighted
  simp only [scoreDensity,map_smul] at hh
  change (∫ x,F' p x) = innerSL ℝ (∫ x,density p x • gradient x p) at hh
  rw [hz] at hh
  have hn := congrArg norm hh.symm
  rw [innerSL_apply_norm,norm_zero] at hn
  exact norm_eq_zero.mp hn

noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (gradient x p)).smulRight (gradient x p)

private theorem rankOne_measurable {p : V} (ht : 0 < p 2) :
    Measurable (fun x ↦ rankOne x p) := by
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous p ht i)
  apply Continuous.measurable
  exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
    ((innerSL ℝ).continuous.comp hc)).clm_apply hc

private theorem norm_rankOne (x : ℝ) (p : V) :
    ‖rankOne x p‖ = ‖gradient x p‖^2 := by
  rw [rankOne,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,pow_two]

theorem rankOne_integrable {p : V} (hp : p ∈ regularDomain) :
    Integrable (fun x ↦ rankOne x p) (law p) := by
  letI := law_isProbabilityMeasure (show p ∈ domain from ⟨hp.1.le,by linarith [hp.2]⟩)
  obtain ⟨B,hB,hG⟩ := compact_score_envelope (K := {p}) isCompact_singleton
    (singleton_subset_iff.mpr hp)
  apply (((integrable_const 1).add (square_integrable hp.1 hp.2)).const_mul B).mono'
    (rankOne_measurable hp.1).aestronglyMeasurable
  filter_upwards [] with x
  rw [norm_rankOne]
  exact hG x p (mem_singleton _)

theorem hessian_integrable {p : V} (hp : p ∈ regularDomain) :
    Integrable (fun x ↦ hessian x p) (law p) := by
  letI := law_isProbabilityMeasure (show p ∈ domain from ⟨hp.1.le,by linarith [hp.2]⟩)
  obtain ⟨r,hr,hball,C,hC,hH⟩ := compact_hessian_envelope hp
  apply (((integrable_const 1).add (square_integrable hp.1 hp.2)).const_mul C).mono'
    (hessian_measurable hp.1).aestronglyMeasurable
  filter_upwards [] with x
  exact hH x p (Metric.mem_closedBall_self hr.le)

theorem gradient_integrable {p : V} (hp : p ∈ regularDomain) :
    Integrable (fun x ↦ gradient x p) (law p) := by
  letI := law_isProbabilityMeasure (show p ∈ domain from ⟨hp.1.le,by linarith [hp.2]⟩)
  obtain ⟨B,hB,hG⟩ := compact_score_envelope (K := {p}) isCompact_singleton
    (singleton_subset_iff.mpr hp)
  apply (((integrable_const 1).add (square_integrable hp.1 hp.2)).const_mul (1+B)).mono'
    (gradient_measurable hp.1).aestronglyMeasurable
  filter_upwards [] with x
  have hh := hG x p (mem_singleton _)
  change ‖gradient x p‖ ≤ (1+B)*(1+x^2)
  nlinarith only [hh,sq_nonneg (‖gradient x p‖-1),sq_nonneg x,norm_nonneg (gradient x p)]

/-- The information identity from the derivative of the centered score.
Both derivatives under the Lebesgue integral have a common integrable
polynomially weighted Student kernel envelope. -/
theorem mean_hessian_rankOne {p : V} (hp : p ∈ regularDomain) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) := by
  obtain ⟨r,hr,hball,C₀,hC₀,hH⟩ := compact_hessian_envelope hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope hK hball
  obtain ⟨B,hB,hG⟩ := compact_score_envelope hK hball
  let E (x : ℝ) := C*(C₀+B)*((1+x^2)*(1+x^2)^(-a))
  have hEi : Integrable E := (weighted_kernel_integrable ha).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖scoreDensityDeriv q x‖ ≤ E x := by
    unfold scoreDensityDeriv E
    rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ density q x from (exp_pos _).le)]
    change density q x * ‖hessian x q+rankOne x q‖ ≤ _
    have hsum : ‖hessian x q+rankOne x q‖ ≤ (C₀+B)*(1+x^2) := by
      refine (norm_add_le _ _).trans ?_
      rw [norm_rankOne]
      linarith only [hH x q hq,hG x q hq]
    calc
      _ ≤ (C*(1+x^2)^(-a))*((C₀+B)*(1+x^2)) :=
        mul_le_mul (hD x q hq) hsum (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hFint : Integrable (scoreDensity p) := by
    have hh := gradient_integrable hp
    rw [law,integrable_withDensity_iff_integrable_smul' (measurable_density p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
    have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
      ENNReal.toReal_ofReal (exp_pos _).le
    change Integrable (fun x ↦ density p x • gradient x p)
    simpa only [he] using hh
  have hFmeas : ∀ᶠ q in 𝓝 p, AEStronglyMeasurable (scoreDensity q) volume := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact (scoreDensity_measurable (hball hq).1).aestronglyMeasurable
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := scoreDensity) (F' := scoreDensityDeriv) (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr) hFmeas hFint
    (scoreDensityDeriv_measurable hp.1).aestronglyMeasurable
    (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ scoreDensity_deriv x (hball hq).1)
  have hEq : (fun q ↦ ∫ x, scoreDensity q x) =ᶠ[𝓝 p] fun _ ↦ (0:V) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    have hh := centered_score (hball hq)
    rw [law,integral_withDensity_eq_integral_toReal_smul (measurable_density q).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
    have he (x : ℝ) : (ENNReal.ofReal (density q x)).toReal = density q x :=
      ENNReal.toReal_ofReal (exp_pos _).le
    simpa only [he,scoreDensity] using hh
  have hz := (hder.congr_of_eventuallyEq hEq.symm).unique (hasFDerivAt_const 0 p)
  have hh : (∫ x, hessian x p+rankOne x p ∂law p) = 0 := by
    rw [law,integral_withDensity_eq_integral_toReal_smul (measurable_density p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
      ENNReal.toReal_ofReal (exp_pos _).le
    simpa only [he,scoreDensityDeriv,rankOne] using hz
  rw [integral_add (hessian_integrable hp) (rankOne_integrable hp)] at hh
  exact eq_neg_of_add_eq_zero_left hh

noncomputable def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ cov[fun x ↦ scoreCoord x p i, fun x ↦ scoreCoord x p j; law p]

theorem score_projection_memLp {p : V} (hp : p ∈ regularDomain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ regularDomain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ regularDomain) (i : Fin 3) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (Face.StudentT.coordCLM i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa only [coord_apply,gradient] using h

theorem score_variance {p : V} (hp : p ∈ regularDomain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := law_isProbabilityMeasure (show p ∈ domain from ⟨hp.1.le,by linarith [hp.2]⟩)
  have h := scoreCoord_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply,gradient]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {p : V} (hp : p ∈ regularDomain) :
    (information p).PosDef := by
  let := law_isProbabilityMeasure (show p ∈ domain from ⟨hp.1.le,by linarith [hp.2]⟩)
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply, information, covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪gradient y p,v⟫_ℝ; law p] by
    rw [score_variance hp, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous p hp.1 i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (gradient_independent hp.1 (congrFun he)))

theorem scoreMoments {p : V} (hp : p ∈ regularDomain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp,gradient_measurable hp.1,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ regularDomain) (i j : Fin 3) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := law_isProbabilityMeasure (show p ∈ domain from ⟨hp.1.le,by linarith [hp.2]⟩)
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl

theorem integral_rankOne_eq {p : V} (hp : p ∈ regularDomain) :
    (∫ x, rankOne x p ∂law p) = op (information p) := by
  ext v i
  rw [ContinuousLinearMap.integral_apply (rankOne_integrable hp) v]
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i
  have hi := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
  have he := pr.integral_comp_comm hi
  change (∫ x, rankOne x p v i ∂law p) = (∫ x, rankOne x p v ∂law p) i at he
  rw [← he]
  have hright : (op (information p) v) i = ∑ j : Fin 3, information p i j*v j := by
    rw [show (op (information p) v) i = ((information p)*ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    rfl
  rw [hright]
  have hleft (x : ℝ) : rankOne x p v i =
      ∑ j : Fin 3, (scoreCoord x p i*scoreCoord x p j)*v j := by
    simp [rankOne,ContinuousLinearMap.smulRight_apply,PiLp.inner_apply,
      Real.inner_apply,gradient,smul_eq_mul,Finset.sum_mul]
    exact Finset.sum_congr rfl (fun j _ ↦ by ring)
  simp_rw [hleft,information_entry hp]
  rw [integral_finsetSum]
  · exact Finset.sum_congr rfl fun j _ ↦ integral_mul_const _ _
  · intro j _
    exact ((scoreCoord_memLp hp i).integrable_mul (scoreCoord_memLp hp j)).mul_const _

theorem mean_hessian {p : V} (hp : p ∈ regularDomain) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]

/-- Efficient regular chart MLE at every finite-variance Student truth.
The fitting domain can include the entire closed unit inverse-df interval
or just the finite-variance open domain. -/
theorem mle_limit_chart {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ regularDomain) {D : Set V}
    (hreg : regularDomain ⊆ D) (hD : D ⊆ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity D m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let := law_isProbabilityMeasure (hD (hreg hp))
  have hcons : Consistent P m.estimate p := by
    apply consistent_near hp.1 hp.2 sample m (slack := fun _ _ ↦ 0) (by
      rw [tendstoInMeasure_iff_dist]
      intro ε hε
      simp [not_le.mpr hε])
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    apply hw
    refine ⟨hD h.1,?_⟩
    have hh := h.2 (hreg hp)
    change sampleLogLikelihood sample logDensity n w p ≤
      sampleLogLikelihood sample logDensity n w (m.estimate n w) at hh
    apply sub_nonpos.mpr
    exact mul_le_mul_of_nonneg_left hh (by positivity : 0 ≤ (n:ℝ)⁻¹)
  have hmax' : Tendsto (fun n ↦ P {w | ¬ IsMaxOn
      (sampleLogLikelihood sample logDensity n w) regularDomain (m.estimate n w)})
      atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    exact hw (h.2.on_subset hreg)
  obtain ⟨hlocal⟩ := localLikelihood hp
  exact ⟨hcons,(hlocal.efficient (sample := sample) m (information_posDef hp)
    (mean_hessian hp) (gradient_measurable hp.1) (score_projection_memLp hp)
    (score_projection_mean hp) (score_variance hp) hcons hmax').2⟩

end Asymptotics.StudentCommon
