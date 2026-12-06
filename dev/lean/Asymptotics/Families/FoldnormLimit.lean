module

public import Asymptotics.Families.Foldnorm
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace BigOperators

namespace Asymptotics.Foldnorm

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

theorem normalDensity_bound {A m s : ℝ} (hA : 1 ≤ A) (hm : |m| ≤ A)
    (hs : 0 < s) (hsA : s ≤ A) (hi : s⁻¹ ≤ A) (x : ℝ) :
    gaussianPDFReal m ⟨s^2,sq_nonneg _⟩ x ≤
      (A/(Real.sqrt (2*Real.pi)))*Real.exp (A^4/2)*Real.exp (-x^2/(4*A^2)) := by
  have hA0 : 0 < A := zero_lt_one.trans_le hA
  have h₁ : -(x-m)^2/(2*s^2) ≤ -x^2/(4*s^2)+m^2/(2*s^2) := by
    have hd : 0 < 4*s^2 := by positivity
    apply (le_of_mul_le_mul_right _ hd)
    have h₁ := sq_nonneg (x-2*m)
    field_simp [hs.ne']
    nlinarith
  have h₂ : -x^2/(4*s^2) ≤ -x^2/(4*A^2) := by
    rw [neg_div,neg_div]
    apply neg_le_neg
    exact div_le_div_of_nonneg_left (sq_nonneg x) (by positivity)
      (by have h := pow_le_pow_left₀ hs.le hsA 2; linarith)
  have hm₂ := pow_le_pow_left₀ (abs_nonneg m) hm 2
  rw [sq_abs] at hm₂
  have hi₂ := pow_le_pow_left₀ (inv_nonneg.mpr hs.le) hi 2
  have h₃ : m^2/(2*s^2) ≤ A^4/2 := by
    rw [div_eq_mul_inv, mul_inv, ← inv_pow]
    have h := mul_le_mul hm₂ hi₂ (sq_nonneg _) (sq_nonneg A)
    nlinarith
  have he : -(x-m)^2/(2*s^2) ≤ A^4/2-x^2/(4*A^2) := by
    calc
      _ ≤ -x^2/(4*s^2)+m^2/(2*s^2) := h₁
      _ ≤ -x^2/(4*A^2)+A^4/2 := add_le_add h₂ h₃
      _ = _ := by ring
  have hnorm : (Real.sqrt (2*Real.pi*s^2))⁻¹ ≤ A/(Real.sqrt (2*Real.pi)) := by
    rw [Real.sqrt_mul (by positivity : 0 ≤ 2*Real.pi),Real.sqrt_sq hs.le,mul_inv]
    exact (mul_le_mul_of_nonneg_left hi (inv_nonneg.mpr (Real.sqrt_nonneg _))).trans_eq (by ring)
  unfold gaussianPDFReal
  change (Real.sqrt (2*Real.pi*s^2))⁻¹ * Real.exp (-(x-m)^2/(2*s^2)) ≤ _
  have hexp := Real.exp_le_exp.mpr he
  rw [show A^4/2-x^2/(4*A^2) = A^4/2+(-x^2/(4*A^2)) by ring,Real.exp_add] at hexp
  calc
    _ ≤ (A/Real.sqrt (2*Real.pi))*(Real.exp (A^4/2)*Real.exp (-x^2/(4*A^2))) :=
      mul_le_mul hnorm hexp (Real.exp_pos _).le (by positivity)
    _ = _ := by ring

noncomputable def densityEnvelope (A x : ℝ) : ℝ :=
  (A/Real.sqrt (2*Real.pi))*Real.exp (A^4/2)*Real.exp (-x^2/(4*A^2))

theorem density_bound {A : ℝ} (hA : 1 ≤ A) (p : Parameter)
    (hm : |p 0| ≤ A) (hs : 0 < p 1) (hsA : p 1 ≤ A) (hi : (p 1)⁻¹ ≤ A) (x : ℝ) :
    symDensity p x ≤ densityEnvelope A x := by
  have h1 := normalDensity_bound hA hm hs hsA hi x
  have h2 := normalDensity_bound (m := -p 0) hA (by simpa using hm) hs hsA hi x
  unfold symDensity densityEnvelope varNN
  linarith

theorem density_envelope_integrable (A : ℝ) (hA : 0 < A) (k : ℕ) :
    Integrable (fun x : ℝ ↦ densityEnvelope A x * |x|^k) := by
  let b := 1/(4*A^2)
  have hb : 0 < b := by dsimp [b]; positivity
  have h := integrable_rpow_mul_exp_neg_mul_sq hb (s := (k:ℝ)) (by linarith [Nat.cast_nonneg (α := ℝ) k])
  have hn : Integrable (fun x : ℝ ↦ |x|^k * Real.exp (-b*x^2)) := by
    apply h.norm.congr
    exact ae_of_all _ fun x ↦ by
      change ‖x^(k:ℝ)*Real.exp (-b*x^2)‖ = _
      rw [Real.rpow_natCast,Real.norm_eq_abs,abs_mul,abs_pow,abs_of_pos (Real.exp_pos _)]
  have he : (fun x : ℝ ↦ densityEnvelope A x * |x|^k) =
      fun x ↦ ((A/Real.sqrt (2*Real.pi))*Real.exp (A^4/2)) *
        (|x| ^ k * Real.exp (-b*x^2)) := by
    funext x
    unfold densityEnvelope b
    rw [show -x^2/(4*A^2) = -(1/(4*A^2))*x^2 by ring]
    ring
  rw [he]
  exact hn.const_mul _

theorem density_polynomial_integrable (A : ℝ) (hA : 0 < A) :
    Integrable (fun x : ℝ ↦ densityEnvelope A x * (1+x^2)^2) := by
  have h0 := density_envelope_integrable A hA 0
  have h2 := density_envelope_integrable A hA 2
  have h4 := density_envelope_integrable A hA 4
  apply ((h0.add (h2.const_mul 2)).add h4).congr
  refine ae_of_all _ fun x ↦ ?_
  change densityEnvelope A x * |x|^0 + 2*(densityEnvelope A x*|x|^2) +
    densityEnvelope A x * |x|^4 = _
  rw [pow_zero,sq_abs,show (4:ℕ)=2*2 by decide,pow_mul,sq_abs]
  ring

theorem score_norm_bound (x : ℝ) (p : Parameter) (hs : 0 < p 1)
    {A : ℝ} (hA : 1 ≤ A) (hm : |p 0| ≤ A) (hi : (p 1)⁻¹ ≤ A) :
    ‖score x p‖ ≤ 10*A^5*(1+x^2) := by
  let B := 5*A^5*(1+x^2)
  have hB : 0 ≤ B := by dsimp [B]; positivity
  have h (i : Fin 2) := pow_le_pow_left₀ (norm_nonneg _) ((score_hessian_bounds x p hs hA hm hi).1 i) 2
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity : 0 ≤ 10*A^5*(1+x^2))).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
  rw [show 10*A^5*(1+x^2) = 2*B by dsimp [B]; ring]
  nlinarith [h 0,h 1,sq_nonneg B]

noncomputable def densityDeriv (p : Parameter) (x : ℝ) : Parameter →L[ℝ] ℝ :=
  symDensity p x • innerSL ℝ (score x p)

theorem hasFDerivAt_density (p : Parameter) (hs : 0 < p 1) (x : ℝ) :
    HasFDerivAt (fun w ↦ symDensity w x) (densityDeriv p x) p := by
  have h := ((local_logDensity_deriv x p hs).sub_const (Real.log 2)).exp
  have he : (fun w ↦ Real.exp (logDensity x w - Real.log 2)) =ᶠ[𝓝 p]
      fun w ↦ symDensity w x := by
    have hpos : ∀ᶠ w : Parameter in 𝓝 p, 0 < w 1 :=
      (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousAt.eventually (Ioi_mem_nhds hs)
    filter_upwards [hpos] with w hw
    rw [logDensity_eq_sym w hw,add_sub_cancel_right,Real.exp_log (symDensity_pos w hw x)]
  refine (h.congr_of_eventuallyEq he.symm).congr_fderiv ?_
  unfold densityDeriv
  rw [logDensity_eq_sym p hs,add_sub_cancel_right,Real.exp_log (symDensity_pos p hs x)]

noncomputable def weightedScoreDeriv (p : Parameter) (x : ℝ) (i : Fin 2) : Parameter →L[ℝ] ℝ :=
  symDensity p x • (score x p i • innerSL ℝ (score x p) + (pr i).comp (hessian x p))

theorem hasFDerivAt_weightedScore (p : Parameter) (hs : 0 < p 1) (x : ℝ) (i : Fin 2) :
    HasFDerivAt (fun w ↦ symDensity w x * score x w i) (weightedScoreDeriv p x i) p := by
  have h := (hasFDerivAt_density p hs x).mul ((pr i).hasFDerivAt.comp p (local_score_deriv x p hs))
  apply h.congr_fderiv
  apply ContinuousLinearMap.ext
  intro v
  simp [densityDeriv,weightedScoreDeriv,smul_apply,ContinuousLinearMap.comp_apply]
  ring

theorem densityEnvelope_nonneg (A : ℝ) (hA : 0 < A) (x : ℝ) :
    0 ≤ densityEnvelope A x := by unfold densityEnvelope; positivity

noncomputable def Aof (p : Parameter) : ℝ :=
  max 1 (max (|p 0|+p 1/2) (max (3*p 1/2) (p 1/2)⁻¹))

theorem Aof_bounds {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ Metric.closedBall p (p 1/2)) :
    1 ≤ Aof p ∧ |w 0| ≤ Aof p ∧ 0 < w 1 ∧ w 1 ≤ Aof p ∧ (w 1)⁻¹ ≤ Aof p := by
  have h := ball_bounds hp hw
  have ha : 1 ≤ Aof p := le_max_left _ _
  have h1 : |w 0| ≤ Aof p := h.1.trans ((le_max_left _ _).trans (le_max_right _ _))
  have hs : 0 < w 1 := (half_pos hp.2).trans_le h.2.1
  have h2 : w 1 ≤ Aof p := h.2.2.trans ((le_max_left _ _).trans ((le_max_right _ _).trans (le_max_right _ _)))
  have h3 : (w 1)⁻¹ ≤ Aof p := ((inv_le_inv₀ hs (half_pos hp.2)).mpr h.2.1).trans
    ((le_max_right _ _).trans ((le_max_right _ _).trans (le_max_right _ _)))
  exact ⟨ha,h1,hs,h2,h3⟩

theorem densityDeriv_bound {p : Parameter} (hp : p ∈ domain) {w : Parameter}
    (hw : w ∈ Metric.closedBall p (p 1/2)) (x : ℝ) :
    ‖densityDeriv w x‖ ≤ (10*(Aof p)^5) * (densityEnvelope (Aof p) x * (1+x^2)^2) := by
  obtain ⟨hA,hm,hs,hsA,hi⟩ := Aof_bounds hp hw
  let A := Aof p
  have hA0 : 0 < A := zero_lt_one.trans_le hA
  unfold densityDeriv
  rw [norm_smul,Real.norm_of_nonneg (symDensity_pos w hs x).le,innerSL_apply_norm]
  have h := mul_le_mul (density_bound hA w hm hs hsA hi x)
    (score_norm_bound x w hs hA hm hi) (norm_nonneg _) (densityEnvelope_nonneg A hA0 x)
  change _ ≤ 10*A^5 * (densityEnvelope A x*(1+x^2)^2)
  apply h.trans
  have hh : 1+x^2 ≤ (1+x^2)^2 := by nlinarith [sq_nonneg x, sq_nonneg (x^2)]
  have hpos : 0 ≤ densityEnvelope A x * (10*A^5) := mul_nonneg (densityEnvelope_nonneg A hA0 x) (by positivity)
  have h' := mul_le_mul_of_nonneg_left hh hpos
  nlinarith only [h']

theorem proj_norm_le (i : Fin 2) : ‖pr i‖ ≤ 1 := by
  apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
  intro v
  simpa using PiLp.norm_apply_le v i

theorem weightedScoreDeriv_bound {p : Parameter} (hp : p ∈ domain) {w : Parameter}
    (hw : w ∈ Metric.closedBall p (p 1/2)) (x : ℝ) (i : Fin 2) :
    ‖weightedScoreDeriv w x i‖ ≤ (50*(Aof p)^10+80*(Aof p)^8) *
      (densityEnvelope (Aof p) x * (1+x^2)^2) := by
  obtain ⟨hA,hm,hs,hsA,hi⟩ := Aof_bounds hp hw
  let A := Aof p
  have hA0 : 0 < A := zero_lt_one.trans_le hA
  have hS := (score_hessian_bounds x w hs hA hm hi).1 i
  have hN := score_norm_bound x w hs hA hm hi
  have hH := norm_hessian_bound x w hs hA hm hi
  have hprod := mul_le_mul hS hN (norm_nonneg _) (by positivity : 0 ≤ 5*A^5*(1+x^2))
  have hcomp : ‖(pr i).comp (hessian x w)‖ ≤ 80*A^8*(1+x^2) := by
    refine (ContinuousLinearMap.opNorm_comp_le _ _).trans ?_
    have h := mul_le_mul (proj_norm_le i) hH (norm_nonneg _) zero_le_one
    simpa using h
  have hinner : ‖score x w i • innerSL ℝ (score x w) + (pr i).comp (hessian x w)‖ ≤
      (50*A^10+80*A^8)*(1+x^2)^2 := by
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,innerSL_apply_norm]
    have hh : 1+x^2 ≤ (1+x^2)^2 := by nlinarith [sq_nonneg x,sq_nonneg (x^2)]
    have h' := mul_le_mul_of_nonneg_left hh (by positivity : 0 ≤ 80*A^8)
    nlinarith only [hprod,hcomp,h']
  unfold weightedScoreDeriv
  rw [norm_smul,Real.norm_of_nonneg (symDensity_pos w hs x).le]
  have hh := mul_le_mul (density_bound hA w hm hs hsA hi x) hinner
    (norm_nonneg _) (densityEnvelope_nonneg A hA0 x)
  exact hh.trans_eq (by ring)

theorem densityDeriv_measurable (p : Parameter) :
    Measurable (densityDeriv p) := by
  unfold densityDeriv
  exact (continuous_symDensity p |>.smul ((innerSL ℝ).continuous.comp (continuous_score p))).measurable

theorem weightedScore_measurable (p : Parameter) (i : Fin 2) :
    Measurable (fun x ↦ symDensity p x * score x p i) :=
  (continuous_symDensity p |>.mul ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i).comp (continuous_score p))).measurable

theorem weightedScoreDeriv_measurable (p : Parameter) (hs : 0 < p 1) (i : Fin 2) :
    Measurable (fun x ↦ weightedScoreDeriv p x i) := by
  unfold weightedScoreDeriv
  have hi := ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i).comp (continuous_score p)).measurable
  have h := (hessian_measurable p hs)
  have hcomp : Measurable (fun x ↦ (pr i).comp (hessian x p)) := by
    exact ((ContinuousLinearMap.compL ℝ Parameter Parameter ℝ) (pr i)).continuous.measurable.comp h
  exact (continuous_symDensity p).measurable.smul
    ((hi.smul ((innerSL ℝ).continuous.comp (continuous_score p)).measurable).add hcomp)

theorem densityDeriv_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (densityDeriv p) := by
  have hA : 0 < Aof p := zero_lt_one.trans_le (le_max_left _ _)
  have hb := (density_polynomial_integrable _ hA).const_mul (10*(Aof p)^5)
  exact hb.mono' (densityDeriv_measurable p).aestronglyMeasurable
    (ae_of_all _ fun x ↦ densityDeriv_bound hp (Metric.mem_closedBall_self (half_pos hp.2).le) x)

theorem weightedScoreDeriv_integrable {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    Integrable (fun x ↦ weightedScoreDeriv p x i) := by
  have hA : 0 < Aof p := zero_lt_one.trans_le (le_max_left _ _)
  have hb := (density_polynomial_integrable _ hA).const_mul (50*(Aof p)^10+80*(Aof p)^8)
  exact hb.mono' (weightedScoreDeriv_measurable p hp.2 i).aestronglyMeasurable
    (ae_of_all _ fun x ↦ weightedScoreDeriv_bound hp (Metric.mem_closedBall_self (half_pos hp.2).le) x i)

theorem densityDeriv_integral_zero {p : Parameter} (hp : p ∈ domain) :
    (∫ x, densityDeriv p x) = 0 := by
  let S := Metric.closedBall p (p 1/2)
  have hS : S ∈ 𝓝 p := Metric.closedBall_mem_nhds _ (half_pos hp.2)
  have hA : 0 < Aof p := zero_lt_one.trans_le (le_max_left _ _)
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := volume) (F := fun w x ↦ symDensity w x) (F' := fun w x ↦ densityDeriv w x)
    (bound := fun x ↦ 10*(Aof p)^5 * (densityEnvelope (Aof p) x*(1+x^2)^2))
    hS (Eventually.of_forall fun w ↦ (continuous_symDensity w).aestronglyMeasurable)
    (symDensity_integrable p) (densityDeriv_measurable p).aestronglyMeasurable
    (ae_of_all _ fun x w hw ↦ densityDeriv_bound hp hw x)
    ((density_polynomial_integrable _ hA).const_mul _)
    (ae_of_all _ fun x w hw ↦ hasFDerivAt_density w (Aof_bounds hp hw).2.2.1 x)
  have he : (fun w ↦ ∫ x, symDensity w x) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [hS] with w hw
    exact symDensity_integral w (Aof_bounds hp hw).2.2.1
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 1 p)

def axis (i : Fin 2) : Parameter := WithLp.toLp 2 (fun j ↦ if j=i then 1 else 0)

theorem inner_axis (v : Parameter) (i : Fin 2) : ⟪v,axis i⟫_ℝ = v i := by
  simp [PiLp.inner_apply,axis,Real.inner_apply,Finset.sum_ite_eq]

theorem weightedScore_integral_zero {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    (∫ x, symDensity p x * score x p i) = 0 := by
  have h := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f (axis i)) (densityDeriv_integral_zero hp)
  rw [ContinuousLinearMap.integral_apply (densityDeriv_integrable hp)] at h
  simpa [densityDeriv,smul_apply,inner_axis] using h

theorem score_mean_coord {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    (∫ x, score x p i ∂law p) = 0 := by
  rw [law_integral_sym hp.2 _ ((score_memLp hp i).integrable (by norm_num))
    (((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i).comp (continuous_score p)).measurable)
    (fun x ↦ by rw [score_even])]
  exact weightedScore_integral_zero hp i

theorem weightedScoreDeriv_integral_zero {p : Parameter} (hp : p ∈ regularDomain) (i : Fin 2) :
    (∫ x, weightedScoreDeriv p x i) = 0 := by
  have hp' : p ∈ domain := ⟨hp.1.le,hp.2⟩
  let S := Metric.closedBall p (p 1/2)
  have hS : S ∈ 𝓝 p := Metric.closedBall_mem_nhds _ (half_pos hp.2)
  have hA : 0 < Aof p := zero_lt_one.trans_le (le_max_left _ _)
  have hi : Integrable (fun x ↦ symDensity p x * score x p i) :=
    weighted_integrable hp.2 _ ((score_memLp hp' i).integrable (by norm_num))
      (((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i).comp (continuous_score p)).measurable)
      (fun x ↦ by rw [score_even])
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := volume) (F := fun w x ↦ symDensity w x * score x w i)
    (F' := fun w x ↦ weightedScoreDeriv w x i)
    (bound := fun x ↦ (50*(Aof p)^10+80*(Aof p)^8) * (densityEnvelope (Aof p) x*(1+x^2)^2))
    hS (Eventually.of_forall fun w ↦ (weightedScore_measurable w i).aestronglyMeasurable)
    hi (weightedScoreDeriv_measurable p hp.2 i).aestronglyMeasurable
    (ae_of_all _ fun x w hw ↦ weightedScoreDeriv_bound hp' hw x i)
    ((density_polynomial_integrable _ hA).const_mul _)
    (ae_of_all _ fun x w hw ↦ hasFDerivAt_weightedScore w (Aof_bounds hp' hw).2.2.1 x i)
  have hdom : ∀ᶠ w in 𝓝 p, w ∈ domain := by
    have h1 := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).continuousAt.eventually (Ioi_mem_nhds hp.1)
    have h2 := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousAt.eventually (Ioi_mem_nhds hp.2)
    filter_upwards [h1,h2] with w h1 h2
    exact ⟨le_of_lt h1,h2⟩
  have he : (fun w ↦ ∫ x, symDensity w x * score x w i) =ᶠ[𝓝 p] fun _ ↦ (0:ℝ) := by
    filter_upwards [hdom] with w hw
    exact weightedScore_integral_zero hw i
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 0 p)

theorem hessian_axis (p : Parameter) (x : ℝ) (i j : Fin 2) :
    hessian x p (axis j) i = hessianMatrix x p i j := by
  rw [hessian,op_apply]
  fin_cases j <;> simp [axis]

theorem hessian_entry_integrable {p : Parameter} (hp : p ∈ domain) (i j : Fin 2) :
    Integrable (fun x ↦ hessianMatrix x p i j) (law p) := by
  let A := Aof p
  obtain ⟨hA,hm,hs,hsA,hi⟩ := Aof_bounds hp (Metric.mem_closedBall_self (half_pos hp.2).le)
  have hmH : Measurable (fun x ↦ hessianMatrix x p i j) := by
    have h := ((pr i).comp (ContinuousLinearMap.apply ℝ Parameter (axis j))).continuous.measurable.comp
      (hessian_measurable p hp.2)
    convert h using 1
    ext x
    exact (hessian_axis p x i j).symm
  apply (integrable_envelope p (20*A^8)).mono' hmH.aestronglyMeasurable
  exact ae_of_all _ fun x ↦ (score_hessian_bounds x p hs hA hm hi).2 i j

theorem hessian_entry_mean {p : Parameter} (hp : p ∈ regularDomain) (i j : Fin 2) :
    (∫ x, hessianMatrix x p i j ∂law p) = -(information p i j) := by
  have hp' : p ∈ domain := ⟨hp.1.le,hp.2⟩
  have h := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f (axis j)) (weightedScoreDeriv_integral_zero hp i)
  rw [ContinuousLinearMap.integral_apply (weightedScoreDeriv_integrable hp' i)] at h
  have he (x : ℝ) : weightedScoreDeriv p x i (axis j) =
      symDensity p x * (score x p i * score x p j + hessianMatrix x p i j) := by
    change symDensity p x * (score x p i * ⟪score x p,axis j⟫_ℝ +
      hessian x p (axis j) i) = _
    rw [inner_axis,hessian_axis]
  simp_rw [he] at h
  let f := fun x ↦ score x p i * score x p j + hessianMatrix x p i j
  have hi : Integrable f (law p) := ((score_memLp hp' i).integrable_mul (score_memLp hp' j)).add
    (hessian_entry_integrable hp' i j)
  have hmH : Measurable (fun x ↦ hessianMatrix x p i j) := by
    have h := ((pr i).comp (ContinuousLinearMap.apply ℝ Parameter (axis j))).continuous.measurable.comp
      (hessian_measurable p hp.2)
    convert h using 1
    ext x
    exact (hessian_axis p x i j).symm
  have hmS (i : Fin 2) := ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i).comp (continuous_score p)).measurable
  have hm : Measurable f := ((hmS i).mul (hmS j)).add hmH
  have hev : ∀ x, f (-x) = f x := by intro x; dsimp [f]; rw [score_even, hessianMatrix_even]
  change (∫ x, symDensity p x * f x) = 0 at h
  rw [← law_integral_sym hp.2 f hi hm hev] at h
  have hc := covariance_eq_sub (score_memLp hp' i) (score_memLp hp' j)
  rw [score_mean_coord hp' i,score_mean_coord hp' j,zero_mul,sub_zero] at hc
  change information p i j = (∫ x, score x p i * score x p j ∂law p) at hc
  change (∫ x, score x p i * score x p j + hessianMatrix x p i j ∂law p) = 0 at h
  have hsum : (∫ x, score x p i * score x p j + hessianMatrix x p i j ∂law p) =
      (∫ x, score x p i * score x p j ∂law p) + ∫ x, hessianMatrix x p i j ∂law p :=
    integral_add ((score_memLp hp' i).integrable_mul (score_memLp hp' j))
      (hessian_entry_integrable hp' i j)
  rw [hsum,← hc] at h
  linarith

theorem mean_hessian {p : Parameter} (hp : p ∈ regularDomain) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  have hp' : p ∈ domain := ⟨hp.1.le,hp.2⟩
  have hi : Integrable (fun x ↦ hessian x p) (law p) := by
    let A := Aof p
    obtain ⟨hA,hm,hs,hsA,hinv⟩ := Aof_bounds hp' (Metric.mem_closedBall_self (half_pos hp.2).le)
    exact (integrable_envelope p (80*A^8)).mono' (hessian_measurable p hp.2).aestronglyMeasurable
      (ae_of_all _ fun x ↦ norm_hessian_bound x p hs hA hm hinv)
  apply ContinuousLinearMap.ext
  intro v
  ext i
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ := (pr i).comp (ContinuousLinearMap.apply ℝ Parameter v)
  change ev (∫ x, hessian x p ∂law p) = _
  rw [← ev.integral_comp_comm hi]
  change (∫ x, (hessian x p v) i ∂law p) = _
  simp_rw [hessian,op_apply]
  rw [integral_add ((hessian_entry_integrable hp' i 0).mul_const _)
    ((hessian_entry_integrable hp' i 1).mul_const _),integral_mul_const,integral_mul_const,
    hessian_entry_mean hp i 0,hessian_entry_mean hp i 1]
  simp [op_apply]
  ring

theorem score_mean {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    (∫ x, ⟪score x p,v⟫_ℝ ∂law p) = 0 := by
  simp_rw [PiLp.inner_apply,Fin.sum_univ_two,Real.inner_apply]
  rw [integral_add (((score_memLp hp 0).integrable (by norm_num)).mul_const _)
    (((score_memLp hp 1).integrable (by norm_num)).mul_const _),
    integral_mul_const,integral_mul_const,score_mean_coord hp 0,score_mean_coord hp 1]
  simp

theorem scoreMoments {p : Parameter} (hp : p ∈ regularDomain) :
    ScoreMoments (law p) (fun x ↦ score x p) (information p) := by
  have hp' : p ∈ domain := ⟨hp.1.le,hp.2⟩
  exact ⟨information_posDef hp,(continuous_score p).measurable,
    score_projection_memLp hp',score_mean hp',score_variance hp'⟩

theorem abs_parameter_logDensity (x : ℝ) (w : Parameter) (hw : w ∈ localDomain) :
    logDensity x (WithLp.toLp 2 ![|w 0|,w 1]) = logDensity x w := by
  let w' : Parameter := WithLp.toLp 2 ![|w 0|,w 1]
  have hs : 0 < w' 1 := hw
  change logDensity x w' = logDensity x w
  rw [logDensity_eq_log_atlas w' hs,logDensity_eq_log_atlas w hw]
  congr 1
  change UnivariateML.FoldedNormal.density x |w 0| ((w 1)^2) =
    UnivariateML.FoldedNormal.density x (w 0) ((w 1)^2)
  rcases le_total 0 (w 0) with h | h
  · rw [abs_of_nonneg h]
  · rw [abs_of_nonpos h]
    unfold UnivariateML.FoldedNormal.density
    rw [show x - -w 0 = x+w 0 by ring,show x + -w 0 = x-w 0 by ring,add_comm]

theorem full_maximizes_local {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : Parameter} {sample : IIDSample P (law p)} {m : EstimatorSequence Ω Parameter}
    (hm : MaximizesInProbability sample logDensity domain m) :
    MaximizesInProbability sample logDensity localDomain m := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hω hfit
  apply hω
  refine ⟨hfit.1.2,?_⟩
  intro w hw
  let w' : Parameter := WithLp.toLp 2 ![|w 0|, w 1]
  have hw' : w' ∈ domain := ⟨abs_nonneg _,hw⟩
  have he : sampleLogLikelihood sample logDensity n ω w' =
      sampleLogLikelihood sample logDensity n ω w := by
    unfold sampleLogLikelihood
    exact Finset.sum_congr rfl fun i _ ↦ abs_parameter_logDensity _ w hw
  change sampleLogLikelihood sample logDensity n ω w ≤ _
  rw [← he]
  exact hfit.2 hw'

/-- Regular physical-coordinate folded-normal MLE limit on the whole fitted
domain, including candidates on the half-normal edge. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ regularDomain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hp' : p ∈ domain := ⟨hp.1.le,hp.2⟩
  have hc := consistent hp' sample m hm
  have hs := scoreMoments hp
  have h := (localLikelihood hp').efficient m hs.posDef (mean_hessian hp)
    hs.measurable_score hs.square_integrable hs.centered hs.variance hc
    (full_maximizes_local hm).tendsto_failure_isMaxOn
  exact ⟨hc,h.2⟩

/-- All held regular slices, with the principal physical-coordinate
information and the same full-domain confinement events. -/
theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ regularDomain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  have hp' : p ∈ domain := ⟨hp.1.le,hp.2⟩
  let A := Held.includeCoordinates e
  let t := Held.freeTruth e p
  let f := Held.chart A p t
  have hf : Isometry f := Held.chart_isometry A (Held.includeCoordinates_isometry e) p t
  have hft : f t = p := by simp [f,Held.chart]
  obtain ⟨a,b,B,ha,hab,hB,hconf⟩ := confined hp' sample
  have hc : Consistent P m.estimate t := by
    apply Held.consistent_of_excludes sample hf (hft ▸ hp') (K := box a b B)
      ?_ ?_ m hm
    · rw [hft]
      exact ⟨1,one_pos,hconf⟩
    · rw [hft]
      exact fun ε hε ↦ compact_separation hp' sample ha ε hε
  have hmax : MaximizesInProbability sample (fun x z ↦ logDensity x (f z))
      (f ⁻¹' localDomain) m := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro ω hω hfit
    apply hω
    refine ⟨hfit.1.2,?_⟩
    intro z hz
    let w := f z
    let w' : Parameter := WithLp.toLp 2 ![|w 0|,w 1]
    have hw : w' ∈ domain := ⟨abs_nonneg _,hz⟩
    have hrange : w' ∈ range f := by
      change w' ∈ range (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p))
      rw [Held.chart_range]
      intro i hi
      have he := Held.chart_held e p z hi
      change w i = p i at he
      fin_cases i
      · change |w 0| = p 0
        change w 0 = p 0 at he
        rw [he,abs_of_nonneg hp.1.le]
      · exact he
    obtain ⟨z',hz'⟩ := hrange
    have hzdom : z' ∈ f ⁻¹' domain := by simpa [hz'] using hw
    have h := hfit.2 hzdom
    have he : sampleLogLikelihood sample (fun x z ↦ logDensity x (f z)) n ω z' =
        sampleLogLikelihood sample (fun x z ↦ logDensity x (f z)) n ω z := by
      unfold sampleLogLikelihood
      exact Finset.sum_congr rfl fun i _ ↦ by
        change logDensity (sample.obs i ω) (f z') = logDensity (sample.obs i ω) (f z)
        rw [hz']
        exact abs_parameter_logDensity _ w hz
    change sampleLogLikelihood sample (fun x z ↦ logDensity x (f z)) n ω z ≤ _
    rw [← he]
    exact h
  have h := Held.mle_limit_of_consistent (localLikelihood hp') (mean_hessian hp) (scoreMoments hp)
    A (Held.includeCoordinates_isometry e) t m hc hmax
  simpa [A,Held.includeCoordinates_information] using h

end Asymptotics.Foldnorm
end
