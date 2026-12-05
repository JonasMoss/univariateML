module

public import Asymptotics.Families.GompertzMoments
public import Asymptotics.Families.ShiftedGompertzLocal
import Mathlib.Analysis.SpecialFunctions.Gamma.Basic
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.Tactic.FinCases
import Mathlib.MeasureTheory.Measure.OpenPos
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false

/-! # Exponential truth in the Gompertz exposure chart -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GompertzBoundary

open Asymptotics.Gompertz

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem exposure_zero {p : V} (hp : p 1 = 0) (j : ℕ) (x : ℝ) :
    exposure p j x = Real.exp (p 0)*(x^(j+1)/((j:ℝ)+1)) := by
  unfold exposure
  simp only [hp,zero_mul,add_zero]
  rw [show (fun t : ℝ ↦ t^j*Real.exp (p 0)) = fun t ↦ Real.exp (p 0)*t^j by
    funext t; ring,intervalIntegral.integral_const_mul,integral_pow]
  simp

theorem logDensity_zero {p : V} (hp : p 1 = 0) (x : ℝ) :
    logDensity x p = p 0-Real.exp (p 0)*x := by
  unfold logDensity
  simp [hp,intervalIntegral.integral_const,smul_eq_mul]
  ring

theorem law_eq_shifted {p : V} (hp : p 1 = 0) :
    law p = ShiftedGompertz.law (Real.exp (p 0),0) := by
  unfold law ShiftedGompertz.law
  congr 1
  funext x
  rw [logDensity_zero hp]
  simp [ShiftedGompertz.logDensity,Real.log_exp]

theorem law_probability {p : V} (hp : p 1 = 0) : IsProbabilityMeasure (law p) := by
  rw [law_eq_shifted hp]
  exact ShiftedGompertz.law_probability ⟨Real.exp_pos _,le_rfl⟩

theorem tilt_integrable {p : V} (hp : p 1 = 0) {R : ℝ}
    (hR : R < Real.exp (p 0)) :
    Integrable (fun x : ℝ ↦ Real.exp (R*x)) (law p) := by
  rw [law_eq_shifted hp]
  exact ShiftedGompertz.exp_tilt_integrable (p:=(Real.exp (p 0),0)) ⟨Real.exp_pos _,le_rfl⟩ hR

theorem power_integrable {p : V} (hp : p 1 = 0) (j : ℕ) :
    Integrable (fun x : ℝ ↦ x^j) (law p) := by
  rw [law_eq_shifted hp]
  exact ShiftedGompertz.power_integrable (p:=(Real.exp (p 0),0)) ⟨Real.exp_pos _,le_rfl⟩ j

theorem power_memLp {p : V} (hp : p 1 = 0) (j : ℕ) :
    MemLp (fun x : ℝ ↦ x^j) 2 (law p) := by
  apply (memLp_two_iff_integrable_sq (by fun_prop)).mpr
  simpa only [pow_mul] using power_integrable hp (j*2)

theorem raw_moment {p : V} (hp : p 1 = 0) (j : ℕ) :
    (∫ x, x^j ∂law p) = (j.factorial:ℝ)/(Real.exp (p 0))^j := by
  let a := Real.exp (p 0)
  have ha : 0 < a := Real.exp_pos _
  have hm : Measurable (fun x ↦ ENNReal.ofReal (Real.exp (logDensity x p))) := by
    simp_rw [logDensity_zero hp]
    fun_prop
  rw [law,integral_withDensity_eq_integral_toReal_smul hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (Real.exp_pos _).le,smul_eq_mul,logDensity_zero hp,
    Real.exp_sub]
  have he (x : ℝ) : Real.exp (p 0)/Real.exp (Real.exp (p 0)*x)*x^j =
      a*(x^j*Real.exp (-(a*x))) := by
    rw [Real.exp_neg]; dsimp [a]; ring
  simp_rw [he]
  rw [MeasureTheory.integral_const_mul]
  have h := Real.integral_rpow_mul_exp_neg_mul_Ioi (a:=(j:ℝ)+1)
    (by positivity : 0 < (j:ℝ)+1) ha
  rw [add_sub_cancel_right,Real.Gamma_nat_eq_factorial] at h
  rw [← Nat.cast_succ,Real.rpow_natCast] at h
  have h' : (∫ x in Ioi (0:ℝ), x^j*Real.exp (-(a*x))) =
      (1/a)^(j+1)*(j.factorial:ℝ) := by simpa only [Real.rpow_natCast] using h
  rw [h',pow_succ,div_pow,one_pow]
  field_simp [ha.ne']
  rfl

theorem exposure_memLp {p : V} (hp : p 1 = 0) (j : ℕ) :
    MemLp (exposure p j) 2 (law p) := by
  have h := (power_memLp hp (j+1)).const_mul (Real.exp (p 0)/((j:ℝ)+1))
  convert h using 1
  funext x
  rw [exposure_zero hp]
  ring

theorem exposure_mean {p : V} (hp : p 1 = 0) (j : ℕ) :
    (∫ x, exposure p j x ∂law p) = ∫ x,x^j ∂law p := by
  simp_rw [exposure_zero hp,show ∀ x : ℝ, Real.exp (p 0)*(x^(j+1)/((j:ℝ)+1)) =
      (Real.exp (p 0)/((j:ℝ)+1))*x^(j+1) by intro; ring]
  rw [MeasureTheory.integral_const_mul,raw_moment hp,raw_moment hp,Nat.factorial_succ,pow_succ]
  push_cast
  field_simp [Real.exp_ne_zero _]

theorem exposure_product_mean {p : V} (hp : p 1 = 0) (i j : ℕ) :
    (∫ x,exposure p i x*exposure p j x ∂law p) =
      ∫ x,x^i*exposure p j x+x^j*exposure p i x ∂law p := by
  let a := Real.exp (p 0)
  let B (k : ℕ) := (a/((k:ℝ)+1))
  have he (j : ℕ) (x : ℝ) : exposure p j x = B j*x^(j+1) := by
    rw [exposure_zero hp]; dsimp [B,a]; ring
  have hL (x : ℝ) : exposure p i x*exposure p j x = (B i*B j)*x^((i+j+1)+1) := by
    rw [he,he,show i+j+1+1 = (i+1)+(j+1) by omega,pow_add]
    ring
  have hR (x : ℝ) : x^i*exposure p j x+x^j*exposure p i x = (B j+B i)*x^(i+j+1) := by
    rw [he,he]
    have hi : x^i*x^(j+1) = x^(i+j+1) := by rw [← pow_add]; congr 1
    have hj : x^j*x^(i+1) = x^(i+j+1) := by rw [← pow_add]; congr 1; omega
    calc
      _ = B j*(x^i*x^(j+1))+B i*(x^j*x^(i+1)) := by ring
      _ = _ := by rw [hi,hj]; ring
  simp_rw [hL,hR]
  rw [MeasureTheory.integral_const_mul,MeasureTheory.integral_const_mul,raw_moment hp,raw_moment hp,
    Nat.factorial_succ,pow_succ]
  dsimp [B,a]
  push_cast
  field_simp [Real.exp_ne_zero _]
  ring

theorem measurable_logDensity_zero {p : V} (hp : p 1 = 0) :
    Measurable (fun x ↦ logDensity x p) := by
  simp_rw [logDensity_zero hp]
  fun_prop

theorem score_memLp {p : V} (hp : p 1 = 0) (i : Fin 2) :
    MemLp (fun x ↦ score p x i) 2 (law p) := by
  simp_rw [score_coord]
  exact (power_memLp hp i.val).sub (exposure_memLp hp i.val)

theorem score_mean_coord {p : V} (hp : p 1 = 0) (i : Fin 2) :
    (∫ x,score p x i ∂law p) = 0 := by
  let := law_probability hp
  simp_rw [score_coord]
  rw [integral_sub ((power_memLp hp i.val).integrable (by norm_num))
    ((exposure_memLp hp i.val).integrable (by norm_num)),exposure_mean hp,sub_self]

/-- The expected negative Hessian entries equal the score covariance. -/
theorem information_entry_eq {p : V} (hp : p 1 = 0) (i j : Fin 2) :
    information p i j = ∫ x,exposure p (i.val+j.val) x ∂law p := by
  let := law_probability hp
  unfold information
  rw [covariance_eq_sub (score_memLp hp i) (score_memLp hp j),
    score_mean_coord hp i,score_mean_coord hp j,zero_mul,sub_zero]
  simp_rw [score_coord]
  let A (x : ℝ) := x^(i.val+j.val)
  let B (x : ℝ) := x^i.val*exposure p j.val x+x^j.val*exposure p i.val x
  let C (x : ℝ) := exposure p i.val x*exposure p j.val x
  have hA : Integrable A (law p) := (power_memLp hp _).integrable (by norm_num)
  have hB : Integrable B (law p) :=
    ((power_memLp hp i.val).integrable_mul (exposure_memLp hp j.val)).add
      ((power_memLp hp j.val).integrable_mul (exposure_memLp hp i.val))
  have hC : Integrable C (law p) := (exposure_memLp hp i.val).integrable_mul
    (exposure_memLp hp j.val)
  have he (x : ℝ) : (x^i.val-exposure p i.val x)*(x^j.val-exposure p j.val x) =
      A x-B x+C x := by
    dsimp [A,B,C]
    rw [pow_add]
    ring
  change (∫ x,(x^i.val-exposure p i.val x)*(x^j.val-exposure p j.val x) ∂law p) = _
  simp_rw [he]
  calc
    (∫ x,A x-B x+C x ∂law p) = (∫ x,A x-B x ∂law p)+∫ x,C x ∂law p :=
      integral_add (hA.sub hB) hC
    _ = ∫ x,A x ∂law p := by
      have hh : (∫ x,C x ∂law p) = ∫ x,B x ∂law p := exposure_product_mean hp _ _
      have hAB : (∫ x,A x-B x ∂law p) = (∫ x,A x ∂law p)-∫ x,B x ∂law p := integral_sub hA hB
      rw [hAB,hh,sub_add_cancel]
    _ = _ := (exposure_mean hp _).symm

theorem score_projection_memLp {p : V} (hp : p 1 = 0) (v : V) :
    MemLp (fun x ↦ ⟪score p x,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p 1 = 0) (v : V) :
    (∫ x,⟪score p x,v⟫_ℝ ∂law p) = 0 := by
  let := law_probability hp
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((score_memLp hp i).integrable (by norm_num)).mul_const (v i))]
  simp [MeasureTheory.integral_mul_const,score_mean_coord hp]

theorem score_projection_variance {p : V} (hp : p 1 = 0) (v : V) :
    Var[fun x ↦ ⟪score p x,v⟫_ℝ;law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := law_probability hp
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem score_projection_constant {p : V} (hp : p 1 = 0) {v : V} {c : ℝ}
    (h : ∀ x > 0, ⟪score p x,v⟫_ℝ=c) : v=0 := by
  let F (x : ℝ) := (1-exposure p 0 x)*v 0+(x-exposure p 1 x)*v 1
  have hF (x : ℝ) : F x = ⟪score p x,v⟫_ℝ := by
    simp [F,score,PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_two]
    ring
  have hd (x : ℝ) : HasDerivAt F (v 1-(v 0+v 1*x)*Real.exp (p 0+p 1*x)) x := by
    have h' := (((exposure_x_derivative p 0 x).const_sub 1).mul_const (v 0)).add
      (((hasDerivAt_id x).sub (exposure_x_derivative p 1 x)).mul_const (v 1))
    convert h' using 1
    · rfl
    · simp
      ring
  have hzero (x : ℝ) (hx : 0<x) : v 1=(v 0+v 1*x)*Real.exp (p 0+p 1*x) := by
    have he : F =ᶠ[𝓝 x] (fun _ ↦ c) := by
      filter_upwards [Ioi_mem_nhds hx] with y hy
      rw [hF]; exact h y hy
    have hh := ((hd x).congr_of_eventuallyEq he.symm).unique (hasDerivAt_const x c)
    linarith
  have hd' (x : ℝ) : HasDerivAt (fun y ↦ (v 0+v 1*y)*Real.exp (p 0+p 1*y))
      ((v 1+p 1*(v 0+v 1*x))*Real.exp (p 0+p 1*x)) x := by
    have hh := (((hasDerivAt_id x).const_mul (v 1)).const_add (v 0)).mul
      (((hasDerivAt_id x).const_mul (p 1)).const_add (p 0)).exp
    convert hh using 1
    · funext y; rfl
    · simp; ring
  have hlin (x : ℝ) (hx : 0<x) : v 1+p 1*(v 0+v 1*x)=0 := by
    have he : (fun y ↦ (v 0+v 1*y)*Real.exp (p 0+p 1*y)) =ᶠ[𝓝 x] (fun _ ↦ v 1) := by
      filter_upwards [Ioi_mem_nhds hx] with y hy
      exact (hzero y hy).symm
    have hh := ((hd' x).congr_of_eventuallyEq he.symm).unique (hasDerivAt_const x (v 1))
    exact (mul_eq_zero.mp hh).resolve_right (Real.exp_pos _).ne'
  have hv1 : v 1=0 := by
    simpa [hp] using hlin 1 one_pos
  have hv0 : v 0=0 := by
    have hh := hzero 1 one_pos
    rw [hv1,zero_mul,add_zero] at hh
    exact (mul_eq_zero.mp hh.symm).resolve_right (Real.exp_pos _).ne'
  ext i
  fin_cases i <;> simp [hv0,hv1]

theorem information_posDef {p : V} (hp : p 1 = 0) :
    (information p).PosDef := by
  let := law_probability hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪score p y,v⟫_ℝ;law p] by
    rw [score_projection_variance hp,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : volume.restrict (Ioi (0:ℝ)) ≪ law p := by
    unfold law
    apply withDensity_absolutelyContinuous' (measurable_logDensity_zero hp).exp.ennreal_ofReal.aemeasurable
    exact ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have he := Measure.eqOn_open_of_ae_eq (hac.ae_eq hae) isOpen_Ioi
    ((score_continuous p).inner continuous_const).continuousOn continuous_const.continuousOn
  exact hx (congrArg WithLp.ofLp (score_projection_constant hp (fun x hx ↦ he hx)))

theorem scoreMoments {p : V} (hp : p 1 = 0) :
    ScoreMoments (law p) (score p) (information p) :=
  ⟨information_posDef hp,(score_continuous p).measurable,
    score_projection_memLp hp,score_projection_mean hp,score_projection_variance hp⟩

theorem hessian_integrable {p : V} (hp : p 1 = 0) :
    Integrable (hessian p) (law p) := by
  let := law_probability hp
  unfold hessian
  exact ((((exposure_memLp hp 0).integrable (by norm_num)).smul_const A00).add
    (((exposure_memLp hp 1).integrable (by norm_num)).smul_const A01) |>.add
    (((exposure_memLp hp 2).integrable (by norm_num)).smul_const A11)).neg

theorem mean_hessian {p : V} (hp : p 1 = 0) :
    (∫ x,hessian p x ∂law p) = -op (information p) := by
  let := law_probability hp
  apply ContinuousLinearMap.ext
  intro v
  ext i
  let ev : (V →L[ℝ] V) →L[ℝ] ℝ := (pr i).comp (ContinuousLinearMap.apply ℝ V v)
  change ev (∫ x,hessian p x ∂law p) = _
  rw [← ev.integral_comp_comm (hessian_integrable hp)]
  change (∫ x,(hessian p x v) i ∂law p) = _
  have hm (j : ℕ) : Integrable (exposure p j) (law p) :=
    (exposure_memLp hp j).integrable (by norm_num)
  fin_cases i
  · simp only [hessian_apply]
    change (∫ x,-(exposure p 0 x*v 0+exposure p 1 x*v 1) ∂law p) = _
    have h : (∫ x,-(exposure p 0 x*v 0+exposure p 1 x*v 1) ∂law p) =
      -((∫ x,exposure p 0 x ∂law p)*v 0+(∫ x,exposure p 1 x ∂law p)*v 1) := by
      rw [MeasureTheory.integral_neg,integral_add ((hm 0).mul_const _) ((hm 1).mul_const _),
        MeasureTheory.integral_mul_const,MeasureTheory.integral_mul_const]
    have h00 : information p 0 0 = ∫ x,exposure p 0 x ∂law p := information_entry_eq hp 0 0
    have h01 : information p 0 1 = ∫ x,exposure p 1 x ∂law p := information_entry_eq hp 0 1
    rw [h,← h00,← h01]
    simp [Matrix.ofLp_toEuclideanCLM,Matrix.mulVec,dotProduct,Fin.sum_univ_two]
  · simp only [hessian_apply]
    change (∫ x,-(exposure p 1 x*v 0+exposure p 2 x*v 1) ∂law p) = _
    have h : (∫ x,-(exposure p 1 x*v 0+exposure p 2 x*v 1) ∂law p) =
      -((∫ x,exposure p 1 x ∂law p)*v 0+(∫ x,exposure p 2 x ∂law p)*v 1) := by
      rw [MeasureTheory.integral_neg,integral_add ((hm 1).mul_const _) ((hm 2).mul_const _),
        MeasureTheory.integral_mul_const,MeasureTheory.integral_mul_const]
    have h10 : information p 1 0 = ∫ x,exposure p 1 x ∂law p := information_entry_eq hp 1 0
    have h11 : information p 1 1 = ∫ x,exposure p 2 x ∂law p := information_entry_eq hp 1 1
    rw [h,← h10,← h11]
    simp [Matrix.ofLp_toEuclideanCLM,Matrix.mulVec,dotProduct,Fin.sum_univ_two]

theorem clippedScoreMoments {p : V} (hp : p 1 = 0) :
    ScoreMoments (law p) (fun x ↦ clippedGradient x p) (information p) := by
  have H := scoreMoments hp
  have he (v : V) : (fun x ↦ ⟪clippedGradient x p,v⟫_ℝ) =ᵐ[law p]
      (fun x ↦ ⟪score p x,v⟫_ℝ) :=
    (clippedGradient_ae_eq p).mono fun x hx ↦ congrArg (fun z : V ↦ ⟪z,v⟫_ℝ) hx
  refine ⟨H.posDef,(score_continuous p).measurable.comp (by fun_prop),?_,?_,?_⟩
  · intro v
    exact (H.square_integrable v).ae_eq (he v).symm
  · intro v
    rw [MeasureTheory.integral_congr_ae (he v)]
    exact H.centered v
  · intro v
    rw [variance_congr (he v)]
    exact H.variance v

theorem clipped_mean_hessian {p : V} (hp : p 1 = 0) :
    (∫ x,clippedHessian x p ∂law p) = -op (information p) := by
  have he : (fun x ↦ clippedHessian x p) =ᵐ[law p] hessian p := by
    filter_upwards [law_ae_pos p] with x hx
    simp [clippedHessian,max_eq_left hx.le]
  rw [MeasureTheory.integral_congr_ae he]
  exact mean_hessian hp


theorem information_zero {p : V} (hp : p 1 = 0) :
    information p = !![1,(Real.exp (p 0))⁻¹;(Real.exp (p 0))⁻¹,2/(Real.exp (p 0))^2] := by
  ext i j
  rw [information_entry_eq hp,exposure_mean hp,raw_moment hp]
  fin_cases i <;> fin_cases j <;> norm_num [one_div]

def ambientPoint (p : V) : InteriorPoint V where
  domain := univ
  truth := p
  isOpen_domain := isOpen_univ
  truth_mem := mem_univ _

theorem exposure_envelope (q : V) (j : ℕ) {x r A : ℝ}
    (hx : 0 ≤ x) (hr : 0 < r) (h0 : q 0 ≤ A) (h1 : q 1 ≤ r) :
    exposure q j x ≤ ((Nat.factorial (j+1):ℕ):ℝ)/r^(j+1)*
      Real.exp A*Real.exp (2*r*x) := by
  have hF : IntervalIntegrable (fun t : ℝ ↦ t^j*Real.exp (q 0+q 1*t)) volume 0 x :=
    (by fun_prop : Continuous _).intervalIntegrable _ _
  have hh : ∀ t ∈ Icc (0:ℝ) x, t^j*Real.exp (q 0+q 1*t) ≤ x^j*Real.exp (A+r*x) := by
    intro t ht
    have hqt : q 1*t ≤ r*x :=
      (mul_le_mul_of_nonneg_right h1 ht.1).trans (mul_le_mul_of_nonneg_left ht.2 hr.le)
    exact mul_le_mul (pow_le_pow_left₀ ht.1 ht.2 _) (Real.exp_le_exp.mpr (by linarith))
      (Real.exp_pos _).le (pow_nonneg hx _)
  have h := intervalIntegral.integral_mono_on hx hF intervalIntegrable_const hh
  have he : exposure q j x ≤ x^(j+1)*Real.exp (A+r*x) := by
    simpa [exposure,pow_succ,intervalIntegral.integral_const,smul_eq_mul,mul_comm,mul_left_comm,mul_assoc] using h
  have hf : 0 < ((Nat.factorial (j+1):ℕ):ℝ) := by exact_mod_cast Nat.factorial_pos _
  have hh := Real.pow_div_factorial_le_exp (r*x) (mul_nonneg hr.le hx) (j+1)
  have hpow : x^(j+1) ≤ ((Nat.factorial (j+1):ℕ):ℝ)/r^(j+1)*Real.exp (r*x) := by
    rw [div_mul_eq_mul_div]
    apply (le_div_iff₀ (pow_pos hr _)).mpr
    rw [← show (r*x)^(j+1) = x^(j+1)*r^(j+1) by rw [mul_pow]; ring]
    exact (div_le_iff₀ hf).mp hh |>.trans_eq (mul_comm _ _)
  apply he.trans
  have hE := mul_le_mul_of_nonneg_right hpow (Real.exp_pos (A+r*x)).le
  apply hE.trans_eq
  rw [Real.exp_add,show Real.exp (2*r*x)=Real.exp (r*x)*Real.exp (r*x) by rw [← Real.exp_add]; congr 1; ring]
  ring


noncomputable def localLikelihood {p : V} (hp : p 1 = 0) :
    LocalLikelihood (ν:=law p) (ambientPoint p) clippedLog clippedGradient clippedHessian := by
  let r := Real.exp (p 0)/4
  have hr : 0 < r := by dsimp [r]; positivity
  have hcoord (q : V) (hq : q ∈ Metric.closedBall p r) (i : Fin 2) :
      |q i-p i| ≤ r := by
    have h := (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    simpa [dist_eq_norm,Real.norm_eq_abs] using h
  let Cj (j : ℕ) := ((Nat.factorial (j+1):ℕ):ℝ)/r^(j+1)*Real.exp (p 0+r)
  let C := Cj 0*‖A00‖+Cj 1*‖A01‖+Cj 2*‖A11‖
  refine { radius := r
           radius_pos := hr
           ball_subset := subset_univ _
           deriv_log := fun x q _ ↦ hasFDerivAt_logDensity q (max x 0)
           deriv_gradient := fun x q _ ↦ score_hasFDerivAt q (max x 0)
           continuous_hessian := fun x ↦ (hessian_param_continuous (max x 0)).continuousOn
           measurable_hessian := fun q _ ↦ (hessian_x_continuous q).measurable.comp (by fun_prop)
           envelope := fun x ↦ C*Real.exp (2*r*max x 0)
           integrable_envelope := ?_
           bound := ?_ }
  · apply ((tilt_integrable hp (R:=2*r) (by dsimp [r]; linarith [Real.exp_pos (p 0)])).const_mul C).congr
    filter_upwards [law_ae_pos p] with x hx
    simp [max_eq_left hx.le]
  · intro x q hq
    let y := max x 0
    have hy : 0 ≤ y := le_max_right _ _
    have hq0 := (abs_le.mp (hcoord q hq 0)).2
    have hq1 := (abs_le.mp (hcoord q hq 1)).2
    have hM (j : ℕ) : exposure q j y ≤ Cj j*Real.exp (2*r*y) :=
      exposure_envelope q j hy hr (by linarith) (by linarith [hp])
    change ‖hessian q y‖ ≤ C*Real.exp (2*r*y)
    apply (hessian_norm_bound q hy).trans
    have h0 := mul_le_mul_of_nonneg_right (hM 0) (norm_nonneg A00)
    have h1 := mul_le_mul_of_nonneg_right (hM 1) (norm_nonneg A01)
    have h2 := mul_le_mul_of_nonneg_right (hM 2) (norm_nonneg A11)
    dsimp [C]
    nlinarith only [h0,h1,h2]


theorem ambient_concave {x : ℝ} (hx : 0 ≤ x) :
    ConcaveOn ℝ univ (logDensity x) := by
  refine ⟨convex_univ,?_⟩
  intro q hq r hr a b ha hb hab
  let F (t : ℝ) := Real.exp (q 0+q 1*t)
  let G (t : ℝ) := Real.exp (r 0+r 1*t)
  let H (t : ℝ) := Real.exp ((a • q+b • r) 0+(a • q+b • r) 1*t)
  have hF : IntervalIntegrable F volume 0 x := (by unfold F; fun_prop : Continuous F).intervalIntegrable _ _
  have hG : IntervalIntegrable G volume 0 x := (by unfold G; fun_prop : Continuous G).intervalIntegrable _ _
  have hH : IntervalIntegrable H volume 0 x := (by unfold H; fun_prop : Continuous H).intervalIntegrable _ _
  have hpt (t : ℝ) : H t ≤ a*F t+b*G t := by
    have hh := convexOn_exp.2 (mem_univ (q 0+q 1*t)) (mem_univ (r 0+r 1*t)) ha hb hab
    simp only [smul_eq_mul] at hh
    change Real.exp (a*q 0+b*r 0+(a*q 1+b*r 1)*t) ≤ _
    convert hh using 1 <;> ring
  have hint := intervalIntegral.integral_mono_on hx hH ((hF.const_mul a).add (hG.const_mul b))
    (fun t _ ↦ hpt t)
  rw [intervalIntegral.integral_add (hF.const_mul a) (hG.const_mul b),
    intervalIntegral.integral_const_mul,intervalIntegral.integral_const_mul] at hint
  change a*(q 0+q 1*x-∫ t in (0:ℝ)..x,F t)+b*(r 0+r 1*x-∫ t in (0:ℝ)..x,G t) ≤
    (a*q 0+b*r 0)+(a*q 1+b*r 1)*x-∫ t in (0:ℝ)..x,H t
  linarith


theorem ambient_clipped_concave (x : ℝ) : ConcaveOn ℝ univ (clippedLog x) :=
  ambient_concave (le_max_right x 0)

theorem logDensity_formula_nonzero {p : V} (hp : p 1 ≠ 0) (x : ℝ) :
    logDensity x p = p 0+p 1*x-Real.exp (p 0)*(Real.exp (p 1*x)-1)/p 1 := by
  have h := UnivariateML.Gompertz.integrated_eq (fun _ : Fin 1 ↦ x) (b:=p 1) hp
  simp [UnivariateML.Gompertz.integrated,UnivariateML.Gompertz.moment] at h
  unfold logDensity
  simp_rw [Real.exp_add,intervalIntegral.integral_const_mul]
  rw [h]
  ring

theorem joint_measurable : Measurable (fun z : ℝ × V ↦ clippedLog z.1 z.2) := by
  have he : (fun z : ℝ × V ↦ clippedLog z.1 z.2) =
      fun z ↦ if z.2 1 = 0 then z.2 0-Real.exp (z.2 0)*max z.1 0
        else z.2 0+z.2 1*max z.1 0-Real.exp (z.2 0)*(Real.exp (z.2 1*max z.1 0)-1)/z.2 1 := by
    funext z
    by_cases h : z.2 1=0
    · simp [clippedLog,h,logDensity_zero h]
    · simp [clippedLog,h,logDensity_formula_nonzero h]
  rw [he]
  have hc (i : Fin 2) : Measurable (fun z : ℝ × V ↦ z.2 i) :=
    ((PiLp.continuous_apply 2 _ i).comp continuous_snd).measurable
  exact Measurable.ite (measurableSet_eq_fun (hc 1) measurable_const) (by fun_prop) (by fun_prop)

end Asymptotics.GompertzBoundary
end
