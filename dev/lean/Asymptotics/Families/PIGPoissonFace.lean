module

public import Asymptotics.Families.PIGRegular
public import Asymptotics.Face.NBinomUnconditional
public import Asymptotics.Families.FaceHessianCommon
import all UnivariateML.Family.Discrete3PIG
import all UnivariateML.Family.Base8CMP
import all Asymptotics.Families.PIGRegular
import all Asymptotics.Face.NBinomUnconditional
import Mathlib.Algebra.Polynomial.Eval.Degree
import Mathlib.Analysis.Calculus.ContDiff.Deriv
import Mathlib.Analysis.Calculus.Deriv.Inv

set_option linter.style.header false

/-! # Poisson-inverse-Gaussian at the Poisson seam

The coordinates are d = -log p(0) and u = p(1)/p(0). The
positive-shape chart is d/2 < u < d; the Poisson seam is u=d.
-/
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Polynomial
open scoped ENNReal NNReal InnerProductSpace Polynomial Matrix
open UnivariateML.Discrete3PIG

open scoped ContDiff

namespace Asymptotics.PIGBesselFace

noncomputable section

def Q (k : ℕ) : ℝ[X] := besselPolynomial (max k 1)
def c (k : ℕ) : ℝ := (k:ℝ)*((k:ℝ)-1)/2

theorem c_nonneg (k : ℕ) : 0≤c k := by
  unfold c
  rcases Nat.eq_zero_or_pos k with rfl|hk
  · norm_num
  · exact div_nonneg (mul_nonneg (Nat.cast_nonneg _) (sub_nonneg.mpr (by exact_mod_cast hk))) (by norm_num)

theorem kmax_c (k : ℕ) : c (max k 1)=c k := by
  rcases Nat.eq_zero_or_pos k with rfl|hk
  · norm_num [c]
  · rw [max_eq_left hk]

theorem Q_zero (k : ℕ) : (Q k).eval 0=1 := by
  rw [Q,← Polynomial.coeff_zero_eq_eval_zero,coeff_besselPolynomial (by omega),besselCoeff]

theorem Q_deriv_zero (k : ℕ) : (Q k).derivative.eval 0=c k := by
  rw [Q,← Polynomial.coeff_zero_eq_eval_zero,coeff_derivative,coeff_besselPolynomial (by omega)]
  norm_num only [Nat.cast_zero,zero_add,mul_one]
  simpa [besselCoeff,c] using kmax_c k

theorem Q_second_zero (k : ℕ) : (Q k).derivative.derivative.eval 0=c k*(c k-1) := by
  rw [Q,← Polynomial.coeff_zero_eq_eval_zero,coeff_derivative,coeff_derivative,coeff_besselPolynomial (by omega)]
  norm_num [besselCoeff]
  have h := kmax_c k
  rw [← h]
  unfold c
  push_cast
  ring

theorem Q_pos (k : ℕ) {t : ℝ} (ht : 0≤t) : 0<(Q k).eval t :=
  bessel_eval_pos (by omega) ht

theorem Q_coeff_nonneg (k j : ℕ) : 0≤(Q k).coeff j := by
  rw [Q,coeff_besselPolynomial (by omega)]
  by_cases h : j<max k 1
  · exact (besselCoeff_pos h).le
  · rw [besselCoeff_zero_of_le (by omega) (by omega)]

theorem Q_coeff_deriv_bound (k j : ℕ) :
    (Q k).derivative.coeff j≤c k*(Q k).coeff j := by
  rw [Q,coeff_derivative,coeff_besselPolynomial (by omega),coeff_besselPolynomial (by omega)]
  have hj : 0<(j:ℝ)+1 := by positivity
  have hc := Q_coeff_nonneg k j
  rw [Q,coeff_besselPolynomial (by omega)] at hc
  rw [besselCoeff]
  have he : (((((max k 1:ℕ):ℝ)*(((max k 1:ℕ):ℝ)-1)-(j:ℝ)*((j:ℝ)+1))/(2*((j:ℝ)+1)))*besselCoeff (max k 1) j)*((j:ℝ)+1) =
      ((((max k 1:ℕ):ℝ)*(((max k 1:ℕ):ℝ)-1)-(j:ℝ)*((j:ℝ)+1))/2)*besselCoeff (max k 1) j := by
    field_simp
  rw [he,← kmax_c k]
  apply mul_le_mul_of_nonneg_right _ hc
  unfold c
  nlinarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) j) (show 0≤(j:ℝ)+1 by positivity)]

private theorem eval_le_of_coeff {A B : ℝ[X]} (h : ∀ j, A.coeff j≤B.coeff j)
    {t : ℝ} (ht : 0≤t) : A.eval t≤B.eval t := by
  let n := max A.natDegree B.natDegree+1
  rw [A.eval_eq_sum_range' (n:=n) (by dsimp [n]; omega),
    B.eval_eq_sum_range' (n:=n) (by dsimp [n]; omega)]
  exact Finset.sum_le_sum fun j _ ↦ mul_le_mul_of_nonneg_right (h j) (pow_nonneg ht _)

theorem Q_deriv_bounds (k : ℕ) {t : ℝ} (ht : 0≤t) :
    0≤(Q k).derivative.eval t ∧ (Q k).derivative.eval t≤c k*(Q k).eval t := by
  constructor
  · have h := eval_le_of_coeff (A:=0) (B:=(Q k).derivative) (fun j ↦ by
      simp only [coeff_zero,coeff_derivative]
      exact mul_nonneg (Q_coeff_nonneg k _) (by positivity)) ht
    simpa using h
  · have h := eval_le_of_coeff (A:=(Q k).derivative) (B:=C (c k)*Q k) (fun j ↦ by
      rw [coeff_C_mul]
      exact Q_coeff_deriv_bound k j) ht
    simpa using h

theorem Q_second_bounds (k : ℕ) {t : ℝ} (ht : 0≤t) :
    0≤(Q k).derivative.derivative.eval t ∧ (Q k).derivative.derivative.eval t≤(c k)^2*(Q k).eval t := by
  constructor
  · have h := eval_le_of_coeff (A:=0) (B:=(Q k).derivative.derivative) (fun j ↦ by
      simp only [coeff_zero,coeff_derivative]
      exact mul_nonneg (mul_nonneg (Q_coeff_nonneg k _) (by positivity)) (by positivity)) ht
    simpa using h
  · have h := eval_le_of_coeff (A:=(Q k).derivative.derivative) (B:=C (c k^2)*Q k) (fun j ↦ by
      rw [coeff_C_mul,coeff_derivative]
      calc
        _ ≤ c k*((Q k).coeff (j+1))*((j:ℝ)+1) := mul_le_mul_of_nonneg_right (Q_coeff_deriv_bound k (j+1)) (by positivity)
        _ = c k*(Q k).derivative.coeff j := by rw [coeff_derivative]; ring
        _ ≤ c k*(c k*(Q k).coeff j) := mul_le_mul_of_nonneg_left (Q_coeff_deriv_bound k j) (c_nonneg k)
        _ = _ := by ring) ht
    simpa using h

/-- C² extension on the negative side: only the seam Taylor polynomial
is continued, not the physical count density. -/
def L (k : ℕ) (t : ℝ) : ℝ :=
  if 0≤t then Real.log ((Q k).eval t) else c k*t-c k*t^2/2
def D (k : ℕ) (t : ℝ) : ℝ :=
  if 0≤t then (Q k).derivative.eval t/(Q k).eval t else c k-c k*t
def H (k : ℕ) (t : ℝ) : ℝ :=
  if 0≤t then (Q k).derivative.derivative.eval t/(Q k).eval t-
    ((Q k).derivative.eval t/(Q k).eval t)^2 else -c k

theorem L_zero (k : ℕ) : L k 0=0 := by simp [L,Q_zero]
theorem D_zero (k : ℕ) : D k 0=c k := by simp [D,Q_zero,Q_deriv_zero]
theorem H_zero (k : ℕ) : H k 0= -c k := by
  simp [H,Q_zero,Q_deriv_zero,Q_second_zero]
  ring

theorem L_deriv_right (k : ℕ) {t : ℝ} (ht : 0≤t) :
    HasDerivAt (fun t ↦ Real.log ((Q k).eval t)) (D k t) t := by
  simp only [D,if_pos ht]
  exact ((Q k).hasDerivAt t).log (Q_pos k ht).ne'

theorem D_deriv_right (k : ℕ) {t : ℝ} (ht : 0≤t) :
    HasDerivAt (fun t ↦ (Q k).derivative.eval t/(Q k).eval t) (H k t) t := by
  simp only [H,if_pos ht]
  convert ((Q k).derivative.hasDerivAt t).div ((Q k).hasDerivAt t) (Q_pos k ht).ne' using 1
  field_simp [(Q_pos k ht).ne']

theorem L_deriv (k : ℕ) (t : ℝ) : HasDerivAt (L k) (D k t) t := by
  rcases lt_trichotomy t 0 with ht|rfl|ht
  · have h : HasDerivAt (fun t ↦ c k*t-c k*t^2/2) (c k-c k*t) t := by
      convert ((hasDerivAt_id t).const_mul (c k)).sub
        (((hasDerivAt_pow 2 t).const_mul (c k)).div_const 2) using 1 <;> first | rfl | (funext x; simp; ring) | ring
    rw [D,if_neg (not_le.mpr ht)]
    apply h.congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds ht] with u hu
    rw [L,if_neg (not_le.mpr hu)]
  · have hR := (L_deriv_right k (t:=0) le_rfl).hasDerivWithinAt (s:=Ici 0)
    have hR' : HasDerivWithinAt (L k) (D k 0) (Ici 0) 0 := by
      apply hR.congr
      · intro x hx; rw [L,if_pos (show 0≤x from hx)]
      · simp [L,Q_zero]
    have hL : HasDerivAt (fun t ↦ c k*t-c k*t^2/2) (D k 0) 0 := by
      rw [D_zero]
      convert ((hasDerivAt_id (0:ℝ)).const_mul (c k)).sub
        (((hasDerivAt_pow 2 (0:ℝ)).const_mul (c k)).div_const 2) using 1 <;> first | rfl | (funext x; simp; ring) | ring
    have hL' : HasDerivWithinAt (L k) (D k 0) (Iic 0) 0 := by
      apply hL.hasDerivWithinAt.congr
      · intro x hx
        rcases lt_or_eq_of_le hx with hx|rfl
        · rw [L,if_neg (not_le.mpr hx)]
        · simp [L_zero]
      · simp [L_zero]
    have h := hR'.union hL'
    rwa [Ici_union_Iic,hasDerivWithinAt_univ] at h
  · apply (L_deriv_right k ht.le).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds ht] with u hu
    rw [L,if_pos hu.le]

theorem D_deriv (k : ℕ) (t : ℝ) : HasDerivAt (D k) (H k t) t := by
  rcases lt_trichotomy t 0 with ht|rfl|ht
  · have h : HasDerivAt (fun t ↦ c k-c k*t) (-c k) t := by
      simpa using ((hasDerivAt_id t).const_mul (c k)).const_sub (c k)
    rw [H,if_neg (not_le.mpr ht)]
    apply h.congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds ht] with u hu
    rw [D,if_neg (not_le.mpr hu)]
  · have hR := (D_deriv_right k (t:=0) le_rfl).hasDerivWithinAt (s:=Ici 0)
    have hR' : HasDerivWithinAt (D k) (H k 0) (Ici 0) 0 := by
      apply hR.congr
      · intro x hx; rw [D,if_pos (show 0≤x from hx)]
      · simp [D]
    have hL : HasDerivAt (fun t ↦ c k-c k*t) (H k 0) 0 := by
      rw [H_zero]
      simpa using ((hasDerivAt_id (0:ℝ)).const_mul (c k)).const_sub (c k)
    have hL' : HasDerivWithinAt (D k) (H k 0) (Iic 0) 0 := by
      apply hL.hasDerivWithinAt.congr
      · intro x hx
        rcases lt_or_eq_of_le hx with hx|rfl
        · rw [D,if_neg (not_le.mpr hx)]
        · simp [D_zero]
      · simp [D_zero]
    have h := hR'.union hL'
    rwa [Ici_union_Iic,hasDerivWithinAt_univ] at h
  · apply (D_deriv_right k ht.le).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds ht] with u hu
    rw [D,if_pos hu.le]

theorem H_continuous (k : ℕ) : Continuous (H k) := by
  apply continuous_iff_continuousAt.mpr
  intro t
  rcases lt_trichotomy t 0 with ht|rfl|ht
  · exact continuousAt_const.congr (by
      filter_upwards [Iio_mem_nhds ht] with u hu
      rw [H,if_neg (not_le.mpr hu)])
  · -- Both expressions have the same value at zero.
    have hR : ContinuousAt (fun t ↦ (Q k).derivative.derivative.eval t/(Q k).eval t-
      ((Q k).derivative.eval t/(Q k).eval t)^2) 0 := by
      have h1 : ContinuousAt (fun t ↦ (Q k).eval t) 0 := (Q k).continuous.continuousAt
      exact (((Q k).derivative.derivative.continuous.continuousAt.div h1 (by rw [Q_zero]; norm_num))).sub
        (((Q k).derivative.continuous.continuousAt.div h1 (by rw [Q_zero]; norm_num)).pow 2)
    have hR' : ContinuousWithinAt (H k) (Ici 0) 0 :=
      hR.continuousWithinAt.congr (fun x hx ↦ by rw [H,if_pos (show 0≤x from hx)]) (by simp [H])
    have hL' : ContinuousWithinAt (H k) (Iic 0) 0 :=
      continuousWithinAt_const.congr (fun x hx ↦ by
        rcases lt_or_eq_of_le hx with hx|rfl
        · rw [H,if_neg (not_le.mpr hx)]
        · exact H_zero k) (H_zero k)
    have h := hR'.union hL'
    rwa [Ici_union_Iic,continuousWithinAt_univ] at h
  · have hR : ContinuousAt (fun t ↦ (Q k).derivative.derivative.eval t/(Q k).eval t-
      ((Q k).derivative.eval t/(Q k).eval t)^2) t := by
      have h1 : ContinuousAt (fun t ↦ (Q k).eval t) t := (Q k).continuous.continuousAt
      exact (((Q k).derivative.derivative.continuous.continuousAt.div h1 (Q_pos k ht.le).ne')).sub
        (((Q k).derivative.continuous.continuousAt.div h1 (Q_pos k ht.le).ne').pow 2)
    exact hR.congr (by
      filter_upwards [Ioi_mem_nhds ht] with u hu
      rw [H,if_pos hu.le])

theorem L_contDiff (k : ℕ) : ContDiff ℝ 2 (L k) := by
  rw [show (2:ℕ∞ω)=1+1 by norm_num,contDiff_succ_iff_deriv]
  refine ⟨fun t ↦ (L_deriv k t).differentiableAt,by simp,?_⟩
  rw [show deriv (L k)=D k from funext fun t ↦ (L_deriv k t).deriv]
  apply contDiff_one_iff_deriv.mpr
  exact ⟨fun t ↦ (D_deriv k t).differentiableAt,
    (H_continuous k).congr fun t ↦ (D_deriv k t).deriv.symm⟩

theorem DH_bound (k : ℕ) {B t : ℝ} (hB : 0≤B) (ht : |t|≤B) :
    |D k t|≤c k*(1+B) ∧ |H k t|≤2*c k^2+c k := by
  by_cases h : 0≤t
  · have hQ := Q_pos k h
    have hD : 0≤(Q k).derivative.eval t/(Q k).eval t ∧
        (Q k).derivative.eval t/(Q k).eval t≤c k :=
      ⟨div_nonneg (Q_deriv_bounds k h).1 hQ.le,
        (div_le_iff₀ hQ).mpr (Q_deriv_bounds k h).2⟩
    have hH : 0≤(Q k).derivative.derivative.eval t/(Q k).eval t ∧
        (Q k).derivative.derivative.eval t/(Q k).eval t≤c k^2 :=
      ⟨div_nonneg (Q_second_bounds k h).1 hQ.le,
        (div_le_iff₀ hQ).mpr (Q_second_bounds k h).2⟩
    rw [D,if_pos h,H,if_pos h,abs_of_nonneg hD.1]
    refine ⟨hD.2.trans (by nlinarith [c_nonneg k,mul_nonneg (c_nonneg k) hB]),?_⟩
    rw [abs_le]
    have hh := pow_le_pow_left₀ hD.1 hD.2 2
    constructor <;> nlinarith [c_nonneg k,sq_nonneg ((Q k).derivative.eval t/(Q k).eval t)]
  · rw [D,if_neg h,H,if_neg h,abs_neg,abs_of_nonneg (c_nonneg k)]
    rw [abs_le] at ht
    rw [abs_le]
    refine ⟨⟨?_,?_⟩,by nlinarith [sq_nonneg (c k)]⟩
    · nlinarith [mul_nonneg (c_nonneg k) (show 0≤1-t by linarith)]
    · nlinarith [mul_nonneg (c_nonneg k) (show 0≤B+t by linarith)]

end
end Asymptotics.PIGBesselFace

namespace Asymptotics.PIGPoissonFace

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

def domain : Set V := {p | 0<p 0 ∧ p 0/2<p 1 ∧ p 1≤p 0}
def arg (p : V) : ℝ := 2*(p 0-p 1)/(p 0)^2
def Q (k : ℕ) : ℝ[X] := besselPolynomial (max k 1)
def truth (μ : ℝ) : V := !₂[μ,μ]
def physical (p : V) : V := !₂[p 1/(1-p 0*arg p),p 1/arg p]
def mass (p : V) (k : ℕ) : ℝ :=
  Real.exp (-p 0)*(p 1)^k*(Q k).eval (arg p)/(k.factorial:ℝ)
def logDensity (k : ℕ) (p : V) : ℝ := Real.log (mass p k)

theorem truth_mem {μ : ℝ} (hμ : 0<μ) : truth μ∈domain := by
  change 0<μ ∧ μ/2<μ ∧ μ≤μ
  exact ⟨hμ,by linarith,le_rfl⟩

theorem unit_pos {p : V} (hp : p∈domain) : 0<p 1 := by linarith [hp.1,hp.2.1]
theorem arg_nonneg {p : V} (hp : p∈domain) : 0≤arg p :=
  div_nonneg (mul_nonneg (by norm_num) (sub_nonneg.mpr hp.2.2)) (sq_nonneg _)
theorem arg_pos {p : V} (hp : p∈domain) (h : p 1<p 0) : 0<arg p :=
  div_pos (mul_pos (by norm_num) (sub_pos.mpr h)) (sq_pos_of_pos hp.1)
theorem arg_mul_lt_one {p : V} (hp : p∈domain) : p 0*arg p<1 := by
  unfold arg
  rw [← mul_div_assoc]
  apply (div_lt_iff₀ (sq_pos_of_pos hp.1)).mpr
  nlinarith [mul_pos hp.1 (sub_pos.mpr hp.2.1)]


theorem physical_mem {p : V} (hp : p∈domain) (h : p 1<p 0) :
    physical p∈PIGRegular.domain := by
  exact ⟨div_pos (unit_pos hp) (sub_pos.mpr (arg_mul_lt_one hp)),
    div_pos (unit_pos hp) (arg_pos hp h)⟩

theorem physical_t {p : V} (hp : p∈domain) (h : p 1<p 0) :
    PIGRegular.t (physical p)=1/arg p-p 0 := by
  unfold PIGRegular.t physical
  change (p 1/arg p)/(p 1/(1-p 0*arg p))=1/arg p-p 0
  field_simp [(unit_pos hp).ne',(arg_pos hp h).ne',(sub_pos.mpr (arg_mul_lt_one hp)).ne']

theorem physical_z {p : V} (hp : p∈domain) (h : p 1<p 0) :
    PIGRegular.z (physical p)=1/arg p := by
  have hs := PIGRegular.z_sq (physical_mem hp h)
  rw [physical_t hp h] at hs
  change (PIGRegular.z (physical p))^2=(1/arg p-p 0)^2+2*(p 1/arg p) at hs
  have harg : arg p*(p 0)^2=2*(p 0-p 1) := by
    unfold arg
    field_simp [hp.1.ne']
  have ht := arg_pos hp h
  have he : (1/arg p-p 0)^2+2*(p 1/arg p)=(1/arg p)^2 := by
    field_simp [ht.ne']
    nlinarith [congrArg (fun x : ℝ ↦ x*arg p) harg]
  rw [he] at hs
  exact sq_eq_sq₀ (PIGRegular.z_pos (physical_mem hp h)).le (by positivity) |>.mp hs

theorem physical_mass {p : V} (hp : p∈domain) (h : p 1<p 0) (k : ℕ) :
    PIGRegular.mass (physical p) k=mass p k := by
  unfold PIGRegular.mass PIGRegular.FderivTerm PIGRegular.F
  change Real.exp (PIGRegular.t (physical p)-PIGRegular.z (physical p))*
    ((physical p) 1/PIGRegular.z (physical p))^k*
    (Q k).eval (1/PIGRegular.z (physical p))/(k.factorial:ℝ)=_
  rw [physical_t hp h,physical_z hp h]
  have he : 1/arg p-p 0-1/arg p = -p 0 := by ring
  rw [he,show physical p 1=p 1/arg p from rfl]
  have hh : p 1/arg p/(1/arg p)=p 1 := by field_simp [(arg_pos hp h).ne']
  rw [hh]
  simp [mass]

theorem Q_zero (k : ℕ) : (Q k).eval 0=1 := by
  rw [Q,← Polynomial.coeff_zero_eq_eval_zero,coeff_besselPolynomial (by omega),besselCoeff]

theorem Q_pos (k : ℕ) {t : ℝ} (ht : 0≤t) : 0<(Q k).eval t :=
  bessel_eval_pos (by omega) ht

theorem mass_pos {p : V} (hp : p∈domain) (k : ℕ) : 0<mass p k := by
  unfold mass
  exact div_pos (mul_pos (mul_pos (Real.exp_pos _) (pow_pos (unit_pos hp) _)) (Q_pos _ (arg_nonneg hp))) (by positivity)

theorem mass_face {p : V} (h : p 1=p 0) (k : ℕ) :
    mass p k=Real.exp (-p 0)*(p 0)^k/(k.factorial:ℝ) := by
  have hz : arg p=0 := by simp [arg,h]
  simp [mass,h,hz,Q_zero]

theorem mass_normalized {p : V} (hp : p∈domain) : HasSum (mass p) 1 := by
  rcases hp.2.2.lt_or_eq with h|h
  · rw [← funext (physical_mass hp h)]
    exact PIGRegular.mass_normalized (physical_mem hp h)
  · rw [funext (mass_face h)]
    exact hasSum_one_poissonMeasure (⟨p 0,hp.1.le⟩ : ℝ≥0)

theorem exp_logDensity {p : V} (hp : p∈domain) (k : ℕ) :
    Real.exp (logDensity k p)=mass p k :=
  Real.exp_log (mass_pos hp k)

theorem logDensity_formula {p : V} (hp : p∈domain) (k : ℕ) :
    logDensity k p= -p 0+(k:ℝ)*Real.log (p 1)+Real.log ((Q k).eval (arg p))-
      Real.log (k.factorial:ℝ) := by
  unfold logDensity mass
  have hu := unit_pos hp
  have hQ := Q_pos k (arg_nonneg hp)
  rw [Real.log_div (mul_ne_zero (mul_ne_zero (Real.exp_ne_zero _) (pow_ne_zero _ hu.ne')) hQ.ne') (by positivity),
    Real.log_mul (mul_ne_zero (Real.exp_ne_zero _) (pow_ne_zero _ hu.ne')) hQ.ne',
    Real.log_mul (Real.exp_ne_zero _) (pow_ne_zero _ hu.ne'),Real.log_exp,Real.log_pow]

def firstMasses (p : V) : ℝ×ℝ := (mass p 0,mass p 1)
def recover (q : ℝ×ℝ) : V := !₂[-Real.log q.1,q.2/q.1]

theorem mass_zero (p : V) : mass p 0=Real.exp (-p 0) := by
  simp [mass,Q,besselPolynomial_one]

theorem mass_one (p : V) : mass p 1=Real.exp (-p 0)*p 1 := by
  simp [mass,Q,besselPolynomial_one]

theorem recover_mass (p : V) : recover (firstMasses p)=p := by
  ext i
  fin_cases i
  · change -Real.log (mass p 0)=p 0
    rw [mass_zero,Real.log_exp,neg_neg]
  · change mass p 1/mass p 0=p 1
    rw [mass_one,mass_zero]
    field_simp [Real.exp_ne_zero]

theorem recover_continuousAt (p : V) : ContinuousAt recover (firstMasses p) := by
  have h0 : (firstMasses p).1≠0 := by simp [firstMasses,mass_zero,Real.exp_ne_zero]
  unfold recover
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  · exact (continuous_fst.continuousAt.log h0).neg
  · exact continuous_snd.continuousAt.div continuous_fst.continuousAt h0

theorem mass_separation (p : V) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ q : V, ε≤dist q p → ∃ j∈Finset.range 2, δ≤|mass q j-mass p j| := by
  obtain ⟨δ,hδ,h⟩ := Metric.continuousAt_iff.mp (recover_continuousAt p) ε hε
  refine ⟨δ,hδ,fun q hdist ↦ ?_⟩
  by_contra! hn
  have hh : dist (firstMasses q) (firstMasses p)<δ := by
    simp only [firstMasses,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨hn 0 (by decide),hn 1 (by decide)⟩
  exact (not_lt_of_ge hdist) (by simpa only [recover_mass] using h hh)

def truthLaw (μ : ℝ) (hμ : 0<μ) : Measure ℕ := poissonMeasure (Real.toNNReal μ)
instance (μ : ℝ) (hμ : 0<μ) : IsProbabilityMeasure (truthLaw μ hμ) := by
  unfold truthLaw
  infer_instance

theorem truth_singleton {μ : ℝ} (hμ : 0<μ) (k : ℕ) :
    (truthLaw μ hμ).real {k}=mass (truth μ) k := by
  rw [truthLaw,poissonMeasure_real_singleton,Real.coe_toNNReal _ hμ.le,mass_face (by rfl)]
  rfl

theorem truth_log_integrable {μ : ℝ} (hμ : 0<μ) :
    Integrable (fun k ↦ logDensity k (truth μ)) (truthLaw μ hμ) := by
  have h1 : Integrable (fun k : ℕ ↦ (k:ℝ)) (truthLaw μ hμ) := by
    simpa [truthLaw] using Face.NBinom.integrable_power (Real.toNNReal μ) 1
  have h2 : Integrable (fun k : ℕ ↦ (k:ℝ)^2) (truthLaw μ hμ) :=
    Face.NBinom.integrable_power (Real.toNNReal μ) 2
  have hlog : Integrable (fun k : ℕ ↦ Real.log (k.factorial:ℝ)) (truthLaw μ hμ) := by
    refine h2.mono' Measurable.of_discrete.aestronglyMeasurable ?_
    filter_upwards with k
    have hb := UnivariateML.Base8CMP.logFactorial_bounds k
    change ‖UnivariateML.CMP.logFactorial k‖≤_
    rw [Real.norm_of_nonneg hb.1]
    exact hb.2
  refine ((integrable_const (-μ)).add (h1.mul_const (Real.log μ))).sub hlog |>.congr ?_
  exact ae_of_all _ fun k ↦ by
    change -μ+(k:ℝ)*Real.log μ-Real.log (k.factorial:ℝ)=logDensity k (truth μ)
    rw [logDensity_formula (truth_mem hμ)]
    change -μ+(k:ℝ)*Real.log μ-Real.log (k.factorial:ℝ)=
      -μ+(k:ℝ)*Real.log μ+Real.log ((Q k).eval (arg (truth μ)))-Real.log (k.factorial:ℝ)
    have he : arg (truth μ)=0 := by simp [arg,truth]
    rw [he,Q_zero,Real.log_one,add_zero]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem excludes_away {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (truthLaw μ hμ))
    {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s logDensity (truth μ))
      {q | q∈domain ∧ ε≤dist q (truth μ)} δ := by
  obtain ⟨d,hd,h⟩ := mass_separation (truth μ) hε
  apply DiscreteCommon.excludes_of_count_law s
    (fun q hq ↦ by rw [show DiscreteCommon.mass logDensity q = mass q from funext (exp_logDensity hq)]; exact mass_normalized hq)
    (truth_mem hμ) (truth_log_integrable hμ)
    (fun k ↦ by rw [DiscreteCommon.mass,exp_logDensity (truth_mem hμ),truth_singleton hμ])
    (Finset.range 2) hd
  intro q hq
  obtain ⟨j,hj,hj'⟩ := h q hq.2
  exact ⟨hq.1,j,hj,by simpa only [DiscreteCommon.mass,exp_logDensity hq.1,exp_logDensity (truth_mem hμ)] using hj'⟩

/-- No escape outside the two-mass chart can approach a positive
Poisson truth's first two cells. -/
theorem consistent {μ : ℝ} (hμ : 0<μ) {D : Set V} (hD : D⊆domain)
    (ht : truth μ∈D) (s : IIDSample P (truthLaw μ hμ)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    Consistent P m.estimate (truth μ) := by
  apply consistent_of_positive_excludes m (domain:=D) (K:=D) (truth:=truth μ)
    (C:=meanGap s logDensity (truth μ)) (slack:=fun _ _ ↦ 0)
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,h⟩ := excludes_away hμ s hε
    exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hD hq.1,hq.2⟩) le_rfl⟩
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 ht) (by positivity))⟩

def chart (q : V) : V := !₂[PIGRegular.z q-PIGRegular.t q,q 1/PIGRegular.z q]

theorem chart_mem {q : V} (hq : q∈PIGRegular.domain) :
    chart q∈domain ∧ chart q 1<chart q 0 := by
  have hz := PIGRegular.z_pos hq
  have ht := PIGRegular.t_pos hq
  have hs := PIGRegular.z_sq hq
  have hd : 0<PIGRegular.z q-PIGRegular.t q := by
    by_contra! h
    nlinarith [mul_nonneg (sub_nonneg.mpr (show PIGRegular.z q≤PIGRegular.t q by linarith)) (add_nonneg hz.le ht.le),hq.2]
  have hu : q 1/PIGRegular.z q=(PIGRegular.z q-PIGRegular.t q)-
      (PIGRegular.z q-PIGRegular.t q)^2/(2*PIGRegular.z q) := by
    field_simp [hz.ne']
    nlinarith
  change (0<PIGRegular.z q-PIGRegular.t q ∧
    (PIGRegular.z q-PIGRegular.t q)/2<q 1/PIGRegular.z q ∧
      q 1/PIGRegular.z q≤PIGRegular.z q-PIGRegular.t q) ∧
      q 1/PIGRegular.z q<PIGRegular.z q-PIGRegular.t q
  have hlt : q 1/PIGRegular.z q<PIGRegular.z q-PIGRegular.t q := by
    rw [hu]
    linarith [div_pos (sq_pos_of_pos hd) (show 0<2*PIGRegular.z q by positivity)]
  refine ⟨⟨hd,?_,hlt.le⟩,hlt⟩
  rw [hu]
  have hh : (PIGRegular.z q-PIGRegular.t q)^2/(2*PIGRegular.z q)<
      (PIGRegular.z q-PIGRegular.t q)/2 := by
    apply (div_lt_iff₀ (by positivity)).mpr
    nlinarith [mul_pos hd ht]
  linarith

theorem chart_arg {q : V} (hq : q∈PIGRegular.domain) : arg (chart q)=1/PIGRegular.z q := by
  have hz := PIGRegular.z_pos hq
  have h := PIGRegular.z_recover hq
  unfold arg chart
  change 2*(PIGRegular.z q-PIGRegular.t q-q 1/PIGRegular.z q)/(PIGRegular.z q-PIGRegular.t q)^2=1/PIGRegular.z q
  have hd : PIGRegular.z q-PIGRegular.t q≠0 := (chart_mem hq).1.1.ne'
  have hs := PIGRegular.z_sq hq
  field_simp [hz.ne',hd]
  nlinarith

theorem physical_chart {q : V} (hq : q∈PIGRegular.domain) : physical (chart q)=q := by
  have hz := PIGRegular.z_pos hq
  have ht := PIGRegular.t_pos hq
  ext i
  fin_cases i
  · change (q 1/PIGRegular.z q)/(1-(PIGRegular.z q-PIGRegular.t q)*arg (chart q))=q 0
    rw [chart_arg hq]
    have he : 1-(PIGRegular.z q-PIGRegular.t q)*(1/PIGRegular.z q)=PIGRegular.t q/PIGRegular.z q := by field_simp <;> ring
    rw [he]
    unfold PIGRegular.t
    field_simp [hz.ne',hq.1.ne',hq.2.ne']
  · change (q 1/PIGRegular.z q)/arg (chart q)=q 1
    rw [chart_arg hq]
    field_simp [hz.ne']

open PIGRegular (scalarGrad hess grad_deriv grad_contDiff hess_deriv hess_continuous)

def A (p : V) : ℝ := -p 0
def B (p : V) : ℝ := Real.log (p 1)
def extLog (k : ℕ) (p : V) : ℝ :=
  A p+(k:ℝ)*B p+PIGBesselFace.L k (arg p)-Real.log (k.factorial:ℝ)

theorem extLog_eq {p : V} (hp : p∈domain) (k : ℕ) : extLog k p=logDensity k p := by
  rw [logDensity_formula hp]
  unfold extLog A B PIGBesselFace.L
  rw [if_pos (arg_nonneg hp)]
  rfl

theorem scalar_contDiff : ContDiffOn ℝ 2 A PIGRegular.domain ∧
    ContDiffOn ℝ 2 B PIGRegular.domain ∧ ContDiffOn ℝ 2 arg PIGRegular.domain := by
  let pr := PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
  have h0 : ContDiffOn ℝ 2 (fun p : V ↦ p 0) PIGRegular.domain := (pr 0).contDiff.contDiffOn
  have h1 : ContDiffOn ℝ 2 (fun p : V ↦ p 1) PIGRegular.domain := (pr 1).contDiff.contDiffOn
  refine ⟨h0.neg,h1.log (fun p hp ↦ hp.2.ne'),?_⟩
  unfold arg
  exact ((contDiffOn_const (c:=(2:ℝ))).mul (h0.sub h1)).div (h0.pow 2) (fun p hp ↦ pow_ne_zero _ hp.1.ne')

def gradient (k : ℕ) (p : V) : V :=
  scalarGrad A p+(k:ℝ) • scalarGrad B p+PIGBesselFace.D k (arg p) • scalarGrad arg p

def hessian (k : ℕ) (p : V) : V →L[ℝ] V :=
  hess A p+(k:ℝ) • hess B p+PIGBesselFace.D k (arg p) • hess arg p+
    (PIGBesselFace.H k (arg p) • innerSL ℝ (scalarGrad arg p)).smulRight (scalarGrad arg p)

theorem extLog_deriv {p : V} (hp : p∈PIGRegular.domain) (k : ℕ) :
    HasFDerivAt (extLog k) (innerSL ℝ (gradient k p)) p := by
  obtain ⟨ha,hb,hc⟩ := scalar_contDiff
  have h := ((grad_deriv ha hp).add ((grad_deriv hb hp).const_mul (k:ℝ))).add
    ((PIGBesselFace.L_deriv k (arg p)).comp_hasFDerivAt p (grad_deriv hc hp)) |>.sub_const (Real.log (k.factorial:ℝ))
  refine h.congr_fderiv ?_
  ext v
  simp [gradient,inner_add_left,inner_smul_left,smul_apply]

theorem gradient_deriv {p : V} (hp : p∈PIGRegular.domain) (k : ℕ) :
    HasFDerivAt (gradient k) (hessian k p) p := by
  obtain ⟨ha,hb,hc⟩ := scalar_contDiff
  have h := ((hess_deriv ha hp).add ((hess_deriv hb hp).const_smul (k:ℝ))).add
    (((PIGBesselFace.D_deriv k (arg p)).comp_hasFDerivAt p (grad_deriv hc hp)).smul (hess_deriv hc hp))
  refine h.congr_fderiv ?_
  ext v
  simp [hessian,smul_apply,add_assoc]

theorem hessian_continuousOn (k : ℕ) : ContinuousOn (hessian k) PIGRegular.domain := by
  obtain ⟨ha,hb,hc⟩ := scalar_contDiff
  have hD : ContDiff ℝ 1 (PIGBesselFace.D k) := by
    apply contDiff_one_iff_deriv.mpr
    exact ⟨fun t ↦ (PIGBesselFace.D_deriv k t).differentiableAt,
      (PIGBesselFace.H_continuous k).congr fun t ↦ (PIGBesselFace.D_deriv k t).deriv.symm⟩
  have hE : ContDiffOn ℝ 1 (fun p : V ↦ PIGBesselFace.D k (arg p)) PIGRegular.domain :=
    hD.comp_contDiffOn (hc.of_le (by norm_num))
  have hs : ContDiffOn ℝ 1 (gradient k) PIGRegular.domain := by
    unfold gradient
    exact ((grad_contDiff ha).add ((contDiffOn_const (c:=(k:ℝ))).smul (grad_contDiff hb))).add
      (hE.smul (grad_contDiff hc))
  exact (hs.continuousOn_fderiv_of_isOpen PIGRegular.isOpen_domain (by norm_num)).congr
    (fun p hp ↦ (gradient_deriv hp k).fderiv.symm)

theorem truth_ambient {μ : ℝ} (hμ : 0<μ) : truth μ∈PIGRegular.domain := ⟨hμ,hμ⟩

theorem bound_exists {p : V} (hp : p∈PIGRegular.domain) :
    ∃ M≥(1:ℝ), ∀ q∈Metric.closedBall p (PIGRegular.radius p),
      |arg q|≤M ∧ ‖scalarGrad arg q‖≤M ∧ ‖hess A q‖≤M ∧
      ‖hess B q‖≤M ∧ ‖hess arg q‖≤M := by
  obtain ⟨ha,hb,hc⟩ := scalar_contDiff
  let f := fun q : V ↦ 1+|arg q|+‖scalarGrad arg q‖+‖hess A q‖+‖hess B q‖+‖hess arg q‖
  have hf : ContinuousOn f PIGRegular.domain :=
    (((((continuousOn_const.add hc.continuousOn.abs).add (grad_contDiff hc).continuousOn.norm).add
      (hess_continuous ha).norm).add (hess_continuous hb).norm).add (hess_continuous hc).norm)
  obtain ⟨b,hb⟩ := (isCompact_closedBall p (PIGRegular.radius p)).bddAbove_image
    (hf.mono (PIGRegular.ball_subset hp))
  let M := max 1 b
  refine ⟨M,le_max_left _ _,fun q hq ↦ ?_⟩
  have h : f q≤M := (hb ⟨q,hq,rfl⟩).trans (le_max_right _ _)
  unfold f at h
  have h1 := abs_nonneg (arg q)
  have h2 := norm_nonneg (scalarGrad arg q)
  have h3 := norm_nonneg (hess A q)
  have h4 := norm_nonneg (hess B q)
  have h5 := norm_nonneg (hess arg q)
  exact ⟨by linarith,by linarith,by linarith,by linarith,by linarith⟩

theorem hessian_bound {q : V} {M : ℝ} (hM : 1≤M)
    (ht : |arg q|≤M) (hg : ‖scalarGrad arg q‖≤M)
    (ha : ‖hess A q‖≤M) (hb : ‖hess B q‖≤M) (hc : ‖hess arg q‖≤M) (k : ℕ) :
    ‖hessian k q‖≤M+(k:ℝ)*M+PIGBesselFace.c k*(1+M)*M+
      (2*(PIGBesselFace.c k)^2+PIGBesselFace.c k)*M^2 := by
  obtain ⟨hd,hh⟩ := PIGBesselFace.DH_bound k (by linarith : 0≤M) ht
  unfold hessian
  have h1 := norm_add_le (hess A q) ((k:ℝ) • hess B q)
  have h2 := norm_add_le (hess A q+(k:ℝ) • hess B q)
    (PIGBesselFace.D k (arg q) • hess arg q)
  refine (norm_add_le _ _).trans ?_
  rw [norm_smul,Real.norm_of_nonneg (Nat.cast_nonneg _)] at h1
  rw [norm_smul,Real.norm_eq_abs] at h2
  rw [ContinuousLinearMap.norm_smulRight_apply,norm_smul,innerSL_apply_norm,Real.norm_eq_abs]
  have h3 := mul_le_mul_of_nonneg_left hb (Nat.cast_nonneg (α:=ℝ) k)
  have h4 := mul_le_mul hd hc (norm_nonneg _) (by positivity [PIGBesselFace.c_nonneg k])
  have h5 : |PIGBesselFace.H k (arg q)| * ‖scalarGrad arg q‖*‖scalarGrad arg q‖≤
      (2*(PIGBesselFace.c k)^2+PIGBesselFace.c k)*M^2 := by
    exact (mul_le_mul (mul_le_mul hh hg (norm_nonneg _) (by linarith [PIGBesselFace.c_nonneg k,sq_nonneg (PIGBesselFace.c k)])) hg (norm_nonneg _)
      (by positivity [PIGBesselFace.c_nonneg k])).trans_eq (by ring)
  linarith

theorem envelope_integrable {μ : ℝ} (hμ : 0<μ) (M : ℝ) :
    Integrable (fun k : ℕ ↦ M+(k:ℝ)*M+PIGBesselFace.c k*(1+M)*M+
      (2*(PIGBesselFace.c k)^2+PIGBesselFace.c k)*M^2) (truthLaw μ hμ) := by
  unfold PIGBesselFace.c
  have he (k : ℕ) : M+(k:ℝ)*M+(k:ℝ)*((k:ℝ)-1)/2*(1+M)*M+
      (2*((k:ℝ)*((k:ℝ)-1)/2)^2+(k:ℝ)*((k:ℝ)-1)/2)*M^2 =
    (M^2/2)*(k:ℝ)^4-M^2*(k:ℝ)^3+
      (M^2+M*(1+M)/2)*(k:ℝ)^2+(M-M^2/2-M*(1+M)/2)*(k:ℝ)+M := by ring
  simp_rw [he]
  refine (Face.NBinom.poly_integrable (Real.toNNReal μ) (M^2/2) (-M^2) (M^2+M*(1+M)/2)
    (M-M^2/2-M*(1+M)/2) M).congr ?_
  exact ae_of_all _ fun k ↦ by ring

theorem localLikelihood {μ : ℝ} (hμ : 0<μ) :
    Nonempty (LocalLikelihood (ν:=truthLaw μ hμ)
      (PIGRegular.interior (truth μ) (truth_ambient hμ)) extLog gradient hessian) := by
  obtain ⟨M,hM,h⟩ := bound_exists (truth_ambient hμ)
  refine ⟨⟨PIGRegular.radius (truth μ),PIGRegular.radius_pos (truth_ambient hμ),
    PIGRegular.ball_subset (truth_ambient hμ),fun k q hq ↦ extLog_deriv (PIGRegular.ball_subset (truth_ambient hμ) hq) k,
    fun k q hq ↦ gradient_deriv (PIGRegular.ball_subset (truth_ambient hμ) hq) k,
    fun k ↦ (hessian_continuousOn k).mono (PIGRegular.ball_subset (truth_ambient hμ)),
    fun _ _ ↦ Measurable.of_discrete,_,envelope_integrable hμ M,?_⟩⟩
  intro k q hq
  obtain ⟨ht,hg,ha,hb,hc⟩ := h q hq
  exact hessian_bound hM ht hg ha hb hc k

local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)

theorem scalarGrad_eq {f : V→ℝ} {p v : V}
    (h : HasFDerivAt f (innerSL ℝ v) p) : scalarGrad f p=v := by
  unfold scalarGrad
  rw [h.fderiv]
  change (InnerProductSpace.toDual ℝ V).symm ((InnerProductSpace.toDual ℝ V) v)=v
  exact (InnerProductSpace.toDual ℝ V).symm_apply_apply v

theorem gradA (p : V) : scalarGrad A p=(!₂[-1,0]:V) := by
  apply scalarGrad_eq
  refine ((pr 0).hasFDerivAt.neg).congr_fderiv ?_
  ext v
  simp [PiLp.inner_apply,Fin.sum_univ_two]

theorem gradB {p : V} (hp : p∈PIGRegular.domain) : scalarGrad B p=(!₂[0,(p 1)⁻¹]:V) := by
  apply scalarGrad_eq
  refine ((pr 1).hasFDerivAt.log hp.2.ne').congr_fderiv ?_
  ext v
  simp [PiLp.inner_apply,Fin.sum_univ_two,div_eq_mul_inv,mul_comm]

def argGrad (p : V) : V := !₂[2*(2*p 1-p 0)/(p 0)^3,-2/(p 0)^2]

theorem div_deriv {f g : V→ℝ} {df dg : V→L[ℝ] ℝ} {p : V}
    (hf : HasFDerivAt f df p) (hg : HasFDerivAt g dg p) (hne : g p≠0) :
    HasFDerivAt (fun q ↦ f q/g q) ((g p)⁻¹ • df-(f p/(g p)^2) • dg) p := by
  have h := hf.mul ((hasDerivAt_inv hne).comp_hasFDerivAt p hg)
  convert h using 1
  · funext q
    simp [div_eq_mul_inv]
  · ext v
    simp [smul_apply,div_eq_mul_inv]
    ring

theorem gradArg {p : V} (hp : p∈PIGRegular.domain) : scalarGrad arg p=argGrad p := by
  apply scalarGrad_eq
  have h := div_deriv (p:=p) (((pr 0).hasFDerivAt.sub (pr 1).hasFDerivAt).const_mul (2:ℝ))
    ((pr 0).hasFDerivAt.pow 2) (pow_ne_zero _ hp.1.ne')
  refine h.congr_fderiv ?_
  ext v
  simp [argGrad,PiLp.inner_apply,Fin.sum_univ_two,div_eq_mul_inv]
  field_simp [hp.1.ne']
  ring

theorem hessA (p : V) : hess A p=0 := by
  unfold hess
  rw [show scalarGrad A=fun _ ↦ (!₂[-1,0]:V) from funext gradA]
  exact (hasFDerivAt_const (!₂[-1,0]:V) p).fderiv

def Bmatrix (p : V) : Matrix (Fin 2) (Fin 2) ℝ := !![0,0;0,-1/(p 1)^2]
def argMatrix (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![(4*p 0-12*p 1)/(p 0)^4,4/(p 0)^3;4/(p 0)^3,0]

theorem op_coord (M : Matrix (Fin 2) (Fin 2) ℝ) (v : V) (i : Fin 2) :
    (op M v) i=M i 0*v 0+M i 1*v 1 := by
  rw [show (op M v) i=(M *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  simp [Matrix.mulVec,dotProduct,Fin.sum_univ_two]

theorem hessB {p : V} (hp : p∈PIGRegular.domain) : hess B p=op (Bmatrix p) := by
  have hd : HasFDerivAt (fun q : V ↦ (!₂[0,(q 1)⁻¹]:V)) (op (Bmatrix p)) p := by
    rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
    intro i
    apply HasFDerivAt.hasFDerivWithinAt
    fin_cases i
    · refine (hasFDerivAt_const (0:ℝ) p).congr_fderiv ?_
      ext v
      simp [op_coord,Bmatrix]
    · refine ((hasDerivAt_inv hp.2.ne').comp_hasFDerivAt p (pr 1).hasFDerivAt).congr_fderiv ?_
      ext v
      simp [op_coord,Bmatrix,div_eq_mul_inv]
  have h := hd.congr_of_eventuallyEq (by filter_upwards [PIGRegular.isOpen_domain.mem_nhds hp] with q hq; exact gradB hq)
  exact h.fderiv

theorem argGrad_deriv {p : V} (hp : p∈PIGRegular.domain) :
    HasFDerivAt argGrad (op (argMatrix p)) p := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  apply HasFDerivAt.hasFDerivWithinAt
  fin_cases i
  · have h := div_deriv (p:=p) ((((pr 1).hasFDerivAt.const_mul (2:ℝ)).sub (pr 0).hasFDerivAt).const_mul (2:ℝ))
      ((pr 0).hasFDerivAt.pow 3) (pow_ne_zero _ hp.1.ne')
    refine h.congr_fderiv ?_
    ext v
    simp [argMatrix,op_coord]
    field_simp [hp.1.ne']
    ring
  · have h := div_deriv (hasFDerivAt_const (-2:ℝ) p) ((pr 0).hasFDerivAt.pow 2) (pow_ne_zero _ hp.1.ne')
    refine h.congr_fderiv ?_
    ext v
    simp [argMatrix,op_coord]
    field_simp [hp.1.ne']
    ring

theorem hessArg {p : V} (hp : p∈PIGRegular.domain) : hess arg p=op (argMatrix p) := by
  have h := (argGrad_deriv hp).congr_of_eventuallyEq
    (by filter_upwards [PIGRegular.isOpen_domain.mem_nhds hp] with q hq; exact gradArg hq)
  exact h.fderiv

theorem arg_truth (μ : ℝ) : arg (truth μ)=0 := by simp [arg,truth]

/-- In the two-cell chart, the score is an affine change of the already
verified two-coordinate Poisson score. -/
def scoreTransform (μ : ℝ) : Matrix (Fin 2) (Fin 2) ℝ := !![2,-1;2/μ^2,-2/μ^2]
def information (μ : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  Held.information (op (scoreTransform μ)) (Face.NBinom.scoreCovariance μ)

theorem scoreTransform_injective {μ : ℝ} (hμ : 0<μ) : Function.Injective (op (scoreTransform μ)) := by
  intro v w hvw
  have h0 := congrArg (fun v : V ↦ v 0) hvw
  have h1 := congrArg (fun v : V ↦ v 1) hvw
  simp [op_coord,scoreTransform] at h0 h1
  have hz : 0<2/μ^2 := by positivity
  have he : v 0-v 1=w 0-w 1 := by
    have hh : (2/μ^2)*(v 0-v 1)=(2/μ^2)*(w 0-w 1) := by linear_combination h1
    exact mul_left_cancel₀ hz.ne' hh
  ext i
  fin_cases i
  · change v 0=w 0; linarith
  · change v 1=w 1; linarith

theorem gradient_truth {μ : ℝ} (hμ : 0<μ) (k : ℕ) :
    gradient k (truth μ)=
      (op (scoreTransform μ)).adjoint (Face.NBinom.score μ k) := by
  apply ext_inner_right ℝ
  intro v
  rw [ContinuousLinearMap.adjoint_inner_left]
  unfold gradient
  rw [gradA,gradB (truth_ambient hμ),gradArg (truth_ambient hμ),arg_truth,PIGBesselFace.D_zero]
  simp only [inner_add_left,real_inner_smul_left]
  rw [Face.NBinom.score_projection hμ]
  simp [argGrad,PiLp.inner_apply,Fin.sum_univ_two,op_coord,scoreTransform,truth,PIGBesselFace.c]
  field_simp [hμ.ne']
  ring

theorem scoreMoments {μ : ℝ} (hμ : 0<μ) :
    ScoreMoments (truthLaw μ hμ) (fun k ↦ gradient k (truth μ)) (information μ) := by
  have h := Held.scoreMoments_restrict (Face.NBinom.score_moments hμ)
    (op (scoreTransform μ)) (scoreTransform_injective hμ)
  simpa only [← gradient_truth hμ,information,truthLaw] using h

theorem info_quad {μ : ℝ} (hμ : 0<μ) (v : V) :
    ⟪op (information μ) v,v⟫_ℝ = (4/μ+2/μ^2)*(v 0)^2-
      2*(2/μ+2/μ^2)*v 0*v 1+(1/μ+2/μ^2)*(v 1)^2 := by
  rw [information,Held.information_quadratic,Face.NBinom.scoreCovariance_operator,
    Face.NBinom.information_inner]
  simp [op_coord,scoreTransform]
  field_simp [hμ.ne']
  ring

theorem hessian_quad {μ : ℝ} (hμ : 0<μ) (k : ℕ) (v : V) :
    ⟪hessian k (truth μ) v,v⟫_ℝ =
      -(k:ℝ)*(v 1)^2/μ^2-PIGBesselFace.c k*(8*(v 0)^2-8*v 0*v 1)/μ^3-
        PIGBesselFace.c k*4*(v 0-v 1)^2/μ^4 := by
  unfold hessian
  rw [hessA,hessB (truth_ambient hμ),hessArg (truth_ambient hμ),
    gradArg (truth_ambient hμ),arg_truth,PIGBesselFace.D_zero,PIGBesselFace.H_zero]
  simp [op_coord,Bmatrix,argMatrix,argGrad,truth,PiLp.inner_apply,Fin.sum_univ_two,
    ContinuousLinearMap.smulRight_apply,smul_apply]
  field_simp [hμ.ne']
  ring

theorem hessian_symmetric {μ : ℝ} (hμ : 0<μ) (k : ℕ) (v w : V) :
    ⟪hessian k (truth μ) v,w⟫_ℝ=⟪hessian k (truth μ) w,v⟫_ℝ := by
  unfold hessian
  rw [hessA,hessB (truth_ambient hμ),hessArg (truth_ambient hμ),
    gradArg (truth_ambient hμ),arg_truth,PIGBesselFace.D_zero,PIGBesselFace.H_zero]
  simp [op_coord,Bmatrix,argMatrix,argGrad,truth,PiLp.inner_apply,Fin.sum_univ_two,
    ContinuousLinearMap.smulRight_apply,smul_apply]
  ring

theorem mean_hessian {μ : ℝ} (hμ : 0<μ) :
    (∫ k,hessian k (truth μ) ∂truthLaw μ hμ) = -op (information μ) := by
  obtain ⟨H⟩ := localLikelihood hμ
  have hi : Integrable (fun k ↦ hessian k (truth μ)) (truthLaw μ hμ) :=
    H.integrable_envelope.mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ H.bound k _ (Metric.mem_closedBall_self H.radius_pos.le))
  let T := ∫ k,hessian k (truth μ) ∂truthLaw μ hμ
  have hs (v w : V) : ⟪T v,w⟫_ℝ=⟪T w,v⟫_ℝ := by
    have he (v w : V) : ⟪T v,w⟫_ℝ=∫ k,⟪hessian k (truth μ) v,w⟫_ℝ ∂truthLaw μ hμ := by
      unfold T
      rw [ContinuousLinearMap.integral_apply hi]
      rw [real_inner_comm]
      change (innerSL ℝ w) (∫ k,hessian k (truth μ) v ∂truthLaw μ hμ)=_
      have hi' : Integrable (fun k ↦ hessian k (truth μ) v) (truthLaw μ hμ) :=
        (ContinuousLinearMap.apply ℝ V v).integrable_comp hi
      rw [← (innerSL ℝ w).integral_comp_comm hi']
      apply integral_congr_ae
      exact ae_of_all _ fun k ↦ by
        change ⟪w,hessian k (truth μ) v⟫_ℝ=⟪hessian k (truth μ) v,w⟫_ℝ
        exact real_inner_comm _ _
    rw [he,he]
    apply integral_congr_ae
    exact ae_of_all _ fun k ↦ hessian_symmetric hμ k v w
  have hq (v : V) : ⟪T v,v⟫_ℝ= -⟪op (information μ) v,v⟫_ℝ := by
    unfold T
    rw [ContinuousLinearMap.integral_apply hi,real_inner_comm]
    change (innerSL ℝ v) (∫ k,hessian k (truth μ) v ∂truthLaw μ hμ)=_
    have hi' : Integrable (fun k ↦ hessian k (truth μ) v) (truthLaw μ hμ) :=
      (ContinuousLinearMap.apply ℝ V v).integrable_comp hi
    rw [← (innerSL ℝ v).integral_comp_comm hi']
    have he (k : ℕ) : (innerSL ℝ v) (hessian k (truth μ) v) =
        -(k:ℝ)*(v 1)^2/μ^2-PIGBesselFace.c k*(8*(v 0)^2-8*v 0*v 1)/μ^3-
        PIGBesselFace.c k*4*(v 0-v 1)^2/μ^4 := by
      change ⟪v,hessian k (truth μ) v⟫_ℝ=_
      rw [real_inner_comm]
      exact hessian_quad hμ k v
    simp_rw [he]
    rw [info_quad hμ]
    let a := -(8*(v 0)^2-8*v 0*v 1)/μ^3-4*(v 0-v 1)^2/μ^4
    have he' (k : ℕ) : -(k:ℝ)*(v 1)^2/μ^2-PIGBesselFace.c k*(8*(v 0)^2-8*v 0*v 1)/μ^3-
        PIGBesselFace.c k*4*(v 0-v 1)^2/μ^4 =
        (0:ℝ)*(k:ℝ)^4+0*(k:ℝ)^3+(a/2)*(k:ℝ)^2+(-a/2-(v 1)^2/μ^2)*k+0 := by
      unfold PIGBesselFace.c a
      ring
    simp_rw [he']
    rw [truthLaw,Face.NBinom.poly_integral,Real.coe_toNNReal _ hμ.le]
    unfold a
    field_simp [hμ.ne']
    ring
  have hI (v w : V) : ⟪op (information μ) v,w⟫_ℝ=⟪op (information μ) w,v⟫_ℝ :=
    (information_inner_comm (scoreMoments hμ).posDef.isHermitian v w).trans (real_inner_comm _ _)
  change T= -op (information μ)
  apply ContinuousLinearMap.ext
  intro v
  apply ext_inner_right ℝ
  intro w
  have h1 := hq (v+w)
  simp only [map_add,inner_add_left,inner_add_right,hs v w,hI v w] at h1
  rw [neg_apply,inner_neg_left]
  linarith [hq v,hq w,hs v w,hI v w]

open Face FaceHessianCommon

theorem domain_convex : Convex ℝ domain := by
  intro p hp q hq a b ha hb hab
  have h0 := hp.1
  have h1 := hq.1
  have hp2 := hp.2.1
  have hq2 := hq.2.1
  change 0<(a • p+b • q) 0 ∧ (a • p+b • q) 0/2<(a • p+b • q) 1 ∧
    (a • p+b • q) 1≤(a • p+b • q) 0
  simp only [PiLp.add_apply,PiLp.smul_apply,smul_eq_mul]
  refine ⟨?_,?_,?_⟩
  · rcases eq_or_lt_of_le ha with rfl|ha'
    · have hb' : b=1 := by linarith
      simpa [hb'] using h1
    · exact add_pos_of_pos_of_nonneg (mul_pos ha' h0) (mul_nonneg hb h1.le)
  · rcases eq_or_lt_of_le ha with rfl|ha'
    · have hb' : b=1 := by linarith
      simpa [hb'] using hq2
    · nlinarith [mul_pos ha' (sub_pos.mpr hp2),mul_nonneg hb (sub_nonneg.mpr hq2.le)]
  · exact add_le_add (mul_le_mul_of_nonneg_left hp.2.2 ha) (mul_le_mul_of_nonneg_left hq.2.2 hb)

def nullDomain : Set V := domain∩{q | q 1=q 0}

theorem null_convex : Convex ℝ nullDomain := by
  intro p hp q hq a b ha hb hab
  refine ⟨domain_convex hp.1 hq.1 ha hb hab,?_⟩
  change (a • p+b • q) 1=(a • p+b • q) 0
  simp only [PiLp.add_apply,PiLp.smul_apply,smul_eq_mul]
  rw [show p 1=p 0 from hp.2,show q 1=q 0 from hq.2]

theorem null_truth {μ : ℝ} (hμ : 0<μ) : truth μ∈nullDomain := ⟨truth_mem hμ,rfl⟩

theorem eventual_wedge {μ : ℝ} (hμ : 0<μ) (h : V) :
    ∀ᶠ n in atTop, 0<localMap (truth μ) n h 0 ∧
      localMap (truth μ) n h 0/2<localMap (truth μ) n h 1 := by
  have hs : Tendsto (fun n : ℕ ↦ (scale n)⁻¹) atTop (𝓝 0) := by
    refine (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    rw [scale_eq hn]; rfl
  have hlim : Tendsto (fun n : ℕ ↦ localMap (truth μ) n h) atTop (𝓝 (truth μ)) := by
    simpa [localMap_apply] using tendsto_const_nhds.add (hs.smul_const h)
  let O : Set V := {q | 0<q 0 ∧ q 0/2<q 1}
  have ho : IsOpen O :=
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
      (isOpen_lt ((PiLp.continuous_apply 2 _ 0).div_const 2) (PiLp.continuous_apply 2 _ 1))
  exact hlim.eventually (ho.mem_nhds (show truth μ∈O from ⟨hμ,by change μ/2<μ; linarith⟩))

def normal : V := !₂[1,-1]

theorem normal_inner (h : V) : ⟪normal,h⟫_ℝ=h 0-h 1 := by
  simp [normal,PiLp.inner_apply,Fin.sum_univ_two]
  ring

theorem normal_ne_zero : normal≠0 := by
  intro h
  have hh := congrArg (fun v : V ↦ v 0) h
  norm_num [normal] at hh

theorem domain_tangent {μ : ℝ} (hμ : 0<μ) :
    tangent domain (truth μ)={h | 0≤⟪normal,h⟫_ℝ} := by
  have he : {h : V | 0≤⟪normal,h⟫_ℝ}={h : V | h 1≤h 0} := by
    ext h
    change 0≤⟪normal,h⟫_ℝ ↔ h 1≤h 0
    rw [normal_inner,sub_nonneg]
  rw [he]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le (PiLp.continuous_apply 2 _ 1) (PiLp.continuous_apply 2 _ 0))
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : localMap (truth μ) n h∈domain := hn
    have hh' : μ+(scale n)⁻¹*h 1≤μ+(scale n)⁻¹*h 0 := hq.2.2
    have hm : (scale n)⁻¹*h 1≤(scale n)⁻¹*h 0 := by linarith
    exact le_of_mul_le_mul_left hm (inv_pos.mpr (scale_pos n))
  · intro h hh
    obtain ⟨n,hn⟩ := (eventual_wedge hμ h).exists
    apply subset_closure (mem_iUnion.mpr ⟨n,?_⟩)
    change localMap (truth μ) n h∈domain
    refine ⟨hn.1,hn.2,?_⟩
    change μ+(scale n)⁻¹*h 1≤μ+(scale n)⁻¹*h 0
    exact add_le_add_right (mul_le_mul_of_nonneg_left hh (inv_nonneg.mpr (scale_pos n).le)) μ

theorem null_tangent {μ : ℝ} (hμ : 0<μ) :
    tangent nullDomain (truth μ)={h | ⟪normal,h⟫_ℝ=0} := by
  have he : {h : V | ⟪normal,h⟫_ℝ=0}={h : V | h 1=h 0} := by
    ext h
    change ⟪normal,h⟫_ℝ=0 ↔ h 1=h 0
    rw [normal_inner,sub_eq_zero]
    exact eq_comm
  rw [he]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_eq (PiLp.continuous_apply 2 _ 1) (PiLp.continuous_apply 2 _ 0))
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : localMap (truth μ) n h∈nullDomain := hn
    have hh' : μ+(scale n)⁻¹*h 1=μ+(scale n)⁻¹*h 0 := hq.2
    have hm : (scale n)⁻¹*h 1=(scale n)⁻¹*h 0 := by linarith
    exact mul_left_cancel₀ (inv_ne_zero (scale_pos n).ne') hm
  · intro h hh
    obtain ⟨n,hn⟩ := (eventual_wedge hμ h).exists
    apply subset_closure (mem_iUnion.mpr ⟨n,?_⟩)
    have hq : localMap (truth μ) n h 1=localMap (truth μ) n h 0 := by
      change μ+(scale n)⁻¹*h 1=μ+(scale n)⁻¹*h 0
      rw [show h 1=h 0 from hh]
    exact ⟨⟨hn.1,hn.2,hq.le⟩,hq⟩

theorem extLog_measurable : Measurable (fun z : ℕ×V ↦ extLog z.1 z.2) := by
  apply measurable_from_prod_countable_right
  intro k
  change Measurable (extLog k)
  unfold extLog A B
  have harg : Measurable arg := by unfold arg; fun_prop
  have hL := ((PIGBesselFace.L_contDiff k).continuous.measurable).comp harg
  exact ((((pr 0).continuous.measurable.neg).add ((pr 1).continuous.measurable.log.const_mul (k:ℝ))).add hL).sub_const _

theorem sample_measurable {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (truthLaw μ hμ)) {f : Ω→V}
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun w ↦ sampleLogLikelihood s extLog n w (f w)) P := by
  unfold sampleLogLikelihood
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    extLog_measurable.comp_aemeasurable ((s.law i).aemeasurable.prodMk hf)

theorem consistent_ext {μ : ℝ} (hμ : 0<μ) {D : Set V} (hD : D⊆domain)
    (ht : truth μ∈D) (s : IIDSample P (truthLaw μ hμ)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog D m) :
    Consistent P m.estimate (truth μ) := by
  apply consistent hμ hD ht s m
  exact (ExpFamily.maximizesInProbability_iff_add s
    (L:=logDensity) (K:=extLog) (c:=fun _ ↦ 0)
    (fun k q hq ↦ by simp [extLog_eq (hD hq)]) m).mp hm

theorem mle_limit_restricted {μ : ℝ} (hμ : 0<μ)
    {D : Set V} (hD : D⊆domain) (hd : Convex ℝ D) (ht : truth μ∈D)
    (s : IIDSample P (truthLaw μ hμ)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog D m) :
    let I := matrixInformation (scoreMoments hμ).posDef
    let b := argmax (C:=tangent D (truth μ)) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate (truth μ) ∧
    TendstoInDistribution (rootNError m.estimate (truth μ)) atTop
      (b ∘ (op (information μ) : V→V)) (fun _ ↦ P) (multivariateGaussian 0 (information μ)⁻¹) := by
  obtain ⟨H⟩ := localLikelihood hμ
  have S := scoreMoments hμ
  let I := matrixInformation S.posDef
  have h := joint_expansions H (mean_hessian hμ) I s (D:=D)
  have hc := consistent_ext hμ hD ht s m hm
  have hl := Face.local_mle_limit (sample:=s) (ℓ:=extLog) (p:=truth μ) hd ht I
    (FaceHessianCommon.score_clt S s) h.1 h.2 m hm hc
    (fun n ↦ (sample_measurable hμ s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable hμ s aemeasurable_const n))
  exact ⟨hc,hl.1⟩

theorem mle_limit_face {μ : ℝ} (hμ : 0<μ)
    (s : IIDSample P (truthLaw μ hμ)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog domain m) :
    let I := matrixInformation (scoreMoments hμ).posDef
    let b := argmax (C:=tangent domain (truth μ)) isClosed_closure (zero_mem_tangent _ _ (truth_mem hμ)) I
    Consistent P m.estimate (truth μ) ∧
    TendstoInDistribution (rootNError m.estimate (truth μ)) atTop
      (b ∘ (op (information μ) : V→V)) (fun _ ↦ P) (multivariateGaussian 0 (information μ)⁻¹) :=
  mle_limit_restricted hμ Subset.rfl domain_convex (truth_mem hμ) s m hm

theorem profile_lr {μ : ℝ} (hμ : 0<μ)
    (s : IIDSample P (truthLaw μ hμ)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog domain m)
    (hf : MaximizesInProbability s extLog nullDomain f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s extLog n w (m.estimate n w)-
        sampleLogLikelihood s extLog n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  obtain ⟨H⟩ := localLikelihood hμ
  have S := scoreMoments hμ
  have hD := (mle_limit_face hμ s m hm).2
  have hF := (mle_limit_restricted hμ inter_subset_left null_convex (null_truth hμ) s f hf).2
  exact profiled_lr H S (mean_hessian hμ) s domain_convex null_convex (truth_mem hμ) (null_truth hμ)
    normal_ne_zero (domain_tangent hμ) (null_tangent hμ) m f hm hf
    (boundedInProbability_of_limit hD) (boundedInProbability_of_limit hF)
    (fun n ↦ (sample_measurable hμ s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable hμ s (f.measurable_estimate n).aemeasurable n))

/-- The zero-shape model is the all-zero atom, represented by a single
point in this mass chart. Its duplicated mean labels are immaterial. -/
def completedDomain : Set V := domain∪{0}
def completedMass (p : V) (k : ℕ) : ℝ := by
  classical
  exact if p∈domain then mass p k else if k=0 then 1 else 0

theorem zero_sample_vanishes {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (truthLaw μ hμ)) :
    Tendsto (fun n ↦ P {w | ∀ i<n,s.obs i w=0}) atTop (𝓝 0) := by
  have hprob (n : ℕ) : P {w | ∀ i<n,s.obs i w=0}=(ENNReal.ofReal (Real.exp (-μ)))^n := by
    have h := s.independent.measure_inter_preimage_eq_mul (Finset.range n)
      (sets:=fun _ ↦ ({0}:Set ℕ)) (fun _ _ ↦ measurableSet_singleton 0)
    have he : {w | ∀ i<n,s.obs i w=0} =
        ⋂ i∈Finset.range n,s.obs i ⁻¹' ({0}:Set ℕ) := by ext w; simp
    rw [he,h]
    have hm (i : ℕ) : P (s.obs i ⁻¹' ({0}:Set ℕ))=ENNReal.ofReal (Real.exp (-μ)) := by
      have hh := (s.law i).measure_eq (p:=fun k ↦ k=0) (measurableSet_singleton 0)
      change P (s.obs i ⁻¹' ({0}:Set ℕ))=truthLaw μ hμ {0} at hh
      rw [hh,truthLaw,poissonMeasure_singleton]
      simp [Real.coe_toNNReal _ hμ.le]
    simp_rw [hm]
    simp
  simp_rw [hprob]
  apply ENNReal.tendsto_pow_atTop_nhds_zero_of_lt_one
  rw [← ENNReal.ofReal_one]
  exact (ENNReal.ofReal_lt_ofReal_iff (by norm_num)).mpr (Real.exp_lt_one_iff.mpr (neg_neg_of_pos hμ))

theorem completed_to_domain {F : Type*} [MeasurableSpace F] {μ : ℝ} (hμ : 0<μ)
    (s : IIDSample P (truthLaw μ hμ)) (f : F→V) (truthF : F) (ht : f truthF=truth μ)
    (m : EstimatorSequence Ω F)
    (hm : Tendsto (fun n ↦ P {w | ¬(m.estimate n w∈f ⁻¹' completedDomain ∧
      IsMaxOn (fun z ↦ ∏ i∈Finset.range n,completedMass (f z) (s.obs i w))
        (f ⁻¹' completedDomain) (m.estimate n w))}) atTop (𝓝 0)) :
    MaximizesInProbability s (fun k z ↦ extLog k (f z)) (f ⁻¹' domain) m := by
  have hz := zero_sample_vanishes hμ s
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞)))
    (by simpa only [add_zero] using hm.add hz) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=
    {w | ¬(m.estimate n w∈f ⁻¹' completedDomain ∧
      IsMaxOn (fun z ↦ ∏ i∈Finset.range n,completedMass (f z) (s.obs i w))
        (f ⁻¹' completedDomain) (m.estimate n w))} ∪ {w | ∀ i<n,s.obs i w=0}) ?_).trans
        (measure_union_le _ _)
  intro ww hbad
  by_contra! hgood
  simp only [mem_union,mem_ofPred_eq,not_or,not_not,not_forall] at hgood
  obtain ⟨⟨hmem,hfit⟩,⟨i,hi,hne⟩⟩ := hgood
  let w := f (m.estimate n ww)
  have hw : w∈domain := by
    by_contra hw
    have hzero : (∏ j∈Finset.range n,completedMass w (s.obs j ww))=0 := by
      have hcell : completedMass w (s.obs i ww)=0 := by
        unfold completedMass
        rw [if_neg hw,if_neg hne]
      exact Finset.prod_eq_zero (Finset.mem_range.mpr hi) hcell
    have hpos : 0<∏ j∈Finset.range n,completedMass (f truthF) (s.obs j ww) :=
      Finset.prod_pos fun j _ ↦ by rw [ht,completedMass,if_pos (truth_mem hμ)]; exact mass_pos (truth_mem hμ) _
    have hmax := hfit (show truthF∈f ⁻¹' completedDomain by change f truthF∈completedDomain; rw [ht]; exact Or.inl (truth_mem hμ))
    change _≤∏ j∈Finset.range n,completedMass w (s.obs j ww) at hmax
    rw [hzero] at hmax
    exact hpos.not_ge hmax
  apply hbad
  refine ⟨hw,?_⟩
  intro z hz'
  have h := hfit (show z∈f ⁻¹' completedDomain from Or.inl hz')
  change (∏ i∈Finset.range n,completedMass (f z) (s.obs i ww))≤
    ∏ i∈Finset.range n,completedMass w (s.obs i ww) at h
  have hz'' : f z∈domain := hz'
  simp only [completedMass,if_pos hz'',if_pos hw] at h
  simp_rw [← exp_logDensity hz'',← exp_logDensity hw,← Real.exp_sum] at h
  have hh := Real.exp_le_exp.mp h
  change (∑ i∈Finset.range n,extLog (s.obs i ww) (f z))≤∑ i∈Finset.range n,extLog (s.obs i ww) w
  simpa only [extLog_eq hz'',extLog_eq hw] using hh

end
end Asymptotics.PIGPoissonFace

end
