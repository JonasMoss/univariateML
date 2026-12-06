module

public import Asymptotics.Families.NIGContinuationIGLaw
public import Asymptotics.Families.NIGContinuationIGInformation
public import Asymptotics.Families.InvGauss
import Mathlib.Tactic
import Mathlib.Analysis.Calculus.Deriv.Polynomial

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
open Asymptotics.NIGContinuationIGLaw UnivariateML.NIGFaces
namespace Asymptotics.NIGContinuationIGMgf

/-- Exact IG positive-side exponential tilt in the observation. -/
theorem mgf_y {h t s : ℝ} (hh : 0<h) (ht : 0<t) (hs : s<t) :
    mgf id (law h t) s=exp (sqrt (2*h*t)-sqrt (2*h*(t-s))) := by
  have ht' : 0<t-s := sub_pos.mpr hs
  have hpdf := (Asymptotics.NIGDistinctEscape.igDensity_continuous hh ht.le).measurable.ennreal_ofReal
  rw [mgf,law,integral_withDensity_eq_integral_toReal_smul hpdf
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_nonneg h t _),smul_eq_mul,id_eq]
  have he (x : ℝ) : igDensity h t x*exp (s*x)=
      exp (sqrt (2*h*t)-sqrt (2*h*(t-s)))*igDensity h (t-s) x := by
    by_cases hx : 0<x
    · unfold igDensity
      rw [ite_eq_left hx,ite_eq_left hx]
      have H : exp (sqrt (2*h*t)-h/(2*x)-t*x)*exp (s*x)=
          exp (sqrt (2*h*t)-sqrt (2*h*(t-s)))*exp (sqrt (2*h*(t-s))-h/(2*x)-(t-s)*x) := by
        rw [←exp_add,←exp_add]
        congr 1; ring
      linear_combination sqrt (h/(2*π*x^3))*H
    · simp [igDensity,hx]
  simp_rw [he]
  rw [integral_const_mul]
  have H := ofReal_integral_eq_lintegral_ofReal (density_integrable hh ht')
      (ae_of_all _ (density_nonneg h (t-s)))
  rw [density_mass hh ht'] at H
  rw [ENNReal.ofReal_eq_one] at H
  rw [H,mul_one]

/-- Exact IG tilt in the inverse observation. -/
theorem mgf_inv_y {h t s : ℝ} (hh : 0<h) (ht : 0<t) (hs : 2*s<h) :
    mgf (fun x : ℝ ↦ x⁻¹) (law h t) s=
      sqrt (h/(h-2*s))*exp (sqrt (2*h*t)-sqrt (2*(h-2*s)*t)) := by
  have hh' : 0<h-2*s := sub_pos.mpr hs
  have hpdf := (Asymptotics.NIGDistinctEscape.igDensity_continuous hh ht.le).measurable.ennreal_ofReal
  rw [mgf,law,integral_withDensity_eq_integral_toReal_smul hpdf
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_nonneg h t _),smul_eq_mul]
  have he (x : ℝ) : igDensity h t x*exp (s*x⁻¹)=
      (sqrt (h/(h-2*s))*exp (sqrt (2*h*t)-sqrt (2*(h-2*s)*t)))*
        igDensity (h-2*s) t x := by
    by_cases hx : 0<x
    · unfold igDensity
      rw [ite_eq_left hx,ite_eq_left hx]
      have Hp : sqrt (h/(2*π*x^3)) =
          sqrt (h/(h-2*s))*sqrt ((h-2*s)/(2*π*x^3)) := by
        rw [←sqrt_mul (by positivity)]
        congr 1
        field_simp
      rw [Hp]
      have H : exp (sqrt (2*h*t)-h/(2*x)-t*x)*exp (s*x⁻¹)=
          exp (sqrt (2*h*t)-sqrt (2*(h-2*s)*t))*
          exp (sqrt (2*(h-2*s)*t)-(h-2*s)/(2*x)-t*x) := by
        rw [←exp_add,←exp_add]
        congr 1
        ring
      linear_combination (sqrt (h/(h-2*s))*sqrt ((h-2*s)/(2*π*x^3)))*H
    · simp [igDensity,hx]
  simp_rw [he]
  rw [integral_const_mul]
  have H := ofReal_integral_eq_lintegral_ofReal (density_integrable hh' ht)
      (ae_of_all _ (density_nonneg (h-2*s) t))
  rw [density_mass hh' ht] at H
  rw [ENNReal.ofReal_eq_one] at H
  rw [H,mul_one]

noncomputable def K (h t s : ℝ) :=
  (log h-log (h-2*s))/2+sqrt (2*h*t)-sqrt (2*(h-2*s)*t)
noncomputable def L (h t s : ℝ) := 1/(h-2*s)+2*t/sqrt (2*(h-2*s)*t)
noncomputable def J (h t s : ℝ) := 2/(h-2*s)^2+
  4*t^2/(sqrt (2*(h-2*s)*t))^3
noncomputable def U (h t s : ℝ) := 8/(h-2*s)^3+
  24*t^3/(sqrt (2*(h-2*s)*t))^5

theorem K_deriv {h t s : ℝ} (ht : 0<t) (hs : 2*s<h) :
    HasDerivAt (K h t) (L h t s) s := by
  have hh : 0<h-2*s := sub_pos.mpr hs
  have hR : 0<2*(h-2*s)*t := by positivity
  have hA := ((hasDerivAt_id s).const_mul 2).const_sub h
  have hB := ((hA.const_mul 2).mul_const t).sqrt hR.ne'
  have hC := (hA.log hh.ne').const_sub (log h)
  unfold K L
  convert ((hC.div_const 2).add_const (sqrt (2*h*t))).sub hB using 1
  · funext x; rfl
  · simp [id_eq]; ring

theorem L_deriv {h t s : ℝ} (ht : 0<t) (hs : 2*s<h) :
    HasDerivAt (L h t) (J h t s) s := by
  have hh : 0<h-2*s := sub_pos.mpr hs
  have hR : 0<2*(h-2*s)*t := by positivity
  have hS : 0<sqrt (2*(h-2*s)*t) := sqrt_pos.mpr hR
  have hA := ((hasDerivAt_id s).const_mul 2).const_sub h
  have hB := ((hA.const_mul 2).mul_const t).sqrt hR.ne'
  unfold L J
  convert ((hasDerivAt_const s (1:ℝ)).div hA hh.ne').add
    ((hasDerivAt_const s (2*t)).div hB hS.ne') using 1
  · funext x; rfl
  · simp [id_eq]; field_simp; ring

theorem J_deriv {h t s : ℝ} (ht : 0<t) (hs : 2*s<h) :
    HasDerivAt (J h t) (U h t s) s := by
  have hh : 0<h-2*s := sub_pos.mpr hs
  have hR : 0<2*(h-2*s)*t := by positivity
  have hS : 0<sqrt (2*(h-2*s)*t) := sqrt_pos.mpr hR
  have hA := ((hasDerivAt_id s).const_mul 2).const_sub h
  have hB := ((hA.const_mul 2).mul_const t).sqrt hR.ne'
  unfold J U
  convert ((hasDerivAt_const s (2:ℝ)).div (hA.pow 2) (pow_ne_zero _ hh.ne')).add
    ((hasDerivAt_const s (4*t^2)).div (hB.pow 3) (pow_ne_zero _ hS.ne')) using 1
  · funext x; rfl
  · simp [id_eq,Pi.pow_apply]; field_simp; ring

theorem mgf_inv_exp_K {h t s : ℝ} (hh : 0<h) (ht : 0<t) (hs : 2*s<h) :
    mgf (fun x : ℝ ↦ x⁻¹) (law h t) s=exp (K h t s) := by
  rw [mgf_inv_y hh ht hs]
  have hh' := sub_pos.mpr hs
  unfold K
  rw [show (log h-log (h-2*s))/2+sqrt (2*h*t)-sqrt (2*(h-2*s)*t)=
    (log h-log (h-2*s))/2+(sqrt (2*h*t)-sqrt (2*(h-2*s)*t)) by ring,exp_add]
  have H : exp ((log h-log (h-2*s))/2)=sqrt (h/(h-2*s)) := by
    rw [←log_div hh.ne' hh'.ne',←log_sqrt (by positivity),exp_log (by positivity)]
  rw [H]

theorem inverse_deriv_first {h t s : ℝ} (hh : 0<h) (ht : 0<t) (hs : 2*s<h) :
    HasDerivAt (mgf (fun x : ℝ ↦ x⁻¹) (law h t)) (exp (K h t s)*L h t s) s := by
  have H := (K_deriv ht hs).exp
  apply H.congr_of_eventuallyEq
  have hs' : s<h/2 := by linarith
  filter_upwards [Iio_mem_nhds hs'] with u hu
  change u<h/2 at hu
  exact mgf_inv_exp_K hh ht (by linarith)

theorem inverse_deriv_second {h t s : ℝ} (hh : 0<h) (ht : 0<t) (hs : 2*s<h) :
    HasDerivAt (deriv (mgf (fun x : ℝ ↦ x⁻¹) (law h t)))
      (exp (K h t s)*((L h t s)^2+J h t s)) s := by
  have H := ((K_deriv (h:=h) ht hs).exp).mul (L_deriv ht hs)
  have H' : HasDerivAt (fun u ↦ exp (K h t u)*L h t u)
      (exp (K h t s)*((L h t s)^2+J h t s)) s := by
    convert H using 1 <;> ring
  apply H'.congr_of_eventuallyEq
  have hs' : s<h/2 := by linarith
  filter_upwards [Iio_mem_nhds hs'] with u hu
  change u<h/2 at hu
  exact (inverse_deriv_first hh ht (by linarith)).deriv

theorem inverse_deriv_third {h t s : ℝ} (hh : 0<h) (ht : 0<t) (hs : 2*s<h) :
    HasDerivAt (deriv (deriv (mgf (fun x : ℝ ↦ x⁻¹) (law h t))))
      (exp (K h t s)*((L h t s)^3+3*L h t s*J h t s+U h t s)) s := by
  have H := ((K_deriv (h:=h) ht hs).exp).mul
    (((L_deriv ht hs).pow 2).add (J_deriv ht hs))
  have H' : HasDerivAt (fun u ↦ exp (K h t u)*((L h t u)^2+J h t u))
      (exp (K h t s)*((L h t s)^3+3*L h t s*J h t s+U h t s)) s := by
    convert H using 1
    simp [Pi.add_apply,Pi.pow_apply]
    ring
  apply H'.congr_of_eventuallyEq
  have hs' : s<h/2 := by linarith
  filter_upwards [Iio_mem_nhds hs'] with u hu
  change u<h/2 at hu
  exact (inverse_deriv_second hh ht (by linarith)).deriv

/-- Three exact inverse moments, through the explicit analytic MGF.
These are the moments needed to center the IG noise and location scores. -/
theorem inverse_moments {h t : ℝ} (hh : 0<h) (ht : 0<t) :
    (∫ x : ℝ,x⁻¹ ∂law h t)=L h t 0 ∧
    (∫ x : ℝ,(x⁻¹)^2 ∂law h t)=(L h t 0)^2+J h t 0 ∧
    (∫ x : ℝ,(x⁻¹)^3 ∂law h t)=(L h t 0)^3+3*L h t 0*J h t 0+U h t 0 := by
  have hinter : (0:ℝ)∈interior (integrableExpSet (fun x : ℝ ↦ x⁻¹) (law h t)) := by
    apply mem_interior_iff_mem_nhds.mpr
    have hpos : 0<h/2 := by positivity
    filter_upwards [Iio_mem_nhds hpos] with s hs
    change s<h/2 at hs
    apply Integrable.of_integral_ne_zero
    change mgf (fun x : ℝ ↦ x⁻¹) (law h t) s ≠0
    rw [mgf_inv_exp_K hh ht (by linarith)]
    exact exp_ne_zero _
  have hk : K h t 0=0 := by unfold K; simp
  have h1 := iteratedDeriv_mgf_zero hinter 1
  have h2 := iteratedDeriv_mgf_zero hinter 2
  have h3 := iteratedDeriv_mgf_zero hinter 3
  rw [iteratedDeriv_one,(inverse_deriv_first hh ht (by simpa using hh)).deriv,hk,exp_zero,one_mul] at h1
  rw [show (2:ℕ)=1+1 by decide,iteratedDeriv_succ,iteratedDeriv_one,
    (inverse_deriv_second hh ht (by simpa using hh)).deriv,hk,exp_zero,one_mul] at h2
  rw [show (3:ℕ)=2+1 by decide,iteratedDeriv_succ,show (2:ℕ)=1+1 by decide,
    iteratedDeriv_succ,iteratedDeriv_one,
    (inverse_deriv_third hh ht (by simpa using hh)).deriv,hk,exp_zero,one_mul] at h3
  exact ⟨by simpa using h1.symm,by simpa [Pi.pow_apply] using h2.symm,
    by simpa [Pi.pow_apply] using h3.symm⟩

theorem y_mean {h t : ℝ} (hh : 0<h) (ht : 0<t) :
    (∫ x : ℝ,x ∂law h t)=h/sqrt (2*h*t) := by
  have hinter : (0:ℝ)∈interior (integrableExpSet id (law h t)) := by
    apply mem_interior_iff_mem_nhds.mpr
    filter_upwards [Iio_mem_nhds ht] with s hs
    apply Integrable.of_integral_ne_zero
    change mgf id (law h t) s ≠0
    rw [mgf_y hh ht hs]
    exact exp_ne_zero _
  have hA := (hasDerivAt_id (0:ℝ)).const_sub t
  have hR := (hA.const_mul (2*h)).sqrt (by change 2*h*(t-0)≠0; positivity)
  have hD := (hR.const_sub (sqrt (2*h*t))).exp
  have hD' : HasDerivAt (fun s ↦ exp (sqrt (2*h*t)-sqrt (2*h*(t-s))))
      (h/sqrt (2*h*t)) 0 := by
    convert hD using 1
    · rfl
    · change h/sqrt (2*h*t)=exp (sqrt (2*h*t)-sqrt (2*h*(t-0)))*
        -(2*h*(-1)/(2*sqrt (2*h*(t-0))))
      rw [sub_zero,sub_self,exp_zero,one_mul]
      ring
  have hM : HasDerivAt (mgf id (law h t)) (h/sqrt (2*h*t)) 0 := by
    apply hD'.congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds ht] with s hs
    exact mgf_y hh ht hs
  have h1 := iteratedDeriv_mgf_zero hinter 1
  rw [iteratedDeriv_one,hM.deriv] at h1
  simpa [id] using h1.symm

theorem inverse_moments_closed {h t : ℝ} (hh : 0<h) (ht : 0<t) :
    let S := sqrt (2*h*t)
    (∫ x : ℝ,x⁻¹ ∂law h t)=(1+S)/h ∧
    (∫ x : ℝ,(x⁻¹)^2 ∂law h t)=(3+3*S+S^2)/h^2 ∧
    (∫ x : ℝ,(x⁻¹)^3 ∂law h t)=(15+15*S+6*S^2+S^3)/h^3 := by
  let S := sqrt (2*h*t)
  have hS : 0<S := by unfold S; positivity
  have hS2 : S^2=2*h*t := sq_sqrt (by positivity)
  have hT : t=S^2/(2*h) := by rw [hS2]; field_simp
  obtain ⟨h1,h2,h3⟩ := inverse_moments hh ht
  have hL : L h t 0=(1+S)/h := by
    unfold L
    simp only [mul_zero,sub_zero]
    change 1/h+2*t/S=_
    rw [hT]
    field_simp
  have hJ : J h t 0=(2+S)/h^2 := by
    unfold J
    simp only [mul_zero,sub_zero]
    change 2/h^2+4*t^2/S^3=_
    rw [hT]
    field_simp
    ring
  have hU : U h t 0=(8+3*S)/h^3 := by
    unfold U
    simp only [mul_zero,sub_zero]
    change 8/h^3+24*t^3/S^5=_
    rw [hT]
    field_simp
    ring
  rw [hL] at h1
  rw [hL,hJ] at h2
  rw [hL,hJ,hU] at h3
  refine ⟨h1,?_,?_⟩
  · rw [h2]; ring
  · rw [h3]; ring

open Asymptotics.NIGContinuationIGInformation

/-- Actual score means at the IG trace vanish, including the inward
noise direction and the moving physical threshold. -/
theorem score_means {h t : ℝ} (hh : 0<h) (ht : 0<t) :
    (∫ x,shapeScore h t x ∂law h t)=0 ∧
    (∫ x,rateScore h t x ∂law h t)=0 ∧
    (∫ x,locationScore h t x ∂law h t)=0 ∧
    (∫ x,noiseScore h t x ∂law h t)=0 := by
  letI : IsProbabilityMeasure (law h t) :=
    ⟨by rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,density_mass hh ht]⟩
  let S := sqrt (2*h*t)
  have hS : 0<S := by unfold S; positivity
  have hS2 : S^2=2*h*t := sq_sqrt (by positivity)
  have hT : t=S^2/(2*h) := by rw [hS2]; field_simp
  obtain ⟨h1,h2,h3⟩ := inverse_moments_closed hh ht
  change (∫ x : ℝ,x⁻¹ ∂law h t)=(1+S)/h at h1
  change (∫ x : ℝ,(x⁻¹)^2 ∂law h t)=(3+3*S+S^2)/h^2 at h2
  change (∫ x : ℝ,(x⁻¹)^3 ∂law h t)=(15+15*S+6*S^2+S^3)/h^3 at h3
  have i1 : Integrable (fun x : ℝ ↦ x⁻¹) (law h t) := by simpa using inverse_power_integrable hh ht 1
  have i2 := inverse_power_integrable hh ht 2
  have i3 := inverse_power_integrable hh ht 3
  have iy : Integrable (fun x : ℝ ↦ x) (law h t) := by simpa using power_integrable hh ht 1
  have hs : shapeScore h t = fun x ↦ (1/(2*h)+t/S)-(1/2)*x⁻¹ := by
    funext x; unfold shapeScore; change _=(1/(2*h)+t/sqrt (2*h*t))-(1/2)*x⁻¹; ring
  have hr : rateScore h t=fun x ↦ h/S-x := rfl
  have hl : locationScore h t=fun x ↦ (3/2)*x⁻¹-(h/2)*(x⁻¹)^2+t := by
    funext x; unfold locationScore; rw [inv_pow]; ring
  have hn : noiseScore h t=fun x ↦ (3/8)*x⁻¹-(3*h/4)*(x⁻¹)^2+
      (h^2/8)*(x⁻¹)^3-h*t^2/(2*S) := by
    funext x; unfold noiseScore; rw [inv_pow,inv_pow]; ring
  refine ⟨?_,?_,?_,?_⟩
  · rw [hs,integral_sub (integrable_const _) (i1.const_mul _),integral_const,integral_const_mul,h1]
    simp only [probReal_univ,one_smul]
    rw [hT]
    field_simp
    ring
  · rw [hr,integral_sub (integrable_const _) iy,integral_const,y_mean hh ht]
    simp [S]
  · rw [hl]
    have H := integral_add ((i1.const_mul (3/2)).sub (i2.const_mul (h/2))) (integrable_const t)
    simp only [Pi.sub_apply] at H
    rw [H,integral_sub (i1.const_mul (3/2)) (i2.const_mul (h/2)),integral_const_mul,integral_const_mul,
      integral_const,h1,h2]
    simp only [probReal_univ,one_smul]
    rw [hT]
    field_simp
    ring
  · rw [hn]
    have H := integral_sub (((i1.const_mul (3/8)).sub (i2.const_mul (3*h/4))).add (i3.const_mul (h^2/8)))
      (integrable_const (h*t^2/(2*S)))
    have H' := integral_add ((i1.const_mul (3/8)).sub (i2.const_mul (3*h/4))) (i3.const_mul (h^2/8))
    simp only [Pi.sub_apply,Pi.add_apply] at H H'
    rw [H,H',integral_sub (i1.const_mul (3/8)) (i2.const_mul (3*h/4)),integral_const_mul,integral_const_mul,
      integral_const_mul,integral_const,h1,h2,h3]
    simp only [probReal_univ,one_smul]
    rw [hT]
    field_simp
    ring

/-- Recurrence for all reciprocal moments, obtained from the exact
inverse-observation MGF (rather than numerical Bessel evaluations). -/
noncomputable def momentPoly : ℕ→Polynomial ℝ
  | 0 => 1
  | n+1 => (Polynomial.C (1+2*(n:ℝ))+Polynomial.X)*momentPoly n -
      Polynomial.X*(momentPoly n).derivative

theorem inverse_mgf_iterated {h t s : ℝ} (hh : 0<h) (ht : 0<t) (hs : 2*s<h)
    (n : ℕ) :
    iteratedDeriv n (mgf (fun x : ℝ ↦ x⁻¹) (law h t)) s=
      exp (K h t s)*(momentPoly n).eval (sqrt (2*(h-2*s)*t))/(h-2*s)^n := by
  induction n generalizing s with
  | zero =>
    simp [momentPoly,mgf_inv_exp_K hh ht hs]
  | succ n ih =>
    rw [iteratedDeriv_succ]
    let z (u : ℝ) := h-2*u
    let S (u : ℝ) := sqrt (2*z u*t)
    have hz : 0<z s := sub_pos.mpr hs
    have hS : 0<S s := by unfold S; positivity
    have zD : HasDerivAt z (-2) s := by unfold z; simpa using ((hasDerivAt_id s).const_mul 2).const_sub h
    have SD : HasDerivAt S (-(S s)/(z s)) s := by
      have H := ((zD.const_mul 2).mul_const t).sqrt (by positivity)
      convert H using 1
      have H2 : (S s)^2=2*z s*t := sq_sqrt (by positivity)
      change -(S s)/(z s)=2*(-2)*t/(2*S s)
      field_simp
      linarith
    have pD := ((momentPoly n).hasDerivAt (S s)).comp s SD
    have eK := (K_deriv (h:=h) ht hs).exp
    have H := (eK.mul pD).div (zD.pow n) (pow_ne_zero _ hz.ne')
    have L_eq : L h t s=(1+S s)/z s := by
      unfold L
      change 1/z s+2*t/S s=_
      have H2 : (S s)^2=2*z s*t := sq_sqrt (by positivity)
      field_simp
      linarith
    have hder : HasDerivAt
        (fun u ↦ exp (K h t u)*(momentPoly n).eval (S u)/(z u)^n)
        (exp (K h t s)*(momentPoly (n+1)).eval (S s)/(z s)^(n+1)) s := by
      convert H using 1
      · rfl
      · rw [L_eq]
        rw [show momentPoly (n+1)=
          (Polynomial.C (1+2*(n:ℝ))+Polynomial.X)*momentPoly n-
            Polynomial.X*(momentPoly n).derivative from rfl]
        simp only [Polynomial.eval_sub,Polynomial.eval_mul,Polynomial.eval_add,
          Polynomial.eval_C,Polynomial.eval_X,Function.comp_apply,Pi.pow_apply]
        rw [pow_succ]
        by_cases hn : n=0
        · subst n
          norm_num [momentPoly]
          ring
        · have hn' : n-1+1=n := Nat.sub_add_cancel (Nat.one_le_iff_ne_zero.mpr hn)
          have hpow : (z s)^(n-1)*(z s)=(z s)^n := by rw [←pow_succ,hn']
          field_simp
          ring_nf
          -- cancellation only uses the positive ordinary rate denominator
          rw [←hpow]
          simp only [Pi.mul_apply,Function.comp_apply]
          ring
    have he : iteratedDeriv n (mgf (fun x : ℝ ↦ x⁻¹) (law h t)) =ᶠ[𝓝 s]
        (fun u ↦ exp (K h t u)*(momentPoly n).eval (S u)/(z u)^n) := by
      have hs' : s<h/2 := by linarith
      filter_upwards [Iio_mem_nhds hs'] with u hu
      change u<h/2 at hu
      exact ih (by linarith)
    rw [he.deriv_eq,hder.deriv]

theorem inverse_moment {h t : ℝ} (hh : 0<h) (ht : 0<t) (n : ℕ) :
    (∫ x : ℝ,(x⁻¹)^n ∂law h t)=(momentPoly n).eval (sqrt (2*h*t))/h^n := by
  have hinter : (0:ℝ)∈interior (integrableExpSet (fun x : ℝ ↦ x⁻¹) (law h t)) := by
    apply mem_interior_iff_mem_nhds.mpr
    have hp : 0<h/2 := by positivity
    filter_upwards [Iio_mem_nhds hp] with s hs
    change s<h/2 at hs
    apply Integrable.of_integral_ne_zero
    change mgf (fun x : ℝ ↦ x⁻¹) (law h t) s≠0
    rw [mgf_inv_exp_K hh ht (by linarith)]
    exact exp_ne_zero _
  have H := iteratedDeriv_mgf_zero hinter n
  rw [inverse_mgf_iterated hh ht (by simpa using hh)] at H
  simpa [K,Pi.pow_apply] using H.symm

theorem y_second {h t : ℝ} (hh : 0<h) (ht : 0<t) :
    (∫ x : ℝ,x^2 ∂law h t)=h^2/(sqrt (2*h*t))^2+h^2/(sqrt (2*h*t))^3 := by
  have hinter : (0:ℝ)∈interior (integrableExpSet id (law h t)) := by
    apply mem_interior_iff_mem_nhds.mpr
    filter_upwards [Iio_mem_nhds ht] with s hs
    apply Integrable.of_integral_ne_zero
    change mgf id (law h t) s≠0
    rw [mgf_y hh ht hs]
    exact exp_ne_zero _
  let S (s : ℝ) := sqrt (2*h*(t-s))
  have hS (s : ℝ) (hs : s<t) : 0<S s := by unfold S; positivity
  have SD (s : ℝ) (hs : s<t) : HasDerivAt S (-h/S s) s := by
    have H := (((hasDerivAt_id s).const_sub t).const_mul (2*h)).sqrt
      (by change 2*h*(t-s)≠0; positivity)
    convert H using 1
    · rfl
    · change -h/S s=2*h*(-1)/(2*S s)
      ring
  let F (s : ℝ) := exp (S 0-S s)
  have FD (s : ℝ) (hs : s<t) : HasDerivAt F (F s*(h/S s)) s := by
    have H := ((SD s hs).const_sub (S 0)).exp
    convert H using 1
    unfold F
    ring
  have M1 (s : ℝ) (hs : s<t) : deriv (mgf id (law h t)) s=F s*(h/S s) := by
    apply HasDerivAt.deriv
    apply (FD s hs).congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds hs] with u hu
    have h := mgf_y hh ht hu
    simpa [F,S] using h
  have hJ := (FD 0 ht).mul ((hasDerivAt_const (0:ℝ) h).div (SD 0 ht) (hS 0 ht).ne')
  have hD : HasDerivAt (fun s ↦ F s*(h/S s)) (h^2/(S 0)^2+h^2/(S 0)^3) 0 := by
    convert hJ using 1
    have hF : F 0=1 := by simp [F]
    simp only [hF,Pi.div_apply]
    field_simp
    ring
  have H := iteratedDeriv_mgf_zero hinter 2
  rw [show (2:ℕ)=1+1 by decide,iteratedDeriv_succ,iteratedDeriv_one] at H
  have he : deriv (mgf id (law h t)) =ᶠ[𝓝 0] fun s ↦ F s*(h/S s) := by
    filter_upwards [Iio_mem_nhds ht] with s hs
    exact M1 s hs
  rw [he.deriv_eq,hD.deriv] at H
  simpa [S,id,Pi.pow_apply] using H.symm

#print axioms y_second
#print axioms inverse_moment
#print axioms inverse_moments_closed
#print axioms score_means
#print axioms y_mean
#print axioms inverse_moments
#print axioms K_deriv
#print axioms L_deriv
#print axioms J_deriv
#print axioms mgf_inv_exp_K
#print axioms mgf_y
#print axioms mgf_inv_y
end Asymptotics.NIGContinuationIGMgf
end
