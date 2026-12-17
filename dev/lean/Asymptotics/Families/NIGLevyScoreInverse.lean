module

public import Asymptotics.Families.NIGContinuationIGMgf
public import Asymptotics.Families.NIGLevyLaw
import Mathlib.Tactic

set_option linter.style.header false

/-! # Reciprocal moments at the Lévy corner of NIG

Tilting by the reciprocal observation changes the shape from h to h−2s.
The moment recurrence is the positive-rate IG recurrence at argument
zero. Its proof here differentiates only in the reciprocal tilt.

## Deviations

These are moments of the positive distance from the threshold. The raw
distance has no finite first moment.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
open UnivariateML.NIGFaces

namespace Asymptotics.NIGLevyScore
open NIGContinuationIGLaw NIGContinuationIGMgf

variable {h s : ℝ}

theorem inverse_mgf (hh : 0 < h) (hs : 2 * s < h) :
    mgf (fun x : ℝ ↦ x⁻¹) (law h 0) s = exp ((log h-log (h-2*s))/2) := by
  have ha := sub_pos.mpr hs
  have hi : (∫ x, igDensity (h-2*s) 0 x) = 1 := by
    let _ := NIGLevyLaw.probability ha
    have hd := (NIGDistinctEscape.igDensity_continuous ha le_rfl).measurable
    have H : (∫ _ : ℝ, (1 : ℝ) ∂law (h-2*s) 0) = 1 := by simp
    rw [law,integral_withDensity_eq_integral_toReal_smul hd.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at H
    simpa only [ENNReal.toReal_ofReal (density_nonneg _ _ _),smul_eq_mul,mul_one] using H
  have hd := (NIGDistinctEscape.igDensity_continuous hh le_rfl).measurable
  rw [mgf,law,integral_withDensity_eq_integral_toReal_smul hd.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_nonneg _ _ _),smul_eq_mul]
  have he (x : ℝ) : igDensity h 0 x * exp (s*x⁻¹) =
      sqrt (h/(h-2*s)) * igDensity (h-2*s) 0 x := by
    by_cases hx : 0 < x
    · have H : sqrt (h/(2*π*x^3)) =
          sqrt (h/(h-2*s))*sqrt ((h-2*s)/(2*π*x^3)) := by
        rw [←sqrt_mul (by positivity)]
        congr 1
        field_simp
      simp only [igDensity,ite_eq_left hx,mul_zero,sqrt_zero,zero_mul,sub_zero,H]
      rw [mul_assoc,←exp_add,←mul_assoc]
      congr 2
      ring
    · simp [igDensity,hx]
  simp_rw [he]
  rw [integral_const_mul,hi,mul_one,←log_div hh.ne' ha.ne',←log_sqrt (by positivity),
    exp_log (by positivity)]

theorem inverse_interior (hh : 0 < h) :
    (0 : ℝ) ∈ interior (integrableExpSet (fun x : ℝ ↦ x⁻¹) (law h 0)) := by
  apply mem_interior_iff_mem_nhds.mpr
  filter_upwards [Iio_mem_nhds (half_pos hh)] with s hs
  change s < h/2 at hs
  apply Integrable.of_integral_ne_zero
  change mgf (fun x : ℝ ↦ x⁻¹) (law h 0) s ≠ 0
  rw [inverse_mgf hh (by linarith)]
  exact exp_ne_zero _

theorem inverse_integrable (hh : 0 < h) (n : ℕ) :
    Integrable (fun x : ℝ ↦ (x⁻¹)^n) (law h 0) :=
  integrable_pow_of_mem_interior_integrableExpSet (inverse_interior hh) n

theorem inverse_deriv (hh : 0 < h) (hs : 2 * s < h) (n : ℕ) :
    iteratedDeriv n (mgf (fun x : ℝ ↦ x⁻¹) (law h 0)) s =
      exp ((log h-log (h-2*s))/2)*(momentPoly n).eval 0/(h-2*s)^n := by
  induction n generalizing s with
  | zero => simp [momentPoly,inverse_mgf hh hs]
  | succ n ih =>
    let z (u : ℝ) := h-2*u
    have hz : 0 < z s := sub_pos.mpr hs
    have zD : HasDerivAt z (-2) s := by
      unfold z
      simpa using ((hasDerivAt_id s).const_mul 2).const_sub h
    have H := (((((zD.log hz.ne').const_sub (log h)).div_const 2).exp).mul_const
      ((momentPoly n).eval 0)).div (zD.pow n) (pow_ne_zero _ hz.ne')
    have hder : HasDerivAt
        (fun u ↦ exp ((log h-log (z u))/2)*(momentPoly n).eval 0/(z u)^n)
        (exp ((log h-log (z s))/2)*(momentPoly (n+1)).eval 0/(z s)^(n+1)) s := by
      convert H using 1
      simp only [momentPoly,Polynomial.eval_sub,Polynomial.eval_mul,Polynomial.eval_add,
        Polynomial.eval_C,Polynomial.eval_X,Pi.pow_apply,zero_mul,add_zero,sub_zero]
      rw [pow_succ]
      by_cases hn : n = 0
      · subst n
        norm_num [momentPoly]
        ring
      · have hpow : z s^(n-1)*z s = z s^n := by
          rw [←pow_succ,Nat.sub_add_cancel (Nat.one_le_iff_ne_zero.mpr hn)]
        field_simp
        ring_nf
        rw [←hpow]
        ring
    have he : iteratedDeriv n (mgf (fun x : ℝ ↦ x⁻¹) (law h 0)) =ᶠ[𝓝 s]
        (fun u ↦ exp ((log h-log (z u))/2)*(momentPoly n).eval 0/(z u)^n) := by
      filter_upwards [Iio_mem_nhds (show s < h/2 by linarith)] with u hu
      change u < h/2 at hu
      exact ih (by linarith)
    rw [iteratedDeriv_succ,he.deriv_eq,hder.deriv]

theorem inverse_moment (hh : 0 < h) (n : ℕ) :
    (∫ x : ℝ, (x⁻¹)^n ∂law h 0) = (momentPoly n).eval 0/h^n := by
  have H := iteratedDeriv_mgf_zero (inverse_interior hh) n
  rw [inverse_deriv hh (by simpa using hh)] at H
  simpa [Pi.pow_apply] using H.symm

end Asymptotics.NIGLevyScore
