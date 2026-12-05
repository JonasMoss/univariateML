module

public import Asymptotics.Families.NIGContinuationIGQuadratic
public import Asymptotics.Families.NIGContinuationIGScoreMoments
public import Asymptotics.Families.NIGContinuationIGMgf
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.NIGContinuationIGLaw Asymptotics.NIGContinuationIGInformation
open Asymptotics.NIGContinuationIGMgf Asymptotics.NIGContinuationIGQuadratic
open Asymptotics.NIGContinuationIGConfinement
namespace Asymptotics.NIGContinuationIGHessianMean

noncomputable def basis (x : ℝ) : Fin 9→ℝ :=
  ![x^2,x,1,x⁻¹,(x⁻¹)^2,(x⁻¹)^3,(x⁻¹)^4,(x⁻¹)^5,(x⁻¹)^6]

noncomputable def coeff (h t a b c d : ℝ) : Fin 9→ℝ :=
  let S := sqrt (2*h*t)
  let C := a/(2*h)+a*t/S+b*h/S+c*t-d*h*t^2/(2*S)
  let p := -a/2+3*c/2+3*d/8
  let q := -h*c/2-3*h*d/4
  let r := h^2*d/8
  let g1 := 2*(a*t+h*b)-h*t^2*d
  let g2 := 4*a*b-2*d*(a*t^2+2*h*t*b)
  ![b^2,-2*b*C,C^2-2*b*p-a^2/(2*h^2)+2*b*c+g2/(2*S)-g1^2/(4*S^3),
    2*C*p-2*b*q,
    p^2+2*C*q-2*b*r-3*a*d/2+3*c^2/2-a*c+3*d*c/4-3*d^2/8,
    2*p*q+2*C*r-3*h*d*c-h*c^2+h*a*d/2-3*h*d^2/8,
    q^2+2*p*r+3*h^2*d^2/4+3*h^2*d*c/4,
    2*q*r-h^3*d^2/8,r^2]

theorem laurent_expansion {h t a b c d x : ℝ} (hh : 0<h) (ht : 0<t) (hx : 0<x) :
    (projection h t a b c d x)^2+second h t a b c d x =
      ∑ i : Fin 9, coeff h t a b c d i*basis x i := by
  unfold projection shapeScore rateScore locationScore noiseScore second coeff basis
  simp only [Fin.sum_univ_succ,Fin.sum_univ_zero,Matrix.cons_val_zero,Matrix.cons_val_succ]
  field_simp
  ring

theorem basis_integrable {h t : ℝ} (hh : 0<h) (ht : 0<t) (i : Fin 9) :
    Integrable (fun x ↦ basis x i) (law h t) := by
  letI : IsProbabilityMeasure (law h t) :=
    ⟨by simp [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,density_mass hh ht]⟩
  fin_cases i
  · exact power_integrable hh ht 2
  · simpa [basis] using power_integrable hh ht 1
  · exact integrable_const _
  · simpa [basis] using inverse_power_integrable hh ht 1
  · exact inverse_power_integrable hh ht 2
  · exact inverse_power_integrable hh ht 3
  · exact inverse_power_integrable hh ht 4
  · exact inverse_power_integrable hh ht 5
  · exact inverse_power_integrable hh ht 6

/-- Information identity for the actual joint IG positive-support
second-order coefficient, including the threshold and noise directions. -/
theorem mean_second_plus_score_sq {h t : ℝ} (hh : 0<h) (ht : 0<t) (a b c d : ℝ) :
    (∫ x, (projection h t a b c d x)^2+second h t a b c d x ∂law h t)=0 := by
  letI : IsProbabilityMeasure (law h t) :=
    ⟨by simp [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,density_mass hh ht]⟩
  have H : (fun x ↦ (projection h t a b c d x)^2+second h t a b c d x) =ᵐ[law h t]
      fun x ↦ ∑ i : Fin 9, coeff h t a b c d i*basis x i := by
    filter_upwards [positive_side hh ht] with x hx
    exact laurent_expansion hh ht hx
  rw [integral_congr_ae H,integral_finsetSum _ (fun i _ ↦ (basis_integrable hh ht i).const_mul _)]
  simp only [integral_const_mul,Fin.sum_univ_succ,Fin.sum_univ_zero,basis,Matrix.cons_val_zero,Matrix.cons_val_succ,
    integral_const,probReal_univ,one_smul]
  rw [y_mean hh ht,y_second hh ht,inverse_moment hh ht 2,inverse_moment hh ht 3,
    inverse_moment hh ht 4,inverse_moment hh ht 5,inverse_moment hh ht 6]
  rw [show (∫ x : ℝ,x⁻¹ ∂law h t)=(momentPoly 1).eval (sqrt (2*h*t))/h by simpa using inverse_moment hh ht 1]
  let S := sqrt (2*h*t)
  have hS : 0<S := by unfold S; positivity
  have hS2 : S^2=2*h*t := sq_sqrt (by positivity)
  have hT : t=S^2/(2*h) := by rw [hS2]; field_simp
  simp only [coeff,Matrix.cons_val_zero,Matrix.cons_val_succ]
  change _ = _
  -- replace the square-root by its local abbreviation before substituting t
  rw [←show S=sqrt (2*h*t) from rfl]
  norm_num [momentPoly]
  rw [hT]
  field_simp
  ring

#print axioms mean_second_plus_score_sq
end Asymptotics.NIGContinuationIGHessianMean
end
