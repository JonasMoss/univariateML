module

public import Asymptotics.Families.NIGContinuationIGLaw
public import Mathlib.Probability.Moments.Basic
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
open Asymptotics.NIGContinuationIGLaw UnivariateML.NIGFaces
namespace Asymptotics.NIGSecondLevyLaplace

/-- Exact negative-argument Laplace transform, using the already
normalized positive-rate IG density as the exponential tilt. -/
theorem levy_mgf {h s : ℝ} (hh : 0<h) (hs : s<0) :
    mgf id (law h 0) s=exp (-sqrt (2*h*(-s))) := by
  have ht : 0 < -s := neg_pos.mpr hs
  have hd := (NIGDistinctEscape.igDensity_continuous hh (by norm_num : (0:ℝ)≤0)).measurable
  rw [mgf,law,integral_withDensity_eq_integral_toReal_smul hd.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_nonneg h 0 _),smul_eq_mul,id_eq]
  have he (x : ℝ) : igDensity h 0 x*exp (s*x)=
      exp (-sqrt (2*h*(-s)))*igDensity h (-s) x := by
    by_cases hx : 0<x
    · unfold igDensity
      rw [ite_eq_left hx,ite_eq_left hx]
      simp only [mul_zero,zero_mul,sqrt_zero,zero_sub,sub_zero,neg_div]
      have H : exp (-(h/(2*x)))*exp (s*x)=
          exp (-sqrt (2*h*(-s)))*exp (sqrt (2*h*(-s))-h/(2*x)- -s*x) := by
        rw [←exp_add,←exp_add]
        congr 1 <;> ring
      linear_combination sqrt (h/(2*π*x^3))*H
    · simp [igDensity,hx]
  simp_rw [he]
  rw [integral_const_mul]
  have H := ofReal_integral_eq_lintegral_ofReal (density_integrable hh ht)
      (ae_of_all _ (density_nonneg h (-s)))
  rw [density_mass hh ht,ENNReal.ofReal_eq_one] at H
  rw [H,mul_one]

/-- The normalized sum has the same negative-argument Laplace
transform for every positive sample size. No stable approximation is
needed on the fixed tangential Levy subface. -/
theorem normalized_sum_mgf {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h s : ℝ} (hh : 0<h) (hs : s<0)
    (sample : IIDSample P (law h 0)) {n : ℕ} (hn : 0<n) :
    mgf (fun ω ↦ ((n:ℝ)^2)⁻¹*(∑ i∈Finset.range n,sample.obs i ω)) P s =
      exp (-sqrt (2*h*(-s))) := by
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hn2 : 0<(n:ℝ)^2 := by positivity
  have hs' : ((n:ℝ)^2)⁻¹*s<0 := mul_neg_of_pos_of_neg (by positivity) hs
  rw [mgf_const_mul]
  rw [show (fun ω ↦ ∑ i∈Finset.range n,sample.obs i ω) = ∑ i∈Finset.range n,sample.obs i from by funext ω; simp]
  rw [sample.independent.mgf_sum₀ (fun i ↦ (sample.law i).aemeasurable)]
  have H (i : ℕ) : mgf (sample.obs i) P (((n:ℝ)^2)⁻¹*s)=exp (-sqrt (2*h*(-(((n:ℝ)^2)⁻¹*s)))) := by
    rw [← mgf_id_map (sample.law i).aemeasurable,(sample.law i).map_eq]
    exact levy_mgf hh hs'
  simp_rw [H,Finset.prod_const,Finset.card_range,←Real.exp_nat_mul]
  congr 1
  have he : 2*h*(-(((n:ℝ)^2)⁻¹*s))=(2*h*(-s))/(n:ℝ)^2 := by
    field_simp
  rw [he,sqrt_div (mul_nonneg (mul_nonneg (by norm_num : (0:ℝ)≤2) hh.le) (neg_nonneg.mpr hs.le)),sqrt_sq hnR.le]
  field_simp

#print axioms levy_mgf
#print axioms normalized_sum_mgf
end Asymptotics.NIGSecondLevyLaplace
