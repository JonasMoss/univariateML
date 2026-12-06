module

public import Asymptotics.Families.NIGContinuousTrace
import all UnivariateML.Generic.NIGBessel
public import UnivariateML.Generic.NIG3BesselAnalytic
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

@[expose] public section

open Set Filter Topology Real MeasureTheory
open UnivariateML.NIGBessel

namespace Asymptotics.NIGDistinctEscape

noncomputable def slopeSecond (z : ℝ) : ℝ :=
  ∫ u in Ioi (0:ℝ), -(exp (-u)*u^2/(√(u*(u+2*z)))^3)

private theorem second_integrand_bound {z u : ℝ} (hz : 0<z) (hu : 0<u) :
    exp (-u)*u^2/(√(u*(u+2*z)))^3≤exp (-u)/(2*z) := by
  let Q := √(u*(u+2*z))
  have hQ : 0<Q := by dsimp [Q]; positivity
  have hQ2 : Q^2=u*(u+2*z) := sq_sqrt (by positivity)
  have hQu : u≤Q := by
    apply (sq_le_sq₀ hu.le hQ.le).mp
    have h : u^2≤Q^2 := by rw [hQ2]; nlinarith
    exact h
  have h := mul_le_mul hQu (show 2*z*u≤Q^2 by rw [hQ2]; nlinarith [sq_nonneg u])
    (by positivity) hQ.le
  apply (div_le_div_iff₀ (pow_pos hQ 3) (by positivity)).2
  nlinarith [mul_nonneg (exp_nonneg (-u)) (sub_nonneg.mpr h)]

theorem slope_hasDerivAt {z : ℝ} (hz : 0<z) : HasDerivAt slope (slopeSecond z) z := by
  apply (hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (μ:=volume.restrict (Ioi 0)) (s:=Ioi (z/2))
    (F:=fun a u : ℝ ↦ exp (-u)*(u/√(u*(u+2*a))))
    (F':=fun a u : ℝ ↦ -(exp (-u)*u^2/(√(u*(u+2*a)))^3))
    (bound:=fun u : ℝ ↦ exp (-u)/z)
    (Ioi_mem_nhds (half_lt_self hz)) ?_ (slope_int hz.le) ?_ ?_
    (int_zero.div_const z) ?_).2
  · exact Eventually.of_forall fun a ↦ (show Measurable (fun u : ℝ ↦ exp (-u)*(u/√(u*(u+2*a)))) by fun_prop).aestronglyMeasurable
  · exact (show Measurable (fun u : ℝ ↦ -(exp (-u)*u^2/(√(u*(u+2*z)))^3)) by fun_prop).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioi] with u hu a ha
    have ha' : 0<a := (half_pos hz).trans ha
    have hu' : 0<u := hu
    rw [Real.norm_eq_abs,abs_neg,abs_of_nonneg (by positivity)]
    exact (second_integrand_bound ha' hu').trans
      (div_le_div_of_nonneg_left (exp_nonneg _) hz (by linarith [show z/2<a from ha]))
  · filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioi] with u hu a ha
    have ha' : 0<a := (half_pos hz).trans ha
    have hu' : 0<u := hu
    have hQ : 0<√(u*(u+2*a)) := by positivity
    have h := ((((hasDerivAt_id a).const_mul 2).const_add u).const_mul u).sqrt (show u*(u+2*a)≠0 by positivity)
    convert ((hasDerivAt_const a u).div h hQ.ne').const_mul (exp (-u)) using 1
    · rfl
    · simp only [id_eq,mul_one,zero_mul,zero_sub]
      field_simp [hQ.ne']

theorem slopeSecond_bound {z : ℝ} (hz : 0<z) : |slopeSecond z|≤1/(2*z) := by
  unfold slopeSecond
  rw [← Real.norm_eq_abs]
  have h := norm_integral_le_of_norm_le (μ:=volume.restrict (Ioi (0:ℝ)))
    (int_zero.div_const (2*z)) (f:=fun u : ℝ ↦ -(exp (-u)*u^2/(√(u*(u+2*z)))^3))
    (by
      filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioi] with u hu
      have hu' : 0<u := hu
      rw [Real.norm_eq_abs,abs_neg,abs_of_nonneg (by positivity)]
      exact second_integrand_bound hz hu')
  rwa [integral_div,gamma_zero] at h

noncomputable def besselRatio (z : ℝ) := slope z/scaled z

noncomputable def besselRatioDerivative (z : ℝ) :=
  slopeSecond z/scaled z-(besselRatio z)^2

theorem besselRatio_bounds {z : ℝ} (hz : 0<z) :
    0<besselRatio z ∧ besselRatio z≤1/(2*z) := by
  have hs : 0<scaled z := zero_lt_one.trans_le (scaled_small_bounds hz.le).1
  refine ⟨div_pos (slope_bounds hz).1 hs,?_⟩
  unfold besselRatio
  apply (div_le_iff₀ hs).mpr
  have h := (slope_bounds hz).2
  convert h using 1 <;> ring

theorem besselRatio_hasDerivAt {z : ℝ} (hz : 0<z) :
    HasDerivAt besselRatio (besselRatioDerivative z) z := by
  have hs : 0<scaled z := zero_lt_one.trans_le (scaled_small_bounds hz.le).1
  unfold besselRatio
  convert (slope_hasDerivAt hz).div (scaled_hasDerivAt hz) hs.ne' using 1
  unfold besselRatioDerivative besselRatio
  field_simp [hs.ne']

theorem besselRatioDerivative_bound {z : ℝ} (hz : 0<z) :
    |besselRatioDerivative z|≤1/(2*z)+(1/(2*z))^2 := by
  have hs : 1≤scaled z := (scaled_small_bounds hz.le).1
  have hsp : 0<scaled z := zero_lt_one.trans_le hs
  unfold besselRatioDerivative
  calc
    _ ≤ |slopeSecond z/scaled z|+|(besselRatio z)^2| := abs_sub _ _
    _ ≤ _ := by
      rw [abs_div,abs_of_pos hsp,abs_of_nonneg (sq_nonneg (besselRatio z))]
      exact add_le_add ((div_le_self (abs_nonneg _) hs).trans (slopeSecond_bound hz))
        (pow_le_pow_left₀ (besselRatio_bounds hz).1.le (besselRatio_bounds hz).2 2)

theorem log_scaled_deriv {z : ℝ} (hz : 0<z) :
    HasDerivAt (fun t ↦ log (scaled t)) (besselRatio z) z := by
  exact (scaled_hasDerivAt hz).log (zero_lt_one.trans_le (scaled_small_bounds hz.le).1).ne'

end Asymptotics.NIGDistinctEscape
