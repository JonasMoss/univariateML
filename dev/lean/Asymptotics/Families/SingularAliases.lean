module

public import Asymptotics.Families.Foldnorm
public import Asymptotics.Singular.SkewNormal
public import UnivariateML.Family.Endpoint2GeneralizedBeta
public import UnivariateML.Family.TLHeldScale
import all Asymptotics.Families.Foldnorm
import all UnivariateML.Family.Endpoint2GeneralizedBeta
import all UnivariateML.Family.TLHeldScale
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false

public section

open Real Set MeasureTheory ProbabilityTheory

namespace Asymptotics.SingularAliases

/-- On the power ridge, the likelihood depends on the product of the
two positive shapes, not on either shape individually. -/
theorem genBeta_ridge {n : ℕ} (x : Fin n → ℝ) (hx : ∀ i, 0 < x i)
    {b p c p' c' : ℝ} (hb : 0 < b) (hp : 0 < p) (hc : 0 < c)
    (hp' : 0 < p') (hc' : 0 < c') (hprod : p*c = p'*c') :
    UnivariateML.Endpoint2GeneralizedBeta.logLik x b p 1 c =
      UnivariateML.Endpoint2GeneralizedBeta.logLik x b p' 1 c' := by
  rw [UnivariateML.Endpoint2GeneralizedBeta.ridge_formula hx hb hp hc,
    UnivariateML.Endpoint2GeneralizedBeta.ridge_formula hx hb hp' hc',hprod]

/-- The two uniform representations are genuinely identical quantile
functions when the scale of the second representation is doubled. -/
theorem tukey_uniform_alias (u : ℝ) (_hu : u ∈ Icc 0 1) :
    UnivariateML.TLHeldScale.Q 1 u = 2 * UnivariateML.TLHeldScale.Q 2 u := by
  norm_num [UnivariateML.TLHeldScale.Q,UnivariateML.LocScaleTukeyLambda.quantile,
    Real.rpow_two]
  ring

/-- In reported coordinates the folded-normal location score vanishes
identically at symmetry; this also gives the zero information entry for
a fixed scale. -/
theorem foldnorm_score_zero (x : ℝ) (p : Foldnorm.Parameter) (h : p 0 = 0) :
    Foldnorm.score x p 0 = 0 := by
  norm_num [Foldnorm.score,Foldnorm.z,h,Foldnorm.T]

theorem foldnorm_information_zero_row (p : Foldnorm.Parameter) (h : p 0 = 0)
    (j : Fin 2) : Foldnorm.information p 0 j = 0 := by
  unfold Foldnorm.information
  simp only [foldnorm_score_zero _ p h]
  simp

theorem foldnorm_scale_score (x : ℝ) (p : Foldnorm.Parameter) (h : p 0 = 0) :
    Foldnorm.score x p 1 = -(p 1)⁻¹ + x^2/(p 1)^3 := by
  simp [Foldnorm.score,h]

/-- The second location derivative is exactly collinear with the
scale score at symmetry, explaining the need for a fourth-order
chart when scale is free. -/
theorem foldnorm_location_curvature (x : ℝ) (p : Foldnorm.Parameter)
    (h : p 0 = 0) (hs : 0 < p 1) :
    Foldnorm.hessianMatrix x p 0 0 = Foldnorm.score x p 1 / p 1 := by
  rw [foldnorm_scale_score x p h]
  norm_num [Foldnorm.hessianMatrix,Foldnorm.z,h,Foldnorm.T]
  field_simp

theorem foldnorm_information_scale_pos (p : Foldnorm.Parameter)
    (h : p 0 = 0) (hs : 0 < p 1) : 0 < Foldnorm.information p 1 1 := by
  rw [Foldnorm.information,covariance_self (Foldnorm.score_memLp ⟨h.ge,hs⟩ 1).aemeasurable]
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hz
  have hae := ae_eq_integral_of_variance_eq_zero (Foldnorm.score_memLp ⟨h.ge,hs⟩ 1) hz
  let c := ∫ y, Foldnorm.score y p 1 ∂Foldnorm.law p
  have hc : Continuous (fun y ↦ Foldnorm.score y p 1) :=
    (PiLp.continuous_apply 2 _ 1).comp (Foldnorm.continuous_score p)
  have ham : MeasurableSet {y : ℝ | Foldnorm.score y p 1 = c} :=
    measurableSet_eq_fun hc.measurable measurable_const
  have hgauss : ∀ᵐ y ∂gaussianReal (p 0) (Foldnorm.varNN p), Foldnorm.score y p 1 = c := by
    change ∀ᵐ y ∂(gaussianReal (p 0) (Foldnorm.varNN p)).map abs, Foldnorm.score y p 1 = c at hae
    rw [ae_map_iff continuous_abs.measurable.aemeasurable ham] at hae
    filter_upwards [hae] with y hy
    rw [foldnorm_scale_score y p h]
    rw [foldnorm_scale_score (|y|) p h, sq_abs] at hy
    exact hy
  have hac : (volume : Measure ℝ) ≪ gaussianReal (p 0) (Foldnorm.varNN p) := by
    rw [gaussianReal_of_var_ne_zero _ (Foldnorm.varNN_ne p hs)]
    apply withDensity_absolutelyContinuous' (measurable_gaussianPDF _ _).aemeasurable
    exact ae_of_all _ fun y ↦ (gaussianPDF_pos _ (Foldnorm.varNN_ne p hs) y).ne'
  have he := Measure.eq_of_ae_eq (hac.ae_eq hgauss) hc continuous_const
  have h0 := congrFun he 0
  have h1 := congrFun he 1
  rw [foldnorm_scale_score 0 p h] at h0
  rw [foldnorm_scale_score 1 p h] at h1
  norm_num at h0 h1
  have hh : 0 < ((p 1)^3)⁻¹ := by positivity
  linarith

/-- At a fixed direct scale the skew-normal chart is constrained by
the exact quadratic relation, so the free-scale cubic limit cannot
simply be restricted to this held slice. -/
theorem skewNormal_held_scale_relation (p : EuclideanSpace ℝ (Fin 3)) :
    (Singular.SkewNormal.toCentered p 1)^2 *
      (1+(Singular.SkewNormal.tOfAlpha (p 2))^2) = (p 1)^2 := by
  change (p 1 / sqrt (1+(Singular.SkewNormal.tOfAlpha (p 2))^2))^2 *
      (1+(Singular.SkewNormal.tOfAlpha (p 2))^2) = (p 1)^2
  rw [div_pow, Real.sq_sqrt (by positivity)]
  field_simp

end Asymptotics.SingularAliases
end
