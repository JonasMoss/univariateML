module

public import Asymptotics.Families.GB2LogLaw
public import Asymptotics.LocScale.Moments
public import Asymptotics.LogLocScale.Model

set_option linter.style.header false

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GB2.HeldBetaShapes

noncomputable section

abbrev Parameter := EuclideanSpace ℝ (Fin 2)

def loss (p q z : ℝ) : ℝ := -GB2LogLaw.logDensity 0 1 p q z

theorem loss_eq (p q z : ℝ) :
    loss p q z = UnivariateML.Beta.logBeta (p,q) - p*z + (p+q)*log (1+exp z) := by
  rw [loss,GB2LogLaw.logDensity_eq,log_one,one_mul,sub_zero]
  ring

theorem derivative_loss (p q z : ℝ) :
    HasDerivAt (loss p q) ((p+q)*sigmoid z-p) z := by
  have h := (((hasDerivAt_exp z).const_add 1).log (by positivity)).const_mul (p+q)
  have hd := (((hasDerivAt_id z).const_mul p).const_sub (UnivariateML.Beta.logBeta (p,q))).add h
  have he : HasDerivAt (fun z ↦ UnivariateML.Beta.logBeta (p,q)-p*z+
      (p+q)*log (1+exp z)) ((p+q)*(exp z/(1+exp z))-p) z := by
    convert hd using 1
    · funext x; rfl
    · ring
  simp_rw [← loss_eq] at he
  have hs : sigmoid z = exp z/(1+exp z) := by
    rw [sigmoid_def,exp_neg]
    field_simp [exp_ne_zero] <;> ring
  rwa [← hs] at he

theorem second_derivative_loss (p q z : ℝ) :
    HasDerivAt (deriv (loss p q)) ((p+q)*sigmoid z*(1-sigmoid z)) z := by
  have he : deriv (loss p q) = fun z ↦ (p+q)*sigmoid z-p :=
    funext fun z ↦ (derivative_loss p q z).deriv
  rw [he]
  convert ((hasDerivAt_sigmoid z).const_mul (p+q)).sub_const p using 1
  ring

theorem contDiff_loss (p q : ℝ) : ContDiff ℝ 2 (loss p q) := by
  have heq : loss p q = fun z ↦ UnivariateML.Beta.logBeta (p,q)-p*z+(p+q)*log (1+exp z) := funext (loss_eq p q)
  rw [heq]
  have he : ContDiff ℝ 2 (fun z : ℝ ↦ 1+exp z) := by fun_prop
  have hlog : ContDiff ℝ 2 (fun z : ℝ ↦ log (1+exp z)) := he.log (fun _ ↦ by positivity)
  exact ((contDiff_const.sub (contDiff_const.mul contDiff_id)).add (contDiff_const.mul hlog))

theorem convex_loss {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    StrictConvexOn ℝ univ (loss p q) := by
  apply StrictMono.strictConvexOn_univ_of_deriv (contDiff_loss p q).continuous
  intro x y hxy
  rw [(derivative_loss p q x).deriv,(derivative_loss p q y).deriv]
  exact sub_lt_sub_right (mul_lt_mul_of_pos_left (sigmoid_strictMono hxy) (add_pos hp hq)) _

theorem deriv_abs_le {p q : ℝ} (hp : 0 < p) (hq : 0 < q) (z : ℝ) :
    |deriv (loss p q) z| ≤ p+q := by
  rw [(derivative_loss p q z).deriv]
  have h := mul_nonneg (add_pos hp hq).le (sigmoid_pos z).le
  have hh := mul_le_mul_of_nonneg_left (sigmoid_lt_one z).le (add_pos hp hq).le
  apply abs_le.mpr
  constructor <;> linarith

theorem second_bounds {p q : ℝ} (hp : 0 < p) (hq : 0 < q) (z : ℝ) :
    0 < deriv (deriv (loss p q)) z ∧ deriv (deriv (loss p q)) z ≤ p+q := by
  rw [(second_derivative_loss p q z).deriv]
  have hs := sigmoid_pos z
  have ht := sigmoid_lt_one z
  have hsum := add_pos hp hq
  refine ⟨by positivity,?_⟩
  have h₁ := mul_le_mul_of_nonneg_left ht.le hsum.le
  have h₂ := mul_le_mul_of_nonneg_left (show 1-sigmoid z ≤ 1 by linarith)
    (mul_pos hsum hs).le
  linarith

theorem base_integrable {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    Integrable (LocScale.baseDensity (loss p q)) := by
  have he : LocScale.baseDensity (loss p q) = fun z ↦ exp (GB2LogLaw.logDensity 0 1 p q z) := by funext z; simp [LocScale.baseDensity,loss]
  rw [he]
  exact GB2LogLaw.integrable_exp_logDensity 0 one_pos hp hq

theorem base_integral {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    (∫ z, LocScale.baseDensity (loss p q) z) = 1 := by
  have h := congrArg ENNReal.toReal (GB2LogLaw.density_normalized 0 one_pos hp hq)
  rw [← integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun z ↦ (exp_pos _).le)
    ((continuous_exp.comp (GB2LogLaw.continuous_logDensity 0 1 p q)).measurable.aestronglyMeasurable)] at h
  have he : LocScale.baseDensity (loss p q) = fun z ↦ exp (GB2LogLaw.logDensity 0 1 p q z) := by funext z; simp [LocScale.baseDensity,loss]
  rw [he]
  simpa using h

theorem base_pow_integrable {p q : ℝ} (hp : 0 < p) (hq : 0 < q) (n : ℕ) :
    Integrable (fun z ↦ LocScale.baseDensity (loss p q) z*z^n) := by
  let ν := GB2LogLaw.law 0 1 p q
  have hi : Integrable (fun z : ℝ ↦ z^n) ν :=
    integrable_pow_of_mem_interior_integrableExpSet (GB2LogLaw.expSet_interior 0 one_pos hp hq) n
  change Integrable (fun z : ℝ ↦ z^n)
    (volume.withDensity (fun z ↦ ENNReal.ofReal (exp (GB2LogLaw.logDensity 0 1 p q z)))) at hi
  have hm : Measurable (fun z ↦ ENNReal.ofReal (exp (GB2LogLaw.logDensity 0 1 p q z))) :=
    (GB2LogLaw.measurable_logDensity 0 1 p q).exp.ennreal_ofReal
  rw [integrable_withDensity_iff hm (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi
  simpa [LocScale.baseDensity,loss,ENNReal.toReal_ofReal (exp_pos _).le,mul_comm] using hi

theorem weighted_integrable {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    Integrable (fun z ↦ LocScale.baseDensity (loss p q) z *
      ((1+z^2)*(1+deriv (loss p q) z^2+|deriv (deriv (loss p q)) z|))) := by
  let d := LocScale.baseDensity (loss p q)
  have hd : Continuous d := continuous_exp.comp (contDiff_loss p q).continuous.neg
  have hD := (contDiff_loss p q).continuous_deriv (by norm_num)
  have hE := ((contDiff_loss p q).deriv' (n := 1)).continuous_deriv (by norm_num)
  have hi := ((base_integrable hp hq).add (base_pow_integrable hp hq 2)).const_mul
    (1+(p+q)^2+(p+q))
  apply hi.mono' ((hd.mul ((continuous_const.add (continuous_id.pow 2)).mul
    ((continuous_const.add (hD.pow 2)).add hE.abs))).measurable.aestronglyMeasurable)
  exact ae_of_all _ fun z ↦ by
    have hd0 : 0 ≤ d z := (exp_pos _).le
    have h1 := pow_le_pow_left₀ (abs_nonneg _) (deriv_abs_le hp hq z) 2
    rw [sq_abs] at h1
    have h2 := second_bounds hp hq z
    change ‖d z*((1+z^2)*(1+deriv (loss p q) z^2+|deriv (deriv (loss p q)) z|))‖ ≤ _
    rw [norm_of_nonneg (by positivity [hd0]),abs_of_pos h2.1]
    change d z * ((1+z^2)*(1+deriv (loss p q) z^2+deriv (deriv (loss p q)) z)) ≤
      (1+(p+q)^2+(p+q))*(d z+d z*z^2)
    calc
      _ ≤ d z*((1+z^2)*(1+(p+q)^2+(p+q))) :=
        mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left (by linarith [h2.2]) (by positivity)) hd0
      _ = _ := by ring

theorem source_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p q : ℝ} (hp : 0 < p) (hq : 0 < q)
    {θ : Parameter} (hθ : θ ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law (loss p q) θ)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (LocScale.logDensity (loss p q)) LocScale.domain m) :
    Consistent P m.estimate θ ∧ Efficient P m.estimate θ (LocScale.information (loss p q) θ) := by
  let := LocScale.isProbabilityMeasure_law hθ (contDiff_loss p q).continuous
    (base_integrable hp hq) (base_integral hp hq)
  have h := LocScale.scoreMoments_and_curvature (contDiff_loss p q) hθ
    (weighted_integrable hp hq) (fun z ↦ (second_bounds hp hq z).1.le)
    (second_bounds hp hq 0).1
  have hr := LocScale.remainderMoments_of_bounded_second_deriv (contDiff_loss p q) hθ
    (fun z ↦ by rw [abs_of_pos (second_bounds hp hq z).1]; exact (second_bounds hp hq z).2)
    (LocScale.affine_sq_memLp_of_fourth_moment hθ (contDiff_loss p q).continuous
      (base_pow_integrable hp hq 4)) h.2
  exact LocScale.mle_limit hθ (convex_loss hp hq).convexOn sample h.1 hr m hm

/-- In the held-beta-shapes regime the remaining reported coordinates
are (power a, physical scale b), without changing the data law. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p q : ℝ} (hp : 0 < p) (hq : 0 < q)
    {θ : Parameter} (hθ : θ ∈ LogLocScale.shapeScaleDomain)
    (sample : IIDSample P (LogLocScale.shapeScaleLaw (loss p q) false θ))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (LogLocScale.shapeScaleLogDensity (loss p q) false)
      LogLocScale.shapeScaleDomain m) :
    Consistent P m.estimate θ ∧ Efficient P m.estimate θ
      (LogLocScale.shapeScaleInformation (loss p q) false θ) := by
  apply LogLocScale.mle_limit_shapeScale false hθ _ sample m hm
  exact fun s est hmax ↦ source_mle_limit hp hq
    ((LogLocScale.toLatent_mem false θ).mpr hθ) s est hmax

theorem logDensity_eq {p q : ℝ} (y : LogLocScale.Positive) {θ : Parameter}
    (hθ : θ ∈ LogLocScale.shapeScaleDomain) :
    LogLocScale.shapeScaleLogDensity (loss p q) false y θ =
      GB2LogLaw.logDensity (log (θ 1)) (θ 0) p q (log (y:ℝ))-log (y:ℝ) := by
  rw [LogLocScale.shapeScaleLogDensity_eq _ _ _ hθ]
  simp [LogLocScale.sign,loss_eq,GB2LogLaw.logDensity_eq]
  rw [log_div y.property.ne' hθ.2.ne']
  ring

end
end Asymptotics.GB2.HeldBetaShapes
