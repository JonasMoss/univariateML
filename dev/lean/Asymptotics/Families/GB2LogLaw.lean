module

public import UnivariateML.Family.GBTGB2
public import Asymptotics.Families.TrGammaLocal
public import Asymptotics.Edge.EndpointCurvature
public import Mathlib.Probability.Distributions.Beta
import Mathlib.MeasureTheory.Function.JacobianOneDim

set_option linter.style.header false

/-! # Common normalized log-observation law for GB2 and beta prime -/

@[expose] public section

open Set MeasureTheory ProbabilityTheory Real Filter Topology
open scoped ENNReal

namespace Asymptotics.GB2LogLaw

noncomputable section

abbrev logDensity := UnivariateML.GBTGB2.logDensity

theorem beta_normalizer (p q : ℝ) :
    UnivariateML.Beta.normalizer (p,q) = ProbabilityTheory.beta p q := rfl

theorem logDensity_eq (v a p q y : ℝ) :
    logDensity v a p q y =
      log a - UnivariateML.Beta.logBeta (p,q) +
        p * (a*(y-v)) - (p+q)*log (1+exp (a*(y-v))) := by
  have h (z : ℝ) : 1 + exp (-z) = (1+exp z)*exp (-z) := by
    rw [add_mul,one_mul,← exp_add,add_neg_cancel,exp_zero,add_comm]
  have hu (z : ℝ) : log (sigmoid z) = z-log (1+exp z) := by
    rw [sigmoid_def,log_inv,h,log_mul (by positivity) (exp_pos _).ne',log_exp]
    ring
  have hv (z : ℝ) : 1-sigmoid z = (1+exp z)⁻¹ := by
    rw [sigmoid_def,h,exp_neg]
    field_simp [exp_ne_zero]
    ring
  change log a - UnivariateML.Beta.logBeta (p,q) +
    p*log (sigmoid (a*(y-v))) + q*log (1-sigmoid (a*(y-v))) = _
  rw [hu,hv,log_inv]
  ring

theorem measurable_logDensity (v a p q : ℝ) : Measurable (logDensity v a p q) := by
  change Measurable (fun y ↦ logDensity v a p q y)
  simp_rw [logDensity_eq]
  fun_prop

theorem continuous_logDensity (v a p q : ℝ) : Continuous (logDensity v a p q) := by
  change Continuous (fun y ↦ logDensity v a p q y)
  simp_rw [logDensity_eq]
  fun_prop (disch := intro y; positivity)

def law (v a p q : ℝ) : Measure ℝ :=
  volume.withDensity (fun y ↦ ENNReal.ofReal (exp (logDensity v a p q y)))

theorem density_normalized (v : ℝ) {a p q : ℝ} (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    (∫⁻ y, ENNReal.ofReal (exp (logDensity v a p q y))) = 1 := by
  let u (y : ℝ) := sigmoid (a*(y-v))
  let d (y : ℝ) := u y*(1-u y)*a
  have hder (y : ℝ) : HasDerivWithinAt u (d y) univ y := by
    apply HasDerivAt.hasDerivWithinAt
    exact (hasDerivAt_sigmoid _).comp y (((hasDerivAt_id y).sub_const v).const_mul a)
      |>.congr_deriv (by dsimp [d]; ring)
  have hu : InjOn u univ := fun x _ y _ h ↦ by
    have he := mul_left_cancel₀ ha.ne' (sigmoid_injective h)
    linarith only [he]
  have hr : u '' univ = Ioo 0 1 := by
    rw [← range_sigmoid]
    ext z
    constructor
    · rintro ⟨y,_,hy⟩
      exact ⟨a*(y-v),hy⟩
    · rintro ⟨t,rfl⟩
      refine ⟨v+t/a,mem_univ _,congrArg sigmoid ?_⟩
      field_simp
      ring
  have hd (y : ℝ) : exp (logDensity v a p q y) =
      |d y| * betaPDFReal p q (u y) := by
    have h₁ : 0 < u y := sigmoid_pos _
    have h₂ : 0 < 1-u y := sub_pos.mpr (sigmoid_lt_one _)
    have hd' : 0 < d y := mul_pos (mul_pos h₁ h₂) ha
    have hB : 0 < ProbabilityTheory.beta p q := beta_pos hp hq
    rw [abs_of_pos hd',betaPDFReal,ite_eq_left ⟨h₁,sigmoid_lt_one _⟩]
    change exp (log a-UnivariateML.Beta.logBeta (p,q)+p*log (u y)+q*log (1-u y)) = _
    unfold UnivariateML.Beta.logBeta
    rw [beta_normalizer,Real.rpow_def_of_pos h₁,Real.rpow_def_of_pos h₂]
    rw [show log a-log (ProbabilityTheory.beta p q)+p*log (u y)+q*log (1-u y) =
      (log (u y)+log (1-u y)+log a-log (ProbabilityTheory.beta p q)) +
        (log (u y)*(p-1)+log (1-u y)*(q-1)) by ring]
    rw [exp_add,exp_sub,exp_add,exp_add,exp_log h₁,exp_log h₂,exp_log ha,exp_log hB,exp_add]
    dsimp [d]
    ring
  have h := lintegral_image_eq_lintegral_abs_deriv_mul MeasurableSet.univ
    (fun y _ ↦ hder y) hu (betaPDF p q)
  rw [hr,Measure.restrict_univ] at h
  simp_rw [hd,ENNReal.ofReal_mul (abs_nonneg _)]
  change (∫⁻ y, ENNReal.ofReal |d y| * betaPDF p q (u y)) = 1
  rw [← h,← lintegral_betaPDF_eq_one hp hq,← lintegral_indicator measurableSet_Ioo]
  apply lintegral_congr
  intro x
  by_cases hx : x ∈ Ioo (0:ℝ) 1
  · simp [hx]
  · rw [Set.indicator_of_notMem hx]
    by_cases hz : x ≤ 0
    · exact (betaPDF_eq_zero_of_nonpos hz).symm
    · exact (betaPDF_eq_zero_of_one_le (le_of_not_gt (fun hlt ↦ hx ⟨lt_of_not_ge hz,hlt⟩))).symm

theorem law_isProbabilityMeasure (v : ℝ) {a p q : ℝ} (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    IsProbabilityMeasure (law v a p q) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ]
  exact density_normalized v ha hp hq

theorem law_volume_ac (v a p q : ℝ) : (volume : Measure ℝ) ≪ law v a p q := by
  apply withDensity_absolutelyContinuous' ((measurable_logDensity v a p q).exp.ennreal_ofReal.aemeasurable)
  exact ae_of_all _ fun y ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne'

theorem integrable_exp_logDensity (v : ℝ) {a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    Integrable (fun y ↦ exp (logDensity v a p q y)) := by
  exact (lintegral_ofReal_ne_top_iff_integrable
    (measurable_logDensity v a p q).exp.aestronglyMeasurable
    (ae_of_all _ fun _ ↦ (exp_pos _).le)).mp (by rw [density_normalized v ha hp hq]; simp)

theorem lintegral_law_exp (v a p q : ℝ) (g : ℝ → ℝ) (hg : Measurable g) :
    (∫⁻ y, ENNReal.ofReal (exp (g y)) ∂law v a p q) =
      ∫⁻ y, ENNReal.ofReal (exp (logDensity v a p q y+g y)) := by
  rw [law,lintegral_withDensity_eq_lintegral_mul _
    ((measurable_logDensity v a p q).exp.ennreal_ofReal) (by fun_prop)]
  apply lintegral_congr
  intro y
  rw [exp_add,ENNReal.ofReal_mul (exp_pos _).le]
  rfl

/-- Shift the two beta shapes in opposite directions, preserving their sum. -/
theorem integrable_exp (v : ℝ) {a p q t : ℝ} (ha : 0 < a)
    (_hp : 0 < p) (_hq : 0 < q) (hpt : 0 < p+t/a) (hqt : 0 < q-t/a) :
    Integrable (fun y ↦ exp (t*y)) (law v a p q) := by
  let C := UnivariateML.Beta.logBeta (p+t/a,q-t/a)-UnivariateML.Beta.logBeta (p,q)+t*v
  have he (y : ℝ) : logDensity v a p q y+t*y =
      C+logDensity v a (p+t/a) (q-t/a) y := by
    rw [logDensity_eq,logDensity_eq]
    dsimp [C]
    rw [show p+t/a+(q-t/a)=p+q by ring]
    field_simp
    ring
  apply (lintegral_ofReal_ne_top_iff_integrable (by fun_prop)
    (ae_of_all _ fun y ↦ (exp_pos (t*y)).le)).mp
  rw [lintegral_law_exp v a p q _ (by fun_prop)]
  simp_rw [he,exp_add,ENNReal.ofReal_mul (exp_pos _).le]
  rw [lintegral_const_mul' _ _ ENNReal.ofReal_ne_top,density_normalized v ha hpt hqt,mul_one]
  exact ENNReal.ofReal_ne_top

theorem expSet_interior (v : ℝ) {a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    (0:ℝ) ∈ _root_.interior (integrableExpSet (fun y : ℝ ↦ y) (law v a p q)) := by
  apply interior_mono (s := {t : ℝ | 0 < p+t/a ∧ 0 < q-t/a})
  · intro t ht
    change Integrable (fun y ↦ exp (t*y)) (law v a p q)
    exact integrable_exp v ha hp hq ht.1 ht.2
  · have ho : IsOpen {t : ℝ | 0 < p+t/a ∧ 0 < q-t/a} :=
      (isOpen_lt continuous_const (by fun_prop : Continuous (fun t : ℝ ↦ p+t/a))).inter
        (isOpen_lt continuous_const (by fun_prop : Continuous (fun t : ℝ ↦ q-t/a)))
    rw [ho.interior_eq]
    simpa using And.intro hp hq

/-- The square-root envelope is integrable, including at truths having
no first moment on the original positive-observation scale. -/
theorem integrable_inverse_root (v : ℝ) {a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    Integrable (fun y ↦ exp (-logDensity v a p q y/2)) (law v a p q) := by
  let C := -(log a)/2-UnivariateML.Beta.logBeta (p,q)/2+
    UnivariateML.Beta.logBeta (p/2,q/2)
  have he (y : ℝ) : logDensity v a p q y + (-logDensity v a p q y/2) =
      C+logDensity v a (p/2) (q/2) y := by
    simp_rw [logDensity_eq]
    dsimp [C]
    ring
  apply (lintegral_ofReal_ne_top_iff_integrable (by
    exact ((measurable_logDensity v a p q).neg.div_const 2).exp.aestronglyMeasurable)
    (ae_of_all _ fun y ↦ (exp_pos _).le)).mp
  rw [lintegral_law_exp v a p q (fun y ↦ -logDensity v a p q y/2) (by exact ((measurable_logDensity v a p q).neg.div_const 2))]
  simp_rw [he,exp_add,ENNReal.ofReal_mul (exp_pos _).le]
  rw [lintegral_const_mul' _ _ ENNReal.ofReal_ne_top,
    density_normalized v ha (half_pos hp) (half_pos hq),mul_one]
  exact ENNReal.ofReal_ne_top

/-- The physical Pareto log kernel of `Edge/EndpointCurvature` is the GB2
log-observation density, shifted by the Jacobian. -/
theorem pareto_eq {y s q g p : ℝ} (hp : 0 < p) (hq : 0 < q) :
    EndpointCurvature.pareto g p y s q = logDensity (log s) g p q (log y) - log y := by
  rw [EndpointCurvature.pareto,logDensity_eq,Special.logBeta_eq hq hp,Special.logBeta_eq hp hq,
    add_comm q p]
  ring

end
end Asymptotics.GB2LogLaw
