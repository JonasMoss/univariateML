module

public import Asymptotics.Families.FKMLMixedScalePeak
import all Asymptotics.Families.FKMLMixedScore
import all Asymptotics.Families.FKMLRegularScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Scale information at a fractional FKML endpoint

## Deviations
Issue #114. Both shapes are held fixed. The identity uses integrability
of the curvature, proved here for a finite opposite endpoint below one half.
Scale is varied at fixed fast endpoint.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLRegular Asymptotics.FKMLGlobal Asymptotics.FKMLFractional
namespace Asymptotics.FKMLMixed

variable {t r p : ℝ}

def S (t r p : ℝ) := score t r p 0

/-- Derivative of the log-scale score with respect to gap distance. -/
def slopeS (t r p : ℝ) :=
  -FKMLFractionalDensity.score t r p - gap t r p * FKMLFractionalDensity.curvature t r p

def scaleCurv (t r p : ℝ) := gap t r p * slopeS t r p

theorem derivS (ht : 0 < t) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (S t r) (slopeS t r p * jac t r p) p := by
  have h : HasDerivAt (FKMLFractionalDensity.score t r)
      (FKMLFractionalDensity.curvature t r p * jac t r p) p :=
    FKMLFractionalDensity.curvature_derivative ht hp
  have he : S t r = fun u ↦ -1 - gap t r u * FKMLFractionalDensity.score t r u :=
    funext (scale_gap ht r)
  rw [he]
  convert ((gap_deriv ht hp).mul h).const_sub (-1) using 1
  unfold slopeS
  ring

theorem gap_derivS (ht : 0 < t) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (S t r ∘ cdfGap t r) (slopeS t r p) (gap t r p) := by
  have he : cdfGap t r (gap t r p) = p := gap_cdf_eq ht r hp
  have h : HasDerivAt (S t r) (slopeS t r p * jac t r p) (cdfGap t r (gap t r p)) := by
    rw [he]; exact derivS ht hp
  simpa only [mul_inv_cancel_right₀ (jac_pos (r := r) ht hp).ne'] using
    h.comp _ (cdfGap_deriv ht r hp)

theorem measurable_slopeS (t r : ℝ) : Measurable (slopeS t r) := by
  have hg := measurable_gap t r
  unfold slopeS FKMLFractionalDensity.curvature FKMLFractionalDensity.score
  fun_prop

theorem slopeS_bound (ht : 0 < t) (hr : 0 < r) (hp : p ∈ Ioo (0 : ℝ) 1)
    {W : ℝ} (h : ∀ u ∈ Ioo (0 : ℝ) 1, gap t r u - gap t r p ≤ (1 - p) ^ r / 2 →
      |S t r u - S t r p| ≤ W * |gap t r u - gap t r p|) : |slopeS t r p| ≤ |W| := by
  rw [← (gap_derivS (r := r) ht hp).deriv,← Real.norm_eq_abs]
  apply norm_deriv_le_of_lip' (abs_nonneg _)
  have hy := sub_pos.mpr hp.2
  have hg := gap_inside ht hr hp
  filter_upwards [Ioo_mem_nhds hg.1 hg.2,
    ge_mem_nhds (show gap t r p < gap t r p + (1-p)^r / 2 from
      lt_add_of_pos_right _ (by positivity))] with y h₁ h₂
  obtain ⟨u,hu,rfl⟩ := solve_gap ht hr h₁
  simp only [Function.comp_apply,cdfGap,gap_cdf_eq ht r hu,gap_cdf_eq ht r hp,Real.norm_eq_abs]
  exact (h u hu (by linarith)).trans (mul_le_mul_of_nonneg_right (le_abs_self _) (abs_nonneg _))

section Finite
variable (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) (1 / 2))
include ht hr

theorem slopeS_int : Integrable (slopeS t r) unitLaw := by
  obtain ⟨W,_,hi,h⟩ := scale_increment (q := ((0,1),t,r)) ht hr
  apply hi.abs.mono' (measurable_slopeS t r).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  rw [Real.norm_eq_abs]
  exact slopeS_bound (by linarith [ht.1]) hr.1 hp (h p hp)

theorem scaleCurv_int : Integrable (scaleCurv t r) unitLaw := by
  have ht0 : 0 < t := by linarith [ht.1]
  apply ((slopeS_int ht hr).abs.const_mul (1+t/r)).mono'
    (((measurable_gap t r).mul (measurable_slopeS t r)).aestronglyMeasurable)
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  have hg := gap_inside ht0 hr.1 hp
  simp only [Pi.mul_apply,Real.norm_eq_abs,abs_mul,abs_of_pos hg.1]
  exact mul_le_mul_of_nonneg_right hg.2.le (abs_nonneg _)

theorem scale_info_pos : 0 < info t r 0 0 :=
  (moments ht ⟨by linarith [hr.1],hr.2⟩).posDef.diag_pos

end Finite

variable (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
include ht hr

private theorem second : (∫ p, S t r p ^ 2 ∂unitLaw) = info t r 0 0 := by
  have h := (moments ht hr).centered (EuclideanSpace.single 0 1)
  simp [EuclideanSpace.inner_single_right] at h
  simp [info,scoreCovariance,covariance,h,S,sq]

private def truncS (c x : ℝ) := x / (1 + c*x^2)
private def truncD (c x : ℝ) := (1 - c*x^2) / (1 + c*x^2)^2

omit ht hr in
private theorem trunc_deriv {c : ℝ} (hc : 0 < c) (x : ℝ) :
    HasDerivAt (truncS c) (truncD c x) x := by
  have h := hasDerivAt_id' x
  convert h.div (((h.pow 2).const_mul c).const_add 1)
    (by simp only [Pi.pow_apply]; positivity) using 1
  · rfl
  unfold truncD
  simp only [Pi.pow_apply]
  ring

omit ht hr in
private theorem trunc_end {c : ℝ} (hc : 0 < c) {l : Filter ℝ} {f g : ℝ → ℝ}
    (hf : Tendsto f l (𝓝 0)) :
    Tendsto (fun p ↦ f p * truncS c (g p)) l (𝓝 0) := by
  rw [tendsto_zero_iff_norm_tendsto_zero]
  have h := (tendsto_zero_iff_norm_tendsto_zero.mp hf).mul_const (1+1/c)
  rw [zero_mul] at h
  apply squeeze_zero (fun _ ↦ norm_nonneg _) _ h
  intro p
  rw [norm_mul]
  apply mul_le_mul_of_nonneg_left _ (norm_nonneg _)
  rw [Real.norm_eq_abs,truncS,abs_div,abs_of_pos (show 0 < 1+c*(g p)^2 by positivity),
    div_le_iff₀ (by positivity)]
  field_simp
  nlinarith [mul_le_mul_of_nonneg_left (show |g p| ≤ 1 + (g p)^2 by
    nlinarith [sq_nonneg (|g p| - 1),sq_abs (g p)]) hc.le,
    mul_nonneg (sq_nonneg c) (sq_nonneg (g p))]

private def criterionD (t r c p : ℝ) :=
  S t r p * truncS c (S t r p) - scaleCurv t r p * truncD c (S t r p)

omit ht hr in
private theorem criterion_bound {c : ℝ} (hc : 0 ≤ c) (p : ℝ) :
    ‖criterionD t r c p‖ ≤ S t r p ^ 2 + |scaleCurv t r p| := by
  let x := S t r p
  have h : 1 ≤ 1 + c*x^2 := by simp [mul_nonneg hc (sq_nonneg x)]
  have hd : |truncD c x| ≤ 1 := by
    rw [truncD, abs_div, abs_of_pos (show 0 < (1+c*x^2)^2 by positivity),
      div_le_iff₀ (by positivity),one_mul]
    apply abs_le.mpr
    constructor <;> nlinarith [mul_nonneg hc (sq_nonneg x)]
  rw [criterionD, Real.norm_eq_abs]
  refine (abs_sub _ _).trans (add_le_add ?_ ?_)
  · rw [truncS, ← mul_div_assoc,← sq,abs_div,abs_of_nonneg (sq_nonneg _),
      abs_of_pos (by positivity)]
    exact div_le_self (sq_nonneg _) h
  rw [abs_mul]
  exact mul_le_of_le_one_right (abs_nonneg _) hd

omit ht hr in
private theorem criterion_measurable (c : ℝ) : Measurable (criterionD t r c) := by
  have hs : Measurable (S t r) := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).measurable.comp
    (measurable_score t r)
  have hg := measurable_gap t r
  have hd := measurable_slopeS t r
  unfold criterionD truncS truncD scaleCurv
  fun_prop

variable (hint : Integrable (scaleCurv t r) unitLaw)
include hint

private theorem criterion_int :
    Integrable (fun p ↦ S t r p ^ 2 + |scaleCurv t r p|) unitLaw :=
  ((components ht hr 0).integrable_sq).add hint.abs

private theorem criterion_zero {c : ℝ} (hc : 0 < c) :
    ∫ p, criterionD t r c p ∂unitLaw = 0 := by
  let e : V := EuclideanSpace.single 0 1
  have ht0 : 0 < t := by linarith [ht.1]
  have hder (p) (hp : p ∈ Ioo (0 : ℝ) 1) :
      HasDerivAt (fun v ↦ flux t r e v * truncS c (S t r v)) (criterionD t r c p) p := by
    have hf : HasDerivAt (flux t r e) (S t r p) p := by
      simpa [e,S,EuclideanSpace.inner_single_right] using derive (a := t) (b := r) e hp
    have hg : flux t r e p * jac t r p = -gap t r p := by
      have hx := hp.1
      have hy := sub_pos.mpr hp.2
      have hj : 0 < p^(t-1)+(1-p)^(r-1) := by positivity
      rw [← true_gap ht0]
      simp [e,flux,scaleFlux,quantile,physical,trueParam,displacement,jac]
      field_simp
      ring
    convert hf.mul ((trunc_deriv hc _).comp _ (derivS (r := r) ht0 hp)) using 1
    · rfl
    simp only [criterionD,scaleCurv,Function.comp_apply]
    linear_combination -(truncD c (S t r p)*slopeS t r p)*hg
  have hi : IntervalIntegrable (criterionD t r c) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact (criterion_int ht hr hint).mono'
      (criterion_measurable (t := t) (r := r) c).aestronglyMeasurable
      (Eventually.of_forall (criterion_bound (t := t) (r := r) hc.le))
  have he := ends ⟨ht.1.le, ht.2⟩ hr e
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one hder hi
    (trunc_end hc he.1) (trunc_end hc he.2)
  rwa [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo, sub_zero] at h

/-- The expected curvature in the log-scale direction is the corresponding
entry of the central information matrix. -/
theorem scale_information_of_integrable : (∫ p, scaleCurv t r p ∂unitLaw) = info t r 0 0 := by
  obtain ⟨c,_,hc,hl⟩ := exists_seq_strictAnti_tendsto (0 : ℝ)
  have h : Tendsto (fun n ↦ ∫ p, criterionD t r (c n) p ∂unitLaw) atTop
      (𝓝 (∫ p, criterionD t r 0 p ∂unitLaw)) := by
    apply tendsto_integral_of_dominated_convergence _ _ (criterion_int ht hr hint)
    · intro n
      exact Eventually.of_forall (criterion_bound (t := t) (r := r) (hc n).le)
    · filter_upwards with p
      have h : ContinuousAt (fun x ↦ criterionD t r x p) 0 := by
        unfold criterionD truncS truncD
        fun_prop (disch := norm_num)
      exact h.tendsto.comp hl
    · intro n
      exact (criterion_measurable (t := t) (r := r) _).aestronglyMeasurable
  simp_rw [criterion_zero ht hr hint (hc _)] at h
  have hz := tendsto_nhds_unique h tendsto_const_nhds
  have he : criterionD t r 0 = fun p ↦ S t r p ^ 2 - scaleCurv t r p := by
    ext
    simp [criterionD,truncS,truncD,sq]
  have hi : Integrable (fun p ↦ S t r p ^ 2) unitLaw :=
    (components ht hr 0).integrable_sq
  rw [he,integral_sub hi hint,second ht hr] at hz
  exact (sub_eq_zero.mp hz).symm

omit ht hr hint in
theorem scale_information (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) (1 / 2)) :
    (∫ p, scaleCurv t r p ∂unitLaw) = info t r 0 0 :=
  scale_information_of_integrable ht ⟨by linarith [hr.1],hr.2⟩ (scaleCurv_int ht hr)

end Asymptotics.FKMLMixed
