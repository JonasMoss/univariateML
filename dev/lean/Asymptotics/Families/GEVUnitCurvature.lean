module

public import Asymptotics.Families.GEVUnitProjection
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Endpoint.GEVScore
import all Asymptotics.LocScale.Gumbel
import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false

/-!
# The fixed-endpoint curvature with physical scale held

The curved path has a second derivative contribution from the scale
score. Centering this contribution leaves the Gumbel source curvature.

## Deviations

All derivatives here keep the endpoint fixed at truth. The envelope
covers exponents from one to two.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitScale

open Face UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ} {a b d e : ℝ}

open RealInnerProductSpace Matrix

noncomputable def slope (a d b : ℝ) : ℝ :=
  let l := log (d/(a*b))
  l - 1 + 1/b - (d/(a*b)) ^ b * (l-1)

noncomputable def curvature (a d b : ℝ) : ℝ :=
  let l := log (d/(a*b))
  1/b + 1/b^2 + (d/(a*b)) ^ b * ((l-1)^2 - 1/b)

theorem derivatives (ha : 0 < a) (hd : 0 < d) (hb : 0 < b) :
    HasDerivAt (term a d 0) (slope a d b) b ∧
    HasDerivAt (slope a d) (-curvature a d b) b := by
  have hi := hasDerivAt_id' b
  have hl : HasDerivAt (fun x ↦ log (d/(a*x))) (-(1/b)) b := by
    have h := ((hasDerivAt_const b d).fun_div (hi.const_mul a) (by positivity)).log (by positivity)
    convert h using 1
    field_simp
    ring
  have hp : HasDerivAt (fun x ↦ (d/(a*x)) ^ x)
      ((d/(a*b)) ^ b * (log (d/(a*b))-1)) b := by
    have h := (hl.fun_mul hi).exp
    rw [← rpow_def_of_pos (by positivity : 0 < d/(a*b))] at h
    have he : (fun x ↦ (d/(a*x)) ^ x) =ᶠ[𝓝 b] fun x ↦ exp (log (d/(a*x)) * x) := by
      filter_upwards [Ioi_mem_nhds hb] with x hx
      change 0 < x at hx
      exact rpow_def_of_pos (by positivity) _
    convert h.congr_of_eventuallyEq he using 1
    field_simp
    ring
  constructor
  · rw [show term a d 0 = fun x ↦ -log a + (x-1)*log (d/(a*x)) - (d/(a*x))^x by
      funext x; simp [term]]
    convert ((((hi.sub_const 1).mul hl).const_add (-log a)).sub hp) using 1
    unfold slope
    field_simp
    ring
  have hr := (hasDerivAt_const b (1 : ℝ)).fun_div hi hb.ne'
  convert (((hl.sub_const 1).add hr).sub (hp.mul (hl.sub_const 1))) using 1
  · rfl
  unfold curvature
  ring

theorem slope_one (ha : 0 < a) (d : ℝ) :
    slope a d 1 = a * nuisanceScore a 1 d 0 + nuisanceScore a 1 d 1 := by
  simp [slope, nuisanceScore]
  field_simp
  ring

theorem curvature_integral (ha : 0 < a) :
    (∫ d, curvature a d 1 ∂distanceLaw a 1) = heldChordInformation a 1 a := by
  let t : Nuisance := !₂[a,1]
  let v : Nuisance := !₂[1,-1 - log a]
  let p := latentTruth a 1
  let ν := LocScale.law Gumbel.loss p
  let H := LocScale.sourceCurvature Gumbel.loss (LocScale.toSource p) v
  have hp := latentTruth_mem_one_le ha le_rfl
  let := Gumbel.isProbabilityMeasure_law hp
  let := distanceLaw_probability (α := 1) ha
  have hg := LocScale.scoreMoments_and_curvature Gumbel.contDiff_loss hp
    Gumbel.integrable_score_weight (fun z ↦ by rw [Gumbel.second_deriv]; positivity)
    (by rw [Gumbel.second_deriv]; positivity)
  have hn := nuisance_score_moments_one_le ha le_rfl
  have hs : (∫ x, H x ∂ν) = heldChordInformation a 1 a := by
    have he := hn.variance t
    have hm : Measurable (fun d ↦ ⟪nuisanceScore a 1 d, t⟫) :=
      hn.measurable_score.inner measurable_const
    rw [← latent_map_eq_one_le ha le_rfl, variance_map hm.aemeasurable
      (show Measurable (fun x : ℝ ↦ exp (-x)) by fun_prop).aemeasurable] at he
    have ht : (!₂[t 1,-(1:ℝ)/a*t 0-log a*t 1] : Nuisance) = v := by
      ext i
      fin_cases i <;> simp [t,v,ha.ne',neg_div]
    simp only [Function.comp_def, nuisance_projection_one_le ha le_rfl, ht] at he
    rw [show (∫ x, H x ∂ν) = _ from hg.2 v, ← hg.1.variance v, he,
      real_inner_comm, Matrix.inner_toEuclideanCLM]
    rfl
  have hmean : (∫ d, (1 - d/a) ∂distanceLaw a 1) = 0 ∧
      Integrable (fun d ↦ 1 - d/a) (distanceLaw a 1) := by
    rw [unit_distance ha]
    let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
    obtain ⟨hm,hE,_⟩ := Threshold.exponential_moments (inv_pos.mpr ha)
    have hi : Integrable (fun x ↦ x/a) (expMeasure a⁻¹) :=
      (hm.integrable one_le_two).div_const _
    refine ⟨?_, (integrable_const _).sub hi⟩
    rw [integral_sub (integrable_const _) hi, integral_div, hE]
    simp [ha.ne']
  have hi : Integrable H ν :=
    Integrable.of_integral_ne_zero (hs.trans_ne (heldChordInformation_pos_one_le ha le_rfl a).ne')
  have hf (x : ℝ) : curvature a (exp (-x)) 1 = H x + (1 - exp (-x)/a) := by
    unfold H p LocScale.sourceCurvature
    rw [latentTruth_eq_one_le ha le_rfl, Gumbel.second_deriv]
    simp only [curvature, ne_eq, one_ne_zero, not_false_eq_true, div_self, one_pow, mul_one,
      rpow_one, log_div (exp_pos _).ne' ha.ne', log_exp, Fin.isValue, cons_val_zero,
      LocScale.toSource, inv_one, cons_val_one, cons_val_fin_one, div_one, one_mul,
      sub_neg_eq_add, neg_add_rev, v]
    rw [show -log a + -x = -x - log a by ring, exp_sub, exp_log ha]
    ring
  rw [← latent_map_eq_one_le ha le_rfl, integral_map (by fun_prop)
    (show Measurable (fun x ↦ curvature a x 1) by unfold curvature; fun_prop).aestronglyMeasurable]
  rw [← latent_map_eq_one_le ha le_rfl] at hmean
  have hi' := hmean.2.comp_measurable (by fun_prop)
  rw [integral_map (by fun_prop) (by fun_prop)] at hmean
  simp only [hf]
  change Integrable (fun x ↦ 1 - exp (-x)/a) ν at hi'
  exact (integral_add hi hi').trans (by rw [hs, hmean.1, add_zero])

theorem curvature_bound (ha : 0 < a) (hd : 0 < d) (hb : 1 ≤ b) (hb' : b ≤ 2) :
    |curvature a d b| ≤ 8 + 2 * (d/a)^4 := by
  let x := d/(a*b)
  have hb0 : 0 < b := by linarith
  have hx : 0 < x := div_pos hd (by positivity)
  have hxp := rpow_pos_of_pos hx b
  have h1 : 1/b ≤ 1 := (div_le_iff₀ hb0).mpr (by linarith)
  have h2 : 1/b^2 ≤ 1 := (div_le_iff₀ (by positivity : 0 < b^2)).mpr (by nlinarith)
  have h3 : 0 ≤ 1/b := by positivity
  have h4 : 0 ≤ 1/b^2 := by positivity
  change |1/b + 1/b^2 + x^b * ((log x-1)^2 - 1/b)| ≤ _
  apply (abs_add_le _ _).trans
  rw [abs_of_nonneg (add_nonneg h3 h4), abs_mul, abs_of_pos hxp]
  have hl : |(log x-1)^2 - 1/b| ≤ (log x-1)^2 + 1 := by
    exact abs_le.mpr ⟨by nlinarith [sq_nonneg (log x-1)], by linarith⟩
  rcases le_total x 1 with h | h
  · have he := log_le_sub_one_of_pos (inv_pos.mpr (sqrt_pos.mpr hx))
    rw [log_inv, log_sqrt hx.le] at he
    have hlog : |log x-1| ≤ 2 * (sqrt x)⁻¹ := by
      rw [abs_of_nonpos (by linarith [log_nonpos hx.le h])]
      linarith
    have hq := pow_le_pow_left₀ (abs_nonneg _) hlog 2
    rw [sq_abs, mul_pow, inv_pow, sq_sqrt hx.le] at hq
    have hp := rpow_le_rpow_of_exponent_ge hx h hb
    rw [rpow_one] at hp
    have H := mul_le_mul hp (hl.trans (add_le_add_left hq _)) (abs_nonneg _) hx.le
    rw [mul_add, ← mul_assoc, mul_comm x, mul_assoc, mul_inv_cancel₀ hx.ne'] at H
    nlinarith [pow_nonneg (div_pos hd ha).le 4]
  have hy := log_nonneg h
  have hq : (log x-1)^2 ≤ x^2 := by
    rw [← sq_abs (log x-1)]
    exact pow_le_pow_left₀ (abs_nonneg _) (abs_le.mpr
      ⟨by linarith, by linarith [log_le_sub_one_of_pos hx]⟩) _
  have hp := rpow_le_rpow_of_exponent_le h hb'
  rw [rpow_two] at hp
  have hxl : x ≤ d/a := div_le_div_of_nonneg_left hd.le ha (by nlinarith)
  have H := mul_le_mul hp (hl.trans (show (log x-1)^2 + 1 ≤ 2*x^2 by nlinarith))
    (abs_nonneg _) (sq_nonneg _)
  nlinarith only [h1,h2,H,pow_le_pow_left₀ hx.le hxl 4]

theorem envelope_integrable (ha : 0 < a) :
    Integrable (fun d ↦ 8 + 2 * (d/a)^4) (distanceLaw a 1) := by
  rw [unit_distance ha]
  let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
  simp only [div_pow]
  exact (integrable_const _).add
    (((TauCeti.Probability.integrable_pow_expMeasure (inv_pos.mpr ha) 4).div_const _).const_mul _)

end Asymptotics.Endpoint.GEV.UnitScale

end
