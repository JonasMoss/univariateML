module

public import Asymptotics.Wald.Blocks
public import Asymptotics.Wald.BlocksEnvelope
public import Asymptotics.Families.CauchyLocation
public import Asymptotics.Local.Gaussian
public import UnivariateML.Family.Cauchy

import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic
import Mathlib.MeasureTheory.Integral.Prod
import Mathlib.LinearAlgebra.Matrix.Notation

set_option linter.style.header false

/-! # Cauchy with free location and scale -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal BigOperators InnerProductSpace

namespace Asymptotics.CauchyLocScale

abbrev Parameter := EuclideanSpace ℝ (Fin 2)

@[expose] def domain : Set Parameter := {p | 0 < p 1}

@[expose] def compactify (p : Parameter) : EReal × EReal :=
  ((p 0 : ℝ), (p 1 : ℝ))

@[expose] def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter where
  domain := domain
  isOpen_domain := isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1)
  truth := p
  truth_mem := hp

@[expose] noncomputable def logDensity (x : ℝ) (p : Parameter) : ℝ :=
  Real.log (p 1) - Real.log Real.pi - Real.log ((x - p 0) ^ 2 + (p 1) ^ 2)

@[expose] noncomputable def law (p : Parameter) : Measure ℝ :=
  cauchyMeasure (p 0) (Real.toNNReal (p 1))

noncomputable instance (p : Parameter) : IsProbabilityMeasure (law p) :=
  inferInstanceAs (IsProbabilityMeasure (cauchyMeasure _ _))

variable {p : Parameter}

private theorem scale_pos (hp : p ∈ domain) : 0 < p 1 := hp

theorem logDensity_eq_log_pdf (hp : p ∈ domain) (x : ℝ) :
    logDensity x p = Real.log (cauchyPDFReal (p 0) (Real.toNNReal (p 1)) x) := by
  have hs := scale_pos hp
  have hD : 0 < (x - p 0) ^ 2 + (p 1) ^ 2 := by positivity
  rw [cauchyPDFReal_def, Real.coe_toNNReal _ hs.le,
    Real.log_mul (mul_ne_zero (inv_ne_zero Real.pi_ne_zero) hs.ne') (inv_ne_zero hD.ne'),
    Real.log_mul (inv_ne_zero Real.pi_ne_zero) hs.ne', Real.log_inv, Real.log_inv]
  unfold logDensity
  ring

theorem continuousOn_logDensity (x : ℝ) : ContinuousOn (logDensity x) domain := by
  intro p hp
  have hs := scale_pos hp
  have hD : 0 < (x - p 0) ^ 2 + (p 1) ^ 2 := by positivity
  unfold logDensity
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).continuousAt (x := p)
  have h1 := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousAt (x := p)
  exact (((h1.log hs.ne').sub continuousAt_const).sub
    ((((continuousAt_const.sub h0).pow 2).add (h1.pow 2)).log hD.ne')).continuousWithinAt

theorem measurable_logDensity (p : Parameter) : Measurable (fun x ↦ logDensity x p) := by
  unfold logDensity
  fun_prop

private noncomputable def q (m s x : ℝ) : ℝ := ((x - m)^2 + s^2) / s

private theorem q_pos (m x : ℝ) {s : ℝ} (hs : 0 < s) : 0 < q m s x := by
  unfold q
  positivity

private theorem logDensity_eq (hp : p ∈ domain) (x : ℝ) :
    logDensity x p = -Real.log Real.pi - Real.log (q (p 0) (p 1) x) := by
  have hs := scale_pos hp
  unfold q logDensity
  rw [Real.log_div (by positivity) hs.ne']
  ring

/-- The product of the two Cauchy denominators after dividing each by scale
is at least the squared separation of the observations. -/
private theorem pair_denominator_bound (m a b : ℝ) {s : ℝ} (hs : 0 < s) :
    (a - b)^2 ≤ q m s a * q m s b := by
  have he : q m s a * q m s b =
      (a - b)^2 + ((s^2 + (a - m) * (b - m)) / s)^2 := by
    unfold q
    field_simp [hs.ne']
    ring
  rw [he]
  exact le_add_of_nonneg_right (sq_nonneg _)

/-- A uniform pair likelihood bound for distinct observations. -/
theorem pairLogLikelihood_le (hp : p ∈ domain) {a b : ℝ} (hab : a ≠ b) :
    logDensity a p + logDensity b p ≤ -2 * Real.log Real.pi - Real.log ((a - b)^2) := by
  have hs := scale_pos hp
  have h := Real.log_le_log (sq_pos_of_ne_zero (sub_ne_zero.mpr hab))
    (pair_denominator_bound (p 0) a b hs)
  rw [Real.log_mul (q_pos _ _ hs).ne' (q_pos _ _ hs).ne'] at h
  rw [logDensity_eq hp, logDensity_eq hp]
  linarith

/-- True Fisher information in location and scale coordinates. -/
@[expose] noncomputable def information (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal (fun _ ↦ (2 * (p 1)^2)⁻¹)

/-- Inverse information in the ordinary location and scale coordinates. -/
theorem information_inv (hp : p ∈ domain) :
    (information p)⁻¹ = Matrix.diagonal (fun _ ↦ 2 * (p 1)^2) := by
  apply Matrix.inv_eq_left_inv
  rw [information, Matrix.diagonal_mul_diagonal, ← Matrix.diagonal_one]
  congr 1
  funext i
  exact mul_inv_cancel₀ (by have hs := scale_pos hp; positivity)

/-- Score in location and scale coordinates. -/
@[expose] noncomputable def score (x : ℝ) (p : Parameter) : Parameter :=
  let d := x - p 0
  let s := p 1
  let D := d^2 + s^2
  WithLp.toLp 2 ![2 * d * D⁻¹, s⁻¹ - 2 * s * D⁻¹]

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

@[expose] noncomputable def hessianMatrix (x : ℝ) (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  let d := x - p 0
  let s := p 1
  let D := d^2 + s^2
  !![2 * (d^2 - s^2) / D^2, -4 * s * d / D^2;
     -4 * s * d / D^2, -(s^2)⁻¹ - 2 / D + 4 * s^2 / D^2]

@[expose] noncomputable def hessian (x : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  op (hessianMatrix x p)

private theorem op_apply (A : Matrix (Fin 2) (Fin 2) ℝ) (v : Parameter) (i : Fin 2) :
    (op A v) i = A i 0 * v 0 + A i 1 * v 1 := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec, dotProduct, Fin.sum_univ_two]

private theorem hasFDerivAt_D (x : ℝ) (p : Parameter) :
    HasFDerivAt (fun v : Parameter ↦ (x - v 0)^2 + (v 1)^2)
      ((-2 * (x - p 0)) • pr 0 + (2 * p 1) • pr 1) p := by
  have h₀ := (pr 0).hasFDerivAt (x := p)
  have h₁ := (pr 1).hasFDerivAt (x := p)
  have h := (((hasFDerivAt_const x p).sub h₀).pow 2).add (h₁.pow 2)
  refine h.congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [smul_apply]

theorem hasFDerivAt_logDensity (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (logDensity x) (innerSL ℝ (score x p)) p := by
  have hs := scale_pos hp
  have hD : 0 < (x - p 0)^2 + (p 1)^2 := by positivity
  have h₁ := (pr 1).hasFDerivAt (x := p)
  have h := ((h₁.log hs.ne').sub (hasFDerivAt_const (Real.log Real.pi) p)).sub
    ((hasFDerivAt_D x p).log hD.ne')
  change HasFDerivAt
    (fun v : Parameter ↦ Real.log (v 1) - Real.log Real.pi -
      Real.log ((x - v 0)^2 + (v 1)^2)) _ p
  refine h.congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [score, PiLp.inner_apply, Fin.sum_univ_two, sub_apply, smul_apply]
  ring

theorem hasFDerivAt_score (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (score x) (hessian x p) p := by
  let d := x - p 0
  let s := p 1
  let D := d^2 + s^2
  have hs : 0 < s := scale_pos hp
  have hD : 0 < D := by dsimp [D]; positivity
  have h₀ := (pr 0).hasFDerivAt (x := p)
  have h₁ := (pr 1).hasFDerivAt (x := p)
  have hInv := (hasDerivAt_inv hD.ne').comp_hasFDerivAt p (hasFDerivAt_D x p)
  have hd := ((hasFDerivAt_const x p).sub h₀).const_mul 2
  have hscale := (hasDerivAt_inv hs.ne').comp_hasFDerivAt p h₁
  dsimp [D, d, s] at hInv hscale
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := hd.mul hInv
    change HasFDerivAt (fun v : Parameter ↦ 2 * (x - v 0) * ((x - v 0)^2 + (v 1)^2)⁻¹) _ p
    refine h.congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    change _ = (hessian x p v) 0
    simp [hessian, op_apply, hessianMatrix, smul_apply]
    field_simp [show (x - p 0)^2 + (p 1)^2 ≠ 0 from hD.ne', show p 1 ≠ 0 from hs.ne']
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := hscale.sub ((h₁.const_mul 2).mul hInv)
    change HasFDerivAt
      (fun v : Parameter ↦ (v 1)⁻¹ - 2 * v 1 * ((x - v 0)^2 + (v 1)^2)⁻¹) _ p
    refine h.congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    change _ = (hessian x p v) 1
    simp [hessian, op_apply, hessianMatrix, smul_apply]
    field_simp [show (x - p 0)^2 + (p 1)^2 ≠ 0 from hD.ne', show p 1 ≠ 0 from hs.ne']
    ring

private theorem norm_score (hp : p ∈ domain) (x : ℝ) : ‖score x p‖ = (p 1)⁻¹ := by
  have hs := scale_pos hp
  have hD : 0 < (x - p 0)^2 + (p 1)^2 := by positivity
  apply (sq_eq_sq₀ (norm_nonneg _) (inv_nonneg.mpr hs.le)).mp
  rw [EuclideanSpace.real_norm_sq_eq, Fin.sum_univ_two]
  simp [score]
  field_simp [hs.ne', hD.ne']
  ring

private theorem logDifference_le (hp : p ∈ domain) {w : Parameter} (hw : w ∈ domain) (x : ℝ) :
    ‖logDensity x w - logDensity x p‖ ≤ (min (p 1) (w 1))⁻¹ * ‖w - p‖ := by
  have ha : 0 < min (p 1) (w 1) := lt_min hp hw
  let S : Set Parameter := {v | min (p 1) (w 1) ≤ v 1}
  have hc : Convex ℝ S := convex_halfSpace_ge (pr 1).toLinearMap.isLinear _
  have hpS : p ∈ S := by change min (p 1) (w 1) ≤ p 1; exact min_le_left _ _
  have hwS : w ∈ S := by change min (p 1) (w 1) ≤ w 1; exact min_le_right _ _
  refine hc.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (fun v hv ↦ (hasFDerivAt_logDensity (ha.trans_le hv) x).hasFDerivWithinAt)
    (fun v hv ↦ ?_) hpS hwS
  rw [innerSL_apply_norm, norm_score (ha.trans_le hv)]
  exact inv_anti₀ ha (show min (p 1) (w 1) ≤ v 1 from hv)

private theorem nnscale_ne_zero (hp : p ∈ domain) : Real.toNNReal (p 1) ≠ 0 :=
  ne_of_gt (Real.toNNReal_pos.mpr hp)

private theorem integrable_logDensity_truth (hp : p ∈ domain) :
    Integrable (fun x ↦ logDensity x p) (law p) := by
  apply (CauchyLocation.waldCondition (nnscale_ne_zero hp) (p 0)).integrable_truth.congr
  filter_upwards with x
  rw [CauchyLocation.logDensity_eq (nnscale_ne_zero hp), logDensity_eq_log_pdf hp]

private theorem integrable_logDensity (hp : p ∈ domain) {w : Parameter} (hw : w ∈ domain) :
    Integrable (fun x ↦ logDensity x w) (law p) := by
  have hi : Integrable (fun x ↦ logDensity x w - logDensity x p) (law p) :=
    (integrable_const ((min (p 1) (w 1))⁻¹ * ‖w - p‖)).mono'
      ((measurable_logDensity w).sub (measurable_logDensity p)).aestronglyMeasurable
      (ae_of_all _ (logDifference_le hp hw))
  exact (hi.add (integrable_logDensity_truth hp)).congr
    (ae_of_all _ fun x ↦ sub_add_cancel _ _)

private theorem law_integral (hp : p ∈ domain) (f : ℝ → ℝ) :
    (∫ x, f x ∂law p) = ∫ x, cauchyPDFReal (p 0) (Real.toNNReal (p 1)) x * f x := by
  rw [law, cauchyMeasure_of_scale_ne_zero _ (nnscale_ne_zero hp),
    integral_withDensity_eq_integral_toReal_smul (measurable_cauchyPDF _ _)
      (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext x
  simp [cauchyPDF, (cauchyPDF_pos _ (nnscale_ne_zero hp) x).le, smul_eq_mul]

private theorem pdf_unique_mode (hp : p ∈ domain) {x : ℝ} (hx : x ≠ p 0) :
    cauchyPDFReal (p 0) (Real.toNNReal (p 1)) x <
      cauchyPDFReal (p 0) (Real.toNNReal (p 1)) (p 0) := by
  have hs := scale_pos hp
  simp only [cauchyPDFReal_def, Real.coe_toNNReal _ hs.le, sub_self, zero_pow (by decide : 2 ≠ 0),
    zero_add]
  apply mul_lt_mul_of_pos_left _ (by positivity)
  apply inv_strictAnti₀ (by positivity)
  linarith [sq_pos_of_ne_zero (sub_ne_zero.mpr hx)]

private theorem pdf_identifiable (hp : p ∈ domain) {w : Parameter} (hw : w ∈ domain)
    (he : ∀ x, cauchyPDFReal (p 0) (Real.toNNReal (p 1)) x =
      cauchyPDFReal (w 0) (Real.toNNReal (w 1)) x) : p = w := by
  have hm : p 0 = w 0 := by
    by_contra h
    have h₁ := pdf_unique_mode hp (Ne.symm h)
    have h₂ := pdf_unique_mode hw h
    rw [he (w 0), he (p 0)] at h₁
    exact (lt_asymm h₂ h₁)
  have hs := scale_pos hp
  have ht := scale_pos hw
  have e := he (p 0)
  rw [hm] at e
  simp only [cauchyPDFReal_def, Real.coe_toNNReal _ hs.le, Real.coe_toNNReal _ ht.le,
    sub_self, zero_pow (by decide : 2 ≠ 0), zero_add] at e
  have e' := (mul_left_cancel₀ (inv_ne_zero Real.pi_ne_zero)) (by
    simpa only [mul_assoc] using e)
  have hscale : p 1 = w 1 := by
    field_simp [hs.ne', ht.ne'] at e'
    nlinarith [mul_pos hs ht]
  ext i
  fin_cases i
  · exact hm
  · exact hscale

/-- The population log likelihood is uniquely maximized at the truth. -/
theorem integral_logDensity_lt (hp : p ∈ domain) {w : Parameter} (hw : w ∈ domain)
    (hne : w ≠ p) :
    (∫ x, logDensity x w ∂law p) < ∫ x, logDensity x p ∂law p := by
  let f := cauchyPDFReal (p 0) (Real.toNNReal (p 1))
  let r := cauchyPDFReal (w 0) (Real.toNNReal (w 1))
  let F := fun x ↦ r x - f x - f x * (logDensity x w - logDensity x p)
  have hf (x : ℝ) : 0 < f x := cauchyPDF_pos _ (nnscale_ne_zero hp) x
  have hr (x : ℝ) : 0 < r x := cauchyPDF_pos _ (nnscale_ne_zero hw) x
  have hF : Continuous F := by
    unfold F f r logDensity
    simp only [cauchyPDFReal_def, Real.coe_toNNReal _ (scale_pos hp).le,
      Real.coe_toNNReal _ (scale_pos hw).le]
    have sp := scale_pos hp
    have sw := scale_pos hw
    have hdp (x : ℝ) : (x - p 0)^2 + (p 1)^2 ≠ 0 := by positivity
    have hdw (x : ℝ) : (x - w 0)^2 + (w 1)^2 ≠ 0 := by positivity
    fun_prop (disch := first | exact hdp | exact hdw)
  have hweight : Integrable (fun x ↦ f x * (logDensity x w - logDensity x p)) := by
    have h := (integrable_logDensity hp hw).sub (integrable_logDensity_truth hp)
    rw [law, cauchyMeasure_of_scale_ne_zero _ (nnscale_ne_zero hp),
      integrable_withDensity_iff_integrable_smul' (measurable_cauchyPDF _ _)
        (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
    simpa [f, cauchyPDF, ENNReal.toReal_ofReal (hf _).le, smul_eq_mul] using h
  have hf_i : Integrable f := integrable_cauchyPDFReal _
  have hr_i : Integrable r := integrable_cauchyPDFReal _
  have he (x : ℝ) : F x = f x * (r x / f x - 1 - Real.log (r x / f x)) := by
    change r x - f x - f x * (logDensity x w - logDensity x p) = _
    rw [logDensity_eq_log_pdf hw, logDensity_eq_log_pdf hp]
    change r x - f x - f x * (Real.log (r x) - Real.log (f x)) = _
    rw [Real.log_div (hr x).ne' (hf x).ne']
    field_simp [(hf x).ne']
  have hn (x : ℝ) : 0 ≤ F x := by
    rw [he]
    exact mul_nonneg (hf x).le (sub_nonneg.mpr (Real.log_le_sub_one_of_pos (div_pos (hr x) (hf x))))
  obtain ⟨y, hy⟩ : ∃ y, f y ≠ r y := by
    by_contra! h
    exact hne (pdf_identifiable hp hw h).symm
  have hstrict : 0 < F y := by
    rw [he]
    have hd : r y / f y ≠ 1 := by
      intro h
      exact hy ((div_eq_iff (hf y).ne').mp h |>.trans (one_mul _) |>.symm)
    exact mul_pos (hf y) (sub_pos.mpr (Real.log_lt_sub_one_of_pos (div_pos (hr y) (hf y)) hd))
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF ((hr_i.sub hf_i).sub hweight)
    hn (x := y) hstrict.ne'
  rw [show (∫ x, F x) = (∫ x, r x - f x) -
      ∫ x, f x * (logDensity x w - logDensity x p) from
      integral_sub (hr_i.sub hf_i) hweight,
    integral_sub hr_i hf_i,
    show (∫ x, r x) = 1 from integral_cauchyPDFReal_eq_one _ (nnscale_ne_zero hw),
    show (∫ x, f x) = 1 from integral_cauchyPDFReal_eq_one _ (nnscale_ne_zero hp),
    show (∫ x, f x * (logDensity x w - logDensity x p)) =
      ∫ x, (logDensity x w - logDensity x p) ∂law p from (law_integral hp _).symm,
    integral_sub (integrable_logDensity hp hw) (integrable_logDensity_truth hp)] at hpos
  linarith

private theorem law_noAtoms (hp : p ∈ domain) : NullSingletonClass (law p) := by
  rw [law, cauchyMeasure_of_scale_ne_zero _ (nnscale_ne_zero hp)]
  exact ⟨fun x ↦ (withDensity_absolutelyContinuous _ _) (measure_singleton x)⟩

private noncomputable def spike (t : ℝ) : ℝ := max 0 (-Real.log t)

private theorem measurable_spike : Measurable spike := by
  unfold spike
  fun_prop

private theorem integrable_spike : Integrable spike volume := by
  have hi : IntegrableOn (fun t : ℝ ↦ Real.log t) (Icc (-1) 1) volume :=
    (intervalIntegrable_iff_integrableOn_Icc_of_le (by norm_num)).mp
      intervalIntegral.intervalIntegrable_log'
  have h : IntegrableOn spike (Icc (-1) 1) volume := by
    refine hi.norm.mono' measurable_spike.aestronglyMeasurable (ae_of_all _ fun t ↦ ?_)
    rw [Real.norm_eq_abs, Real.norm_eq_abs, abs_of_nonneg (le_max_left _ _)]
    exact max_le (abs_nonneg _) (neg_le_abs _)
  apply (integrable_indicator_iff measurableSet_Icc).mpr h |>.congr
  refine ae_of_all _ fun t ↦ ?_
  by_cases ht : t ∈ Icc (-1 : ℝ) 1
  · exact indicator_of_mem ht _
  rw [indicator_of_notMem ht]
  have ht' : 1 ≤ |t| := by
    by_contra! hh
    exact ht ⟨(abs_lt.mp hh).1.le, (abs_lt.mp hh).2.le⟩
  unfold spike
  rw [← Real.log_abs]
  exact (max_eq_left (neg_nonpos.mpr (Real.log_nonneg ht'))).symm

private theorem integrable_spike_prod (hp : p ∈ domain) :
    Integrable (fun x : ℝ × ℝ ↦ spike (x.2 - x.1)) ((law p).prod (law p)) := by
  have hs := scale_pos hp
  let f := cauchyPDFReal (p 0) (Real.toNNReal (p 1))
  let K := Real.pi⁻¹ * (p 1)⁻¹
  have hK (x : ℝ) : f x ≤ K := by
    rw [show f x = _ from cauchyPDFReal_def' _ _ _, NNReal.coe_inv, Real.coe_toNNReal _ hs.le]
    exact mul_le_of_le_one_right (by positivity)
      (inv_le_one_of_one_le₀ (le_add_of_nonneg_right (sq_nonneg _)))
  have htranslate (x : ℝ) : Integrable (fun y ↦ K * spike (y - x)) :=
    (integrable_spike.comp_sub_right x).const_mul K
  have hsp (t : ℝ) : 0 ≤ spike t := le_max_left _ _
  have hdom (x y : ℝ) : ‖f y * spike (y - x)‖ ≤ K * spike (y - x) := by
    rw [Real.norm_of_nonneg (mul_nonneg (show 0 ≤ f y from
      (cauchyPDF_pos _ (nnscale_ne_zero hp) y).le) (hsp _))]
    exact mul_le_mul_of_nonneg_right (hK y) (le_max_left _ _)
  have hwi (x : ℝ) : Integrable (fun y ↦ f y * spike (y - x)) :=
    (htranslate x).mono' ((measurable_cauchyPDFReal _ _).mul
      (measurable_spike.comp (measurable_id.sub_const x))).aestronglyMeasurable
      (ae_of_all _ (hdom x))
  have hfi (x : ℝ) : Integrable (fun y ↦ spike (y - x)) (law p) := by
    rw [law, cauchyMeasure_of_scale_ne_zero _ (nnscale_ne_zero hp),
      integrable_withDensity_iff_integrable_smul' (measurable_cauchyPDF _ _)
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa [cauchyPDF, f, ENNReal.toReal_ofReal (cauchyPDF_pos _ (nnscale_ne_zero hp) _).le,
      smul_eq_mul] using hwi x
  have hm : Measurable (fun x : ℝ × ℝ ↦ spike (x.2 - x.1)) :=
    measurable_spike.comp (measurable_snd.sub measurable_fst)
  refine (integrable_prod_iff hm.aestronglyMeasurable).mpr ⟨ae_of_all _ hfi, ?_⟩
  refine (integrable_const (K * ∫ y, spike y)).mono'
    hm.aestronglyMeasurable.norm.integral_prod_right' (ae_of_all _ fun x ↦ ?_)
  have he (y : ℝ) : ‖spike (y - x)‖ = spike (y - x) :=
    Real.norm_of_nonneg (le_max_left _ _)
  simp_rw [he]
  rw [Real.norm_of_nonneg (integral_nonneg fun y ↦ hsp (y - x)), law_integral hp]
  calc
    _ ≤ ∫ y, K * spike (y - x) := integral_mono (hwi x) (htranslate x) fun y ↦
      mul_le_mul_of_nonneg_right (hK y) (le_max_left _ _)
    _ = _ := by rw [integral_const_mul, integral_sub_right_eq_self]

private noncomputable def pairUpper (x : Fin 2 → ℝ) : ℝ :=
  -2 * Real.log Real.pi + 2 * spike (x 1 - x 0)

private theorem integrable_pairUpper (hp : p ∈ domain) :
    Integrable pairUpper (Measure.pi fun _ : Fin 2 ↦ law p) := by
  have h := (integrable_const (-2 * Real.log Real.pi)).add
    ((integrable_spike_prod hp).const_mul 2)
  exact (MeasureTheory.measurePreserving_finTwoArrow (law p)).integrable_comp_of_integrable h

private theorem ae_pair_ne (hp : p ∈ domain) :
    ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), x 0 ≠ x 1 := by
  let _ := law_noAtoms hp
  have he : ∀ᵐ x ∂(law p).prod (law p), x.1 ≠ x.2 := by
    have hm : MeasurableSet {x : ℝ × ℝ | x.1 ≠ x.2} :=
      (measurableSet_eq_fun (measurable_fst : Measurable (Prod.fst : ℝ × ℝ → ℝ))
        measurable_snd).compl
    exact (Measure.ae_prod_iff_ae_ae hm).mpr (ae_of_all _ fun a ↦ by
      simpa [eq_comm] using (law p).ae_ne a)
  have h := MeasureTheory.measurePreserving_finTwoArrow (law p)
  apply ae_of_ae_map (p := fun x : ℝ × ℝ ↦ x.1 ≠ x.2) h.measurable.aemeasurable
  rwa [h.map_eq]

private theorem ae_pair_avoid (hp : p ∈ domain) (a : ℝ) :
    ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), x 0 ≠ a ∧ x 1 ≠ a := by
  let _ := law_noAtoms hp
  have h (i : Fin 2) : ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), x i ≠ a := by
    have hp' := measurePreserving_eval (fun _ : Fin 2 ↦ law p) i
    exact ae_of_ae_map (p := fun y ↦ y ≠ a) hp'.measurable.aemeasurable
      (hp'.map_eq.symm ▸ (law p).ae_ne a)
  exact (h 0).and (h 1)

private theorem pair_measurable (w : Parameter) :
    Measurable (fun x : Fin 2 → ℝ ↦ finLogLikelihood logDensity x w) :=
  Finset.measurable_fun_sum _ fun i _ ↦ (measurable_logDensity w).comp (measurable_pi_apply i)

private theorem pair_continuousOn (x : Fin 2 → ℝ) :
    ContinuousOn (finLogLikelihood logDensity x) domain :=
  continuousOn_finsetSum _ fun i _ ↦ continuousOn_logDensity (x i)

private theorem pair_integrable (hp : p ∈ domain) {w : Parameter} (hw : w ∈ domain) :
    Integrable (fun x : Fin 2 → ℝ ↦ finLogLikelihood logDensity x w)
      (Measure.pi fun _ : Fin 2 ↦ law p) :=
  integrable_finsetSum _ fun i _ ↦
    (measurePreserving_eval (fun _ : Fin 2 ↦ law p) i).integrable_comp_of_integrable
      (integrable_logDensity hp hw)

private theorem pair_integral (hp : p ∈ domain) {w : Parameter} (hw : w ∈ domain) :
    (∫ x : Fin 2 → ℝ, finLogLikelihood logDensity x w ∂(Measure.pi fun _ : Fin 2 ↦ law p)) =
      2 * ∫ x, logDensity x w ∂law p := by
  unfold finLogLikelihood
  rw [integral_finsetSum _ (f := fun i (x : Fin 2 → ℝ) ↦ logDensity (x i) w) (fun i _ ↦
    (measurePreserving_eval (fun _ : Fin 2 ↦ law p) i).integrable_comp_of_integrable
      (integrable_logDensity hp hw))]
  have he (i : Fin 2) : (∫ x : Fin 2 → ℝ, logDensity (x i) w
      ∂(Measure.pi fun _ : Fin 2 ↦ law p)) = ∫ x, logDensity x w ∂law p := by
    let h := measurePreserving_eval (fun _ : Fin 2 ↦ law p) i
    have hh := integral_map (μ := Measure.pi fun _ : Fin 2 ↦ law p)
      (φ := Function.eval i) (f := fun x ↦ logDensity x w) h.measurable.aemeasurable
      (measurable_logDensity w).aestronglyMeasurable
    rw [h.map_eq] at hh
    exact hh.symm
  simp only [he, Fin.sum_univ_two, two_mul]

theorem compactify_isOpenEmbedding : IsOpenEmbedding compactify :=
  (EReal.isOpenEmbedding_coe.prodMap EReal.isOpenEmbedding_coe).comp
    (((PiLp.homeomorph 2 (fun _ : Fin 2 ↦ ℝ)).trans
      (Homeomorph.piFinTwo (fun _ : Fin 2 ↦ ℝ))).isOpenEmbedding)

private theorem q_scale_le (m a : ℝ) {s : ℝ} (hs : 0 < s) : s ≤ q m s a := by
  apply (le_div_iff₀ hs).2
  nlinarith [sq_nonneg (a - m)]

private theorem q_abs_le (m a : ℝ) {s : ℝ} (hs : 0 < s) : |a - m| ≤ q m s a := by
  apply (le_div_iff₀ hs).2
  have h := sq_nonneg (|a - m| - s)
  rw [sub_sq, sq_abs] at h
  nlinarith [mul_nonneg (abs_nonneg (a - m)) hs.le]

private theorem pair_le_of_q (x : Fin 2 → ℝ) (hp : p ∈ domain) (C : ℝ)
    (h : ∀ i, Real.exp (-C / 2 - Real.log Real.pi) ≤ q (p 0) (p 1) (x i)) :
    finLogLikelihood logDensity x p ≤ C := by
  have hlog (i : Fin 2) := Real.log_le_log (Real.exp_pos _) (h i)
  simp only [Real.log_exp] at hlog
  simp only [finLogLikelihood, Fin.sum_univ_two, logDensity_eq hp]
  linarith [hlog 0, hlog 1]

private theorem boundary_pair (hp : p ∈ domain) (z : EReal × EReal)
    (hz : z ∉ compactify '' domain) (C : ℝ) :
    ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), ∃ W ∈ 𝓝 z,
      ∀ w ∈ domain ∩ compactify ⁻¹' W, finLogLikelihood logDensity x w ≤ C := by
  let R := Real.exp (-C / 2 - Real.log Real.pi)
  have hR : 0 < R := Real.exp_pos _
  have htop (h : z.2 = ⊤) : ∀ x : Fin 2 → ℝ, ∃ W ∈ 𝓝 z,
      ∀ w ∈ domain ∩ compactify ⁻¹' W, finLogLikelihood logDensity x w ≤ C := by
    intro x
    refine ⟨Prod.snd ⁻¹' Ioi (R : EReal), continuous_snd.continuousAt.preimage_mem_nhds
      (Ioi_mem_nhds (h ▸ EReal.coe_lt_top R)), ?_⟩
    intro w hw
    have hs := scale_pos hw.1
    have hRw : R < w 1 := EReal.coe_lt_coe_iff.mp hw.2
    exact pair_le_of_q x hw.1 C fun i ↦ hRw.le.trans (q_scale_le _ _ hs)
  by_cases h : z.2 = ⊤
  · exact ae_of_all _ (htop h)
  by_cases hm : z.1 = ⊤ ∨ z.1 = ⊥
  · refine ae_of_all _ fun x ↦ ?_
    let B := R + |x 0| + |x 1|
    have hB (i : Fin 2) : R + |x i| ≤ B := by
      fin_cases i <;> dsimp [B] <;> linarith [abs_nonneg (x 0), abs_nonneg (x 1)]
    have aux (w : Parameter) (hw : w ∈ domain) (hb : B ≤ |w 0|) :
        finLogLikelihood logDensity x w ≤ C := by
      apply pair_le_of_q x hw
      intro i
      apply le_trans _ (q_abs_le _ _ (scale_pos hw))
      have ht := abs_sub_le (w 0) (x i) 0
      rw [sub_zero, sub_zero, abs_sub_comm (w 0)] at ht
      linarith [hB i]
    rcases hm with hm | hm
    · refine ⟨Prod.fst ⁻¹' Ioi (B : EReal), continuous_fst.continuousAt.preimage_mem_nhds
        (Ioi_mem_nhds (hm ▸ EReal.coe_lt_top B)), fun w hw ↦ aux w hw.1 ?_⟩
      exact (EReal.coe_lt_coe_iff.mp hw.2).le.trans (le_abs_self _)
    · refine ⟨Prod.fst ⁻¹' Iio ((-B : ℝ) : EReal), continuous_fst.continuousAt.preimage_mem_nhds
        (Iio_mem_nhds (hm ▸ EReal.bot_lt_coe (-B))), fun w hw ↦ aux w hw.1 ?_⟩
      have ht : w 0 < -B := EReal.coe_lt_coe_iff.mp hw.2
      linarith [neg_le_abs (w 0)]
  have hm₀ := not_or.mp hm
  let a := z.1.toReal
  have ha : (a : EReal) = z.1 := EReal.coe_toReal hm₀.1 hm₀.2
  have hz₂ : z.2 ≤ 0 := by
    by_contra! hz₂
    have hb : (z.2.toReal : EReal) = z.2 :=
      EReal.coe_toReal h (ne_bot_of_gt hz₂)
    apply hz
    refine ⟨WithLp.toLp 2 ![a, z.2.toReal], ?_, Prod.ext ha hb⟩
    exact EReal.coe_lt_coe_iff.mp (hb ▸ hz₂)
  filter_upwards [ae_pair_avoid hp a] with x hx
  let d := min |x 0 - a| |x 1 - a| / 2
  have hd : 0 < d := half_pos (lt_min (abs_pos.mpr (sub_ne_zero.mpr hx.1))
    (abs_pos.mpr (sub_ne_zero.mpr hx.2)))
  let S := d^2 / R
  have hS : 0 < S := by dsimp [S]; positivity
  refine ⟨Ioo ((a - d : ℝ) : EReal) ((a + d : ℝ) : EReal) ×ˢ Iio (S : EReal),
    (isOpen_Ioo.prod isOpen_Iio).mem_nhds ⟨?_, ?_⟩, ?_⟩
  · rw [← ha]
    exact ⟨EReal.coe_lt_coe_iff.mpr (by linarith), EReal.coe_lt_coe_iff.mpr (by linarith)⟩
  · exact hz₂.trans_lt (EReal.coe_lt_coe_iff.mpr hS)
  intro w hw
  have hs := scale_pos hw.1
  have hsS : w 1 < S := EReal.coe_lt_coe_iff.mp hw.2.2
  have hloc : |w 0 - a| < d := abs_lt.mpr
    ⟨by linarith [EReal.coe_lt_coe_iff.mp hw.2.1.1],
      by linarith [EReal.coe_lt_coe_iff.mp hw.2.1.2]⟩
  apply pair_le_of_q x hw.1
  intro i
  have hdist : 2 * d ≤ |x i - a| := by
    fin_cases i
    · dsimp [d]; linarith [min_le_left |x 0 - a| |x 1 - a|]
    · dsimp [d]; linarith [min_le_right |x 0 - a| |x 1 - a|]
  have htri := abs_sub_le (x i) (w 0) a
  have hdi : d ≤ |x i - w 0| := by linarith
  have hsq : d^2 ≤ (x i - w 0)^2 := by
    rw [← sq_abs (x i - w 0)]
    exact pow_le_pow_left₀ hd.le hdi _
  apply (le_div_iff₀ hs).2
  have hRs := (lt_div_iff₀ hR).mp hsS
  linarith [sq_nonneg (w 1)]

/-- Cauchy location-scale satisfies Wald's condition for pairs. -/
theorem blockWald (hp : p ∈ domain) :
    BlockWaldCondition (law p) 2 compactify domain p logDensity := by
  refine ⟨fun w _ ↦ measurable_logDensity w, pair_integrable hp hp, ?_⟩
  intro z hz
  have hu : ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p),
      ∀ w ∈ domain, finLogLikelihood logDensity x w ≤ pairUpper x := by
    filter_upwards [ae_pair_ne hp] with x hx w hw
    rw [finLogLikelihood, Fin.sum_univ_two]
    refine (pairLogLikelihood_le hw hx).trans ?_
    rw [Real.log_pow, Nat.cast_ofNat, show x 0 - x 1 = -(x 1 - x 0) by ring,
      Real.log_neg_eq_log]
    unfold pairUpper spike
    linarith [le_max_right (0 : ℝ) (-Real.log (x 1 - x 0))]
  by_cases h : z ∈ compactify '' domain
  · obtain ⟨w, hw, rfl⟩ := h
    have hne : w ≠ p := fun e ↦ hz (congrArg compactify e)
    refine exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
      pair_continuousOn (pair_measurable w) (pair_integrable hp hw) (integrable_pairUpper hp)
      hu (ae_of_all _ fun x ε hε ↦ ?_) ?_
    · have he := (pair_continuousOn x w hw).eventually_lt_const (lt_add_of_pos_right _ hε)
      obtain ⟨V, hV, hv⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp he
      refine ⟨compactify '' V, compactify_isOpenEmbedding.isOpenMap.image_mem_nhds hV,
        fun v hv' ↦ ?_⟩
      obtain ⟨v', hv'', he'⟩ := hv'.2
      have e := compactify_isOpenEmbedding.injective he'
      exact (hv ⟨e ▸ hv'', hv'.1⟩).le
    · rw [pair_integral hp hw, pair_integral hp hp]
      linarith [integral_logDensity_lt hp hw hne]
  · let C := (∫ x : Fin 2 → ℝ, finLogLikelihood logDensity x p
      ∂(Measure.pi fun _ : Fin 2 ↦ law p)) - 1
    refine exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w) pair_continuousOn
      (measurable_const (a := C)) (integrable_const C) (integrable_pairUpper hp) hu ?_ ?_
    · filter_upwards [boundary_pair hp z h C] with x hx ε hε
      obtain ⟨W, hW, hb⟩ := hx
      exact ⟨W, hW, fun w hw ↦ (hb w hw).trans (le_add_of_nonneg_right hε.le)⟩
    · simp [C]

/-- Every sequence of measurable joint maximizers is consistent. -/
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hp : p ∈ domain) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p := by
  apply (blockWald hp).consistent (by decide) _ hp continuousOn_logDensity sample m hmax
  intro ε hε
  obtain ⟨V, hV, hpre⟩ :=
    compactify_isOpenEmbedding.isEmbedding.isInducing.isOpen_iff.mp
      (Metric.isOpen_ball (x := p) (ε := ε))
  refine ⟨V, hV, ?_, ?_⟩
  · change p ∈ compactify ⁻¹' V
    rw [hpre]
    exact Metric.mem_ball_self hε
  · rw [hpre]
    exact inter_subset_right

private theorem hessianMatrix_trace (hp : p ∈ domain) (x : ℝ) :
    hessianMatrix x p 0 0 + hessianMatrix x p 1 1 = -(p 1)⁻¹ ^ 2 := by
  have hs := scale_pos hp
  have hD : 0 < (x - p 0)^2 + (p 1)^2 := by positivity
  simp [hessianMatrix]
  field_simp [hD.ne', hs.ne']
  ring

private theorem hessian_entry_bound (hp : p ∈ domain) (x : ℝ) (i j : Fin 2) :
    ‖hessianMatrix x p i j‖ ≤ 3 / (p 1)^2 := by
  let d := x - p 0
  let s := p 1
  let D := d^2 + s^2
  have hs : 0 < s := hp
  have hD : 0 < D := by dsimp [D]; positivity
  have hDs : s^2 ≤ D := by dsimp [D]; linarith [sq_nonneg d]
  have hd : |d^2 - s^2| ≤ D := by
    apply abs_le.mpr
    constructor <;> dsimp [D] <;> linarith [sq_nonneg d, sq_nonneg s]
  have hsd : 2 * s * |d| ≤ D := by
    have h := sq_nonneg (|d| - s)
    rw [sub_sq, sq_abs] at h
    dsimp [D]
    nlinarith
  have hmul (a : ℝ) (ha : a ≤ 2 * D) : a / D^2 ≤ 2 / s^2 := by
    calc
      _ ≤ (2 * D) / D^2 := div_le_div_of_nonneg_right ha (sq_nonneg D)
      _ = 2 / D := by field_simp
      _ ≤ _ := div_le_div_of_nonneg_left (by norm_num) (by positivity) hDs
  have h00 : ‖hessianMatrix x p 0 0‖ ≤ 2 / s^2 := by
    change |2 * (d^2 - s^2) / D^2| ≤ _
    rw [abs_div, abs_mul, abs_of_nonneg (by norm_num : (0 : ℝ) ≤ 2),
      abs_of_nonneg (sq_nonneg D)]
    exact hmul _ (by linarith)
  have h01 : ‖hessianMatrix x p 0 1‖ ≤ 2 / s^2 := by
    change |-4 * s * d / D^2| ≤ _
    rw [abs_div, abs_mul, abs_mul, abs_of_nonneg hs.le,
      abs_of_nonneg (sq_nonneg D), show |(-4 : ℝ)| = 4 by norm_num]
    exact hmul _ (by linarith)
  have h11 : ‖hessianMatrix x p 1 1‖ ≤ 3 / s^2 := by
    have he : hessianMatrix x p 1 1 = -(s^2)⁻¹ - hessianMatrix x p 0 0 := by
      have h := hessianMatrix_trace hp x
      rw [inv_pow] at h
      linarith
    rw [he]
    refine (norm_sub_le _ _).trans ?_
    rw [norm_neg, Real.norm_of_nonneg (by positivity : 0 ≤ (s^2)⁻¹)]
    simp only [div_eq_mul_inv] at h00 ⊢
    linarith
  have h23 : 2 / s^2 ≤ 3 / s^2 := div_le_div_of_nonneg_right (by norm_num) (sq_nonneg _)
  fin_cases i <;> fin_cases j
  · exact h00.trans h23
  · exact h01.trans h23
  · exact h01.trans h23
  · exact h11

private theorem norm_hessian_le (hp : p ∈ domain) (x : ℝ) :
    ‖hessian x p‖ ≤ 12 / (p 1)^2 := by
  let B := 3 / (p 1)^2
  have hB : 0 ≤ B := by dsimp [B]; positivity
  have e : 12 / (p 1)^2 = 4 * B := by dsimp [B]; ring
  rw [e]
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 2) : ‖hessian x p v i‖ ≤ 2 * B * ‖v‖ := by
    rw [hessian, op_apply]
    refine (norm_add_le _ _).trans ?_
    rw [norm_mul, norm_mul]
    have h (j : Fin 2) : ‖hessianMatrix x p i j‖ * ‖v j‖ ≤ B * ‖v‖ :=
      mul_le_mul (hessian_entry_bound hp x i j) (PiLp.norm_apply_le v j)
        (norm_nonneg _) hB
    linarith [h 0, h 1]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq, Fin.sum_univ_two]
  have hh (i : Fin 2) : ‖hessian x p v i‖ ^ 2 ≤ (2 * B * ‖v‖)^2 :=
    pow_le_pow_left₀ (norm_nonneg _) (hrow i) _
  nlinarith [hh 0, hh 1, sq_nonneg (B * ‖v‖)]

open scoped Matrix.Norms.Elementwise in
private theorem hessian_continuousOn :
    ContinuousOn (fun z : ℝ × Parameter ↦ hessian z.1 z.2) (univ ×ˢ domain) := by
  have hOp : Continuous (op : Matrix (Fin 2) (Fin 2) ℝ → _) :=
    (op : Matrix (Fin 2) (Fin 2) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  have hc (k : Fin 2) : Continuous (fun z : ℝ × Parameter ↦ z.2 k) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) k).comp continuous_snd
  have hd : Continuous (fun z : ℝ × Parameter ↦ z.1 - z.2 0) := continuous_fst.sub (hc 0)
  have hD := (hd.pow 2).add ((hc 1).pow 2)
  have hn (z : ℝ × Parameter) (hz : z ∈ univ ×ˢ domain) :
      (z.1 - z.2 0)^2 + (z.2 1)^2 ≠ 0 := by
    have hs := scale_pos hz.2
    positivity
  have hsn (z : ℝ × Parameter) (hz : z ∈ univ ×ˢ domain) : z.2 1 ≠ 0 :=
    (scale_pos hz.2).ne'
  have hi := (hD.continuousOn.pow 2).inv₀ fun z hz ↦ pow_ne_zero _ (hn z hz)
  have hInv := hD.continuousOn.inv₀ hn
  have hscale := ((hc 1).continuousOn.pow 2).inv₀ fun z hz ↦ pow_ne_zero _ (hsn z hz)
  have aux₀ := ((hd.pow 2).sub ((hc 1).pow 2)).continuousOn.const_mul 2 |>.mul hi
  have aux₁ := (((hc 1).mul hd).continuousOn.const_mul (-4)).mul hi
  have aux₂ := (hscale.neg.sub (hInv.const_mul 2)).add
    (((hc 1).pow 2).continuousOn.const_mul 4 |>.mul hi)
  fin_cases i <;> fin_cases j
  · refine aux₀.congr ?_
    intro z _
    simp [hessianMatrix, div_eq_mul_inv]
  · refine aux₁.congr ?_
    intro z _
    simp [hessianMatrix, div_eq_mul_inv, mul_assoc]
  · refine aux₁.congr ?_
    intro z _
    simp [hessianMatrix, div_eq_mul_inv, mul_assoc]
  · refine aux₂.congr ?_
    intro z _
    simp [hessianMatrix, div_eq_mul_inv, mul_assoc]

private theorem hessian_measurable (hp : p ∈ domain) : Measurable (fun x ↦ hessian x p) :=
  (hessian_continuousOn.comp_continuous (continuous_id.prodMk continuous_const)
    (fun _ ↦ ⟨mem_univ _, hp⟩)).measurable

private theorem integrable_hessian (hp : p ∈ domain) :
    Integrable (fun x ↦ hessian x p) (law p) :=
  (integrable_const (12 / (p 1)^2)).mono' (hessian_measurable hp).aestronglyMeasurable
    (ae_of_all _ (norm_hessian_le hp))

private theorem lower_scale {w : Parameter}
    (hw : w ∈ Metric.closedBall p (p 1 / 2)) : p 1 / 2 ≤ w 1 := by
  have hw' := Metric.mem_closedBall.mp hw
  rw [dist_eq_norm] at hw'
  have h := (PiLp.norm_apply_le (w - p) 1).trans hw'
  change ‖w 1 - p 1‖ ≤ p 1 / 2 at h
  rw [Real.norm_eq_abs] at h
  linarith [(abs_le.mp h).1]

/-- A constant envelope works on the ball whose radius is half the true scale. -/
noncomputable def localLikelihood (hp : p ∈ domain) :
    LocalLikelihood (ν := law p) (interior p hp) logDensity score hessian := by
  have hs := scale_pos hp
  have hpos : 0 < p 1 / 2 := half_pos hs
  have hsub : Metric.closedBall p (p 1 / 2) ⊆ domain :=
    fun _ hw ↦ hpos.trans_le (lower_scale hw)
  refine ⟨p 1 / 2, hpos, hsub, fun x _ hw ↦ hasFDerivAt_logDensity (hsub hw) x,
    fun x _ hw ↦ hasFDerivAt_score (hsub hw) x, ?_, fun _ hw ↦ hessian_measurable (hsub hw),
    fun _ ↦ 12 / (p 1 / 2)^2, integrable_const _, ?_⟩
  · intro x
    change ContinuousOn (fun w : Parameter ↦ hessian x w) (Metric.closedBall p (p 1 / 2))
    let f : Parameter → ℝ × Parameter := fun w ↦ (x, w)
    have hf : Continuous f := continuous_const.prodMk continuous_id
    have hmaps : MapsTo f (Metric.closedBall p (p 1 / 2)) (univ ×ˢ domain) :=
      fun w hw ↦ ⟨mem_univ x, hsub hw⟩
    have hcomp := ContinuousOn.comp' (f := f)
      (g := fun z : ℝ × Parameter ↦ hessian z.1 z.2)
      hessian_continuousOn hf.continuousOn hmaps
    exact hcomp
  · intro x w hw
    exact (norm_hessian_le (hsub hw) x).trans
      (div_le_div_of_nonneg_left (by norm_num) (by positivity)
        (pow_le_pow_left₀ hpos.le (lower_scale hw) _))

private theorem score_measurable (p : Parameter) : Measurable (fun x ↦ score x p) := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · change Measurable (fun x : ℝ ↦ 2 * (x - p 0) * ((x - p 0)^2 + (p 1)^2)⁻¹)
    fun_prop
  · change Measurable (fun x : ℝ ↦ (p 1)⁻¹ - 2 * p 1 * ((x - p 0)^2 + (p 1)^2)⁻¹)
    fun_prop

private theorem score_memLp (hp : p ∈ domain) (i : Fin 2) :
    MemLp (fun x ↦ score x p i) 2 (law p) := by
  have hm : Measurable (fun x ↦ score x p i) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i).measurable.comp (score_measurable p)
  refine memLp_of_bounded (a := -(p 1)⁻¹) (b := (p 1)⁻¹) ?_ hm.aestronglyMeasurable 2
  exact ae_of_all _ fun x ↦ abs_le.mp (by
    rw [← Real.norm_eq_abs, ← norm_score hp x]
    exact PiLp.norm_apply_le (score x p) i)

private theorem location_score_eq (hp : p ∈ domain) (x : ℝ) :
    score x p 0 = CauchyLocation.score (Real.toNNReal (p 1)) x (p 0) := by
  have hs := scale_pos hp
  have hD : 0 < (x - p 0)^2 + (p 1)^2 := by positivity
  simp [score, CauchyLocation.score, Real.coe_toNNReal _ hs.le]
  field_simp [hs.ne', hD.ne']
  ring

private theorem location_hessian_eq (hp : p ∈ domain) (x : ℝ) :
    hessianMatrix x p 0 0 = CauchyLocation.curvature (Real.toNNReal (p 1)) x (p 0) := by
  have hs := scale_pos hp
  have hD : 0 < (x - p 0)^2 + (p 1)^2 := by positivity
  simp [hessianMatrix, CauchyLocation.curvature, Real.coe_toNNReal _ hs.le]
  field_simp [hs.ne', hD.ne']
  ring

private theorem location_score_mean (hp : p ∈ domain) :
    (∫ x, score x p 0 ∂law p) = 0 := by
  simpa only [location_score_eq hp, law] using
    CauchyLocation.score_mean (nnscale_ne_zero hp) (p 0)

private theorem location_score_second (hp : p ∈ domain) :
    (∫ x, (score x p 0)^2 ∂law p) = (2 * (p 1)^2)⁻¹ := by
  have hv := CauchyLocation.score_variance (nnscale_ne_zero hp) (p 0)
  rw [← show (fun x ↦ score x p 0) =
    (fun x ↦ CauchyLocation.score (Real.toNNReal (p 1)) x (p 0)) from
      funext (location_score_eq hp)] at hv
  change Var[fun x ↦ score x p 0; law p] = _ at hv
  rw [variance_eq_sub (score_memLp hp 0), location_score_mean hp] at hv
  simpa [CauchyLocation.information, Real.coe_toNNReal _ (scale_pos hp).le] using hv

private theorem location_hessian_mean (hp : p ∈ domain) :
    (∫ x, hessianMatrix x p 0 0 ∂law p) = -(2 * (p 1)^2)⁻¹ := by
  simpa only [location_hessian_eq hp, law, CauchyLocation.information,
    Real.coe_toNNReal _ (scale_pos hp).le] using
    CauchyLocation.curvature_mean (nnscale_ne_zero hp) (p 0)

private theorem hessian_entry_integrable (hp : p ∈ domain) (i j : Fin 2) :
    Integrable (fun x ↦ hessianMatrix x p i j) (law p) := by
  let E : Parameter := WithLp.toLp 2 (Pi.single j 1)
  have he (x : ℝ) : (hessian x p E) i = hessianMatrix x p i j := by
    rw [hessian, op_apply]
    fin_cases j <;> simp [E]
  simp_rw [← he]
  exact (pr i).integrable_comp ((ContinuousLinearMap.apply ℝ Parameter E).integrable_comp
    (integrable_hessian hp))

private theorem law_integral_eq_zero_of_odd (hp : p ∈ domain) {f : ℝ → ℝ}
    (hf : ∀ x, f (2 * p 0 - x) = -f x) : (∫ x, f x ∂law p) = 0 := by
  rw [law_integral hp]
  let g := fun x ↦ cauchyPDFReal (p 0) (Real.toNNReal (p 1)) x * f x
  change (∫ x, g x) = 0
  have he (x : ℝ) : g (2 * p 0 - x) = -g x := by
    unfold g
    rw [hf, mul_neg, cauchyPDFReal_def, cauchyPDFReal_def]
    congr 3
    ring
  have hshift := integral_sub_right_eq_self (μ := volume) (fun x ↦ g (-x)) (2 * p 0)
  simp only [neg_sub, he, integral_neg_eq_self, integral_neg] at hshift
  linarith

private theorem scale_score_mean (hp : p ∈ domain) :
    (∫ x, score x p 1 ∂law p) = 0 := by
  have hs := scale_pos hp
  have he (x : ℝ) : score x p 1 =
      (p 1)⁻¹ - p 1 * ((score x p 0)^2 - hessianMatrix x p 0 0) := by
    have hD : 0 < (x - p 0)^2 + (p 1)^2 := by positivity
    simp [score, hessianMatrix]
    field_simp [hs.ne', hD.ne']
    ring
  let f := fun x ↦ (score x p 0)^2 - hessianMatrix x p 0 0
  have hf : Integrable f (law p) := (score_memLp hp 0).integrable_sq.sub
    (hessian_entry_integrable hp 0 0)
  simp_rw [he]
  change (∫ x, (p 1)⁻¹ - p 1 * f x ∂law p) = 0
  rw [integral_sub (integrable_const _) (hf.const_mul _), integral_const, integral_const_mul]
  have hfmean : (∫ x, f x ∂law p) = (2 * (p 1)^2)⁻¹ - (-(2 * (p 1)^2)⁻¹) := by
    exact (integral_sub (score_memLp hp 0).integrable_sq
      (hessian_entry_integrable hp 0 0)).trans (by
        rw [location_score_second hp, location_hessian_mean hp])
  rw [hfmean]
  simp only [probReal_univ, one_smul]
  field_simp [hs.ne']
  ring

private theorem scale_score_second (hp : p ∈ domain) :
    (∫ x, (score x p 1)^2 ∂law p) = (2 * (p 1)^2)⁻¹ := by
  have hs := scale_pos hp
  have he (x : ℝ) : (score x p 1)^2 = (p 1)⁻¹ ^ 2 - (score x p 0)^2 := by
    have h := congrArg (fun z : ℝ ↦ z^2) (norm_score hp x)
    rw [EuclideanSpace.real_norm_sq_eq, Fin.sum_univ_two] at h
    linarith
  simp_rw [he]
  rw [integral_sub (integrable_const _) (score_memLp hp 0).integrable_sq,
    integral_const, location_score_second hp]
  simp only [probReal_univ, one_smul]
  field_simp [hs.ne']
  ring

private theorem cross_score_second (hp : p ∈ domain) :
    (∫ x, score x p 0 * score x p 1 ∂law p) = 0 := by
  apply law_integral_eq_zero_of_odd hp
  intro x
  have he : 2 * p 0 - x - p 0 = -(x - p 0) := by ring
  simp [score, he]
  ring

private theorem hessian_cross_mean (hp : p ∈ domain) :
    (∫ x, hessianMatrix x p 0 1 ∂law p) = 0 := by
  apply law_integral_eq_zero_of_odd hp
  intro x
  have he : 2 * p 0 - x - p 0 = -(x - p 0) := by ring
  change -4 * p 1 * (2 * p 0 - x - p 0) /
    ((2 * p 0 - x - p 0)^2 + (p 1)^2)^2 =
      -(-4 * p 1 * (x - p 0) / ((x - p 0)^2 + (p 1)^2)^2)
  rw [he, neg_sq]
  ring

private theorem hessian_scale_mean (hp : p ∈ domain) :
    (∫ x, hessianMatrix x p 1 1 ∂law p) = -(2 * (p 1)^2)⁻¹ := by
  have hs := scale_pos hp
  have he (x : ℝ) : hessianMatrix x p 1 1 =
      -(p 1)⁻¹ ^ 2 - hessianMatrix x p 0 0 := by linarith [hessianMatrix_trace hp x]
  simp_rw [he]
  rw [integral_sub (integrable_const _) (hessian_entry_integrable hp 0 0),
    integral_const, location_hessian_mean hp]
  simp only [probReal_univ, one_smul]
  field_simp [hs.ne']
  ring

/-- The population Hessian equals negative Fisher information. -/
theorem mean_hessian (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  apply ContinuousLinearMap.ext
  intro v
  ext i
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ Parameter v)
  change ev (∫ x, hessian x p ∂law p) = _
  rw [← ev.integral_comp_comm (integrable_hessian hp)]
  change (∫ x, (hessian x p v) i ∂law p) = _
  simp_rw [hessian, op_apply]
  rw [integral_add ((hessian_entry_integrable hp i 0).mul_const _)
    ((hessian_entry_integrable hp i 1).mul_const _), integral_mul_const, integral_mul_const]
  have hm (i j : Fin 2) :
      (∫ x, hessianMatrix x p i j ∂law p) = -(information p i j) := by
    fin_cases i <;> fin_cases j
    · exact location_hessian_mean hp
    · simpa [information] using hessian_cross_mean hp
    · change (∫ x, hessianMatrix x p 1 0 ∂law p) = -(information p 1 0)
      have eq : (fun x ↦ hessianMatrix x p 1 0) = (fun x ↦ hessianMatrix x p 0 1) := rfl
      rw [eq, hessian_cross_mean hp]
      simp [information]
    · exact hessian_scale_mean hp
  rw [hm, hm]
  change _ = -(op (information p) v i)
  rw [op_apply]
  ring

private theorem projection_eq (x : ℝ) (v : Parameter) :
    ⟪score x p, v⟫_ℝ = score x p 0 * v 0 + score x p 1 * v 1 := by
  simp [PiLp.inner_apply, Fin.sum_univ_two, mul_comm]

private theorem projection_memLp (hp : p ∈ domain) (v : Parameter) :
    MemLp (fun x ↦ ⟪score x p, v⟫_ℝ) 2 (law p) := by
  simp_rw [projection_eq]
  exact ((score_memLp hp 0).mul_const _).add ((score_memLp hp 1).mul_const _)

private theorem projection_mean (hp : p ∈ domain) (v : Parameter) :
    (∫ x, ⟪score x p, v⟫_ℝ ∂law p) = 0 := by
  have he (i : Fin 2) := ((score_memLp hp i).integrable (by norm_num)).mul_const
  simp_rw [projection_eq]
  rw [integral_add (he 0 _) (he 1 _), integral_mul_const, integral_mul_const,
    location_score_mean hp, scale_score_mean hp]
  ring

/-- The score covariance equals the displayed information in every direction. -/
theorem score_variance (hp : p ∈ domain) (v : Parameter) :
    Var[fun x ↦ ⟪score x p, v⟫_ℝ; law p] = ⟪op (information p) v, v⟫_ℝ := by
  rw [variance_eq_sub (projection_memLp hp v), projection_mean hp]
  simp only [zero_pow (by decide : 2 ≠ 0), sub_zero]
  have he (x : ℝ) : ⟪score x p, v⟫_ℝ^2 =
      (score x p 0)^2 * (v 0)^2 + (2 * v 0 * v 1) * (score x p 0 * score x p 1)
        + (score x p 1)^2 * (v 1)^2 := by rw [projection_eq]; ring
  change (∫ x, ⟪score x p, v⟫_ℝ ^ 2 ∂law p) = _
  simp_rw [he]
  have h₀ := (score_memLp hp 0).integrable_sq.mul_const ((v 0)^2)
  have h₁ := (score_memLp hp 1).integrable_sq.mul_const ((v 1)^2)
  let f := fun x ↦ score x p 0 * score x p 1
  have hf : Integrable f (law p) := (score_memLp hp 0).integrable_mul (score_memLp hp 1)
  let g := fun x ↦ 2 * v 0 * v 1 * f x
  have hg : Integrable g (law p) := hf.const_mul _
  let g₀ := fun x ↦ (score x p 0)^2 * (v 0)^2
  let g₁ := fun x ↦ (score x p 1)^2 * (v 1)^2
  change (∫ x, (g₀ + g) x + g₁ x ∂law p) = _
  rw [integral_add (f := g₀ + g) (g := g₁) (h₀.add hg) h₁]
  have hsum := integral_add' (f := g₀) (g := g) h₀ hg
  rw [hsum]
  dsimp only [g₀, g, g₁, f]
  rw [integral_const_mul, integral_mul_const, integral_mul_const,
    location_score_second hp, cross_score_second hp, scale_score_second hp]
  simp [PiLp.inner_apply, Fin.sum_univ_two, information, op_apply]
  ring

/-- Joint score moments at the truth for the full model and its coordinate restrictions. -/
theorem scoreMoments (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ score x p) (information p) :=
  ⟨Matrix.posDef_diagonal_iff.mpr (fun _ ↦ by have hs := scale_pos hp; positivity),
    score_measurable p, projection_memLp hp, projection_mean hp, score_variance hp⟩

/-- Every measurable sequence that maximizes with probability tending to one
is consistent and has the efficient Gaussian limit. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hp : p ∈ domain) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hc := consistent hp sample m hmax
  have hs := scoreMoments hp
  have h := (localLikelihood hp).efficient (sample := sample) m hs.posDef (mean_hessian hp)
    hs.measurable_score hs.square_integrable hs.centered hs.variance hc
    hmax.tendsto_failure_isMaxOn
  exact ⟨hc, h.2⟩

/-- The finite-sample existence and uniqueness criterion from the Cauchy atlas,
transported to the Euclidean coordinates used for asymptotics. -/
theorem jointMLE {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ a, 2 * UnivariateML.Cauchy.multiplicity x a < n) :
    ∃! p : Parameter, p ∈ domain ∧ IsMaxOn (finLogLikelihood logDensity x) domain p := by
  have same (p : Parameter) (hp : p ∈ domain) :
      finLogLikelihood logDensity x p = UnivariateML.Cauchy.logLik x (p 0) (p 1) := by
    unfold finLogLikelihood UnivariateML.Cauchy.logLik
    apply Finset.sum_congr rfl
    intro i _
    unfold logDensity UnivariateML.Cauchy.logDensity
    ring_nf
  obtain ⟨p, ⟨hp, hm⟩, hu⟩ := UnivariateML.Cauchy.jointMLE hn x hx
  let v : Parameter := WithLp.toLp 2 ![p.1, p.2]
  have hv : v ∈ domain := hp.2
  refine ⟨v, ⟨hv, ?_⟩, ?_⟩
  · intro w hw
    change finLogLikelihood logDensity x w ≤ finLogLikelihood logDensity x v
    rw [same w hw, same v hv]
    exact hm (show (w 0, w 1) ∈ UnivariateML.Cauchy.domain from ⟨mem_univ _, hw⟩)
  · intro w ⟨hw, hwm⟩
    have e := hu (w 0, w 1) ⟨⟨mem_univ _, hw⟩, ?_⟩
    · ext i
      fin_cases i
      · exact congrArg Prod.fst e
      · exact congrArg Prod.snd e
    · intro z hz
      let z' : Parameter := WithLp.toLp 2 ![z.1, z.2]
      have hz' : z' ∈ domain := hz.2
      have hh := hwm hz'
      change finLogLikelihood logDensity x z' ≤ finLogLikelihood logDensity x w at hh
      rw [same z' hz', same w hw] at hh
      exact hh

/-- A Borel estimator agrees with the unique joint maximizer on injective
samples of size at least three. Its values elsewhere are arbitrary. -/
theorem exists_measurable_argmax {n : ℕ} (hn : 3 ≤ n) :
    ∃ m : (Fin n → ℝ) → Parameter, Measurable m ∧
      ∀ x, Function.Injective x →
        m x ∈ domain ∧ IsMaxOn (finLogLikelihood logDensity x) domain (m x) := by
  classical
  let L := fun (x : Fin n → ℝ) (w : Parameter) ↦ finLogLikelihood logDensity x w
  let U (x : Fin n → ℝ) : EReal := ⨆ w : domain, (L x w : EReal)
  have hmU : Measurable U := measurable_logEnvelope domain L
    (fun w _ ↦ Finset.measurable_fun_sum _ fun i _ ↦
      (measurable_logDensity w).comp (measurable_pi_apply i))
    (fun x ↦ continuousOn_finsetSum _ fun i _ ↦ continuousOn_logDensity (x i))
  have hmL : Measurable (fun z : (Fin n → ℝ) × Parameter ↦ L z.1 z.2) := by
    apply Finset.measurable_fun_sum
    intro i _
    change Measurable (fun z : (Fin n → ℝ) × Parameter ↦ logDensity (z.1 i) z.2)
    unfold logDensity
    have h (j : Fin 2) : Measurable (fun z : (Fin n → ℝ) × Parameter ↦ z.2 j) :=
      (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) j).measurable.comp measurable_snd
    have h' : Measurable (fun z : (Fin n → ℝ) × Parameter ↦ z.1 i) :=
      (measurable_pi_apply i).comp measurable_fst
    fun_prop
  let G : Set ((Fin n → ℝ) × Parameter) := {z | Function.Injective z.1 ∧ z.2 ∈ domain ∧
    U z.1 ≤ (L z.1 z.2 : EReal)}
  have hG : MeasurableSet G := by
    have hI : MeasurableSet {z : (Fin n → ℝ) × Parameter | Function.Injective z.1} := by
      have he : {z : (Fin n → ℝ) × Parameter | Function.Injective z.1} =
          ⋂ i : Fin n, ⋂ j : Fin n, {z | z.1 i = z.1 j → i = j} := by
        ext z
        simp [Function.Injective]
      rw [he]
      refine MeasurableSet.iInter fun i ↦ MeasurableSet.iInter fun j ↦ ?_
      by_cases hij : i = j
      · simp [hij]
      · have eq :
          {z : (Fin n → ℝ) × Parameter | z.1 i = z.1 j → i = j} =
            {z | z.1 i = z.1 j}ᶜ := by ext z; simp [hij]
        rw [eq]
        exact (measurableSet_eq_fun ((measurable_pi_apply i).comp measurable_fst)
          ((measurable_pi_apply j).comp measurable_fst)).compl
    have hD : MeasurableSet domain :=
      (interior (WithLp.toLp 2 ![0, 1]) (by norm_num [domain])).isOpen_domain.measurableSet
    exact hI.inter ((measurable_snd hD).inter
      (measurableSet_le (hmU.comp measurable_fst) (continuous_coe_real_ereal.measurable.comp hmL)))
  have hmax (x : Fin n → ℝ) (w : Parameter) :
      U x ≤ (L x w : EReal) ↔ IsMaxOn (L x) domain w := by
    constructor
    · intro h v hv
      exact EReal.coe_le_coe_iff.mp ((le_iSup (fun t : domain ↦ (L x t : EReal))
        ⟨v, hv⟩).trans h)
    · intro h
      exact iSup_le fun v ↦ EReal.coe_le_coe_iff.mpr (h v.prop)
  have ex (x : Fin n → ℝ) (hx : Function.Injective x) :
      ∃! w, w ∈ domain ∧ IsMaxOn (L x) domain w := by
    apply jointMLE (by omega) x
    intro a
    have hm : UnivariateML.Cauchy.multiplicity x a ≤ 1 := by
      unfold UnivariateML.Cauchy.multiplicity
      apply Finset.card_le_one.mpr
      intro i hi j hj
      exact hx ((Finset.mem_filter.mp hi).2.trans (Finset.mem_filter.mp hj).2.symm)
    omega
  have hinj : InjOn Prod.fst G := by
    intro a ha b hb he
    have ha' : Function.Injective a.1 ∧ a.2 ∈ domain ∧ U a.1 ≤ (L a.1 a.2 : EReal) := ha
    have hb' : Function.Injective b.1 ∧ b.2 ∈ domain ∧ U b.1 ≤ (L b.1 b.2 : EReal) := hb
    obtain ⟨w, _, hu⟩ := ex a.1 ha'.1
    have e₁ := hu a.2 ⟨ha'.2.1, (hmax _ _).mp ha'.2.2⟩
    have e₂ := hu b.2 ⟨hb'.2.1, he ▸ (hmax _ _).mp hb'.2.2⟩
    exact Prod.ext he (e₁.trans e₂.symm)
  have hEmb := continuous_fst.continuousOn.measurableEmbedding hG hinj
  obtain ⟨m, hm, he⟩ := hEmb.exists_measurable_extend
    (g := fun z : G ↦ z.val.2) (measurable_snd.comp measurable_subtype_coe) fun _ ↦ inferInstance
  refine ⟨m, hm, fun x hx ↦ ?_⟩
  obtain ⟨w, hw, _⟩ := ex x hx
  have hG' : (x, w) ∈ G := ⟨hx, hw.1, (hmax _ _).mpr hw.2⟩
  have eq : m x = w := congrFun he ⟨(x, w), hG'⟩
  rwa [eq]

/-- An IID Cauchy sample admits a measurable joint MLE almost surely for all
sample sizes at least three. -/
theorem exists_measurable_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (hp : p ∈ domain) (sample : IIDSample P (law p)) :
    ∃ m : EstimatorSequence Ω Parameter, ∀ n ≥ 3, ∀ᵐ ω ∂P,
      m.estimate n ω ∈ domain ∧
        IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω) := by
  classical
  have hchoice (n : ℕ) : ∃ a : (Fin n → ℝ) → Parameter, Measurable a ∧
      (∀ _ : 3 ≤ n, ∀ x, Function.Injective x →
        a x ∈ domain ∧ IsMaxOn (finLogLikelihood logDensity x) domain (a x)) := by
    by_cases hn : 3 ≤ n
    · obtain ⟨a, hm, ha⟩ := exists_measurable_argmax hn
      exact ⟨a, hm, fun _ ↦ ha⟩
    · exact ⟨fun _ ↦ p, measurable_const, fun hb ↦ (hn hb).elim⟩
  choose a ha hm using hchoice
  let obs (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  have hob (i : ℕ) : Measurable (obs i) := (sample.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ a n (fun i ↦ obs i ω), fun n ↦ (ha n).comp
    (Measurable.of_eval fun i : Fin n ↦ hob i)⟩, ?_⟩
  intro n hn
  have he : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (sample.law i).aemeasurable.ae_eq_mk
  have hne (i j : Fin n) (hij : i ≠ j) : ∀ᵐ ω ∂P, sample.obs i ω ≠ sample.obs j ω := by
    let ids : Fin 2 → ℕ := ![(i : ℕ), (j : ℕ)]
    have hin : Function.Injective ids := by
      intro a b e
      fin_cases a <;> fin_cases b
      · rfl
      · exact (hij (Fin.ext e)).elim
      · exact (hij (Fin.ext e.symm)).elim
      · rfl
    have hl := sample.tupleLaw hin
    apply ae_of_ae_map (p := fun x : Fin 2 → ℝ ↦ x 0 ≠ x 1) hl.aemeasurable
    rw [hl.map_eq]
    exact ae_pair_ne hp
  have hdist : ∀ᵐ ω ∂P, ∀ i j : Fin n, i ≠ j → sample.obs i ω ≠ sample.obs j ω :=
    ae_all_iff.mpr fun i ↦ ae_all_iff.mpr fun j ↦ by
      by_cases h : i = j
      · simp [h]
      · simpa [h] using hne i j h
  filter_upwards [he, hdist] with ω hω hdistinct
  have hdata : Function.Injective (fun i : Fin n ↦ obs i ω) := by
    intro i j hij
    by_contra h
    exact hdistinct i j h (by simpa only [hω] using hij)
  have hlik : sampleLogLikelihood sample logDensity n ω =
      finLogLikelihood logDensity (fun i : Fin n ↦ obs i ω) := by
    funext w
    rw [sampleLogLikelihood_eq_fin]
    exact congrArg (fun x ↦ finLogLikelihood logDensity x w) (funext fun i : Fin n ↦ hω i)
  rw [hlik]
  exact hm n hn _ hdata

end Asymptotics.CauchyLocScale

end
