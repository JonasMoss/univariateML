module

public import Asymptotics.Local.Likelihood
public import Mathlib.Probability.Distributions.Cauchy
public import Mathlib.Topology.Instances.EReal.Lemmas

import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.MeasureTheory.Integral.Bochner.ContinuousLinearMap
import Mathlib.Topology.Maps.Proper.Basic
import Mathlib.Analysis.Calculus.Deriv.Pow

set_option linter.style.header false

/-! # Cauchy location with known positive scale -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.CauchyLocation

private noncomputable def q (u : ℝ) : ℝ := 1 + u ^ 2

private theorem q_one_le (u : ℝ) : 1 ≤ q u := by unfold q; linarith [sq_nonneg u]

private theorem q_pos (u : ℝ) : 0 < q u := zero_lt_one.trans_le (q_one_le u)

/-- Log density, parameterized by location. -/
@[expose] noncomputable def logDensity (σ : ℝ≥0) (x μ : ℝ) : ℝ :=
  Real.log (Real.pi⁻¹ * (σ : ℝ)⁻¹) - Real.log (1 + ((x - μ) / (σ : ℝ)) ^ 2)

/-- Location score at a single observation. -/
@[expose] noncomputable def score (σ : ℝ≥0) (x μ : ℝ) : ℝ :=
  2 * ((x - μ) / (σ : ℝ)) / ((σ : ℝ) * (1 + ((x - μ) / (σ : ℝ)) ^ 2))

/-- Second location derivative at a single observation. -/
@[expose] noncomputable def curvature (σ : ℝ≥0) (x μ : ℝ) : ℝ :=
  2 * (((x - μ) / (σ : ℝ)) ^ 2 - 1) / ((σ : ℝ) ^ 2 * (1 + ((x - μ) / (σ : ℝ)) ^ 2) ^ 2)

@[expose] noncomputable def information (σ : ℝ≥0) : ℝ := (2 * (σ : ℝ) ^ 2)⁻¹

variable {σ : ℝ≥0}

private theorem scale_pos (hσ : σ ≠ 0) : 0 < (σ : ℝ) :=
  NNReal.coe_pos.mpr (pos_iff_ne_zero.mpr hσ)

theorem logDensity_eq (hσ : σ ≠ 0) (x μ : ℝ) :
    logDensity σ x μ = Real.log (cauchyPDFReal μ σ x) := by
  have hs := scale_pos hσ
  rw [logDensity, cauchyPDFReal_def', NNReal.coe_inv,
    Real.log_mul (by positivity : Real.pi⁻¹ * (σ : ℝ)⁻¹ ≠ 0)
      (inv_ne_zero (show 1 + ((x - μ) / (σ : ℝ)) ^ 2 ≠ 0 from
        (q_pos _).ne')), Real.log_inv, sub_eq_add_neg]

theorem hasDerivAt_logDensity (hσ : σ ≠ 0) (x μ : ℝ) :
    HasDerivAt (logDensity σ x) (score σ x μ) μ := by
  have hu : HasDerivAt (fun t : ℝ ↦ (x - t) / (σ : ℝ)) (-1 / (σ : ℝ)) μ := by
    simpa using ((hasDerivAt_const μ x).sub (hasDerivAt_id μ)).div_const (σ : ℝ)
  have hv : HasDerivAt (fun t : ℝ ↦ 1 + ((x - t) / (σ : ℝ)) ^ 2)
      (2 * ((x - μ) / (σ : ℝ)) * (-1 / (σ : ℝ))) μ := by
    rw [hasDerivAt_const_add_iff]
    convert hu.pow 2 using 1
    norm_num
  have hd := (hasDerivAt_const μ (Real.log (Real.pi⁻¹ * (σ : ℝ)⁻¹))).sub
    (hv.log (q_pos ((x - μ) / (σ : ℝ))).ne')
  convert hd using 1
  · rfl
  unfold score
  have hs := (scale_pos hσ).ne'
  have hq := (q_pos ((x - μ) / (σ : ℝ))).ne'
  unfold q at hq
  field_simp
  ring

theorem hasDerivAt_score (hσ : σ ≠ 0) (x μ : ℝ) :
    HasDerivAt (score σ x) (curvature σ x μ) μ := by
  have hu : HasDerivAt (fun t : ℝ ↦ (x - t) / (σ : ℝ)) (-1 / (σ : ℝ)) μ := by
    simpa using ((hasDerivAt_const μ x).sub (hasDerivAt_id μ)).div_const (σ : ℝ)
  have hv : HasDerivAt (fun t : ℝ ↦ 1 + ((x - t) / (σ : ℝ)) ^ 2)
      (2 * ((x - μ) / (σ : ℝ)) * (-1 / (σ : ℝ))) μ := by
    rw [hasDerivAt_const_add_iff]
    convert hu.pow 2 using 1
    norm_num
  have hd := (hu.const_mul 2).div (hv.const_mul (σ : ℝ))
    (mul_ne_zero (scale_pos hσ).ne' (q_pos ((x - μ) / (σ : ℝ))).ne')
  convert hd using 1
  · rfl
  unfold curvature
  have hs := (scale_pos hσ).ne'
  have hq := (q_pos ((x - μ) / (σ : ℝ))).ne'
  unfold q at hq
  field_simp
  ring

theorem norm_score_le (hσ : σ ≠ 0) (x μ : ℝ) : ‖score σ x μ‖ ≤ (σ : ℝ)⁻¹ := by
  let u := (x - μ) / (σ : ℝ)
  have hp := scale_pos hσ
  change |2 * u / ((σ : ℝ) * q u)| ≤ (σ : ℝ)⁻¹
  rw [abs_div, abs_mul, abs_of_pos (mul_pos hp (q_pos _)),
    abs_of_nonneg (by norm_num : 0 ≤ (2 : ℝ)), div_le_iff₀ (mul_pos hp (q_pos _))]
  rw [← mul_assoc, inv_mul_cancel₀ hp.ne', one_mul]
  unfold q
  nlinarith [sq_nonneg (|u| - 1), sq_abs u]

theorem norm_curvature_le (hσ : σ ≠ 0) (x μ : ℝ) :
    ‖curvature σ x μ‖ ≤ 2 / (σ : ℝ) ^ 2 := by
  let u := (x - μ) / (σ : ℝ)
  have hp := scale_pos hσ
  have hqpos := q_pos u
  change |2 * (u ^ 2 - 1) / ((σ : ℝ) ^ 2 * q u ^ 2)| ≤ 2 / (σ : ℝ) ^ 2
  rw [abs_div, abs_mul, abs_of_nonneg (by norm_num : 0 ≤ (2 : ℝ)),
    abs_of_pos (by positivity : 0 < (σ : ℝ) ^ 2 * q u ^ 2), div_le_div_iff₀ (by positivity)
      (by positivity)]
  have hq : |u ^ 2 - 1| ≤ q u := abs_le.mpr (by unfold q; constructor <;> nlinarith)
  have hq' : q u ≤ q u ^ 2 := by nlinarith [q_one_le u, sq_nonneg (q u - 1)]
  have hh := mul_le_mul_of_nonneg_right (hq.trans hq') (show 0 ≤ 2 * (σ : ℝ) ^ 2 by positivity)
  convert hh using 1 <;> ring

private theorem logDensity_lipschitz (hσ : σ ≠ 0) (x : ℝ) :
    LipschitzWith σ⁻¹ (logDensity σ x) := by
  refine lipschitzWith_iff_norm_sub_le.mpr fun y z ↦ ?_
  exact Convex.norm_image_sub_le_of_norm_hasDerivWithin_le
    (fun t _ ↦ (hasDerivAt_logDensity hσ x t).hasDerivWithinAt)
    (fun t _ ↦ norm_score_le hσ x t) (convex_univ : Convex ℝ (univ : Set ℝ))
    (mem_univ z) (mem_univ y)

private theorem cauchyIntegral (hσ : σ ≠ 0) (μ : ℝ) (f : ℝ → ℝ) :
    (∫ x, f x ∂cauchyMeasure μ σ) = ∫ x, cauchyPDFReal μ σ x * f x := by
  rw [cauchyMeasure_of_scale_ne_zero μ hσ,
    integral_withDensity_eq_integral_toReal_smul (measurable_cauchyPDF μ σ)
      (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext x
  simp [cauchyPDF, (cauchyPDF_pos μ hσ x).le, smul_eq_mul]

private theorem integrable_logDensity_truth (hσ : σ ≠ 0) (μ : ℝ) :
    Integrable (fun x ↦ logDensity σ x μ) (cauchyMeasure μ σ) := by
  have hlog : Integrable (fun x ↦ Real.log (q ((x - μ) / (σ : ℝ)))) (cauchyMeasure μ σ) := by
    rw [cauchyMeasure_of_scale_ne_zero μ hσ,
      integrable_withDensity_iff_integrable_smul' (measurable_cauchyPDF μ σ)
        (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    have hdom : Integrable (fun u : ℝ ↦ q u ^ (-(3 / 4 : ℝ))) := by
      simpa [q, Real.norm_eq_abs, sq_abs, show (-(3 / 2) / 2 : ℝ) = -(3 / 4) by norm_num] using
        (integrable_rpow_neg_one_add_norm_sq (E := ℝ) (μ := volume) (r := 3 / 2) (by norm_num))
    have hdom' := ((hdom.comp_div (scale_pos hσ).ne').comp_sub_right μ).const_mul
      (4 * (Real.pi⁻¹ * (σ : ℝ)⁻¹))
    refine hdom'.mono' (by unfold q cauchyPDF; fun_prop) (ae_of_all _ fun x ↦ ?_)
    let u := (x - μ) / (σ : ℝ)
    let k := Real.pi⁻¹ * (σ : ℝ)⁻¹
    have hk : 0 ≤ k := by positivity
    have hq := q_pos u
    have hlog := Real.log_le_rpow_div hq.le (by norm_num : (0 : ℝ) < 1 / 4)
    rw [Real.norm_eq_abs, cauchyPDF, ENNReal.toReal_ofReal (cauchyPDF_pos μ hσ x).le,
      cauchyPDFReal_def', NNReal.coe_inv, smul_eq_mul]
    change |k * (q u)⁻¹ * Real.log (q u)| ≤ 4 * k * q u ^ (-(3 / 4 : ℝ))
    rw [abs_of_nonneg (mul_nonneg (mul_nonneg hk (inv_nonneg.mpr hq.le))
      (Real.log_nonneg (q_one_le u)))]
    calc
      _ ≤ k * (q u)⁻¹ * (q u ^ (1 / 4 : ℝ) / (1 / 4)) :=
        mul_le_mul_of_nonneg_left hlog (mul_nonneg hk (inv_nonneg.mpr hq.le))
      _ = _ := by
        have he : (q u)⁻¹ * q u ^ (1 / 4 : ℝ) = q u ^ (-(3 / 4 : ℝ)) := by
          rw [← Real.rpow_neg_one, ← Real.rpow_add hq]
          norm_num
        linear_combination (4 * k) * he
  exact (integrable_const _).sub hlog

private theorem integrable_logDensity (hσ : σ ≠ 0) (μ θ : ℝ) :
    Integrable (fun x ↦ logDensity σ x θ) (cauchyMeasure μ σ) := by
  have hi : Integrable (fun x ↦ logDensity σ x θ - logDensity σ x μ) (cauchyMeasure μ σ) := by
    refine (integrable_const ((σ : ℝ)⁻¹ * ‖θ - μ‖)).mono' (by unfold logDensity; fun_prop)
      (ae_of_all _ fun x ↦ ?_)
    exact (lipschitzWith_iff_norm_sub_le.mp (logDensity_lipschitz hσ x)) θ μ
  exact (hi.add (integrable_logDensity_truth hσ μ)).congr (ae_of_all _ fun x ↦ sub_add_cancel _ _)

private theorem integral_logDensity_lt (hσ : σ ≠ 0) {μ θ : ℝ} (ht : θ ≠ μ) :
    (∫ x, logDensity σ x θ ∂cauchyMeasure μ σ) <
      ∫ x, logDensity σ x μ ∂cauchyMeasure μ σ := by
  let p := cauchyPDFReal μ σ
  let r := cauchyPDFReal θ σ
  let F := fun x ↦ r x - p x - p x * (logDensity σ x θ - logDensity σ x μ)
  have hp (x : ℝ) : 0 < p x := cauchyPDF_pos μ hσ x
  have hr (x : ℝ) : 0 < r x := cauchyPDF_pos θ hσ x
  have hF : Continuous F := by
    unfold F p r logDensity
    simp only [cauchyPDFReal_def']
    fun_prop (disch := first | exact fun x ↦ (q_pos _).ne' | positivity)
  have hweight : Integrable (fun x ↦ p x * (logDensity σ x θ - logDensity σ x μ)) := by
    have h := (integrable_logDensity hσ μ θ).sub (integrable_logDensity_truth hσ μ)
    rw [cauchyMeasure_of_scale_ne_zero μ hσ,
      integrable_withDensity_iff_integrable_smul' (measurable_cauchyPDF μ σ)
        (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
    simpa [p, cauchyPDF, ENNReal.toReal_ofReal (hp _).le, smul_eq_mul] using h
  have hi : Integrable F := (integrable_cauchyPDFReal θ).sub
    (integrable_cauchyPDFReal μ) |>.sub hweight
  have he (x : ℝ) : F x = p x * (r x / p x - 1 - Real.log (r x / p x)) := by
    change r x - p x - p x * (logDensity σ x θ - logDensity σ x μ) = _
    rw [logDensity_eq hσ, logDensity_eq hσ]
    change r x - p x - p x * (Real.log (r x) - Real.log (p x)) = _
    rw [Real.log_div (hr x).ne' (hp x).ne']
    field_simp [(hp x).ne']
  have hn (x : ℝ) : 0 ≤ F x := by
    rw [he]
    exact mul_nonneg (hp x).le (sub_nonneg.mpr (Real.log_le_sub_one_of_pos (div_pos (hr x) (hp x))))
  have hneq : r μ / p μ ≠ 1 := by
    have hh : r μ < p μ := by
      change cauchyPDFReal θ σ μ < cauchyPDFReal μ σ μ
      rw [cauchyPDFReal_def', cauchyPDFReal_def', sub_self, zero_div, zero_pow (by decide),
        add_zero, inv_one, mul_one]
      apply mul_lt_of_lt_one_right (by positivity)
      apply inv_lt_one_of_one_lt₀
      have hne : (μ - θ) / (σ : ℝ) ≠ 0 := div_ne_zero (sub_ne_zero.mpr ht.symm) (scale_pos hσ).ne'
      nlinarith [sq_pos_of_ne_zero hne]
    exact (div_lt_one (hp μ)).mpr hh |>.ne
  have hstrict : 0 < F μ := by
    rw [he]
    exact mul_pos (hp μ) (sub_pos.mpr (Real.log_lt_sub_one_of_pos (div_pos (hr μ) (hp μ)) hneq))
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF hi hn (x := μ) hstrict.ne'
  rw [show (∫ x, F x) = (∫ x, r x - p x) -
      ∫ x, p x * (logDensity σ x θ - logDensity σ x μ) from
      integral_sub ((integrable_cauchyPDFReal θ).sub (integrable_cauchyPDFReal μ)) hweight,
    integral_sub (integrable_cauchyPDFReal θ) (integrable_cauchyPDFReal μ),
    integral_cauchyPDFReal_eq_one θ hσ, integral_cauchyPDFReal_eq_one μ hσ,
    ← cauchyIntegral hσ, integral_sub (integrable_logDensity hσ μ θ)
      (integrable_logDensity_truth hσ μ)] at hpos
  linarith

private theorem upper_logDensity (x θ : ℝ) :
    logDensity σ x θ ≤ Real.log (Real.pi⁻¹ * (σ : ℝ)⁻¹) :=
  sub_le_self _ (Real.log_nonneg (q_one_le _))

private theorem tendsto_density_zero (x : ℝ) (σ : ℝ≥0) {l : Filter ℝ}
    (h : Tendsto (abs : ℝ → ℝ) l atTop) :
    Tendsto (fun θ ↦ cauchyPDFReal θ σ x) l (𝓝 0) := by
  have hd : Tendsto (fun θ ↦ (x - θ) ^ 2 + (σ : ℝ) ^ 2) l atTop := by
    refine tendsto_atTop.mpr fun b ↦ ?_
    filter_upwards [h.eventually (eventually_ge_atTop (|x| + |b| + 1))] with θ hθ
    have htri : |θ| ≤ |θ - x| + |x| := by
      convert abs_add_le (θ - x) x using 1
      rw [sub_add_cancel]
    rw [abs_sub_comm] at htri
    have hb : |b| + 1 ≤ |x - θ| := by linarith
    nlinarith [sq_abs (x - θ), sq_nonneg (|x - θ| - 1), le_abs_self b]
  have ht := (tendsto_inv_atTop_zero.comp hd).const_mul (Real.pi⁻¹ * (σ : ℝ))
  simpa [cauchyPDFReal_def, Function.comp_def] using ht

/-- Both infinite endpoints have pointwise zero density. -/
theorem density_zero_at_endpoints (σ : ℝ≥0) (x : ℝ) :
    Tendsto (fun θ ↦ cauchyPDFReal θ σ x) atBot (𝓝 0) ∧
      Tendsto (fun θ ↦ cauchyPDFReal θ σ x) atTop (𝓝 0) :=
  ⟨tendsto_density_zero x σ tendsto_abs_atBot_atTop,
    tendsto_density_zero x σ tendsto_abs_atTop_atTop⟩

/-- The compactification is the extended real line. At either infinite
endpoint a bounded observation window provides a strict expected loss. -/
theorem waldCondition (hσ : σ ≠ 0) (μ : ℝ) :
    WaldCondition (cauchyMeasure μ σ) ((↑) : ℝ → EReal) μ (logDensity σ) := by
  refine ⟨by unfold logDensity; fun_prop, integrable_logDensity_truth hσ μ, ?_⟩
  intro z hz
  let C := Real.log (Real.pi⁻¹ * (σ : ℝ)⁻¹)
  let A : Set ℝ := Ioo (μ - 1) (μ + 1)
  let ν := cauchyMeasure μ σ
  have hAm : MeasurableSet A := measurableSet_Ioo
  have hA : ν A ≠ 0 := by
    change cauchyMeasure μ σ A ≠ 0
    rw [cauchyMeasure_of_scale_ne_zero μ hσ]
    intro hzero
    have hzero' := (withDensity_apply_eq_zero (μ := volume) (s := A)
      (measurable_cauchyPDF μ σ)).mp hzero
    have hf : ∀ x : ℝ, cauchyPDF μ σ x ≠ 0 := fun x ↦
      (ENNReal.ofReal_pos.mpr (cauchyPDF_pos μ hσ x)).ne'
    have hp : 0 < volume A :=
      isOpen_Ioo.measure_pos volume ⟨μ,
        ⟨by change μ - 1 < μ; linarith, by change μ < μ + 1; linarith⟩⟩
    exact hp.ne' (by simpa [hf] using hzero')
  have hmass : 0 < ν.real A :=
    ENNReal.toReal_pos hA (measure_ne_top ν A)
  let M := max 1 ((C - (∫ x, logDensity σ x μ ∂ν) + 1) / ν.real A)
  have hM : 0 < M := zero_lt_one.trans_le (le_max_left _ _)
  let g := fun x ↦ C - A.indicator (fun _ ↦ M) x
  have hgm : Measurable g := measurable_const.sub (measurable_const.indicator hAm)
  have hgi : Integrable g ν := (integrable_const _).sub ((integrable_const _).indicator hAm)
  have hgap : (∫ x, g x ∂ν) < ∫ x, logDensity σ x μ ∂ν := by
    have hh := (div_le_iff₀ hmass).mp (le_max_right 1
      ((C - (∫ x, logDensity σ x μ ∂ν) + 1) / ν.real A))
    rw [show (∫ x, g x ∂ν) = (∫ _ : ℝ, C ∂ν) -
        ∫ x, A.indicator (fun _ ↦ M) x ∂ν from
      integral_sub (integrable_const _) ((integrable_const _).indicator hAm),
      integral_const, integral_indicator hAm, setIntegral_const]
    simp only [probReal_univ, smul_eq_mul]
    linarith
  let R := |μ| + 1 + (σ : ℝ) * (1 + Real.exp M)
  have hfar (θ : ℝ) (hθ : R < |θ|) (x : ℝ) : logDensity σ x θ ≤ g x := by
    by_cases hx : x ∈ A
    · have hx' : |x| ≤ |μ| + 1 := by
        have habs : |x - μ| ≤ 1 := abs_le.mpr (by constructor <;> linarith [hx.1, hx.2])
        calc
          |x| = |x - μ + μ| := by rw [sub_add_cancel]
          _ ≤ _ := (abs_add_le _ _).trans (by linarith)
      have htri : |θ| ≤ |x - θ| + |x| := by
        calc
          |θ| = |(θ - x) + x| := by rw [sub_add_cancel]
          _ ≤ _ := by simpa [abs_sub_comm] using abs_add_le (θ - x) x
      have hs := scale_pos hσ
      let u := (x - θ) / (σ : ℝ)
      have hu : 1 + Real.exp M ≤ |u| := by
        change 1 + Real.exp M ≤ |(x - θ) / (σ : ℝ)|
        rw [abs_div, abs_of_pos hs, le_div_iff₀ hs]
        dsimp [R] at hθ
        nlinarith
      have he : Real.exp M ≤ q u := by
        unfold q
        nlinarith [Real.exp_pos M, sq_abs u, sq_nonneg (|u| - 1)]
      have hl : M ≤ Real.log (q u) := (Real.le_log_iff_exp_le (q_pos u)).mpr he
      simp only [g, indicator_of_mem hx, logDensity, C]
      exact sub_le_sub_left hl _
    · simpa [g, hx, C] using upper_logDensity (σ := σ) x θ
  induction z using EReal.rec with
  | bot =>
    refine ⟨Iio ((-R : ℝ) : EReal), g, isOpen_Iio, EReal.bot_lt_coe _, hgm, hgi, ?_, hgap⟩
    intro θ ht x
    have hθ : θ < -R := EReal.coe_lt_coe_iff.mp ht
    exact hfar θ (by linarith [neg_le_abs θ]) x
  | top =>
    refine ⟨Ioi (R : EReal), g, isOpen_Ioi, EReal.coe_lt_top _, hgm, hgi, ?_, hgap⟩
    intro θ ht x
    exact hfar θ ((EReal.coe_lt_coe_iff.mp ht).trans_le (le_abs_self θ)) x
  | coe θ =>
    have hne : θ ≠ μ := fun e ↦ hz (congrArg ((↑) : ℝ → EReal) e)
    have hlt := integral_logDensity_lt hσ hne
    let d := ((∫ x, logDensity σ x μ ∂ν) - (∫ x, logDensity σ x θ ∂ν)) / 2
    have hd : 0 < d := by dsimp [d, ν]; linarith
    let r := d * (σ : ℝ)
    have hr : 0 < r := mul_pos hd (scale_pos hσ)
    let U := Ioo ((θ - r : ℝ) : EReal) ((θ + r : ℝ) : EReal)
    refine ⟨U, fun x ↦ logDensity σ x θ + d, isOpen_Ioo, ⟨?_, ?_⟩, ?_, ?_, ?_, ?_⟩
    · exact EReal.coe_lt_coe_iff.mpr (by linarith)
    · exact EReal.coe_lt_coe_iff.mpr (by linarith)
    · exact Measurable.add_const (by unfold logDensity; fun_prop) _
    · exact (integrable_logDensity hσ μ θ).add (integrable_const _)
    · intro t ht x
      have ht' : |t - θ| ≤ r := abs_le.mpr ⟨by linarith [EReal.coe_lt_coe_iff.mp ht.1],
        by linarith [EReal.coe_lt_coe_iff.mp ht.2]⟩
      have h := (lipschitzWith_iff_norm_sub_le.mp (logDensity_lipschitz hσ x)) t θ
      rw [NNReal.coe_inv, Real.norm_eq_abs, Real.norm_eq_abs] at h
      have hs := scale_pos hσ
      have he : (σ : ℝ)⁻¹ * r = d := by dsimp [r]; field_simp
      have hb := mul_le_mul_of_nonneg_left ht' (by positivity : 0 ≤ (σ : ℝ)⁻¹)
      rw [he] at hb
      linarith [(le_abs_self (logDensity σ x t - logDensity σ x θ)).trans (h.trans hb)]
    · rw [integral_add (integrable_logDensity hσ μ θ) (integrable_const _), integral_const]
      simp only [probReal_univ, one_smul]
      dsimp [d, ν]
      linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Consistency applies to every measurable maximizing sequence, including
sequences whose maximizer changes among ties. -/
theorem consistent (hσ : σ ≠ 0) {μ : ℝ} (sample : IIDSample P (cauchyMeasure μ σ))
    (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn
      (fun θ ↦ ∑ i ∈ Finset.range n, logDensity σ (sample.obs i ω) θ) univ
        (m.estimate n ω)}) atTop (𝓝 0)) : Consistent P m.estimate μ := by
  apply (waldCondition hσ μ).consistent EReal.isEmbedding_coe sample m
    (slack := fun _ _ ↦ 0) (tendstoInMeasure_of_tendsto_ae
      (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ tendsto_const_nhds))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro ω hw hf
  exact hw (by
    simp only [empiricalMean, add_zero, smul_eq_mul]
    exact mul_le_mul_of_nonneg_left (hf (mem_univ μ)) (by positivity))

private theorem integral_standardized (hσ : σ ≠ 0) (μ : ℝ) (F : ℝ → ℝ) :
    (∫ x, F ((x - μ) / (σ : ℝ)) ∂cauchyMeasure μ σ) =
      Real.pi⁻¹ * ∫ u, (q u)⁻¹ * F u := by
  rw [cauchyIntegral hσ]
  simp only [cauchyPDFReal_def', NNReal.coe_inv, mul_assoc]
  let f := fun u : ℝ ↦ (q u)⁻¹ * F u
  change (∫ x : ℝ, Real.pi⁻¹ * ((σ : ℝ)⁻¹ * f ((x - μ) / (σ : ℝ)))) = _
  rw [integral_const_mul, integral_const_mul]
  have hshift := integral_sub_right_eq_self (μ := volume) (fun x : ℝ ↦ f (x / (σ : ℝ))) μ
  rw [hshift, Measure.integral_comp_div f, abs_of_pos (scale_pos hσ), smul_eq_mul]
  rw [← mul_assoc (σ : ℝ)⁻¹, inv_mul_cancel₀ (scale_pos hσ).ne', one_mul]

private theorem inv_q_pow_integrable {k : ℕ} (hk : 0 < k) :
    Integrable (fun x : ℝ ↦ (q x)⁻¹ ^ k) := by
  refine (integrable_inv_one_add_sq).mono' (by unfold q; fun_prop)
    (ae_of_all _ fun x ↦ ?_)
  have hq : 0 ≤ (q x)⁻¹ := inv_nonneg.mpr (q_pos x).le
  rw [Real.norm_of_nonneg (pow_nonneg hq _)]
  exact pow_le_pow_of_le_one hq (inv_le_one_of_one_le₀ (q_one_le x)) (by omega : 1 ≤ k)
    |>.trans_eq (pow_one _)

private theorem tendsto_primitive (l : Filter ℝ)
    (hl : Tendsto (fun x : ℝ ↦ x⁻¹) l (𝓝 0)) (k : ℕ) (hk : 0 < k)
    (hne : ∀ᶠ x in l, x ≠ 0) :
    Tendsto (fun x : ℝ ↦ x * (q x)⁻¹ ^ k) l (𝓝 0) := by
  apply squeeze_zero_norm' _ (tendsto_zero_iff_norm_tendsto_zero.mp hl)
  filter_upwards [hne] with x hx
  have hq := (q_pos x).le
  have hi : 0 ≤ (q x)⁻¹ := inv_nonneg.mpr hq
  have hpow : (q x)⁻¹ ^ k ≤ (q x)⁻¹ :=
    (pow_le_pow_of_le_one hi (inv_le_one_of_one_le₀ (q_one_le x))
      (by omega : 1 ≤ k)).trans_eq (pow_one _)
  have hx' := abs_pos.mpr hx
  rw [norm_mul, Real.norm_of_nonneg (pow_nonneg hi _), Real.norm_eq_abs,
    Real.norm_eq_abs (x⁻¹), abs_inv]
  calc
    _ ≤ |x| * (q x)⁻¹ := mul_le_mul_of_nonneg_left hpow hx'.le
    _ = |x| / q x := (div_eq_mul_inv _ _).symm
    _ ≤ |x| / |x| ^ 2 := div_le_div_of_nonneg_left hx'.le (by positivity)
      (by unfold q; rw [sq_abs]; linarith)
    _ = _ := by field_simp [hx'.ne']

private theorem rational_recurrence {k : ℕ} (hk : 0 < k) :
    (2 * (k : ℝ)) * (∫ u : ℝ, (q u)⁻¹ ^ (k + 1)) =
      (2 * (k : ℝ) - 1) * (∫ u : ℝ, (q u)⁻¹ ^ k) := by
  let F := fun x : ℝ ↦ x * (q x)⁻¹ ^ k
  let D := fun x : ℝ ↦ (2 * (k : ℝ)) * (q x)⁻¹ ^ (k + 1) -
    (2 * (k : ℝ) - 1) * (q x)⁻¹ ^ k
  have hd (x : ℝ) : HasDerivAt F (D x) x := by
    have hq : HasDerivAt q (2 * x) x := by
      unfold q
      exact ((hasDerivAt_id x).pow 2 |>.const_add 1).congr_deriv (by simp)
    have hraw := (hasDerivAt_id x).mul ((hq.inv (q_pos x).ne').pow k)
    convert hraw using 1
    · rfl
    · simp only [D, id_eq, one_mul, Pi.pow_apply, Pi.inv_apply]
      have he : (q x)⁻¹ ^ k = (q x)⁻¹ ^ (k - 1) * (q x)⁻¹ := by
        conv_lhs => rw [show k = k - 1 + 1 by omega, pow_succ]
      rw [pow_succ, he]
      have hx : q x = 1 + x ^ 2 := rfl
      field_simp [(q_pos x).ne']
      rw [hx]
      ring
  have hi := (inv_q_pow_integrable (k := k + 1) (by omega)).const_mul (2 * (k : ℝ))
  have hj := (inv_q_pow_integrable hk).const_mul (2 * (k : ℝ) - 1)
  have hbot := tendsto_primitive atBot tendsto_inv_atBot_zero k hk
    ((eventually_lt_atBot (0 : ℝ)).mono fun _ ht ↦ ht.ne)
  have htop := tendsto_primitive atTop tendsto_inv_atTop_zero k hk
    ((eventually_gt_atTop (0 : ℝ)).mono fun _ ht ↦ ht.ne')
  have h := integral_of_hasDerivAt_of_tendsto hd (hi.sub hj) hbot htop
  rw [show (∫ x, D x) = _ from integral_sub hi hj, integral_const_mul, integral_const_mul,
    sub_zero] at h
  linarith

private theorem integral_inv_q_two : (∫ u : ℝ, (q u)⁻¹ ^ 2) = Real.pi / 2 := by
  have h := rational_recurrence (k := 1) (by decide)
  norm_num only [Nat.cast_one, Nat.reduceAdd, mul_one, pow_one,
    show (2 : ℝ) - 1 = 1 by norm_num, one_mul] at h
  change 2 * (∫ u : ℝ, (q u)⁻¹ ^ 2) = ∫ u : ℝ, (1 + u ^ 2)⁻¹ at h
  rw [integral_univ_inv_one_add_sq] at h
  linarith

private theorem integral_inv_q_three : (∫ u : ℝ, (q u)⁻¹ ^ 3) = 3 * Real.pi / 8 := by
  have h := rational_recurrence (k := 2) (by decide)
  norm_num only [Nat.cast_ofNat, Nat.reduceAdd, show (2 : ℝ) * 2 = 4 by norm_num,
    show (4 : ℝ) - 1 = 3 by norm_num] at h
  rw [integral_inv_q_two] at h
  linarith

theorem score_mean (hσ : σ ≠ 0) (μ : ℝ) :
    (∫ x, score σ x μ ∂cauchyMeasure μ σ) = 0 := by
  rw [show (fun x ↦ score σ x μ) = fun x ↦
      (fun u : ℝ ↦ 2 * u / ((σ : ℝ) * q u)) ((x - μ) / (σ : ℝ)) from rfl,
    integral_standardized hσ μ (fun u ↦ 2 * u / ((σ : ℝ) * q u))]
  let f := fun u : ℝ ↦ (q u)⁻¹ * (2 * u / ((σ : ℝ) * q u))
  suffices (∫ u, f u) = 0 by change Real.pi⁻¹ * (∫ u, f u) = _; rw [this, mul_zero]
  have he (u : ℝ) : f ((-1 : ℝ) * u) = -f u := by simp [f, q, neg_div, mul_neg]
  have h := Measure.integral_comp_mul_left f (-1)
  simp only [he, integral_neg, inv_neg, inv_one, abs_neg, abs_one, one_smul] at h
  linarith

theorem score_variance (hσ : σ ≠ 0) (μ : ℝ) :
    Var[fun x ↦ score σ x μ; cauchyMeasure μ σ] = information σ := by
  have hm : Measurable (fun x ↦ score σ x μ) := by unfold score; fun_prop
  rw [variance_eq_integral hm.aemeasurable, score_mean hσ μ]
  simp only [sub_zero]
  rw [show (fun x ↦ score σ x μ ^ 2) = fun x ↦
      (fun u : ℝ ↦ (2 * u / ((σ : ℝ) * q u)) ^ 2) ((x - μ) / (σ : ℝ)) from rfl,
    integral_standardized hσ μ (fun u ↦ (2 * u / ((σ : ℝ) * q u)) ^ 2)]
  have he (u : ℝ) : (q u)⁻¹ * (2 * u / ((σ : ℝ) * q u)) ^ 2 =
      (4 / (σ : ℝ) ^ 2) * ((q u)⁻¹ ^ 2 - (q u)⁻¹ ^ 3) := by
    have hq := (q_pos u).ne'
    have hs := (scale_pos hσ).ne'
    field_simp
    unfold q
    ring
  simp_rw [he]
  rw [integral_const_mul, integral_sub (inv_q_pow_integrable (by decide))
    (inv_q_pow_integrable (by decide)), integral_inv_q_two, integral_inv_q_three]
  unfold information
  field_simp [Real.pi_ne_zero, (scale_pos hσ).ne']
  ring

theorem curvature_mean (hσ : σ ≠ 0) (μ : ℝ) :
    (∫ x, curvature σ x μ ∂cauchyMeasure μ σ) = -information σ := by
  rw [show (fun x ↦ curvature σ x μ) = fun x ↦
      (fun u : ℝ ↦ 2 * (u ^ 2 - 1) / ((σ : ℝ) ^ 2 * q u ^ 2)) ((x - μ) / (σ : ℝ))
      from rfl, integral_standardized hσ μ
        (fun u ↦ 2 * (u ^ 2 - 1) / ((σ : ℝ) ^ 2 * q u ^ 2))]
  have he (u : ℝ) : (q u)⁻¹ * (2 * (u ^ 2 - 1) / ((σ : ℝ) ^ 2 * q u ^ 2)) =
      (2 / (σ : ℝ) ^ 2) * ((q u)⁻¹ ^ 2 - 2 * (q u)⁻¹ ^ 3) := by
    have hq := (q_pos u).ne'
    have hs := (scale_pos hσ).ne'
    field_simp
    unfold q
    ring
  simp_rw [he]
  rw [integral_const_mul, integral_sub (inv_q_pow_integrable (by decide))
    ((inv_q_pow_integrable (by decide)).const_mul 2), integral_const_mul,
    integral_inv_q_two, integral_inv_q_three]
  unfold information
  field_simp [Real.pi_ne_zero, (scale_pos hσ).ne']
  ring

private theorem measurable_maximizer_on_unit_interval {D : Type*} [TopologicalSpace D]
    [MeasurableSpace D] [OpensMeasurableSpace D] {F : D → ℝ → ℝ}
    (hF : Continuous (fun z : D × ℝ ↦ F z.1 z.2)) :
    ∃ a : D → ℝ, Measurable a ∧ ∀ d, a d ∈ Icc (-1 : ℝ) 1 ∧
      IsMaxOn (F d) (Icc (-1 : ℝ) 1) (a d) := by
  classical
  let I := Icc (-1 : ℝ) 1
  have hI : IsCompact I := isCompact_Icc
  have hnon : I.Nonempty := ⟨0, by norm_num [I]⟩
  have hslice (d : D) : Continuous (F d) := hF.comp (continuous_const.prodMk continuous_id)
  let G (d : D) := {t ∈ I | IsMaxOn (F d) I t}
  have hg (d : D) : IsClosed (G d) := by
    have he : G d = I ∩ ⋂ t : I, {u | F d t ≤ F d u} := by
      ext t
      change (t ∈ I ∧ IsMaxOn (F d) I t) ↔ _
      simp only [mem_inter_iff, mem_iInter, mem_ofPred_eq, isMaxOn_iff]
      exact and_congr_right fun _ ↦ ⟨fun h u ↦ h u u.prop, fun h u hu ↦ h ⟨u, hu⟩⟩
    rw [he]
    exact isClosed_Icc.inter (isClosed_iInter fun _ ↦ isClosed_le continuous_const (hslice d))
  have hgn (d : D) : (G d).Nonempty := by
    obtain ⟨t, ht, hm⟩ := hI.exists_isMaxOn hnon (hslice d).continuousOn
    exact ⟨t, ht, hm⟩
  have hm (d : D) : ∃ t ∈ G d, IsMinOn id (G d) t :=
    (hI.of_isClosed_subset (hg d) (fun _ ht ↦ ht.1)).exists_isMinOn
      (hgn d) continuous_id.continuousOn
  choose a ha hmin using hm
  refine ⟨a, measurable_of_Iic fun c ↦ ?_, ha⟩
  let : CompactSpace I := isCompact_iff_compactSpace.mp hI
  let S : Set (D × I) := {z | IsMaxOn (F z.1) I z.2 ∧ (z.2 : ℝ) ≤ c}
  have hS : IsClosed S := by
    have he : S = (⋂ t : I, {z : D × I | F z.1 t ≤ F z.1 z.2}) ∩
        {z : D × I | (z.2 : ℝ) ≤ c} := by
      ext z
      change (IsMaxOn (F z.1) I z.2 ∧ (z.2 : ℝ) ≤ c) ↔ _
      simp only [mem_inter_iff, mem_iInter, mem_ofPred_eq, isMaxOn_iff]
      exact and_congr_left fun _ ↦ ⟨fun h u ↦ h u u.prop, fun h u hu ↦ h ⟨u, hu⟩⟩
    rw [he]
    exact (isClosed_iInter fun t ↦ isClosed_le
      (hF.comp (continuous_fst.prodMk continuous_const))
      (hF.comp (continuous_fst.prodMk (continuous_subtype_val.comp continuous_snd)))).inter
      (isClosed_le (continuous_subtype_val.comp continuous_snd) continuous_const)
  have he : a ⁻¹' Iic c = Prod.fst '' S := by
    ext d
    constructor
    · intro hd
      exact ⟨(d, ⟨a d, (ha d).1⟩), ⟨(ha d).2, hd⟩, rfl⟩
    · rintro ⟨⟨e, t⟩, ht, rfl⟩
      have hle : a e ≤ (t : ℝ) := hmin e (show (t : ℝ) ∈ G e from ⟨t.prop, ht.1⟩)
      exact hle.trans ht.2
  rw [he]
  exact (isClosedMap_fst_of_compactSpace S hS).measurableSet

/-- A Borel measurable global maximizer exists for each finite data vector,
including tied and constant data. -/
theorem exists_measurable_argmax {n : ℕ} (hσ : σ ≠ 0) :
    ∃ a : (Fin n → ℝ) → ℝ, Measurable a ∧ ∀ x,
      IsMaxOn (fun θ ↦ ∑ i, logDensity σ (x i) θ) univ (a x) := by
  let R (x : Fin n → ℝ) := 1 + ∑ i, |x i|
  have hR : Continuous R := by unfold R; fun_prop
  have hr (x : Fin n → ℝ) : 0 < R x := by unfold R; positivity
  let F (x : Fin n → ℝ) (t : ℝ) := ∑ i, logDensity σ (x i) (R x * t)
  have hf : Continuous (fun z : (Fin n → ℝ) × ℝ ↦ F z.1 z.2) := by
    unfold F logDensity
    fun_prop (disch := exact fun _ ↦ (q_pos _).ne')
  obtain ⟨a, ham, ha⟩ := measurable_maximizer_on_unit_interval hf
  refine ⟨fun x ↦ R x * a x, hR.measurable.mul ham, ?_⟩
  intro x
  rw [isMaxOn_iff]
  intro θ _
  let y := max (-R x) (min (R x) θ)
  have hy : y ∈ Icc (-R x) (R x) := ⟨le_max_left _ _,
    max_le (by linarith [hr x]) (min_le_left _ _)⟩
  have hy' : y / R x ∈ Icc (-1 : ℝ) 1 := by
    constructor
    · exact (le_div_iff₀ (hr x)).mpr (by simpa using hy.1)
    · exact (div_le_iff₀ (hr x)).mpr (by simpa using hy.2)
  have hfit := (ha x).2 hy'
  have hmul : R x * (y / R x) = y := by field_simp [(hr x).ne']
  change (∑ i, logDensity σ (x i) (R x * (y / R x))) ≤
    ∑ i, logDensity σ (x i) (R x * a x) at hfit
  rw [hmul] at hfit
  apply le_trans _ hfit
  apply Finset.sum_le_sum
  intro i _
  have hx' : |x i| ≤ R x := by
    have hs := Finset.single_le_sum (f := fun i : Fin n ↦ |x i|) (fun j _ ↦ abs_nonneg (x j))
      (Finset.mem_univ i)
    unfold R
    linarith
  have hx := abs_le.mp hx'
  have hdist : |x i - y| ≤ |x i - θ| := by
    by_cases hhi : R x ≤ θ
    · have he : y = R x := by
        dsimp [y]
        rw [min_eq_left hhi, max_eq_right (by linarith [hr x])]
      rw [he, abs_of_nonpos (by linarith [hx.2]), abs_of_nonpos (by linarith [hx.2])]
      linarith
    · by_cases hlo : θ ≤ -R x
      · have he : y = -R x := by
          dsimp [y]
          rw [min_eq_right (by linarith [hr x]), max_eq_left hlo]
        rw [he, abs_of_nonneg (by linarith [hx.1]), abs_of_nonneg (by linarith [hx.1])]
        linarith
      · have he : y = θ := by
          dsimp [y]
          rw [min_eq_right (le_of_not_ge hhi), max_eq_right (le_of_not_ge hlo)]
        rw [he]
  unfold logDensity
  apply sub_le_sub_left
  apply Real.log_le_log (q_pos _)
  have hs := scale_pos hσ
  have hd : |(x i - y) / (σ : ℝ)| ≤ |(x i - θ) / (σ : ℝ)| := by
    simpa [abs_div, abs_of_pos hs, div_le_div_iff_of_pos_right hs] using hdist
  exact add_le_add_right (sq_le_sq.mpr hd) 1

omit [IsProbabilityMeasure P] in
/-- Measurable sample estimators attain the likelihood almost surely at every
sample size. The almost-sure qualification allows the pilot's a.e.-measurable
observations. -/
theorem exists_measurable_mle (hσ : σ ≠ 0) {μ : ℝ}
    (sample : IIDSample P (cauchyMeasure μ σ)) :
    ∃ m : EstimatorSequence Ω ℝ, ∀ n, ∀ᵐ ω ∂P, IsMaxOn
      (fun θ ↦ ∑ i ∈ Finset.range n, logDensity σ (sample.obs i ω) θ) univ
        (m.estimate n ω) := by
  classical
  choose a ham ha using fun n : ℕ ↦ exists_measurable_argmax (n := n) hσ
  let obs (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (sample.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ a n (fun i ↦ obs i ω), fun n ↦ (ham n).comp
    (Measurable.of_eval fun i : Fin n ↦ hm i)⟩, ?_⟩
  intro n
  have he : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (sample.law i).aemeasurable.ae_eq_mk
  filter_upwards [he] with ω hω
  simp only [← Fin.sum_univ_eq_sum_range, hω]
  exact ha n (fun i ↦ obs i ω)

private def location (μ : ℝ) : InteriorPoint ℝ := ⟨univ, isOpen_univ, μ, mem_univ μ⟩

private noncomputable def scalarOperator : ℝ →L[ℝ] (ℝ →L[ℝ] ℝ) :=
  (ContinuousLinearMap.id ℝ ℝ).smulRight (ContinuousLinearMap.id ℝ ℝ)

private theorem scalarOperator_apply (c : ℝ) :
    scalarOperator c = c • ContinuousLinearMap.id ℝ ℝ := rfl

private noncomputable def curvatureOperator (σ : ℝ≥0) (x θ : ℝ) : ℝ →L[ℝ] ℝ :=
  scalarOperator (curvature σ x θ)

private noncomputable def localLikelihood (hσ : σ ≠ 0) (μ : ℝ) :
    LocalLikelihood (ν := cauchyMeasure μ σ) (location μ) (logDensity σ) (score σ)
      (curvatureOperator σ) where
  radius := 1
  radius_pos := one_pos
  ball_subset := subset_univ _
  deriv_log := fun x θ _ ↦ by
    have hd := (hasDerivAt_logDensity hσ x θ).hasFDerivAt
    convert hd using 1
    apply ContinuousLinearMap.ext
    intro t
    rfl
  deriv_gradient := fun x θ _ ↦ by
    have hd := (hasDerivAt_score hσ x θ).hasFDerivAt
    convert hd using 1
    apply ContinuousLinearMap.ext
    intro t
    simp [curvatureOperator, scalarOperator_apply, smul_eq_mul, mul_comm]
  continuous_hessian := fun x ↦ by
    have hs := scale_pos hσ
    refine (scalarOperator.continuous.comp (f := curvature σ x) ?_).continuousOn
    unfold curvature
    have hden (θ : ℝ) : (σ : ℝ) ^ 2 * (1 + ((x - θ) / (σ : ℝ)) ^ 2) ^ 2 ≠ 0 :=
      mul_ne_zero (pow_ne_zero _ hs.ne') (pow_ne_zero _ (q_pos _).ne')
    fun_prop (disch := exact hden)
  measurable_hessian := fun θ _ ↦ by
    refine scalarOperator.continuous.measurable.comp ?_
    unfold curvature
    fun_prop
  envelope := fun _ ↦ 2 / (σ : ℝ) ^ 2
  integrable_envelope := integrable_const _
  bound := fun x θ _ ↦ by
    rw [curvatureOperator, scalarOperator_apply, norm_smul]
    exact (mul_le_of_le_one_right (norm_nonneg _) ContinuousLinearMap.norm_id_le).trans
      (norm_curvature_le hσ x θ)

private noncomputable def informationEquiv (hσ : σ ≠ 0) : ℝ ≃L[ℝ] ℝ :=
  ContinuousLinearEquiv.equivOfInverse
    (scalarOperator (information σ)) (scalarOperator (2 * (σ : ℝ) ^ 2))
    (fun t ↦ by
      simp only [scalarOperator_apply, smul_apply, ContinuousLinearMap.id_apply,
        smul_eq_mul, information]
      have h : (2 * (σ : ℝ) ^ 2) ≠ 0 := by have := scale_pos hσ; positivity
      rw [← mul_assoc, mul_inv_cancel₀ h, one_mul])
    (fun t ↦ by
      simp only [scalarOperator_apply, smul_apply, ContinuousLinearMap.id_apply,
        smul_eq_mul, information]
      have h : (2 * (σ : ℝ) ^ 2) ≠ 0 := by have := scale_pos hσ; positivity
      rw [← mul_assoc, inv_mul_cancel₀ h, one_mul])

/-- Every measurable maximizing sequence is consistent, has the
inverse-information linear expansion, and has a centered Gaussian limit
with variance (2σ²). -/
theorem mle_limit (hσ : σ ≠ 0) {μ : ℝ}
    (sample : IIDSample P (cauchyMeasure μ σ)) (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn
      (fun θ ↦ ∑ i ∈ Finset.range n, logDensity σ (sample.obs i ω) θ) univ
        (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate μ ∧
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate μ n ω -
      (2 * (σ : ℝ) ^ 2) * ((Real.sqrt (n : ℝ))⁻¹ *
        ∑ i ∈ Finset.range n, score σ (sample.obs i ω) μ)) atTop (fun _ ↦ 0) ∧
    TendstoInDistribution (rootNError m.estimate μ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2 * σ ^ 2)) := by
  let ν := cauchyMeasure μ σ
  let c : ℝ := 2 * (σ : ℝ) ^ 2
  let v (x : ℝ) := c * score σ x μ
  let X (n : ℕ) (ω : Ω) := v (sample.obs n ω)
  have hc : 0 < c := by dsimp [c]; have := scale_pos hσ; positivity
  have hg : Measurable (fun x ↦ score σ x μ) := by unfold score; fun_prop
  have hv : Measurable v := hg.const_mul c
  have hg2 : MemLp (fun x ↦ score σ x μ) 2 ν :=
    MemLp.of_bound hg.aestronglyMeasurable _ (ae_of_all _ fun x ↦ norm_score_le hσ x μ)
  have hv2 : MemLp v 2 ν := by
    exact MemLp.ae_eq (ae_of_all _ fun x ↦ rfl) (hg2.const_smul c)
  have hmean : (∫ ω, X 0 ω ∂P) = 0 := by
    have he : (∫ ω, X 0 ω ∂P) = ∫ x, v x ∂ν :=
      (sample.law 0).integral_comp hv.aestronglyMeasurable
    rw [he, show (∫ x, v x ∂ν) = c * (∫ x, score σ x μ ∂ν) from integral_const_mul _ _,
      score_mean hσ μ, mul_zero]
  have hvar : Var[X 0; P] = c := by
    have hm := hv.comp_aemeasurable (sample.law 0).aemeasurable
    change Var[v ∘ sample.obs 0; P] = c
    rw [← covariance_self hm,
      show cov[v ∘ sample.obs 0, v ∘ sample.obs 0; P] = cov[v, v; ν] from
        (sample.law 0).covariance_fun_comp hv.aemeasurable hv.aemeasurable,
      covariance_self hv.aemeasurable, show v = fun x ↦ c * score σ x μ from rfl,
      variance_const_mul, score_variance hσ μ]
    change c ^ 2 * c⁻¹ = c
    rw [pow_two, mul_assoc, mul_inv_cancel₀ hc.ne', mul_one]
  have hY : HasLaw id (gaussianReal 0 Var[X 0; P].toNNReal) (gaussianReal 0 (2 * σ ^ 2)) := by
    rw [hvar]
    have he : c.toNNReal = 2 * σ ^ 2 := by
      apply NNReal.eq
      simp [c, Real.toNNReal_of_nonneg hc.le]
    rw [he]
    exact HasLaw.id
  have hCLT := tendstoInDistribution_inv_sqrt_mul_sum_sub hY
    ((sample.law 0).memLp_comp hv2)
    (sample.independent.comp (fun _ ↦ v) (fun _ ↦ hv))
    (fun n ↦ (sample.identDistrib n 0).comp hv)
  rw [hmean] at hCLT
  let J := informationEquiv hσ
  have hCLT' : TendstoInDistribution
      (fun (n : ℕ) ω ↦ J.symm ((Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        score σ (sample.obs i ω) μ)) atTop id (fun _ ↦ P) (gaussianReal 0 (2 * σ ^ 2)) :=
    hCLT.congr (fun n ↦ ae_of_all P fun ω ↦ by
      change (Real.sqrt (n : ℝ))⁻¹ * ((∑ i ∈ Finset.range n,
        c * score σ (sample.obs i ω) μ) - (n : ℝ) * 0) =
        c * ((Real.sqrt (n : ℝ))⁻¹ * ∑ i ∈ Finset.range n, score σ (sample.obs i ω) μ)
      rw [← Finset.mul_sum]
      ring) (ae_of_all _ fun _ ↦ rfl)
  have hcurv : Integrable (fun x ↦ curvature σ x μ) ν := by
    refine (integrable_const (2 / (σ : ℝ) ^ 2)).mono' ?_
      (ae_of_all _ fun x ↦ norm_curvature_le hσ x μ)
    exact Measurable.aestronglyMeasurable (by unfold curvature; fun_prop)
  have hH : (∫ x, curvatureOperator σ x (location μ).truth ∂ν) =
      -(J : ℝ →L[ℝ] ℝ) := by
    change (∫ x, scalarOperator (curvature σ x μ) ∂ν) = -scalarOperator (information σ)
    rw [scalarOperator.integral_comp_comm hcurv, curvature_mean hσ μ, map_neg]
  have hcons := consistent hσ sample m hmax
  obtain ⟨he, hl⟩ := (localLikelihood hσ μ).mle_limit sample m J hH hcons hmax hCLT'
  exact ⟨hcons, he, hl⟩

end Asymptotics.CauchyLocation

end
