module

public import Asymptotics.Families.CauchyLocScale
public import Asymptotics.Held.Limit
public import Asymptotics.Held.Coordinates

import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.LinearAlgebra.Matrix.Notation
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic
import Mathlib.MeasureTheory.Integral.Prod

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal BigOperators InnerProductSpace

namespace Asymptotics.CauchyLocScale.Held

open Asymptotics.CauchyLocScale
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

variable {p : Parameter}
private theorem scale_pos (hp : p ∈ domain) : 0 < p 1 := hp

@[expose] def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter where
  domain := domain
  isOpen_domain := isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1)
  truth := p
  truth_mem := hp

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

private theorem nnscale_ne_zero (hp : p ∈ domain) : Real.toNNReal (p 1) ≠ 0 :=
  ne_of_gt (Real.toNNReal_pos.mpr hp)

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

private theorem hessian_entry_integrable (hp : p ∈ domain) (i j : Fin 2) :
    Integrable (fun x ↦ hessianMatrix x p i j) (law p) := by
  let E : Parameter := WithLp.toLp 2 (Pi.single j 1)
  have he (x : ℝ) : (hessian x p E) i = hessianMatrix x p i j := by
    rw [hessian, op_apply]
    fin_cases j <;> simp [E]
  simp_rw [← he]
  exact (pr i).integrable_comp ((ContinuousLinearMap.apply ℝ Parameter E).integrable_comp
    (integrable_hessian hp))

private theorem law_integral (hp : p ∈ domain) (f : ℝ → ℝ) :
    (∫ x, f x ∂law p) = ∫ x, cauchyPDFReal (p 0) (Real.toNNReal (p 1)) x * f x := by
  rw [law, cauchyMeasure_of_scale_ne_zero _ (nnscale_ne_zero hp),
    integral_withDensity_eq_integral_toReal_smul (measurable_cauchyPDF _ _)
      (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext x
  simp [cauchyPDF, (cauchyPDF_pos _ (nnscale_ne_zero hp) x).le, smul_eq_mul]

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

theorem scoreMoments (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ score x p) (information p) :=
  ⟨Matrix.posDef_diagonal_iff.mpr (fun _ ↦ by have hs := scale_pos hp; positivity),
    score_measurable p, projection_memLp hp, projection_mean hp, score_variance hp⟩

/-- Cauchy location held at the truth, scale free. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Asymptotics.Held.chart (Asymptotics.Held.coordinate 1)
        p (Asymptotics.Held.scalar (p 1)) z))
      ((Asymptotics.Held.point (Asymptotics.Held.coordinate 1) (interior p hp)
        (Asymptotics.Held.scalar (p 1))).domain) m) :
    Consistent P m.estimate (Asymptotics.Held.scalar (p 1)) ∧
      Efficient P m.estimate (Asymptotics.Held.scalar (p 1))
        ((information p).submatrix (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1)) := by
  let A := Asymptotics.Held.coordinate 1
  let t := Asymptotics.Held.scalar (p 1)
  let f := Asymptotics.Held.chart A p t
  have ha := Asymptotics.Held.coordinate_isometry 1
  have hf := Asymptotics.Held.chart_isometry A ha p t
  have H : BlockWaldCondition (law p) 2 (compactify ∘ f) (f ⁻¹' domain) t
      (fun x z ↦ logDensity x (f z)) :=
    Asymptotics.Held.blockWald_restrict f (by simpa [f, Asymptotics.Held.chart] using blockWald hp)
  have hc : Consistent P m.estimate t := by
    apply H.consistent (by decide) _ (by simpa [f, Asymptotics.Held.chart] using hp)
      (fun x ↦ (continuousOn_logDensity x).comp hf.continuous.continuousOn (fun z hz ↦ hz)) sample m hm
    intro ε hε
    obtain ⟨V,hV,hpre⟩ :=
      compactify_isOpenEmbedding.isEmbedding.isInducing.isOpen_iff.mp
        (Metric.isOpen_ball (x := p) (ε := ε))
    refine ⟨V,hV,?_,?_⟩
    · change f t ∈ compactify ⁻¹' V
      rw [hpre]
      simpa [f, Asymptotics.Held.chart] using Metric.mem_ball_self (x := p) hε
    · intro z hz
      have hz' : f z ∈ compactify ⁻¹' V := hz.2
      rw [hpre, Metric.mem_ball] at hz'
      rw [Metric.mem_ball, ← hf.dist_eq]
      simpa [f, Asymptotics.Held.chart] using hz'
  have h := Asymptotics.Held.mle_limit_of_consistent (localLikelihood hp) (mean_hessian hp)
    (scoreMoments hp) A ha t m hc hm
  simpa [A, t, Asymptotics.Held.coordinate_information] using h

/-- The affine chart literally holds the location and reports scale. -/
theorem scaleChart_eq (p : Parameter) (z : EuclideanSpace ℝ (Fin 1)) :
    Asymptotics.Held.chart (Asymptotics.Held.coordinate 1) p
      (Asymptotics.Held.scalar (p 1)) z = WithLp.toLp 2 ![p 0,z 0] := by
  ext i
  fin_cases i <;>
    simp [Asymptotics.Held.chart, Asymptotics.Held.coordinate, Asymptotics.Held.line_apply,
      Asymptotics.Held.scalar, PiLp.single_apply] <;> ring

theorem scaleChart_domain (hp : p ∈ domain) :
    (Asymptotics.Held.point (Asymptotics.Held.coordinate 1) (interior p hp)
      (Asymptotics.Held.scalar (p 1))).domain =
      {z | 0 < z 0} := by
  ext z
  change (Asymptotics.Held.chart (Asymptotics.Held.coordinate 1) p
    (Asymptotics.Held.scalar (p 1)) z ∈ domain) ↔ _
  rw [scaleChart_eq]
  rfl

/-- Ordinary positive scale coordinate, fixed true location. -/
theorem mle_limit_scale {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (WithLp.toLp 2 ![p 0,z 0])) {z | 0 < z 0} m) :
    Consistent P m.estimate (Asymptotics.Held.scalar (p 1)) ∧
      Efficient P m.estimate (Asymptotics.Held.scalar (p 1))
        ((information p).submatrix (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1)) :=
  mle_limit hp sample m (by simpa only [scaleChart_eq, scaleChart_domain hp] using hm)

end Asymptotics.CauchyLocScale.Held
end
