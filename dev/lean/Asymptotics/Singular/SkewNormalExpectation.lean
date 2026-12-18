module

public import Asymptotics.Singular.SkewNormalRegularity
public import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.Chaining Asymptotics Matrix
open UnivariateML.SkewLSGaussian (φ Φ phi_formula phi_pos phi_integrable cdf_pos cdf_zero
  cdf_lt_one cdf_reflect cdf_continuous phi_hasDerivAt)
open scoped ENNReal NNReal

namespace Asymptotics.Singular.SkewNormal

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "N0" => gaussianReal 0 1

theorem phi_continuous : Continuous φ :=
  continuous_iff_continuousAt.mpr fun x ↦ (phi_hasDerivAt x).continuousAt

theorem phi_integral : (∫ x, φ x) = 1 := by
  have h := integral_gaussianReal_eq_integral_smul (μ := 0) (v := 1)
    (f := fun _ : ℝ ↦ (1:ℝ)) one_ne_zero
  simpa [φ,smul_eq_mul] using h.symm

private theorem skewKernel_integrable (a : ℝ) : Integrable (fun z ↦ φ z*Φ (a*z)) := by
  apply phi_integrable.mono' ((phi_continuous.mul
    (cdf_continuous.comp (continuous_const.mul continuous_id))).aestronglyMeasurable)
  filter_upwards with z
  change ‖φ z*Φ (a*z)‖ ≤ φ z
  rw [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg (phi_pos _).le (cdf_pos _).le)]
  exact mul_le_of_le_one_right (phi_pos z).le (cdf_lt_one _).le

/-- Normalization of the scalar skew kernel, by reflection of the
Gaussian CDF. No stochastic representation is assumed. -/
theorem skewKernel_integral (a : ℝ) : (∫ z, φ z*Φ (a*z)) = 1/2 := by
  let f (z : ℝ) := φ z*Φ (a*z)
  have hf : Integrable f := skewKernel_integrable a
  have hg : Integrable (fun z ↦ φ z*Φ ((-a)*z)) := skewKernel_integrable (-a)
  have he (z : ℝ) : f (-z) = φ z*Φ ((-a)*z) := by
    unfold f
    rw [phi_formula,phi_formula,neg_sq]
    ring
  have h := Measure.integral_comp_mul_left f (-1)
  have h' : (∫ z, φ z*Φ ((-a)*z)) = ∫ z, f z := by
    simpa [neg_mul,he,smul_eq_mul] using h
  have hsum (z : ℝ) : f z + φ z*Φ ((-a)*z) = φ z := by
    unfold f
    rw [neg_mul,cdf_reflect]
    ring
  have hh : (∫ z, f z) + (∫ z, φ z*Φ ((-a)*z)) = 1 := by
    rw [← integral_add hf hg]
    simp_rw [hsum]
    exact phi_integral
  linarith

theorem density_integral {p : V} (hp : p ∈ directDomain) : (∫ x, density x p) = 1 := by
  let f (z : ℝ) := φ z*Φ (p 2*z)
  have hσ : 0 < p 1 := hp
  have he : (fun x ↦ density x p) = fun x ↦ (2/p 1)*f ((x-p 0)/p 1) := by
    funext x; unfold density f; ring
  rw [he,integral_const_mul,integral_sub_right_eq_self (fun x ↦ f (x/p 1)),
    Measure.integral_comp_div,abs_of_pos hσ,smul_eq_mul]
  rw [show (∫ z, f z) = 1/2 from skewKernel_integral _]
  field_simp [hσ.ne']

theorem directDensity_truth (x : ℝ) : density x truth = φ x := by
  simp [density,truth,cdf_zero]
  ring

theorem toDirect_truth : toDirect truth = truth := by
  ext i
  fin_cases i <;> simp [toDirect,truth,tOfGamma_zero,alphaOfT]

theorem logDensity_truth (x : ℝ) : logDensity x truth = log (φ x) := by
  rw [logDensity,toDirect_truth,directLogDensity,directDensity_truth]

theorem logContrast_exp (x : ℝ) {p : V} (hp : p ∈ centeredDomain) :
    exp (logDensity x p-logDensity x truth) = density x (toDirect p)/φ x := by
  rw [logDensity_truth,logDensity,directLogDensity,exp_sub,
    exp_log (density_pos x (toDirect_mem hp)),exp_log (phi_pos x)]

theorem logContrast_exp_integral {p : V} (hp : p ∈ centeredDomain) :
    (∫ x, exp (logDensity x p-logDensity x truth) ∂N0) = 1 := by
  rw [integral_gaussianReal_eq_integral_smul one_ne_zero]
  simp_rw [logContrast_exp _ hp,smul_eq_mul]
  have he (x : ℝ) : gaussianPDFReal 0 1 x * (density x (toDirect p)/φ x) =
      density x (toDirect p) := by
    change φ x * (density x (toDirect p)/φ x) = _
    field_simp [(phi_pos x).ne']
  simp_rw [he]
  exact density_integral (toDirect_mem hp)

/-- A Gaussian-ratio bound that retains exponential integrability
under the standard normal truth. -/
theorem logContrast_exp_bound (x : ℝ) {p : V} (hp : p ∈ centeredDomain)
    (hξ : |toDirect p 0| ≤ 1) (hω₁ : 1/2 ≤ toDirect p 1) (hω₂ : toDirect p 1 ≤ 2) :
    exp (logDensity x p-logDensity x truth) ≤ 4*exp 2*exp (7*x^2/16) := by
  let q := toDirect p
  let ξ := q 0
  let ω := q 1
  have hω : 0 < ω := by dsimp [ω,q]; linarith
  rw [logContrast_exp _ hp]
  have he : density x q/φ x =
      (2/ω)*exp (x^2/2-((x-ξ)/ω)^2/2)*Φ (q 2*((x-ξ)/ω)) := by
    unfold density
    dsimp only
    rw [phi_formula,phi_formula]
    change (2/ω*(1/sqrt (2*π)*exp (-(((x-ξ)/ω)^2/2)))*Φ (q 2*((x-ξ)/ω))) /
      (1/sqrt (2*π)*exp (-(x^2/2))) = _
    rw [exp_sub,exp_neg,exp_neg]
    have hs : sqrt (2*π) ≠ 0 := (sqrt_pos.mpr (by positivity)).ne'
    field_simp [hs,exp_ne_zero]
  change density x q/φ x ≤ _
  rw [he]
  have h1 : 2/ω ≤ 4 := (div_le_iff₀ hω).mpr (by linarith [hω₁])
  have h2 : x^2/2-((x-ξ)/ω)^2/2 ≤ 2+7*x^2/16 := by
    have hsq : x^2/2-ξ^2 ≤ (x-ξ)^2 := by nlinarith [sq_nonneg (x-2*ξ)]
    have hξsq : ξ^2 ≤ 1 := by
      have h := pow_le_pow_left₀ (abs_nonneg ξ) hξ 2
      simpa [sq_abs] using h
    have hωsq : ω^2 ≤ 4 := by nlinarith [pow_le_pow_left₀ hω.le hω₂ 2]
    have hωsq' : 1/4 ≤ ω^2 := by nlinarith [pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 1/2) hω₁ 2]
    have hA : x^2/16 ≤ (x-ξ)^2/(2*ω^2)+2 := by
      have hh : x^2 ≤ 2*(x-ξ)^2+2 := by nlinarith
      have hh' : (x-ξ)^2/8 ≤ (x-ξ)^2/(2*ω^2) := by
        apply div_le_div_of_nonneg_left (sq_nonneg _) (by positivity) (by linarith)
      linarith
    rw [div_pow,div_div]
    rw [mul_comm (ω^2) 2]
    linarith
  calc
    _ ≤ (2/ω)*exp (x^2/2-((x-ξ)/ω)^2/2) :=
      mul_le_of_le_one_right (by positivity) (cdf_lt_one _).le
    _ ≤ 4*exp (2+7*x^2/16) := mul_le_mul h1 (exp_le_exp.mpr h2) (exp_pos _).le (by norm_num)
    _ = _ := by rw [exp_add]; ring


/-- The polynomial times the Gaussian-ratio envelope remains integrable
under normal truth. -/
theorem weighted_polynomial_integrable :
    Integrable (fun x : ℝ ↦ (1+|x|)^12 * exp (7*x^2/16)) N0 := by
  rw [gaussianReal_of_var_ne_zero 0 one_ne_zero,
    integrable_withDensity_iff_integrable_smul' (measurable_gaussianPDF _ _)
      (ae_of_all _ fun x ↦ gaussianPDF_lt_top)]
  simp only [toReal_gaussianPDF,smul_eq_mul]
  have h0 : Integrable (fun x : ℝ ↦ exp (-(1/16)*x^2)) := integrable_exp_neg_mul_sq (by norm_num)
  have h12 : Integrable (fun x : ℝ ↦ x^12*exp (-(1/16)*x^2)) := by
    convert integrable_rpow_mul_exp_neg_mul_sq (b := 1/16) (s := (12:ℝ)) (by norm_num) (by norm_num) using 1
    funext x
    congr 1
    exact (Real.rpow_natCast x 12).symm
  let C := (1/sqrt (2*π)) * (2:ℝ)^12
  have hC : 0 < C := by dsimp [C]; positivity
  have hdom : Integrable (fun x : ℝ ↦ C*(exp (-(1/16)*x^2)+x^12*exp (-(1/16)*x^2))) :=
    (h0.add h12).const_mul _
  refine hdom.mono' ?_ (ae_of_all _ fun x ↦ ?_)
  · exact ((phi_continuous.mul
      (((continuous_const.add continuous_abs).pow 12).mul
        ((continuous_const.mul (continuous_pow 2)).div_const 16).rexp))).aestronglyMeasurable
  · change ‖φ x * ((1+|x|)^12*exp (7*x^2/16))‖ ≤ _
    rw [Real.norm_eq_abs,abs_of_nonneg (by positivity [phi_pos x])]
    have he : φ x * ((1+|x|)^12*exp (7*x^2/16)) =
        (1/sqrt (2*π)) * (1+|x|)^12 * exp (-(1/16)*x^2) := by
      rw [phi_formula]
      have hh : exp (-(x^2/2))*exp (7*x^2/16) = exp (-(1/16)*x^2) := by
        rw [← exp_add]; congr 1; ring
      calc
        _ = (1/sqrt (2*π))*(1+|x|)^12*(exp (-(x^2/2))*exp (7*x^2/16)) := by ring
        _ = _ := by rw [hh]
    rw [he]
    have hpoly : (1+|x|)^12 ≤ (2:ℝ)^12*(1+x^12) := by
      by_cases h : |x| ≤ 1
      · have h₁ := pow_le_pow_left₀ (by positivity : 0 ≤ 1+|x|) (show 1+|x| ≤ 2 by linarith) 12
        exact h₁.trans (le_mul_of_one_le_right (by positivity) (by nlinarith [sq_nonneg (x^6)]))
      · have h₁ := pow_le_pow_left₀ (by positivity : 0 ≤ 1+|x|) (show 1+|x| ≤ 2 * |x| by linarith) 12
        rw [mul_pow,← abs_pow,abs_of_nonneg (by positivity : 0 ≤ x^12)] at h₁
        exact h₁.trans (mul_le_mul_of_nonneg_left (by linarith) (by positivity))
    calc
      _ ≤ (1/sqrt (2*π))*((2:ℝ)^12*(1+x^12))*exp (-(1/16)*x^2) :=
        mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hpoly (by positivity)) (exp_pos _).le
      _ = _ := by dsimp [C]; ring

/-- A small closed ball on which both the score envelope and the
Gaussian density-ratio envelope apply. -/
theorem local_ball :
    ∃ ρ > 0, Metric.closedBall truth ρ ⊆ localBox ∧
      ∀ p ∈ Metric.closedBall truth ρ,
        |toDirect p 0| ≤ 1 ∧ 1/2 ≤ toDirect p 1 ∧ toDirect p 1 ≤ 2 := by
  obtain ⟨r,hr,hrsub⟩ := localBox_ball
  have hdom : Metric.closedBall truth r ⊆ centeredDomain := hrsub.trans localBox_subset
  let U : Set V := {p | |toDirect p 0| < 1 ∧ 1/2 < toDirect p 1 ∧ toDirect p 1 < 2}
  have hcoord (i : Fin 3) : ContinuousAt (fun p : V ↦ toDirect p i) truth :=
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).continuousAt.comp
      (continuousOn_toDirect.continuousAt (centeredDomain_open.mem_nhds truth_mem))
  have hU : U ∈ 𝓝 truth := by
    have h0 : ∀ᶠ p in 𝓝 truth, |toDirect p 0| < (1:ℝ) :=
      (hcoord 0).abs.eventually_lt continuousAt_const (by rw [toDirect_truth]; norm_num [truth])
    have h1 : ∀ᶠ p in 𝓝 truth, (1/2:ℝ) < toDirect p 1 :=
      continuousAt_const.eventually_lt (hcoord 1) (by rw [toDirect_truth]; norm_num [truth])
    have h2 : ∀ᶠ p in 𝓝 truth, toDirect p 1 < (2:ℝ) :=
      (hcoord 1).eventually_lt continuousAt_const (by rw [toDirect_truth]; norm_num [truth])
    filter_upwards [h0,h1,h2] with p hp0 hp1 hp2
    exact ⟨hp0,hp1,hp2⟩
  obtain ⟨s,hs,hsub⟩ := Metric.mem_nhds_iff.mp hU
  let ρ := min r (s/2)
  have hρ : 0 < ρ := lt_min hr (by positivity)
  refine ⟨ρ,hρ,Metric.closedBall_subset_closedBall (min_le_left _ _) |>.trans hrsub,?_⟩
  intro p hp
  have hp' : p ∈ U := hsub (Metric.mem_ball.mpr (hp.trans_lt
    ((min_le_right _ _).trans_lt (by linarith))))
  exact ⟨hp'.1.le,hp'.2.1.le,hp'.2.2.le⟩

/-- For a fixed parameter in the open model the log density is a
measurable observation function. Totalized definitions outside the
model are measurable as well. -/
theorem logDensity_measurable (p : V) : Measurable (fun x ↦ logDensity x p) := by
  let q := toDirect p
  have hz : Continuous (fun x : ℝ ↦ (x-q 0)/q 1) := (continuous_id.sub continuous_const).div_const _
  have h : Continuous (fun x ↦ density x q) := by
    unfold density
    exact ((continuous_const (y := 2/q 1)).mul (phi_continuous.comp hz)).mul
      (cdf_continuous.comp ((continuous_const (y := q 2)).mul hz))
  exact h.measurable.log

/-- The envelope proof supplies the score's observation measurability
on the model, via its joint continuity. -/
theorem fullScore_measurable {p : V} (hp : p ∈ centeredDomain) :
    Measurable (fun x ↦ fullScore x p) := by
  apply Continuous.measurable
  apply continuous_iff_continuousAt.mpr
  intro x
  have h : ContinuousAt (fun q : ℝ × V ↦ fullScore q.1 q.2) (x,p) :=
    fullScore_continuousOn.continuousAt ((centeredDomain_open.preimage continuous_snd).mem_nhds hp)
  have hg : ContinuousAt (fun z : ℝ ↦ (z,p)) x := (continuous_id.prodMk continuous_const).continuousAt
  exact ContinuousAt.comp (f := fun z : ℝ ↦ (z,p)) h hg

theorem fullScore_parameter_continuous (x : ℝ) :
    ContinuousOn (fullScore x) centeredDomain := by
  intro p hp
  have h : ContinuousAt (fun q : ℝ × V ↦ fullScore q.1 q.2) (x,p) :=
    fullScore_continuousOn.continuousAt ((centeredDomain_open.preimage continuous_snd).mem_nhds hp)
  have hg : ContinuousAt (fun z : V ↦ (x,z)) p := (continuous_const.prodMk continuous_id).continuousAt
  exact (h.comp hg).continuousWithinAt

theorem fullScore_truth (x : ℝ) : fullScore x truth = score x := by
  rw [truth,fullScore_symmetry,score,symmetryScore,H3]


/-- Second-order scalar exponential divided difference. -/
@[expose] noncomputable def expQuotient (u : ℝ) : ℝ :=
  if u = 0 then 1/2 else (exp u-1-u)/u^2

theorem expQuotient_witness (u : ℝ) :
    ∃ v ∈ uIcc 0 u, expQuotient u = exp v/2 := by
  by_cases hu : u = 0
  · subst u
    exact ⟨0,left_mem_uIcc,by simp [expQuotient]⟩
  · obtain ⟨v,hv,he⟩ := taylor_mean_remainder_lagrange_iteratedDeriv (n := 1) (Ne.symm hu)
      (contDiff_exp.contDiffOn : ContDiffOn ℝ 2 exp (uIcc 0 u))
    have h1 := iteratedDerivWithin_eq_iteratedDeriv (n := 1) (uniqueDiffOn_uIcc (Ne.symm hu))
      (contDiff_exp.contDiffAt : ContDiffAt ℝ 1 exp 0) left_mem_uIcc
    simp only [taylorWithinEval_succ,taylor_within_zero_eval,h1,iteratedDeriv_one,
      Real.deriv_exp,exp_zero,iteratedDeriv_succ',Nat.cast_one,sub_zero,smul_eq_mul] at he
    norm_num [iteratedDeriv_one,Real.deriv_exp] at he
    refine ⟨v,Ioo_subset_Icc_self hv,?_⟩
    rw [expQuotient,ite_eq_right hu]
    have hh : exp u-1-u = exp v*u^2/2 := by linarith
    rw [hh]
    field_simp [hu]

theorem expQuotient_continuousAt : ContinuousAt expQuotient 0 := by
  apply Metric.continuousAt_iff.mpr
  intro ε hε
  have hc : ContinuousAt (fun v : ℝ ↦ exp v/2) 0 := continuous_exp.continuousAt.div_const _
  obtain ⟨δ,hδ,hnear⟩ := Metric.continuousAt_iff.mp hc ε hε
  refine ⟨δ,hδ,?_⟩
  intro u hu
  obtain ⟨v,hv,he⟩ := expQuotient_witness u
  have hv' : |v| ≤ |u| := by simpa using abs_sub_left_of_mem_uIcc hv
  rw [he]
  have hh := hnear (show dist v 0 < δ by
    rw [Real.dist_eq,sub_zero] at hu ⊢
    exact hv'.trans_lt hu)
  simpa [expQuotient] using hh

theorem expQuotient_bound (u : ℝ) : |expQuotient u| ≤ (1+exp u)/2 := by
  obtain ⟨v,hv,he⟩ := expQuotient_witness u
  rw [he,abs_of_nonneg (by positivity)]
  have h : v ≤ max 0 u := hv.2
  have hh := exp_le_exp.mpr h
  by_cases hu : 0 ≤ u
  · rw [max_eq_right hu] at hh
    linarith [exp_pos u]
  · rw [max_eq_left (le_of_not_ge hu),exp_zero] at hh
    linarith [exp_pos u]

theorem expQuotient_identity (u : ℝ) : expQuotient u*u^2 = exp u-1-u := by
  by_cases hu : u = 0
  · simp [hu]
  · rw [expQuotient,ite_eq_right hu]
    field_simp [hu]

private theorem expQuotient_measurable : Measurable expQuotient := by
  unfold expQuotient
  exact Measurable.ite (measurableSet_singleton 0) measurable_const
    (((continuous_exp.measurable.sub_const 1).sub measurable_id).div (measurable_id.pow_const 2))

/-- Pointwise first-order likelihood bound from the actual continuous
score and the convex mean value theorem. -/
theorem logContrast_bound {ρ C : ℝ} (hρ : 0 < ρ)
    (hbox : Metric.closedBall truth ρ ⊆ localBox)
    (henv : ∀ x p, p ∈ localBox → ‖fullScore x p‖ ≤ C*(1+|x|)^6)
    (x : ℝ) (h : V) (hh : ‖h‖ ≤ ρ) :
    |logDensity x (truth+h)-logDensity x truth| ≤ C*(1+|x|)^6*‖h‖ := by
  have hdom := hbox.trans localBox_subset
  have htruth : truth ∈ Metric.closedBall truth ρ := Metric.mem_closedBall_self hρ.le
  have hp : truth+h ∈ Metric.closedBall truth ρ := by
    rwa [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left]
  have he := (convex_closedBall truth ρ).norm_image_sub_le_of_norm_hasFDerivWithin_le
    (fun p hp ↦ (logDensity_hasFDerivAt x (hdom hp)).hasFDerivWithinAt)
    (fun p hp ↦ by rw [innerSL_apply_norm]; exact henv x p (hbox hp)) htruth hp
  simpa [Real.norm_eq_abs,add_sub_cancel_left] using he

/-- Expected criterion at normal symmetry. The proof uses the same
polynomial score and polynomial-Gaussian density domination as the
ground report, but integrates the scalar exponential Taylor identity
instead of expanding and integrating the t-polynomial to order six. -/
theorem expected_expansion :
    ∃ ρ > 0, Metric.closedBall truth ρ ⊆ localBox ∧
    ∀ ε > (0:ℝ), ∃ δ > (0:ℝ), ∀ h : V,
      ‖h‖ ≤ ρ → ‖h‖ < δ →
      |(∫ x, shellResidual logDensity score truth h x ∂N0) +
        ((h 0)^2+2*(h 1)^2+(h 2)^2/6)/2| ≤ ε*‖h‖^2 := by
  obtain ⟨ρ,hρ,hbox,hdir⟩ := local_ball
  obtain ⟨C,hC,henv⟩ := fullScore_polynomial_envelope
  let B (x : ℝ) := C*(1+|x|)^6
  have hB (x : ℝ) : 0 ≤ B x := by dsimp [B]; positivity
  have hBlp : MemLp B 4 N0 := polynomial_envelope_memLp C
  have hBint : Integrable B N0 := hBlp.integrable (by norm_num)
  have hdom := hbox.trans localBox_subset
  have htruth : truth ∈ Metric.closedBall truth ρ := Metric.mem_closedBall_self hρ.le
  let Δ (h : V) (x : ℝ) := logDensity x (truth+h)-logDensity x truth
  let X (h : V) (x : ℝ) := Δ h x / ‖h‖
  let Y (h : V) (x : ℝ) := ⟪score x,h⟫ / ‖h‖
  let Q (h : V) (x : ℝ) := expQuotient (Δ h x)*X h x^2 - Y h x^2/2
  have hθ (h : V) (hh : ‖h‖ ≤ ρ) : truth+h ∈ Metric.closedBall truth ρ := by
    rwa [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left]
  have hΔ (h : V) (hh : ‖h‖ ≤ ρ) (x : ℝ) : |Δ h x| ≤ B x*‖h‖ :=
    logContrast_bound hρ hbox henv x h hh
  have hS (h : V) (x : ℝ) : |⟪score x,h⟫| ≤ B x*‖h‖ := by
    rw [← Real.norm_eq_abs]
    exact (norm_inner_le_norm _ _).trans (mul_le_mul_of_nonneg_right
      (by rw [← fullScore_truth]; exact henv x truth (hbox htruth)) (norm_nonneg _))
  have hX (h : V) (hh : ‖h‖ ≤ ρ) (x : ℝ) : |X h x| ≤ B x := by
    by_cases h0 : h = 0
    · simp [h0,X,hB]
    · dsimp only [X]
      rw [abs_div,abs_of_nonneg (norm_nonneg h)]
      exact (div_le_iff₀ (norm_pos_iff.mpr h0)).mpr (hΔ h hh x)
  have hY (h : V) (x : ℝ) : |Y h x| ≤ B x := by
    by_cases h0 : h = 0
    · simp [h0,Y,hB]
    · dsimp only [Y]
      rw [abs_div,abs_of_nonneg (norm_nonneg h)]
      exact (div_le_iff₀ (norm_pos_iff.mpr h0)).mpr (hS h x)
  have hΔm (h : V) : Measurable (Δ h) := (logDensity_measurable _).sub (logDensity_measurable _)
  have hXm (h : V) : Measurable (X h) := (hΔm h).div_const _
  have hYm (h : V) : Measurable (Y h) := (score_continuous.measurable.inner_const (𝕜 := ℝ)).div_const _
  have hQm (h : V) : Measurable (Q h) := ((expQuotient_measurable.comp (hΔm h)).mul
    ((hXm h).pow_const 2)).sub ((hYm h).pow_const 2 |>.div_const 2)
  have hevent : ∀ᶠ h : V in 𝓝 0, ‖h‖ ≤ ρ := by
    filter_upwards [Metric.ball_mem_nhds (0:V) hρ] with h hh
    exact (by simpa [Metric.mem_ball] using hh : ‖h‖ < ρ).le
  have hDelta0 (x : ℝ) : Tendsto (fun h : V ↦ Δ h x) (𝓝 0) (𝓝 0) := by
    have hd := (logDensity_hasFDerivAt x truth_mem).continuousAt
    have hm : ContinuousAt (fun h : V ↦ truth+h) 0 := (continuous_const.add continuous_id).continuousAt
    have hc := ContinuousAt.comp (f := fun h : V ↦ truth+h) (x := (0:V))
      (show ContinuousAt (logDensity x) (truth+0) by simpa using hd) hm
    have he := hc.tendsto.sub (tendsto_const_nhds (x := logDensity x truth))
    simpa [Δ] using he
  have hdiff (x : ℝ) : Tendsto (fun h : V ↦ X h x-Y h x) (𝓝 0) (𝓝 0) := by
    have hd := logDensity_hasFDerivAt x truth_mem
    rw [fullScore_truth x] at hd
    have ho := hasFDerivAt_iff_isLittleO_nhds_zero.mp hd
    apply Metric.tendsto_nhds.mpr
    intro ε he
    filter_upwards [ho.bound (show 0 < ε/2 by positivity)] with h hh
    by_cases h0 : h = 0
    · simp [h0,X,Y,he]
    · have hnorm := norm_pos_iff.mpr h0
      rw [Real.dist_eq,sub_zero]
      change |Δ h x/‖h‖-⟪score x,h⟫/‖h‖| < ε
      rw [← sub_div,abs_div,abs_of_pos hnorm]
      apply (div_lt_iff₀ hnorm).mpr
      have hh' : |Δ h x-⟪score x,h⟫| ≤ ε/2*‖h‖ := by
        simpa [Δ,Real.norm_eq_abs] using hh
      exact hh'.trans_lt (mul_lt_mul_of_pos_right (by linarith) hnorm)
  have hQlim (x : ℝ) : Tendsto (fun h : V ↦ Q h x) (𝓝 0) (𝓝 0) := by
    have hq := expQuotient_continuousAt.tendsto.comp (hDelta0 x)
    have hq' : Tendsto (fun h : V ↦ expQuotient (Δ h x)-1/2) (𝓝 0) (𝓝 0) := by
      have hh := hq.sub (tendsto_const_nhds (x := (1/2:ℝ)))
      simpa [Function.comp_def,expQuotient] using hh
    have hbound := (hq'.abs.mul_const ((B x)^2)).add ((hdiff x).abs.mul_const (B x))
    have ht : Tendsto (fun h : V ↦ |expQuotient (Δ h x)-1/2| * (B x)^2 +
        |X h x-Y h x| * B x) (𝓝 0) (𝓝 0) := by simpa using hbound
    apply Metric.tendsto_nhds.mpr
    intro ε he
    filter_upwards [hevent,ht.eventually (Iio_mem_nhds he)] with h hh hsmall
    rw [Real.dist_eq,sub_zero]
    have hx := hX h hh x
    have hy := hY h x
    calc
      |Q h x| = |(expQuotient (Δ h x)-1/2)*X h x^2 +
          (X h x-Y h x)*(X h x+Y h x)/2| := by unfold Q; congr 1; ring
      _ ≤ |expQuotient (Δ h x)-1/2| * (B x)^2 + |X h x-Y h x| * B x := by
        refine (abs_add_le _ _).trans ?_
        have heq : |(X h x-Y h x)*(X h x+Y h x)/2| =
            |X h x-Y h x| * |X h x+Y h x| /2 := by
          rw [abs_div,abs_mul,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
        rw [abs_mul,abs_pow,heq]
        have hs : |X h x+Y h x| ≤ 2*B x := (abs_add_le _ _).trans (by linarith)
        have ha := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hx 2)
          (abs_nonneg (expQuotient (Δ h x)-1/2))
        have hb := mul_le_mul_of_nonneg_left hs (abs_nonneg (X h x-Y h x))
        linarith
      _ < ε := hsmall
  let D (x : ℝ) := C^2*(2+4*exp 2)*((1+|x|)^12*exp (7*x^2/16))
  have hDint : Integrable D N0 := weighted_polynomial_integrable.const_mul _
  have hQbound (h : V) (hh : ‖h‖ ≤ ρ) (x : ℝ) : ‖Q h x‖ ≤ D x := by
    have hx := hX h hh x
    have hy := hY h x
    have hq := expQuotient_bound (Δ h x)
    have hp := hdir _ (hθ h hh)
    have hE := logContrast_exp_bound x (hdom (hθ h hh)) hp.1 hp.2.1 hp.2.2
    change exp (Δ h x) ≤ _ at hE
    have he : 1 ≤ exp (7*x^2/16) := one_le_exp_iff.mpr (by positivity)
    rw [Real.norm_eq_abs]
    unfold Q
    calc
      _ ≤ |expQuotient (Δ h x)*X h x^2| + |Y h x^2/2| := abs_sub _ _
      _ ≤ ((1+exp (Δ h x))/2)*(B x)^2+(B x)^2/2 := by
        have heq : |Y h x^2/2| = |Y h x| ^ 2/2 := by
          rw [abs_div,abs_pow,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
        rw [abs_mul,abs_pow,heq]
        exact add_le_add (mul_le_mul hq (pow_le_pow_left₀ (abs_nonneg _) hx 2)
          (by positivity) (by positivity)) (div_le_div_of_nonneg_right
            (pow_le_pow_left₀ (abs_nonneg _) hy 2) (by norm_num))
      _ ≤ D x := by
        have h1 : 1+exp (Δ h x) ≤ (1+4*exp 2)*exp (7*x^2/16) := by linarith
        have h2 := mul_le_mul_of_nonneg_right h1 (sq_nonneg (B x))
        have h3 := mul_le_mul_of_nonneg_right he (sq_nonneg (B x))
        have hD : D x = (B x)^2*(2+4*exp 2)*exp (7*x^2/16) := by dsimp [D,B]; ring
        rw [hD]
        have hpos : 0 ≤ (B x)^2*(2+4*exp 2)*exp (7*x^2/16) := by positivity
        nlinarith only [h2,h3,hpos]
  have hlimit : Tendsto (fun h : V ↦ ∫ x, Q h x ∂N0) (𝓝 0) (𝓝 0) := by
    have hl := tendsto_integral_filter_of_dominated_convergence (μ := N0)
      (F := Q) (f := fun _ ↦ (0:ℝ)) D
      (Eventually.of_forall fun h ↦ (hQm h).aestronglyMeasurable)
      (hevent.mono fun h hh ↦ ae_of_all _ (hQbound h hh))
      hDint (ae_of_all _ hQlim)
    simpa using hl
  refine ⟨ρ,hρ,hbox,?_⟩
  intro ε he
  have hev := hlimit.eventually (Metric.ball_mem_nhds 0 he)
  obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhds_iff.mp hev
  refine ⟨δ,hδ,?_⟩
  intro h hh hh'
  by_cases h0 : h = 0
  · simp [h0,shellResidual]
  have hn : 0 < ‖h‖ := norm_pos_iff.mpr h0
  have hqsmall : |∫ x, Q h x ∂N0| < ε := by
    have hmem := hsmall (Metric.mem_ball.mpr (by simpa using hh'))
    simpa [Metric.mem_ball,Real.dist_eq] using hmem
  have hΔint : Integrable (Δ h) N0 :=
    (hBint.mul_const ‖h‖).mono' (hΔm h).aestronglyMeasurable (ae_of_all _ fun x ↦ by
      simpa [Real.norm_eq_abs] using hΔ h hh x)
  have hEint : Integrable (fun x ↦ exp (Δ h x)) N0 := by
    by_contra hn
    have he := logContrast_exp_integral (hdom (hθ h hh))
    change (∫ x, exp (Δ h x) ∂N0) = 1 at he
    rw [integral_undef hn] at he
    norm_num at he
  have hYint : Integrable (fun x ↦ Y h x^2) N0 := by
    have hi : MemLp (Y h) 2 N0 := by
      simpa only [Y,div_eq_mul_inv] using (projection_memLp h).mul_const ‖h‖⁻¹
    exact (memLp_two_iff_integrable_sq (hYm h).aestronglyMeasurable).mp hi
  have hqeq (x : ℝ) : expQuotient (Δ h x)*X h x^2 =
      (exp (Δ h x)-1-Δ h x)/‖h‖^2 := by
    dsimp only [X]
    rw [div_pow,← mul_div_assoc,expQuotient_identity]
  have hQeq : (∫ x, Q h x ∂N0) =
      (-(∫ x, Δ h x ∂N0)-((h 0)^2+2*(h 1)^2+(h 2)^2/6)/2)/‖h‖^2 := by
    unfold Q
    simp_rw [hqeq]
    have hsub : Integrable (fun x ↦ exp (Δ h x)-1) N0 := hEint.sub (integrable_const _)
    have hsub2 : Integrable (fun x ↦ exp (Δ h x)-1-Δ h x) N0 := hsub.sub hΔint
    rw [integral_sub (hsub2.div_const (‖h‖^2)) (hYint.div_const 2),
      integral_div,integral_sub hsub hΔint,integral_sub hEint (integrable_const (1:ℝ))]
    have he := logContrast_exp_integral (hdom (hθ h hh))
    change (∫ x, exp (Δ h x) ∂N0) = 1 at he
    rw [he,integral_const]
    simp [Measure.real, smul_eq_mul]
    unfold Y
    simp_rw [div_pow]
    rw [integral_div,integral_div,projection_second]
    ring
  have hR : (∫ x, shellResidual logDensity score truth h x ∂N0) = ∫ x, Δ h x ∂N0 := by
    unfold shellResidual
    rw [integral_sub hΔint ((projection_memLp h).integrable (by norm_num)),projection_mean,sub_zero]
  rw [hR]
  rw [hQeq,abs_div,abs_of_nonneg (sq_nonneg ‖h‖)] at hqsmall
  have hbound := (div_lt_iff₀ (sq_pos_of_pos hn)).mp hqsmall
  rw [show -(∫ x, Δ h x ∂N0)-((h 0)^2+2*(h 1)^2+(h 2)^2/6)/2 =
    -((∫ x, Δ h x ∂N0)+((h 0)^2+2*(h 1)^2+(h 2)^2/6)/2) by ring,abs_neg] at hbound
  exact hbound.le


/-- The nonsingular information operator in the standardized centred chart. -/
noncomputable def informationEquiv : V ≃L[ℝ] V := by
  let I := information 1
  let A := Matrix.toEuclideanCLM (𝕜 := ℝ) I
  let B := Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹
  have hI := information_posDef (σ := 1) one_pos
  have hd := (Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit
  have hAB (x : V) : A (B x) = x := by
    dsimp [A,B]
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.mul_nonsing_inv I hd,map_one]
    rfl
  have hBA (x : V) : B (A x) = x := by
    dsimp [A,B]
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.nonsing_inv_mul I hd,map_one]
    rfl
  exact ContinuousLinearEquiv.ofBijective A
    (LinearMap.ker_eq_bot.mpr (Function.LeftInverse.injective hBA))
    (LinearMap.range_eq_top.mpr (Function.RightInverse.surjective hAB))

theorem informationEquiv_operator :
    (informationEquiv : V →L[ℝ] V) = Matrix.toEuclideanCLM (𝕜 := ℝ) (information 1) := by
  unfold informationEquiv
  exact ContinuousLinearEquiv.coe_ofBijective _ _ _

theorem informationEquiv_positive (v : V) (hv : v ≠ 0) :
    0 < ⟪informationEquiv v,v⟫ := by
  change 0 < ⟪(informationEquiv : V →L[ℝ] V) v,v⟫
  rw [informationEquiv_operator,information_inner]
  have hn : 0 < ‖v‖^2 := sq_pos_of_pos (norm_pos_iff.mpr hv)
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three] at hn
  nlinarith [sq_nonneg (v 0),sq_nonneg (v 1),sq_nonneg (v 2)]

/-- All local hypotheses of the generic shell route are discharged for
the actual skew-normal likelihood at normal symmetry. -/
noncomputable def shellLikelihood :
    ShellLocalLikelihood 4 N0 parameter logDensity score informationEquiv := by
  classical
  let ρ := Classical.choose expected_expansion
  have hρ := (Classical.choose_spec expected_expansion).1
  have hbox := (Classical.choose_spec expected_expansion).2.1
  have hmean := (Classical.choose_spec expected_expansion).2.2
  have hdom := hbox.trans localBox_subset
  let H := fullScore_polynomial_envelope
  let C := Classical.choose H
  have hC := (Classical.choose_spec H).1
  have henv := (Classical.choose_spec H).2
  let S (x : ℝ) (p : V) := if p ∈ centeredDomain then fullScore x p else 0
  have hS (p : V) (hp : p ∈ centeredDomain) : ∀ x, S x p = fullScore x p :=
    fun x ↦ ite_eq_left hp
  have hSt : (fun x ↦ S x truth) = score := by
    funext x
    rw [hS truth truth_mem,fullScore_truth]
  have hm (p : V) : Measurable (fun x ↦ S x p) := by
    by_cases hp : p ∈ centeredDomain
    · simpa [S,hp] using fullScore_measurable hp
    · simp [S,hp]
  have hd (x : ℝ) (p : V) (hp : p ∈ Metric.closedBall truth ρ) :
      HasFDerivWithinAt (logDensity x) (innerSL ℝ (S x p)) (Metric.closedBall truth ρ) p := by
    rw [hS p (hdom hp)]
    exact (logDensity_hasFDerivAt x (hdom hp)).hasFDerivWithinAt
  have hc (x : ℝ) : ContinuousOn (S x) (Metric.closedBall truth ρ) :=
    ((fullScore_parameter_continuous x).mono hdom).congr (fun p hp ↦ hS p (hdom hp) x)
  have hb (x : ℝ) (p : V) (hp : p ∈ Metric.closedBall truth ρ) :
      ‖S x p‖ ≤ C*(1+|x|)^6 := by rw [hS p (hdom hp)]; exact henv x p (hbox hp)
  have fields := shell_fields_of_score (ν := N0) (θ := truth) (ρ := ρ) 4 (by decide) hρ logDensity S
    logDensity_measurable hm hd hc _ (polynomial_envelope_memLp C) hb
  rw [hSt] at fields
  let L := Classical.choose fields
  have hL := Classical.choose_spec fields
  refine {
    radius := ρ
    radius_pos := hρ
    ball_subset := hdom
    measurable_score := scoreMoments.measurable_score
    score_lp := score_lp
    centered := scoreMoments.centered
    lipschitz := L
    bounded := hL.1
    vanishing := hL.2.1
    measurable_shell := fun r hr hrρ ↦ (hL.2.2 r hr hrρ).1
    lp_shell := fun r hr hrρ ↦ (hL.2.2 r hr hrρ).2.1
    continuous_shell := fun r hr hrρ ↦ (hL.2.2 r hr hrρ).2.2.1
    lip_shell := fun r hr hrρ ↦ (hL.2.2 r hr hrρ).2.2.2
    order := by decide
    mean_expansion := ?_
    symmetric := ?_
    positive := informationEquiv_positive }
  · intro ε he
    obtain ⟨δ,hδ,hq⟩ := hmean ε he
    refine ⟨δ,hδ,fun h hh hh' ↦ ?_⟩
    change |(∫ x, shellResidual logDensity score truth h x ∂N0) +
      ⟪(informationEquiv : V →L[ℝ] V) h,h⟫/2| ≤ ε*‖h‖^2
    rw [informationEquiv_operator,information_inner]
    exact hq h hh hh'
  · intro x y
    change ⟪(informationEquiv : V →L[ℝ] V) x,y⟫ = ⟪(informationEquiv : V →L[ℝ] V) y,x⟫
    rw [informationEquiv_operator]
    exact (information_inner_comm (information_posDef one_pos).isHermitian x y).trans (real_inner_comm _ _)

/-- Centred root-n asymptotic linearity and efficiency, conditional only
on global consistency (discharged in the global module). -/
theorem mle_limit_of_consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (sample : IIDSample P N0)
    (m : EstimatorSequence Ω V) (hcons : Consistent P m.estimate truth)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) (information 1)⁻¹ (normalizedScore sample score n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate truth ∧ Efficient P m.estimate truth (information 1) :=
  shellLikelihood.efficient_mle_limit sample
    (shellLikelihood.peelingBound (by decide) (by decide) sample) m (information 1)
    scoreMoments informationEquiv_operator hcons hmax

end Asymptotics.Singular.SkewNormal
end
