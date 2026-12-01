module

public import Asymptotics.LocScale.Moments
public import UnivariateML.Family.LocScaleInstances
import Asymptotics.Basic.Argmax
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.NumberTheory.ZetaValues
import Mathlib.Analysis.SpecialFunctions.Gamma.Basic
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.MeasureTheory.Measure.Prod

set_option linter.style.header false

/-! # The logistic location-scale model -/

public section

open Set Filter Topology MeasureTheory Real ProbabilityTheory RealInnerProductSpace
open scoped Matrix ENNReal

namespace Asymptotics.Logistic

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "loss" => UnivariateML.LocScaleInstances.logisticLoss

/-- Standard logistic density. -/
@[expose] noncomputable def density (z : ℝ) : ℝ := exp (-loss z)

private noncomputable def cdf (z : ℝ) : ℝ := (1 + exp (-z))⁻¹

private theorem loss_derivative (z : ℝ) :
    HasDerivAt loss (1 - 2 / (1 + exp z)) z := by
  have he : HasDerivAt (fun t : ℝ ↦ exp (-t)) (-exp (-z)) z := by
    simpa using ((hasDerivAt_id z).neg.exp)
  have hd := (hasDerivAt_id z).add ((he.const_add 1).log (by positivity) |>.const_mul 2)
  change HasDerivAt loss (1 + 2 * (-exp (-z) / (1 + exp (-z)))) z at hd
  rw [exp_neg] at hd
  convert hd using 1
  have h : 0 < exp z := exp_pos _
  have h₁ : 0 < 1 + exp z := by positivity
  have h₂ : 0 < 1 + (exp z)⁻¹ := by positivity
  field_simp [h.ne', h₁.ne', h₂.ne']
  ring

theorem strictConvex_loss : StrictConvexOn ℝ univ loss := by
  apply StrictMono.strictConvexOn_univ_of_deriv
    (continuous_iff_continuousAt.mpr fun z ↦ (loss_derivative z).continuousAt)
  intro x y hxy
  rw [(loss_derivative x).deriv, (loss_derivative y).deriv]
  have h := div_lt_div_of_pos_left (by norm_num : (0 : ℝ) < 2)
    (by positivity : 0 < 1 + exp x)
    (by linarith only [exp_lt_exp.mpr hxy] : 1 + exp x < 1 + exp y)
  linarith

theorem continuous_loss : Continuous loss :=
  continuous_iff_continuousAt.mpr fun z ↦ (loss_derivative z).continuousAt

private theorem abs_le_loss (z : ℝ) : |z| ≤ loss z := by
  unfold UnivariateML.LocScaleInstances.logisticLoss
  rcases le_or_gt 0 z with hz | hz
  · rw [abs_of_nonneg hz]
    have h := log_nonneg (show 1 ≤ 1 + exp (-z) by linarith only [exp_pos (-z)])
    linarith
  · rw [abs_of_neg hz]
    have h := log_le_log (exp_pos (-z)) (show exp (-z) ≤ 1 + exp (-z) by linarith)
    rw [log_exp] at h
    linarith

private theorem density_formula (z : ℝ) : density z = exp (-z) / (1 + exp (-z)) ^ 2 := by
  have h : 0 < 1 + exp (-z) := by positivity
  unfold density UnivariateML.LocScaleInstances.logisticLoss
  rw [show -(z + 2 * log (1 + exp (-z))) = -z - (2 : ℕ) * log (1 + exp (-z)) by
    norm_num; ring, exp_sub, exp_nat_mul, exp_log h]

private theorem cdf_derivative (z : ℝ) : HasDerivAt cdf (density z) z := by
  have he : HasDerivAt (fun t : ℝ ↦ exp (-t)) (-exp (-z)) z := by
    simpa using ((hasDerivAt_id z).neg.exp)
  have h : 0 < 1 + exp (-z) := by positivity
  rw [density_formula]
  have hd : HasDerivAt (fun t : ℝ ↦ (1 + exp (-t))⁻¹) _ z :=
    (he.const_add 1).inv h.ne'
  unfold cdf
  simpa only [neg_neg] using hd

theorem contDiff_loss : ContDiff ℝ 2 loss := by
  unfold UnivariateML.LocScaleInstances.logisticLoss
  have h : ContDiff ℝ 2 (fun z : ℝ ↦ 1 + exp (-z)) := by fun_prop
  exact contDiff_id.add (contDiff_const.mul (h.log (fun _ ↦ by positivity)))

theorem integrable_density : Integrable density := by
  have hm : Continuous density := continuous_exp.comp continuous_loss.neg
  rw [← integrableOn_univ, ← Iic_union_Ioi (a := (0 : ℝ))]
  apply IntegrableOn.union
  · refine (integrableOn_exp_Iic 0).mono' hm.aestronglyMeasurable ?_
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Iic] with z hz
    rw [Real.norm_eq_abs, density, abs_of_pos (exp_pos _)]
    apply exp_le_exp.mpr
    have h := abs_le_loss z
    rw [abs_of_nonpos hz] at h
    linarith
  · refine (integrableOn_exp_neg_Ioi 0).mono' hm.aestronglyMeasurable ?_
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with z hz
    rw [Real.norm_eq_abs, density, abs_of_pos (exp_pos _)]
    apply exp_le_exp.mpr
    have hp : 0 < z := hz
    have h := abs_le_loss z
    rw [abs_of_pos hp] at h
    linarith

private theorem cdf_atBot : Tendsto cdf atBot (𝓝 0) := by
  unfold cdf
  apply tendsto_inv_atTop_zero.comp
  apply tendsto_atTop.mpr
  intro b
  filter_upwards [(tendsto_atTop.mp (tendsto_exp_atTop.comp tendsto_neg_atBot_atTop)) b]
    with x hx
  change b ≤ exp (-x) at hx
  change b ≤ 1 + exp (-x)
  linarith

private theorem cdf_atTop : Tendsto cdf atTop (𝓝 1) := by
  have h := (tendsto_exp_atBot.comp tendsto_neg_atTop_atBot).const_add 1
  unfold cdf
  simpa only [Function.comp_apply, add_zero, inv_one] using h.inv₀ (by norm_num)

theorem integral_density : (∫ z, density z) = 1 := by
  simpa using integral_of_hasDerivAt_of_tendsto cdf_derivative integrable_density
    cdf_atBot cdf_atTop

private theorem derivative_eq_cdf (z : ℝ) : deriv loss z = 2 * cdf z - 1 := by
  rw [(loss_derivative z).deriv, cdf, exp_neg]
  have h : 0 < exp z := exp_pos _
  have h₁ : 0 < 1 + exp z := by positivity
  have h₂ : 0 < 1 + (exp z)⁻¹ := by positivity
  field_simp [h.ne', h₁.ne', h₂.ne']
  ring

theorem hasDerivAt_loss_deriv (z : ℝ) : HasDerivAt (deriv loss) (2 * density z) z := by
  rw [show deriv loss = (fun t ↦ 2 * cdf t - 1) from funext derivative_eq_cdf]
  exact ((cdf_derivative z).const_mul 2).sub_const 1

/-- The standardized location score has second moment (1/3). -/
theorem integral_location_score_sq : (∫ z, density z * (deriv loss z) ^ 2) = 1 / 3 := by
  let G (u : ℝ) := 4 / 3 * u ^ 3 - 2 * u ^ 2 + u
  have hG (u : ℝ) : HasDerivAt G ((2 * u - 1) ^ 2) u := by
    have h := ((((hasDerivAt_id u).pow 3).const_mul (4 / 3)).sub
      (((hasDerivAt_id u).pow 2).const_mul 2)).add (hasDerivAt_id u)
    have he : HasDerivAt G _ u := h
    convert he using 1
    simp only [id_eq]
    ring
  have hder (z : ℝ) : HasDerivAt (G ∘ cdf) (density z * (deriv loss z) ^ 2) z := by
    rw [derivative_eq_cdf, mul_comm (density z)]
    exact (hG (cdf z)).comp z (cdf_derivative z)
  have hcont : Continuous cdf := continuous_iff_continuousAt.mpr
    fun z ↦ (cdf_derivative z).continuousAt
  have hi : Integrable (fun z ↦ density z * (deriv loss z) ^ 2) := by
    simp_rw [derivative_eq_cdf]
    refine integrable_density.mono' (by
      exact ((continuous_exp.comp continuous_loss.neg).mul
        (((hcont.const_mul 2).sub continuous_const).pow 2)).aestronglyMeasurable)
      (ae_of_all _ fun z ↦ ?_)
    have hc₁ : 0 < cdf z := by unfold cdf; positivity
    have hx : 1 ≤ 1 + exp (-z) := by linarith [exp_pos (-z)]
    have hc₂ : cdf z ≤ 1 := inv_le_one_of_one_le₀ hx
    have hs : (2 * cdf z - 1) ^ 2 ≤ 1 := by
      have h := abs_le.mpr (show -1 ≤ 2 * cdf z - 1 ∧ 2 * cdf z - 1 ≤ 1 by constructor <;> linarith)
      simpa using (sq_le_sq.mpr (show |2 * cdf z - 1| ≤ |(1 : ℝ)| by simpa using h))
    have hd : 0 ≤ density z := (exp_pos _).le
    rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg hd (sq_nonneg _))]
    simpa using mul_le_mul_of_nonneg_left hs hd
  have hGc : Continuous G := by unfold G; fun_prop
  rw [integral_of_hasDerivAt_of_tendsto hder hi
    ((hGc.tendsto 0).comp cdf_atBot) ((hGc.tendsto 1).comp cdf_atTop)]
  norm_num [G]

private theorem cdf_neg (z : ℝ) : cdf (-z) = 1 - cdf z := by
  have h : 0 < exp z := exp_pos _
  have h₁ : 0 < 1 + exp z := by positivity
  have h₂ : 0 < 1 + (exp z)⁻¹ := by positivity
  simp only [cdf, neg_neg, exp_neg]
  field_simp [h.ne', h₁.ne', h₂.ne']
  ring

private theorem deriv_loss_neg (z : ℝ) : deriv loss (-z) = -(deriv loss z) := by
  rw [derivative_eq_cdf, derivative_eq_cdf, cdf_neg]
  ring

private theorem density_neg (z : ℝ) : density (-z) = density z := by
  have h : 0 < exp z := exp_pos _
  have h₁ : 0 < 1 + exp z := by positivity
  have h₂ : 0 < 1 + (exp z)⁻¹ := by positivity
  simp only [density_formula, neg_neg, exp_neg]
  field_simp [h.ne', h₁.ne', h₂.ne']
  ring

/-- The standardized location and scale score product integrates to zero. -/
theorem integral_location_scale_score :
    (∫ z, density z * (deriv loss z * (z * deriv loss z - 1))) = 0 := by
  let F (z : ℝ) := density z * (deriv loss z * (z * deriv loss z - 1))
  have hneg (z : ℝ) : F (-z) = - F z := by
    simp only [F, density_neg, deriv_loss_neg]
    ring
  have h := Measure.integral_comp_mul_left F (-1)
  norm_num only [neg_one_mul, inv_neg, abs_neg, abs_one, inv_one, one_smul, hneg, integral_neg] at h
  change (∫ z, F z) = 0
  linarith

private theorem density_derivative (z : ℝ) :
    HasDerivAt density (-(deriv loss z) * density z) z := by
  have h := ((loss_derivative z).neg.exp)
  rw [(loss_derivative z).deriv]
  change HasDerivAt (fun x ↦ exp (-loss x)) (-(1 - 2 / (1 + exp z)) * exp (-loss z)) z
  rw [mul_comm]
  exact h

private theorem deriv_loss_abs_le (z : ℝ) : |deriv loss z| ≤ 1 := by
  rw [derivative_eq_cdf]
  have hp : 0 < cdf z := by unfold cdf; positivity
  have h : 1 ≤ 1 + exp (-z) := by linarith [exp_pos (-z)]
  have hl : cdf z ≤ 1 := inv_le_one_of_one_le₀ h
  exact abs_le.mpr ⟨by linarith, by linarith⟩

/-- The standardized logistic density has moments of every nonnegative integer order. -/
theorem integrable_abs_pow_mul_density (k : ℕ) :
    Integrable (fun z ↦ |z| ^ k * density z) := by
  let F (z : ℝ) := |z| ^ k * density z
  have hF : Continuous F := (continuous_abs.pow k).mul (continuous_exp.comp continuous_loss.neg)
  have hplus : IntegrableOn F (Ioi 0) := by
    have hd : IntegrableOn (fun z : ℝ ↦ z ^ k * exp (-z)) (Ioi 0) := by
      simpa only [rpow_one, rpow_natCast] using
        (integrableOn_rpow_mul_exp_neg_rpow (s := (k : ℝ)) (p := 1)
          (by linarith [Nat.cast_nonneg (α := ℝ) k]) one_pos)
    refine hd.mono' hF.aestronglyMeasurable ?_
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with z hz
    have hpos : 0 < z := hz
    have hden : density z ≤ exp (-z) := by
      unfold density
      apply exp_le_exp.mpr
      exact neg_le_neg (by simpa only [abs_of_pos hpos] using abs_le_loss z)
    change ‖|z| ^ k * density z‖ ≤ z ^ k * exp (-z)
    have hnonneg : 0 ≤ density z := (exp_pos _).le
    rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (pow_nonneg (abs_nonneg z) _) hnonneg),
      abs_of_pos hpos]
    exact mul_le_mul_of_nonneg_left hden (pow_nonneg hpos.le _)
  have hminus : IntegrableOn F (Iic 0) := by
    have hplus' : IntegrableOn F (Ici 0) := Iff.mpr integrableOn_Ici_iff_integrableOn_Ioi hplus
    have h : IntegrableOn (fun z : ℝ ↦ F (-z)) (Iic 0) :=
      IntegrableOn.comp_neg_Iic (by simpa only [neg_zero] using hplus')
    refine h.congr_fun (fun z _ ↦ ?_) measurableSet_Iic
    simp [F, density_neg]
  rw [← integrableOn_univ, ← Iic_union_Ioi (a := (0 : ℝ))]
  exact hminus.union hplus

private theorem integrable_density_mul_deriv :
    Integrable (fun z ↦ density z * deriv loss z) := by
  refine integrable_density.mono' (by
    exact ((continuous_exp.comp continuous_loss.neg).mul
      (contDiff_loss.continuous_deriv (by norm_num))).aestronglyMeasurable)
    (ae_of_all _ fun z ↦ ?_)
  rw [Real.norm_eq_abs, abs_mul, abs_of_pos (show 0 < density z from exp_pos _)]
  simpa only [mul_one] using mul_le_mul_of_nonneg_left (deriv_loss_abs_le z)
    (show 0 ≤ density z from (exp_pos _).le)

/-- The standardized location score is centered. -/
theorem integral_location_score : (∫ z, density z * deriv loss z) = 0 := by
  have hd (z : ℝ) : HasDerivAt (fun t ↦ -density t) (density z * deriv loss z) z := by
    convert (density_derivative z).neg using 1
    ring
  exact integral_eq_zero_of_hasDerivAt_of_integrable hd integrable_density_mul_deriv
    integrable_density.neg

/-- The standardized scale score is centered. -/
theorem integral_scale_score : (∫ z, density z * (z * deriv loss z - 1)) = 0 := by
  have hint : Integrable (fun z ↦ z * density z) := by
    refine (integrable_abs_pow_mul_density 1).mono'
      (((continuous_id.mul (continuous_exp.comp continuous_loss.neg))).aestronglyMeasurable)
      (ae_of_all _ fun z ↦ ?_)
    simp [Real.norm_eq_abs, abs_of_pos (show 0 < density z from exp_pos _)]
  have hweighted : Integrable (fun z ↦ density z * (z * deriv loss z)) := by
    refine (integrable_abs_pow_mul_density 1).mono' (by
      exact ((continuous_exp.comp continuous_loss.neg).mul
        (continuous_id.mul (contDiff_loss.continuous_deriv (by norm_num)))).aestronglyMeasurable)
      (ae_of_all _ fun z ↦ ?_)
    rw [Real.norm_eq_abs, abs_mul, abs_mul, abs_of_pos (show 0 < density z from exp_pos _), pow_one]
    calc
      _ ≤ density z * (|z| * 1) := mul_le_mul_of_nonneg_left
        (mul_le_mul_of_nonneg_left (deriv_loss_abs_le z) (abs_nonneg z)) (exp_pos _).le
      _ = _ := by ring
  have hsub : Integrable (fun z ↦ density z * (z * deriv loss z - 1)) := by
    have h : Integrable (fun z ↦ density z * (z * deriv loss z) - density z) :=
      hweighted.sub integrable_density
    simpa only [mul_sub, mul_one] using h
  have hd (z : ℝ) : HasDerivAt (fun t ↦ -(t * density t))
      (density z * (z * deriv loss z - 1)) z := by
    have he : HasDerivAt (fun t ↦ -(t * density t)) _ z :=
      ((hasDerivAt_id z).mul (density_derivative z)).neg
    convert he using 1
    simp only [id_eq]
    ring
  exact integral_eq_zero_of_hasDerivAt_of_integrable hd hsub hint.neg

theorem isProbabilityMeasure_law {p : V} (hp : p ∈ LocScale.domain) :
    IsProbabilityMeasure (LocScale.law loss p) :=
  LocScale.isProbabilityMeasure_law hp continuous_loss integrable_density integral_density

/-- The joint logistic MLE exists and is unique for a nonconstant real sample. -/
theorem existsUnique_mle_nonconstant {n : ℕ} {x : Fin n → ℝ}
    (hx : UnivariateML.LocationScale.Nonconstant x) :
    ∃! p, p ∈ LocScale.domain ∧
      IsMaxOn (finLogLikelihood (LocScale.logDensity loss) x) LocScale.domain p := by
  obtain ⟨p, hp, hu⟩ := UnivariateML.LocScaleInstances.logistic_existsUnique_mle hx
  let pair (q : V) : ℝ × ℝ := (q 0, q 1)
  let vec (q : ℝ × ℝ) : V := !₂[q.1, q.2]
  have hval (q : V) : finLogLikelihood (LocScale.logDensity loss) x q =
      UnivariateML.LocationScale.logLik loss x (pair q) := rfl
  have hs (q : V) : q ∈ LocScale.domain ↔ pair q ∈ UnivariateML.LocationScale.domain := by
    change 0 < q 1 ↔ (q 0 ∈ (univ : Set ℝ) ∧ q 1 ∈ Ioi 0)
    simp
  have hv (q : ℝ × ℝ) : pair (vec q) = q := rfl
  refine ⟨vec p, ⟨(hs _).mpr (hv p ▸ hp.1), ?_⟩, ?_⟩
  · rw [isMaxOn_iff]
    intro q hq
    rw [hval, hval, hv]
    exact hp.2 ((hs _).mp hq)
  · intro q hq
    have hqp : pair q = p := hu (pair q) ⟨(hs _).mp hq.1, by
      rw [isMaxOn_iff]
      intro r hr
      have hm := (isMaxOn_iff.mp hq.2) (vec r) ((hs (vec r)).mpr (hv r ▸ hr))
      simpa only [hval, hv] using hm⟩
    ext i
    fin_cases i
    · exact congrArg Prod.fst hqp
    · exact congrArg Prod.snd hqp

/-- A nonempty sample has a joint maximum precisely when it is nonconstant. -/
theorem exists_mle_iff_nonconstant {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} :
    (∃ p ∈ LocScale.domain, IsMaxOn (finLogLikelihood (LocScale.logDensity loss) x)
      LocScale.domain p) ↔ UnivariateML.LocationScale.Nonconstant x := by
  constructor
  · rintro ⟨p, hp, hm⟩
    by_contra hx
    let i₀ : Fin n := ⟨0, hn⟩
    have hconst (i : Fin n) : x i = x i₀ :=
      not_ne_iff.mp fun hi ↦ hx ⟨i, i₀, hi⟩
    let a := finLogLikelihood (LocScale.logDensity loss) x p
    let r := exp (-((a + 1) / (n : ℝ) + loss 0))
    let q : V := !₂[x i₀, r]
    have hq : q ∈ LocScale.domain := exp_pos _
    have hlt := (isMaxOn_iff.mp hm) q hq
    have he : finLogLikelihood (LocScale.logDensity loss) x q = a + 1 := by
      simp only [finLogLikelihood, LocScale.logDensity, hconst,
        show q 0 = x i₀ from rfl, show q 1 = r from rfl]
      simp only [sub_self, zero_div, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
        nsmul_eq_mul, r, log_exp]
      have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
      field_simp
      ring
    rw [he] at hlt
    change a + 1 ≤ a at hlt
    linarith
  · intro hx
    obtain ⟨p, hp, _⟩ := existsUnique_mle_nonconstant hx
    exact ⟨p, hp.1, hp.2⟩

/-- Measurable finite-sample maximization on the nonconstant sample set. -/
theorem exists_measurable_argmax (n : ℕ) :
    ∃ a : (Fin n → ℝ) → V, Measurable a ∧ ∀ x,
      a x ∈ LocScale.domain ∧ (UnivariateML.LocationScale.Nonconstant x →
        IsMaxOn (finLogLikelihood (LocScale.logDensity loss) x) LocScale.domain (a x)) := by
  classical
  let D := Fin n → ℝ
  let N : Set D := {x | UnivariateML.LocationScale.Nonconstant x}
  have hN : MeasurableSet N := by
    have he : N = ⋃ i : Fin n, ⋃ j : Fin n, {x : D | x i ≠ x j} := by
      ext x
      simp [N, UnivariateML.LocationScale.Nonconstant]
    rw [he]
    exact MeasurableSet.iUnion fun i ↦ MeasurableSet.iUnion fun j ↦
      (measurableSet_eq_fun (measurable_pi_apply i) (measurable_pi_apply j)).compl
  let p₀ : V := !₂[0, 1]
  have hp₀ : p₀ ∈ LocScale.domain := by
    change (0 : ℝ) < 1
    exact zero_lt_one
  let F (x : D) := finLogLikelihood (LocScale.logDensity loss) x
  have hchoice (x : D) : ∃ p : V, p ∈ LocScale.domain ∧
      (x ∈ N → IsMaxOn (F x) LocScale.domain p) := by
    by_cases hx : x ∈ N
    · obtain ⟨p, hp, _⟩ := existsUnique_mle_nonconstant hx
      exact ⟨p, hp.1, fun _ ↦ hp.2⟩
    · exact ⟨p₀, hp₀, fun h ↦ (hx h).elim⟩
  choose a ha ham using hchoice
  let b (x : D) := if x ∈ N then a x else p₀
  have hb (x : D) : b x ∈ LocScale.domain := by
    by_cases h : x ∈ N <;> simp [b, h, ha, hp₀]
  have hbm (x : D) (hx : x ∈ N) : IsMaxOn (F x) LocScale.domain (b x) := by
    rw [show b x = a x from ite_eq_left hx]
    exact ham x hx
  refine ⟨b, measurable_of_isClosed fun C hC ↦ ?_, fun x ↦ ⟨hb x, hbm x⟩⟩
  let K (k : ℕ) : Set V :=
    Metric.closedBall 0 ((k : ℝ) + 1) ∩ {p | ((k : ℝ) + 1)⁻¹ ≤ p 1}
  have hK (k : ℕ) : IsCompact (K k) :=
    (isCompact_closedBall _ _).inter_right
      (isClosed_le continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1))
  have hkdom (k : ℕ) : K k ⊆ LocScale.domain := fun p hp ↦
    show 0 < p 1 from (by positivity : 0 < ((k : ℝ) + 1)⁻¹).trans_le hp.2
  have hcover (p : V) (hp : p ∈ LocScale.domain) : ∃ k, p ∈ K k := by
    have hpos : 0 < p 1 := hp
    obtain ⟨k, hk⟩ := exists_nat_gt (max ‖p‖ (p 1)⁻¹)
    have hn : ‖p‖ < (k : ℝ) := (le_max_left _ _).trans_lt hk
    have hi : (p 1)⁻¹ < (k : ℝ) + 1 := by
      linarith [(le_max_right ‖p‖ (p 1)⁻¹).trans_lt hk]
    have hkpos : 0 < (k : ℝ) + 1 := by positivity
    refine ⟨k, ?_, ?_⟩
    · rw [Metric.mem_closedBall, dist_zero_right]
      linarith
    · change ((k : ℝ) + 1)⁻¹ ≤ p 1
      rw [inv_le_comm₀ hkpos hpos]
      exact hi.le
  let S (k : ℕ) : Set (D × K k) :=
    {z | (z.2 : V) ∈ C ∧ IsMaxOn (F z.1) LocScale.domain z.2}
  have hcont {T : Type} [TopologicalSpace T] {a' : T → D} {p' : T → V}
      (ha' : Continuous a') (hp' : Continuous p') (hpos : ∀ t, p' t ∈ LocScale.domain) :
      Continuous (fun t ↦ F (a' t) (p' t)) := by
    apply continuous_finsetSum
    intro i _
    have hloc : Continuous (fun t ↦ p' t 0) :=
      (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).comp hp'
    have hscale : Continuous (fun t ↦ p' t 1) :=
      (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).comp hp'
    have hx : Continuous (fun t ↦ a' t i) := (continuous_apply i).comp ha'
    have hnz (t : T) : p' t 1 ≠ 0 := (show 0 < p' t 1 from hpos t).ne'
    exact (hscale.log hnz).neg.sub (continuous_loss.comp ((hx.sub hloc).div hscale hnz))
  have hS (k : ℕ) : IsClosed (S k) := by
    have he : S k = (fun z : D × K k ↦ (z.2 : V)) ⁻¹' C ∩
        ⋂ p : LocScale.domain, {z | F z.1 p ≤ F z.1 z.2} := by
      ext z
      simp only [S, mem_ofPred_eq, mem_inter_iff, mem_preimage, mem_iInter, isMaxOn_iff]
      exact and_congr_right fun _ ↦ ⟨fun h p ↦ h p p.prop, fun h p hp ↦ h ⟨p, hp⟩⟩
    rw [he]
    refine (hC.preimage (continuous_subtype_val.comp continuous_snd)).inter
      (isClosed_iInter fun p ↦ isClosed_le
        (hcont continuous_fst continuous_const (fun _ ↦ p.prop))
        (hcont continuous_fst (continuous_subtype_val.comp continuous_snd)
          (fun z : D × K k ↦ hkdom k z.2.prop)))
  have hmeas (k : ℕ) : MeasurableSet (Prod.fst '' S k) := by
    let : CompactSpace (K k) := isCompact_iff_compactSpace.mp (hK k)
    exact (isClosedMap_fst_of_compactSpace _ (hS k)).measurableSet
  have he : b ⁻¹' C = (N ∩ ⋃ k : ℕ, Prod.fst '' S k) ∪ (if p₀ ∈ C then Nᶜ else ∅) := by
    ext x
    by_cases hx : x ∈ N
    · simp only [mem_preimage, mem_union, mem_inter_iff, hx, true_and, mem_iUnion]
      have hoff : x ∉ (if p₀ ∈ C then Nᶜ else ∅) := by split <;> simp [hx]
      rw [or_iff_left hoff]
      constructor
      · intro h
        obtain ⟨k, hk⟩ := hcover (b x) (hb x)
        exact ⟨k, (x, ⟨b x, hk⟩), ⟨h, hbm x hx⟩, rfl⟩
      · rintro ⟨k, ⟨y, u⟩, ⟨huC, hu⟩, rfl⟩
        obtain ⟨q, _, hq⟩ := existsUnique_mle_nonconstant hx
        have hEq : (u : V) = b y :=
          (hq u ⟨hkdom k u.prop, hu⟩).trans (hq (b y) ⟨hb y, hbm y hx⟩).symm
        exact hEq ▸ huC
    · by_cases hc : p₀ ∈ C <;> simp [b, hx, hc]
  rw [he]
  apply (hN.inter (MeasurableSet.iUnion hmeas)).union
  split
  · exact hN.compl
  · exact .empty

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem ae_distinct {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) :
    ∀ᵐ ω ∂P, sample.obs 0 ω ≠ sample.obs 1 ω := by
  let := isProbabilityMeasure_law hp
  have hoff : MeasurableSet {x : ℝ × ℝ | x.1 ≠ x.2} :=
    (measurableSet_eq_fun measurable_fst measurable_snd).compl
  have hprod := (sample.independent.indepFun (show (0 : ℕ) ≠ 1 by decide)).map_prod_eq_prod_map_map
    (sample.law 0).aemeasurable (sample.law 1).aemeasurable
  rw [(sample.law 0).map_eq, (sample.law 1).map_eq] at hprod
  rw [← ae_map_iff ((sample.law 0).aemeasurable.prodMk (sample.law 1).aemeasurable)
    hoff, hprod]
  refine (Measure.ae_prod_iff_ae_ae hoff).2 (ae_of_all _ fun x ↦ ?_)
  rw [ae_iff]
  have hnull : LocScale.law loss p {x} = 0 :=
    withDensity_absolutelyContinuous _ _ (measure_singleton x)
  simpa [eq_comm] using hnull

/-- One measurable estimator sequence maximizes almost surely for each sample size
of at least two. Its values have positive scale even on the exceptional set. -/
theorem exists_measurable_mle {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) :
    ∃ m : EstimatorSequence Ω V, (∀ n ω, m.estimate n ω ∈ LocScale.domain) ∧
      ∀ n ≥ 2, ∀ᵐ ω ∂P,
        IsMaxOn (sampleLogLikelihood sample (LocScale.logDensity loss) n ω)
          LocScale.domain (m.estimate n ω) := by
  classical
  choose a ham ha using exists_measurable_argmax
  let obs (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (sample.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ a n (fun i ↦ obs i ω), fun n ↦ (ham n).comp
    (Measurable.of_eval fun i : Fin n ↦ hm i)⟩, fun n ω ↦ (ha n _).1, ?_⟩
  intro n hn
  have he : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (sample.law i).aemeasurable.ae_eq_mk
  filter_upwards [he, ae_distinct hp sample] with ω hω hneq
  have hlik : sampleLogLikelihood sample (LocScale.logDensity loss) n ω =
      finLogLikelihood (LocScale.logDensity loss) (fun i : Fin n ↦ obs i ω) := by
    funext θ
    rw [sampleLogLikelihood_eq_fin]
    exact congrArg (fun data ↦ finLogLikelihood (LocScale.logDensity loss) data θ)
      (funext fun i : Fin n ↦ hω i)
  rw [hlik]
  apply (ha n _).2
  exact ⟨⟨0, by omega⟩, ⟨1, by omega⟩, by simpa only [← hω] using hneq⟩

/-- There is a measurable logistic fit that maximizes with probability tending to one. -/
theorem exists_maximizesInProbability {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) :
    ∃ m : EstimatorSequence Ω V,
      MaximizesInProbability sample (LocScale.logDensity loss) LocScale.domain m := by
  obtain ⟨m, hd, hm⟩ := exists_measurable_mle hp sample
  refine ⟨m, tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_ge_atTop (2 : ℕ)] with n hn
  exact (ae_iff.mp ((hm n hn).mono fun ω hω ↦ And.intro (hd n ω) hω)).symm

/-- The logistic local remainder converges pointwise to half the observed curvature. -/
theorem rootN_remainder_tendsto {p : V} (hp : p ∈ LocScale.domain) (v : V) (x : ℝ) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * likelihoodRemainder (LocScale.sourceLogDensity loss)
      (LocScale.sourceScore loss (LocScale.toSource p)) (LocScale.toSource p)
      ((Real.sqrt (n : ℝ))⁻¹ • v) x)
      atTop (𝓝 (LocScale.sourceCurvature loss (LocScale.toSource p) v x / 2)) :=
  LocScale.rootN_remainder_tendsto contDiff_loss (LocScale.toSource_mapsTo hp) v x

private theorem density_pos (z : ℝ) : 0 < density z := exp_pos _

private theorem density_le_one (z : ℝ) : density z ≤ 1 := by
  unfold density
  exact exp_le_one_iff.mpr (by linarith [abs_le_loss z, abs_nonneg z])

/-- The logistic loss has globally bounded second derivative. -/
theorem abs_second_deriv_le (z : ℝ) : |deriv (deriv loss) z| ≤ 2 := by
  have h : 0 ≤ 2 * density z := mul_nonneg (by norm_num) (density_pos z).le
  rw [(hasDerivAt_loss_deriv z).deriv, abs_of_nonneg h]
  linarith [density_le_one z]

private theorem integrable_density_affine_sq_mul {F : ℝ → ℝ} (hF : Continuous F)
    {C : ℝ} (hC : 0 ≤ C) (hbound : ∀ z, |F z| ≤ C) (a b : ℝ) :
    Integrable (fun z ↦ density z * ((a * z + b) ^ 2 * F z)) := by
  have h := ((integrable_abs_pow_mul_density 2).const_mul (2 * a ^ 2 * C)).add
    (integrable_density.const_mul (2 * b ^ 2 * C))
  have hcont : Continuous (fun z ↦ density z * ((a * z + b) ^ 2 * F z)) := by
    have hd : Continuous density := continuous_exp.comp continuous_loss.neg
    fun_prop
  refine h.mono' hcont.aestronglyMeasurable (ae_of_all _ fun z ↦ ?_)
  rw [Real.norm_eq_abs, abs_mul, abs_mul, abs_of_nonneg (density_pos z).le,
    abs_of_nonneg (sq_nonneg (a * z + b))]
  calc
    _ ≤ density z * ((a * z + b) ^ 2 * C) :=
      mul_le_mul_of_nonneg_left
        (mul_le_mul_of_nonneg_left (hbound z) (sq_nonneg _)) (density_pos z).le
    _ ≤ density z * ((2 * a ^ 2 * |z| ^ 2 + 2 * b ^ 2) * C) := by
      apply mul_le_mul_of_nonneg_left _ (density_pos z).le
      apply mul_le_mul_of_nonneg_right _ hC
      rw [sq_abs]
      nlinarith [sq_nonneg (a * z - b)]
    _ = _ := by simp only [Pi.add_apply]; ring

private theorem integral_tail_kernel (r : ℝ) (hr : 0 < r) :
    (∫ z : ℝ in Ioi 0, z * exp (-(r * z))) = 1 / r ^ 2 := by
  have h := integral_rpow_mul_exp_neg_mul_Ioi (a := 2) (by norm_num) hr
  have hΓ : Gamma 2 = 1 := by simp
  have hpow : r⁻¹ ^ (2 : ℝ) = r⁻¹ ^ (2 : ℕ) := Real.rpow_natCast _ 2
  simpa only [show (2 : ℝ) - 1 = 1 by norm_num, Real.rpow_one, hΓ,
    mul_one, one_div, hpow, ← inv_pow] using h

private theorem integrable_tail_kernel (r : ℝ) (hr : 0 < r) :
    IntegrableOn (fun z : ℝ ↦ z * exp (-(r * z))) (Ioi 0) := by
  simpa only [Real.rpow_one, neg_mul] using
    (integrableOn_rpow_mul_exp_neg_mul_rpow (p := 1) (s := 1)
      (by norm_num) one_pos hr)

set_option maxHeartbeats 600000 in
-- The summability proof combines the geometric series with the even-odd zeta split.
private theorem integral_logistic_tail :
    (∫ z : ℝ in Ioi 0, z * (exp (-z) / (1 + exp (-z)))) = π ^ 2 / 12 := by
  let a (n : ℕ) : ℝ := 1 / (n : ℝ) ^ 2
  let K (n : ℕ) (z : ℝ) := z * exp (-((n : ℝ) * z))
  let U (n : ℕ) (z : ℝ) := K (2 * n + 1) z - K (2 * n + 2) z
  have hs : Summable a := hasSum_zeta_two.summable
  have hshift : Summable (fun n ↦ a (n + 1)) := (summable_nat_add_iff 1).mpr hs
  have hinj₀ : Function.Injective (fun n : ℕ ↦ 2 * n) := by intro i j hij; dsimp at hij; omega
  have hinj₁ : Function.Injective (fun n : ℕ ↦ 2 * n + 1) := by intro i j hij; dsimp at hij; omega
  have ho : Summable (fun n ↦ a (2 * n + 1)) := hshift.comp_injective hinj₀
  have he : Summable (fun n ↦ a (2 * n + 2)) := hshift.comp_injective hinj₁
  have hKi (n : ℕ) (hn : 0 < n) : IntegrableOn (K n) (Ioi 0) :=
    integrable_tail_kernel _ (by exact_mod_cast hn)
  have hK (n : ℕ) (hn : 0 < n) : (∫ z in Ioi 0, K n z) = a n :=
    integral_tail_kernel _ (by exact_mod_cast hn)
  have hUi (n : ℕ) : IntegrableOn (U n) (Ioi 0) :=
    (hKi _ (by omega)).sub (hKi _ (by omega))
  have hU (n : ℕ) : (∫ z in Ioi 0, U n z) = a (2 * n + 1) - a (2 * n + 2) := by
    change (∫ z in Ioi 0, K (2 * n + 1) z - K (2 * n + 2) z) = _
    rw [integral_sub (hKi (2 * n + 1) (by omega)) (hKi (2 * n + 2) (by omega)),
      hK (2 * n + 1) (by omega), hK (2 * n + 2) (by omega)]
  have hUn (n : ℕ) (z : ℝ) (hz : z ∈ Ioi (0 : ℝ)) : 0 ≤ U n z := by
    apply sub_nonneg.mpr
    apply mul_le_mul_of_nonneg_left (exp_le_exp.mpr _) (le_of_lt hz)
    push_cast
    nlinarith [le_of_lt hz]
  have hUnI (n : ℕ) : (∫ z in Ioi 0, ‖U n z‖) = ∫ z in Ioi 0, U n z :=
    setIntegral_congr_fun measurableSet_Ioi (fun z hz ↦ norm_of_nonneg (hUn n z hz))
  have hsum := hasSum_integral_of_summable_integral_norm hUi
    (show Summable (fun n ↦ ∫ z in Ioi 0, ‖U n z‖) by
      simp_rw [hUnI, hU]
      exact ho.sub he)
  have hpoint (z : ℝ) (hz : z ∈ Ioi (0 : ℝ)) :
      (∑' n, U n z) = z * (exp (-z) / (1 + exp (-z))) := by
    let q := exp (-z)
    have hq : 0 < q := exp_pos _
    have hq' : q < 1 := exp_lt_one_iff.mpr (neg_neg_of_pos hz)
    have hpow (n : ℕ) : K n z = z * q ^ n := by
      unfold K q
      rw [← Real.exp_nat_mul]
      congr 2
      ring
    have hterm (n : ℕ) : U n z = (z * (q - q ^ 2)) * (q ^ 2) ^ n := by
      dsimp [U]
      rw [hpow, hpow, pow_add, pow_add, pow_mul]
      ring
    simp_rw [hterm, tsum_mul_left, tsum_geometric_of_norm_lt_one
      (show ‖q ^ 2‖ < 1 by
        rw [norm_of_nonneg (sq_nonneg _)]
        nlinarith [mul_pos hq (sub_pos.mpr hq')])]
    change _ = z * (q / (1 + q))
    field_simp [ne_of_gt (show 0 < 1 - q ^ 2 by nlinarith [mul_pos hq (sub_pos.mpr hq')]),
      show 1 + q ≠ 0 by positivity]
    ring
  rw [← setIntegral_congr_fun measurableSet_Ioi hpoint, ← hsum.tsum_eq]
  simp_rw [hU, ho.tsum_sub he]
  have htotal : (∑' n, a (n + 1)) = π ^ 2 / 6 := by
    have h := hasSum_zeta_two.tsum_eq
    change (∑' n, a n) = _ at h
    rw [hs.tsum_eq_zero_add, show a 0 = 0 by simp [a], zero_add] at h
    exact h
  have hsplit : (∑' n, a (2 * n + 1)) + (∑' n, a (2 * n + 2)) =
      ∑' n, a (n + 1) := by
    exact tsum_even_add_odd (f := fun n ↦ a (n + 1)) ho he
  have hdouble (n : ℕ) : a (2 * n + 2) = (1 / 4 : ℝ) * a (n + 1) := by
    unfold a
    push_cast
    have h : (n : ℝ) + 1 ≠ 0 := by positivity
    field_simp
    ring
  have hev : (∑' n, a (2 * n + 2)) = π ^ 2 / 24 := by
    simp_rw [hdouble, tsum_mul_left, htotal]
    ring
  linarith

/-- The second moment of the standard logistic observation. -/
theorem integral_standard_second_moment : (∫ z, density z * z ^ 2) = π ^ 2 / 3 := by
  let T (z : ℝ) := exp (-z) / (1 + exp (-z))
  have hT (z : ℝ) : T z = 1 - cdf z := by
    unfold T cdf
    field_simp
    ring
  have hTd (z : ℝ) : HasDerivAt T (-density z) z := by
    rw [show T = fun t ↦ 1 - cdf t from funext hT]
    exact (cdf_derivative z).const_sub 1
  have hTb (z : ℝ) : 0 ≤ T z ∧ T z ≤ exp (-z) := by
    constructor
    · unfold T
      positivity
    · apply div_le_self (exp_pos _).le
      linarith [exp_pos (-z)]
  have hi : IntegrableOn (fun z : ℝ ↦ z * T z) (Ioi 0) := by
    have hc : Continuous T := by
      unfold T
      exact (continuous_exp.comp continuous_neg).div
        (continuous_const.add (continuous_exp.comp continuous_neg)) (fun _ ↦ by positivity)
    refine (integrable_tail_kernel 1 one_pos).mono' (continuous_id.mul hc).aestronglyMeasurable ?_
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with z hz
    rw [norm_of_nonneg (mul_nonneg (le_of_lt hz) (hTb z).1), one_mul]
    exact mul_le_mul_of_nonneg_left (hTb z).2 (le_of_lt hz)
  have hid : IntegrableOn (fun z : ℝ ↦ density z * z ^ 2) (Ioi 0) := by
    have h : Integrable (fun z : ℝ ↦ density z * z ^ 2) := by
      simpa only [sq_abs, mul_comm] using integrable_abs_pow_mul_density 2
    exact h.integrableOn
  have hder (z : ℝ) (_ : z ∈ Ici 0) :
      HasDerivAt (fun z ↦ z ^ 2 * T z) (2 * (z * T z) - density z * z ^ 2) z := by
    convert ((hasDerivAt_id z).pow 2).mul (hTd z) using 1
    · rfl
    · norm_num [Pi.pow_apply]
      ring
  have htend : Tendsto (fun z : ℝ ↦ z ^ 2 * T z) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (tendsto_pow_mul_exp_neg_atTop_nhds_zero 2)
      (Eventually.of_forall fun z ↦ mul_nonneg (sq_nonneg _) (hTb z).1)
      (Eventually.of_forall fun z ↦ mul_le_mul_of_nonneg_left (hTb z).2 (sq_nonneg _))
  have h := integral_Ioi_of_hasDerivAt_of_tendsto' hder ((hi.const_mul 2).sub hid) htend
  rw [integral_sub (hi.const_mul 2) hid, integral_const_mul, integral_logistic_tail] at h
  simp only [zero_pow (by norm_num : (2 : ℕ) ≠ 0), zero_mul, sub_zero] at h
  have hab (z : ℝ) : density z * z ^ 2 = density |z| * |z| ^ 2 := by
    rw [sq_abs]
    rcases le_or_gt 0 z with hz | hz
    · rw [abs_of_nonneg hz]
    · rw [abs_of_neg hz, density_neg]
  rw [show (fun z ↦ density z * z ^ 2) = _ from funext hab,
    integral_comp_abs (f := fun z ↦ density z * z ^ 2)]
  linarith

/-- Integration by parts in standardized coordinates gives the directional
expected-curvature identity. -/
theorem integral_affine_curvature (a b : ℝ) :
    (∫ z, density z * (a ^ 2 + deriv (deriv loss) z * (a * z + b) ^ 2)) =
    ∫ z, density z * (a - (a * z + b) * deriv loss z) ^ 2 := by
  let A (z : ℝ) := a * z + b
  let D := deriv loss
  have hD : Continuous D := contDiff_loss.continuous_deriv (by norm_num)
  have hdd : Continuous (deriv D) := by
    have he : deriv D = fun z ↦ 2 * density z := funext fun z ↦
      (hasDerivAt_loss_deriv z).deriv
    rw [he]
    exact continuous_const.mul (continuous_exp.comp continuous_loss.neg)
  have hA (z : ℝ) : HasDerivAt A a z := by
    simpa [A] using ((hasDerivAt_id z).const_mul a).add_const b
  have hF : Integrable (fun z ↦ density z * (A z ^ 2 * D z)) :=
    integrable_density_affine_sq_mul hD zero_le_one deriv_loss_abs_le a b
  let K (z : ℝ) := density z * (a ^ 2 + deriv D z * A z ^ 2)
  let S (z : ℝ) := density z * (a - A z * D z) ^ 2
  have hK : Integrable K := by
    have h := (integrable_density.const_mul (a ^ 2)).add
      (integrable_density_affine_sq_mul hdd (by norm_num) abs_second_deriv_le a b)
    convert h using 1
    funext z
    dsimp [K, A]
    ring
  have hS : Integrable S := by
    have h := (integrable_density.const_mul (2 * a ^ 2)).add
      (integrable_density_affine_sq_mul (F := fun _ ↦ 2) (C := 2) continuous_const (by norm_num)
        (fun _ ↦ by norm_num) a b)
    have hcont : Continuous S := by
      have hd : Continuous density := continuous_exp.comp continuous_loss.neg
      dsimp [S, A]
      fun_prop
    refine h.mono' hcont.aestronglyMeasurable (ae_of_all _ fun z ↦ ?_)
    change ‖density z * (a - A z * D z) ^ 2‖ ≤
      2 * a ^ 2 * density z + density z * (A z ^ 2 * 2)
    rw [norm_of_nonneg (mul_nonneg (density_pos z).le (sq_nonneg _))]
    have hDz : (D z) ^ 2 ≤ 1 := by
      calc
        (D z) ^ 2 = |D z| ^ 2 := (sq_abs _).symm
        _ ≤ 1 ^ 2 := pow_le_pow_left₀ (abs_nonneg _) (deriv_loss_abs_le z) 2
        _ = 1 := by norm_num
    have hs : (A z * D z) ^ 2 ≤ A z ^ 2 := by
      rw [mul_pow]
      simpa using mul_le_mul_of_nonneg_left hDz (sq_nonneg (A z))
    calc
      _ ≤ density z * (2 * a ^ 2 + 2 * (A z * D z) ^ 2) := by
        apply mul_le_mul_of_nonneg_left _ (density_pos z).le
        nlinarith [sq_nonneg (a + A z * D z)]
      _ ≤ density z * (2 * a ^ 2 + 2 * A z ^ 2) := by
        apply mul_le_mul_of_nonneg_left _ (density_pos z).le
        linarith
      _ = _ := by ring
  have hd (z : ℝ) : HasDerivAt (fun z ↦ density z * (A z ^ 2 * D z)) (K z - S z) z := by
    have he := (density_derivative z).mul (((hA z).pow 2).mul (hasDerivAt_loss_deriv z))
    convert he using 1
    dsimp [K, S, D]
    rw [(hasDerivAt_loss_deriv z).deriv]
    ring
  have hz := integral_eq_zero_of_hasDerivAt_of_integrable hd (hK.sub hS) hF
  rw [integral_sub hK hS, sub_eq_zero] at hz
  exact hz

/-- Scale Fisher information in standardized logistic coordinates. -/
theorem integral_scale_score_sq :
    (∫ z, density z * (z * deriv loss z - 1) ^ 2) = (π ^ 2 + 3) / 9 := by
  let D := deriv loss
  have hd : Continuous density := continuous_exp.comp continuous_loss.neg
  have hD : Continuous D := contDiff_loss.continuous_deriv (by norm_num)
  have hχ (z : ℝ) : D z ^ 2 = 1 - 4 * density z := by
    change deriv loss z ^ 2 = _
    rw [derivative_eq_cdf, density_formula]
    unfold cdf
    field_simp
    ring
  have h1 : Integrable (fun z ↦ z * density z) := by
    refine (integrable_abs_pow_mul_density 1).mono' (continuous_id.mul hd).aestronglyMeasurable
      (ae_of_all _ fun z ↦ ?_)
    rw [norm_mul, Real.norm_eq_abs z, norm_of_nonneg (density_pos z).le, pow_one]
  have h2 : Integrable (fun z ↦ density z * z ^ 2) := by
    simpa only [sq_abs, mul_comm] using integrable_abs_pow_mul_density 2
  have h3 : Integrable (fun z ↦ density z * (density z * z ^ 2)) := by
    have h := integrable_density_affine_sq_mul hd zero_le_one
      (fun z ↦ by rw [abs_of_pos (density_pos z)]; exact density_le_one z) 1 0
    simpa only [one_mul, add_zero, mul_comm (density _) (_ ^ 2)] using h
  let F (z : ℝ) := -(density z * (z ^ 2 * D z)) - 2 * (z * density z)
  have hF : Integrable F := by
    have h : Integrable (fun z ↦
        -(density z * ((1 * z + 0) ^ 2 * D z)) - 2 * (z * density z)) :=
      (integrable_density_affine_sq_mul hD zero_le_one deriv_loss_abs_le 1 0).neg.sub
        (h1.const_mul 2)
    simpa only [F, one_mul, add_zero] using h
  let K (z : ℝ) := density z * z ^ 2 - 6 * (density z * (density z * z ^ 2)) -
    2 * density z
  have hK : Integrable K := (h2.sub (h3.const_mul 6)).sub (integrable_density.const_mul 2)
  have hder (z : ℝ) : HasDerivAt F (K z) z := by
    have h := ((density_derivative z).mul (((hasDerivAt_id z).pow 2).mul
      (hasDerivAt_loss_deriv z))).neg.sub
      (((hasDerivAt_id z).mul (density_derivative z)).const_mul 2)
    convert h using 1
    · rfl
    dsimp [K]
    change _ = -( (-D z * density z) * (z ^ 2 * D z) +
      density z * (2 * z ^ (2 - 1) * 1 * D z + z ^ 2 * (2 * density z))) -
      2 * (1 * density z + z * (-D z * density z))
    norm_num
    linear_combination -(density z * z ^ 2) * hχ z
  have hzero := integral_eq_zero_of_hasDerivAt_of_integrable hder hK hF
  have he₁ : (∫ z, K z) =
      (∫ z, density z * z ^ 2 - 6 * (density z * (density z * z ^ 2))) -
        ∫ z, 2 * density z :=
    integral_sub (h2.sub (h3.const_mul 6)) (integrable_density.const_mul 2)
  have he₂ : (∫ z, density z * z ^ 2 - 6 * (density z * (density z * z ^ 2))) =
      (∫ z, density z * z ^ 2) - ∫ z, 6 * (density z * (density z * z ^ 2)) :=
    integral_sub h2 (h3.const_mul 6)
  rw [he₁, he₂, integral_const_mul, integral_const_mul,
    integral_standard_second_moment, integral_density] at hzero
  have h := integral_affine_curvature 1 0
  simp only [one_mul, one_pow, add_zero, fun z ↦ (hasDerivAt_loss_deriv z).deriv,
    show ∀ a : ℝ, (1 - a) ^ 2 = (a - 1) ^ 2 by intro a; ring] at h
  rw [show (fun z ↦ density z * (1 + 2 * density z * z ^ 2)) =
    (fun z ↦ density z + 2 * (density z * (density z * z ^ 2))) by
      funext z
      ring,
    integral_add integrable_density (h3.const_mul 2), integral_const_mul, integral_density] at h
  linarith

private theorem integrable_score_weight :
    Integrable (fun z ↦ LocScale.baseDensity loss z *
      ((1 + z ^ 2) * (1 + deriv loss z ^ 2 + |deriv (deriv loss) z|))) := by
  have hd : Continuous density := continuous_exp.comp continuous_loss.neg
  have hD := contDiff_loss.continuous_deriv (by norm_num)
  have h₂ : Integrable (fun z ↦ density z * z ^ 2) := by
    simpa only [sq_abs, mul_comm] using integrable_abs_pow_mul_density 2
  have hi := (integrable_density.add h₂).const_mul 4
  have he (z : ℝ) : deriv (deriv loss) z = 2 * density z := (hasDerivAt_loss_deriv z).deriv
  simp_rw [he]
  change Integrable (fun z ↦ density z * ((1 + z ^ 2) * (1 + deriv loss z ^ 2 + |2 * density z|)))
  refine hi.mono' (by fun_prop) (ae_of_all _ fun z ↦ ?_)
  have hz : 0 ≤ density z := (density_pos z).le
  rw [norm_of_nonneg (by positivity)]
  change _ ≤ 4 * (density z + density z * z ^ 2)
  calc
    _ ≤ density z * ((1 + z ^ 2) * 4) := by
      apply mul_le_mul_of_nonneg_left _ hz
      apply mul_le_mul_of_nonneg_left _ (by positivity)
      have hs : deriv loss z ^ 2 ≤ 1 := by
        simpa only [sq_abs, one_pow] using
          pow_le_pow_left₀ (abs_nonneg _) (deriv_loss_abs_le z) 2
      rw [abs_of_nonneg (by positivity)]
      linarith [density_le_one z]
    _ = _ := by ring

private theorem moments_and_curvature {p : V} (hp : p ∈ LocScale.domain) :
    ScoreMoments (LocScale.law loss p) (LocScale.sourceScore loss (LocScale.toSource p))
      (LocScale.sourceInformation loss p) ∧
      ∀ v, (∫ x, LocScale.sourceCurvature loss (LocScale.toSource p) v x ∂LocScale.law loss p) =
        ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (LocScale.sourceInformation loss p) v, v⟫ :=
  LocScale.scoreMoments_and_curvature contDiff_loss hp integrable_score_weight
    (fun z ↦ by
      rw [(hasDerivAt_loss_deriv z).deriv]
      exact mul_nonneg (by norm_num) (density_pos z).le)
    (by
      rw [(hasDerivAt_loss_deriv 0).deriv]
      exact mul_pos (by norm_num) (density_pos 0))

/-- Source-coordinate logistic score moments at every interior truth. -/
theorem scoreMoments {p : V} (hp : p ∈ LocScale.domain) :
    ScoreMoments (LocScale.law loss p) (LocScale.sourceScore loss (LocScale.toSource p))
      (LocScale.sourceInformation loss p) :=
  (moments_and_curvature hp).1

/-- The expected source curvature is the Fisher quadratic form. -/
theorem integral_sourceCurvature_eq_information {p : V} (hp : p ∈ LocScale.domain) (v : V) :
    (∫ x, LocScale.sourceCurvature loss (LocScale.toSource p) v x ∂LocScale.law loss p) =
      ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (LocScale.sourceInformation loss p) v, v⟫ :=
  (moments_and_curvature hp).2 v

/-- Logistic limit conditional on verification of the score and remainder moments. -/
theorem mle_limit_of_moments {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p))
    (hs : ScoreMoments (LocScale.law loss p) (LocScale.sourceScore loss (LocScale.toSource p))
      (LocScale.sourceInformation loss p))
    (hr : LocScale.RemainderMoments loss p) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (LocScale.logDensity loss) LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (LocScale.information loss p) :=
  LocScale.mle_limit hp strictConvex_loss.convexOn sample hs hr m hm

/-- Logistic one-observation remainder moments at every interior truth. -/
theorem remainderMoments {p : V} (hp : p ∈ LocScale.domain) :
    LocScale.RemainderMoments loss p := by
  let := isProbabilityMeasure_law hp
  have h₄ : Integrable (fun z ↦ LocScale.baseDensity loss z * z ^ 4) := by
    have he (z : ℝ) : |z| ^ 4 = z ^ 4 := by
      rw [show |z| ^ 4 = (|z| ^ 2) ^ 2 by ring, sq_abs]
      ring
    change Integrable (fun z ↦ density z * z ^ 4)
    simpa only [he, mul_comm] using integrable_abs_pow_mul_density 4
  exact LocScale.remainderMoments_of_bounded_second_deriv contDiff_loss hp abs_second_deriv_le
    (LocScale.affine_sq_memLp_of_fourth_moment hp continuous_loss h₄)
    (integral_sourceCurvature_eq_information hp)

/-- Every asymptotically maximizing logistic estimator is consistent and efficient. -/
theorem mle_limit {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (LocScale.logDensity loss) LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (LocScale.information loss p) :=
  mle_limit_of_moments hp sample (scoreMoments hp) (remainderMoments hp) m hm

end Asymptotics.Logistic

end
