module

public import Asymptotics.LocScale.Taylor
public import UnivariateML.Family.LocScaleInstances
import Asymptotics.Basic.Argmax
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.MeasureTheory.Measure.Prod

set_option linter.style.header false

/-! # The logistic location-scale model -/

public section

open Set Filter Topology MeasureTheory Real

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

/-- Logistic limit conditional on verification of the score and remainder moments. -/
theorem mle_limit_of_moments {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p))
    (hs : ScoreMoments (LocScale.law loss p) (LocScale.sourceScore loss (LocScale.toSource p))
      (LocScale.sourceInformation loss p))
    (hr : LocScale.RemainderMoments loss p) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (LocScale.logDensity loss) LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (LocScale.information loss p) :=
  LocScale.mle_limit hp strictConvex_loss.convexOn sample hs hr m hm

end Asymptotics.Logistic

end
