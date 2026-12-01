module

public import Asymptotics.Local.Gaussian
public import Asymptotics.Wald.Blocks
public import UnivariateML.Family.GenGammaTwoPoint
import UnivariateML.Family.Shape3GenGamma

import Mathlib.MeasureTheory.Measure.OpenPos
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Probability.Distributions.Gamma
import Mathlib.Probability.Moments.MGFAnalytic
import Mathlib.Analysis.Calculus.Deriv.Polynomial
import Mathlib.Analysis.Calculus.FDeriv.Pow

set_option linter.style.header false

/-! # Prentice generalized gamma in log observation coordinates -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GenGamma

noncomputable section

abbrev Parameter := EuclideanSpace ℝ (Fin 3)

def domain : Set Parameter := {p | 0 < p 1}

def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter where
  domain := domain
  isOpen_domain := isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1)
  truth := p
  truth_mem := hp

/-- The log density of the log observation. The Jacobian on the original
positive observation scale adds a term independent of the parameters. -/
def logDensity (y : ℝ) (p : Parameter) : ℝ :=
  UnivariateML.GenGammaTwoPoint.logDensity (p 0) (p 1) (p 2) y

theorem measurable_logDensity (p : Parameter) : Measurable (fun y ↦ logDensity y p) := by
  unfold logDensity UnivariateML.GenGammaTwoPoint.logDensity
  split <;> fun_prop

def law (p : Parameter) : Measure ℝ :=
  volume.withDensity (fun y ↦ ENNReal.ofReal (Real.exp (logDensity y p)))

theorem law_eq_gaussian {p : Parameter} (hp : p ∈ domain) (hq : p 2 = 0) :
    law p = gaussianReal (p 0) (Real.toNNReal ((p 1)^2)) := by
  have hs : 0 < p 1 := hp
  have hv : 0 < (p 1)^2 := sq_pos_of_pos hs
  rw [gaussianReal_of_var_ne_zero _ (by simpa using hv.ne')]
  unfold law gaussianPDF
  congr 1
  funext y
  congr 1
  rw [logDensity, UnivariateML.GenGammaTwoPoint.logDensity, ite_eq_left hq,
    gaussianPDFReal_def, Real.coe_toNNReal _ hv.le]
  have hπ : 0 < 2 * Real.pi := by positivity
  rw [show (-Real.log (p 1) - Real.log (2 * Real.pi) / 2 -
      ((y - p 0) / p 1)^2 / 2) =
      -Real.log (p 1 * Real.sqrt (2 * Real.pi)) - (y - p 0)^2 / (2 * (p 1)^2) by
    rw [Real.log_mul hs.ne' (Real.sqrt_pos.mpr hπ).ne', Real.log_sqrt hπ.le]
    field_simp
    ring,
    sub_eq_add_neg, Real.exp_add, Real.exp_neg, Real.exp_log (mul_pos hs (Real.sqrt_pos.mpr hπ)),
    Real.sqrt_mul hπ.le, Real.sqrt_sq hs.le]
  simp only [mul_comm (p 1) (Real.sqrt (2 * Real.pi)), neg_div]

private def gammaChart (p : Parameter) (y : ℝ) : ℝ :=
  (1 / (p 2)^2) * Real.exp ((p 2 / p 1) * (y - p 0))

private theorem gammaChart_deriv (p : Parameter) (y : ℝ) :
    HasDerivAt (gammaChart p) (gammaChart p y * (p 2 / p 1)) y := by
  have h := ((hasDerivAt_id y).sub_const (p 0)).const_mul (p 2 / p 1)
  unfold gammaChart
  simpa only [id, mul_one, mul_assoc] using h.exp.const_mul (1 / (p 2)^2)

private theorem gammaChart_injective {p : Parameter} (hp : p ∈ domain) (hq : p 2 ≠ 0) :
    Function.Injective (gammaChart p) := by
  have hs : p 1 ≠ 0 := (show 0 < p 1 from hp).ne'
  intro a b h
  have he := Real.exp_injective (mul_left_cancel₀ (one_div_ne_zero (pow_ne_zero 2 hq)) h)
  exact sub_left_inj.mp (mul_left_cancel₀ (div_ne_zero hq hs) he)

private theorem gammaChart_range {p : Parameter} (hp : p ∈ domain) (hq : p 2 ≠ 0) :
    range (gammaChart p) = Ioi 0 := by
  have hs : p 1 ≠ 0 := (show 0 < p 1 from hp).ne'
  let k := 1 / (p 2)^2
  have hk : 0 < k := one_div_pos.mpr (sq_pos_of_ne_zero hq)
  ext x
  constructor
  · rintro ⟨y, rfl⟩
    exact mul_pos hk (Real.exp_pos _)
  · intro hx
    refine ⟨p 0 + Real.log (x / k) / (p 2 / p 1), ?_⟩
    change k * Real.exp ((p 2 / p 1) * (p 0 + Real.log (x / k) / (p 2 / p 1) - p 0)) = x
    rw [show p 0 + Real.log (x / k) / (p 2 / p 1) - p 0 =
      Real.log (x / k) / (p 2 / p 1) by ring, mul_div_cancel₀ _ (div_ne_zero hq hs),
      Real.exp_log (div_pos hx hk), mul_div_cancel₀ _ hk.ne']

private theorem density_eq_gamma {p : Parameter} (hp : p ∈ domain) (hq : p 2 ≠ 0) (y : ℝ) :
    Real.exp (logDensity y p) =
      |gammaChart p y * (p 2 / p 1)| * gammaPDFReal (1 / (p 2)^2) 1 (gammaChart p y) := by
  have hs : 0 < p 1 := hp
  let k := 1 / (p 2)^2
  let w := p 2 / p 1 * (y - p 0)
  have hk : 0 < k := one_div_pos.mpr (sq_pos_of_ne_zero hq)
  have hx : 0 < k * Real.exp w := mul_pos hk (Real.exp_pos _)
  have hg : 0 < Real.Gamma k := Real.Gamma_pos_of_pos hk
  have hr : 0 < |p 2| / p 1 := div_pos (abs_pos.mpr hq) hs
  rw [logDensity, UnivariateML.GenGammaTwoPoint.logDensity, ite_eq_right hq]
  change Real.exp (Real.log (|p 2| / p 1) + (k * Real.log k - k - Real.log (Real.Gamma k)) -
    k * (Real.exp w - 1 - w)) =
    |(k * Real.exp w) * (p 2 / p 1)| * gammaPDFReal k 1 (k * Real.exp w)
  rw [gammaPDFReal, ite_eq_left hx.le, one_mul, Real.one_rpow, abs_mul, abs_of_pos hx, abs_div,
    abs_of_pos hs, Real.rpow_def_of_pos hx, Real.log_mul hk.ne' (Real.exp_ne_zero _), Real.log_exp]
  have he : Real.log (|p 2| / p 1) + (k * Real.log k - k - Real.log (Real.Gamma k)) -
      k * (Real.exp w - 1 - w) = Real.log (|p 2| / p 1) - Real.log (Real.Gamma k) +
      Real.log k + w + (Real.log k + w) * (k - 1) - k * Real.exp w := by ring
  rw [he, Real.exp_sub, Real.exp_add, Real.exp_add, Real.exp_add, Real.exp_sub,
    Real.exp_log hr, Real.exp_log hg, Real.exp_log hk, div_eq_mul_inv, ← Real.exp_neg]
  ring

private theorem lintegral_gammaChart {p : Parameter} (hp : p ∈ domain) (hq : p 2 ≠ 0)
    {a : ℝ} (ha : 0 < a) :
    (∫⁻ y : ℝ, ENNReal.ofReal (|gammaChart p y * (p 2 / p 1)| *
      gammaPDFReal a 1 (gammaChart p y))) = 1 := by
  have hc := lintegral_image_eq_lintegral_abs_deriv_mul (s := (univ : Set ℝ))
    MeasurableSet.univ (fun y _ ↦ (gammaChart_deriv p y).hasDerivWithinAt)
    (gammaChart_injective hp hq).injOn (gammaPDF a 1)
  rw [image_univ, gammaChart_range hp hq, Measure.restrict_univ] at hc
  simp_rw [ENNReal.ofReal_mul (abs_nonneg _)]
  change (∫⁻ y : ℝ, ENNReal.ofReal |gammaChart p y * (p 2 / p 1)| *
    gammaPDF a 1 (gammaChart p y)) = 1
  rw [← hc, ← lintegral_gammaPDF_eq_one ha one_pos, ← lintegral_indicator measurableSet_Ioi]
  apply lintegral_congr_ae
  filter_upwards [(volume : Measure ℝ).ae_ne 0] with y hy
  by_cases hy' : 0 < y
  · simp [hy']
  · simp [hy', gammaPDF, gammaPDFReal, show ¬ 0 ≤ y from fun hh ↦
      hy (le_antisymm (le_of_not_gt hy') hh)]

theorem law_isProbabilityMeasure {p : Parameter} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p) := by
  by_cases hq : p 2 = 0
  · rw [law_eq_gaussian hp hq]
    infer_instance
  constructor
  rw [law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ]
  simp_rw [density_eq_gamma hp hq]
  exact lintegral_gammaChart hp hq (one_div_pos.mpr (sq_pos_of_ne_zero hq))

private def standardized (p : Parameter) (y : ℝ) : ℝ := (y - p 0) / p 1

private def logGammaResidual (p : Parameter) (y : ℝ) : ℝ := (p 2 / p 1) * (y - p 0)

private theorem residual_eq (p : Parameter) (y : ℝ) :
    logGammaResidual p y = p 2 * standardized p y := by
  unfold logGammaResidual standardized
  ring

private theorem tilted_density {p : Parameter} (hp : p ∈ domain) (hq : p 2 ≠ 0)
    (t : ℝ) (ht : 0 < 1 / (p 2) ^ 2 + t) (y : ℝ) :
    Real.exp (logGammaResidual p y * t) * Real.exp (logDensity y p) =
      (Real.Gamma (1 / (p 2) ^ 2 + t) / (Real.Gamma (1 / (p 2)^2) *
        (1 / (p 2)^2) ^ t)) * (|gammaChart p y * (p 2 / p 1)| *
        gammaPDFReal (1 / (p 2) ^ 2 + t) 1 (gammaChart p y)) := by
  let k := 1 / (p 2)^2
  let w := logGammaResidual p y
  have hk : 0 < k := one_div_pos.mpr (sq_pos_of_ne_zero hq)
  have hx : 0 < gammaChart p y := mul_pos hk (Real.exp_pos _)
  have he : Real.exp (w * t) = (gammaChart p y) ^ t / k ^ t := by
    change Real.exp (w * t) = (k * Real.exp w) ^ t / k ^ t
    rw [Real.mul_rpow hk.le (Real.exp_pos _).le,
      mul_div_cancel_left₀ _ (Real.rpow_pos_of_pos hk t).ne',
      Real.rpow_def_of_pos (Real.exp_pos w), Real.log_exp, mul_comm]
  rw [density_eq_gamma hp hq]
  change Real.exp (w * t) * _ = _
  rw [he]
  simp only [gammaPDFReal, ite_eq_left hx.le, Real.one_rpow, one_div, one_mul]
  have hpow : (gammaChart p y) ^ (k + t - 1) =
      (gammaChart p y) ^ t * (gammaChart p y) ^ (k - 1) := by
    rw [show k + t - 1 = t + (k - 1) by ring, Real.rpow_add hx]
  rw [show (p 2 ^ 2)⁻¹ = k by simp [k], hpow]
  have hgt : Real.Gamma (k + t) ≠ 0 := (Real.Gamma_pos_of_pos ht).ne'
  field_simp [hgt, (Real.Gamma_pos_of_pos hk).ne',
    (Real.rpow_pos_of_pos hk t).ne']

private theorem lintegral_exp_residual {p : Parameter} (hp : p ∈ domain) (hq : p 2 ≠ 0)
    {t : ℝ} (ht : 0 < 1 / (p 2) ^ 2 + t) :
    (∫⁻ y, ENNReal.ofReal (Real.exp (t * logGammaResidual p y)) ∂law p) =
      ENNReal.ofReal (Real.Gamma (1 / (p 2) ^ 2 + t) /
        (Real.Gamma (1 / (p 2)^2) * (1 / (p 2)^2)^t)) := by
  rw [law, lintegral_withDensity_eq_lintegral_mul _ ((measurable_logDensity p).exp.ennreal_ofReal)
    (by unfold logGammaResidual; fun_prop)]
  change (∫⁻ y : ℝ, ENNReal.ofReal (Real.exp (logDensity y p)) *
    ENNReal.ofReal (Real.exp (t * logGammaResidual p y))) =
    ENNReal.ofReal (Real.Gamma (1 / (p 2) ^ 2 + t) /
      (Real.Gamma (1 / (p 2)^2) * (1 / (p 2)^2)^t))
  let k := 1 / (p 2)^2
  have hC : 0 ≤ Real.Gamma (k + t) / (Real.Gamma k * k^t) := by
    have hk : 0 < k := one_div_pos.mpr (sq_pos_of_ne_zero hq)
    exact div_nonneg (Real.Gamma_pos_of_pos ht).le
      (mul_pos (Real.Gamma_pos_of_pos hk) (Real.rpow_pos_of_pos hk t)).le
  calc
    _ = ∫⁻ y : ℝ, ENNReal.ofReal (Real.Gamma (k + t) / (Real.Gamma k * k^t)) *
        ENNReal.ofReal (|gammaChart p y * (p 2 / p 1)| *
          gammaPDFReal (k + t) 1 (gammaChart p y)) := by
      apply lintegral_congr
      intro y
      rw [mul_comm, ← ENNReal.ofReal_mul (Real.exp_pos _).le,
        mul_comm t, tilted_density hp hq t ht]
      exact ENNReal.ofReal_mul hC
    _ = _ := by
      rw [lintegral_const_mul' _ _ ENNReal.ofReal_ne_top, lintegral_gammaChart hp hq ht, mul_one]

private theorem integrable_exp_residual {p : Parameter} (hp : p ∈ domain) (hq : p 2 ≠ 0)
    {t : ℝ} (ht : 0 < 1 / (p 2) ^ 2 + t) :
    Integrable (fun y ↦ Real.exp (t * logGammaResidual p y)) (law p) :=
  (lintegral_ofReal_ne_top_iff_integrable (by unfold logGammaResidual; fun_prop)
    (Filter.Eventually.of_forall fun y ↦ (Real.exp_pos _).le)).mp
    (lintegral_exp_residual hp hq ht ▸ ENNReal.ofReal_ne_top)

private theorem mgf_residual {p : Parameter} (hp : p ∈ domain) (hq : p 2 ≠ 0)
    {t : ℝ} (ht : 0 < 1 / (p 2) ^ 2 + t) :
    mgf (logGammaResidual p) (law p) t = Real.Gamma (1 / (p 2) ^ 2 + t) /
      (Real.Gamma (1 / (p 2)^2) * (1 / (p 2)^2)^t) := by
  let k := 1 / (p 2)^2
  have hk : 0 < k := one_div_pos.mpr (sq_pos_of_ne_zero hq)
  have hC : 0 ≤ Real.Gamma (k + t) / (Real.Gamma k * k^t) :=
    div_nonneg (Real.Gamma_pos_of_pos ht).le
      (mul_pos (Real.Gamma_pos_of_pos hk) (Real.rpow_pos_of_pos hk t)).le
  unfold mgf
  have h := ofReal_integral_eq_lintegral_ofReal (integrable_exp_residual hp hq ht)
    (Filter.Eventually.of_forall fun y ↦ (Real.exp_pos _).le)
  rw [lintegral_exp_residual hp hq ht] at h
  exact (ENNReal.ofReal_eq_ofReal_iff (integral_nonneg fun _ ↦ (Real.exp_pos _).le) hC).mp h

/-- The log density at the mode for unit scale. -/
def peak (q : ℝ) : ℝ := UnivariateML.GenGammaTwoPoint.logDensity 0 1 q 0

private theorem peak_derivative {q : ℝ} (hq : q ≠ 0) :
    HasDerivAt peak (1 / q + 2 / q^3 *
      (deriv Real.Gamma (1 / q^2) / Real.Gamma (1 / q^2) - Real.log (1 / q^2))) q := by
  let k (u : ℝ) := 1 / u^2
  have hk : 0 < k q := one_div_pos.mpr (sq_pos_of_ne_zero hq)
  have hK : HasDerivAt k (-2 / q^3) q := by
    have h := ((hasDerivAt_id q).pow 2).inv (pow_ne_zero 2 hq)
    convert h using 1
    · funext u
      exact one_div _
    · change -2 / q ^ 3 = -(2 * q ^ 1 * 1) / (q ^ 2)^2
      field_simp
  have hG : HasDerivAt Real.Gamma (deriv Real.Gamma (k q)) (k q) := by
    have h := Real.hasDerivAt_Gamma_of_pos hk
    rw [h.deriv]
    exact h
  have h := ((Real.hasDerivAt_log hq).add ((hK.mul (hK.log hk.ne')).sub hK)).sub
    ((hG.comp q hK).log (Real.Gamma_pos_of_pos hk).ne')
  have he : peak =ᶠ[𝓝 q] fun u ↦ Real.log u + (k u * Real.log (k u) - k u) -
      Real.log (Real.Gamma (k u)) := by
    filter_upwards [isOpen_ne.mem_nhds hq] with u (hu : u ≠ 0)
    simp [peak, UnivariateML.GenGammaTwoPoint.logDensity, hu, k, Real.log_abs]
    ring
  refine (h.congr_of_eventuallyEq he).congr_deriv ?_
  change q⁻¹ + (-2 / q^3 * Real.log (k q) + k q * ((-2 / q^3) / k q) -
    (-2 / q^3)) - (deriv Real.Gamma (k q) * (-2 / q^3)) / Real.Gamma (k q) = _
  rw [← mul_div_assoc (k q), mul_div_cancel_left₀ _ hk.ne']
  change _ = 1 / q + 2 / q^3 * (deriv Real.Gamma (k q) / Real.Gamma (k q) - Real.log (k q))
  ring

/-- Score components in the order location, scale, signed shape. -/
def score (y : ℝ) (p : Parameter) : Parameter :=
  let z := (y - p 0) / p 1
  let q := p 2
  if q = 0 then
    WithLp.toLp 2 ![z / p 1, (z^2 - 1) / p 1, -z^3 / 6]
  else
    let e := Real.exp (q * z)
    WithLp.toLp 2 ![(e - 1) / (p 1 * q), (z * (e - 1) / q - 1) / p 1,
      deriv peak q + 2 * (e - 1 - q * z) / q^3 - z * (e - 1) / q^2]

theorem continuous_score (p : Parameter) : Continuous (fun y ↦ score y p) := by
  simp only [score]
  by_cases h : p 2 = 0 <;> simp only [h, ite_true, ite_false] <;>
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp <;> apply continuous_pi <;>
    intro i <;> fin_cases i <;> fun_prop

private theorem normal_standardize {p : Parameter} (hp : p ∈ domain) (hq : p 2 = 0) :
    (law p).map (standardized p) = gaussianReal 0 1 := by
  have hs : 0 < p 1 := hp
  rw [law_eq_gaussian hp hq, show standardized p =
    (fun x : ℝ ↦ x / p 1) ∘ (fun x : ℝ ↦ x - p 0) from rfl,
    ← Measure.map_map (by fun_prop) (by fun_prop),
    gaussianReal_map_sub_const, sub_self, gaussianReal_map_div_const, zero_div]
  congr 1
  ext
  simp [Real.coe_toNNReal _ (sq_nonneg (p 1)), div_self (pow_ne_zero 2 hs.ne')]

private theorem residual_interior {p : Parameter} (hp : p ∈ domain) (hq : p 2 ≠ 0)
    {t : ℝ} (ht : 0 < 1 / (p 2) ^ 2 + t) :
    t ∈ _root_.interior (integrableExpSet (logGammaResidual p) (law p)) := by
  apply interior_mono (s := {u | 0 < 1 / (p 2)^2 + u})
  · exact fun u hu ↦ integrable_exp_residual hp hq hu
  · have ho : IsOpen {u : ℝ | 0 < 1 / (p 2)^2 + u} :=
      isOpen_lt continuous_const (by fun_prop)
    exact ho.interior_eq.symm ▸ ht

theorem score_memLp {p : Parameter} (hp : p ∈ domain) (i : Fin 3) :
    MemLp (fun y ↦ score y p i) 2 (law p) := by
  let := law_isProbabilityMeasure hp
  let z := standardized p
  by_cases hq : p 2 = 0
  · have hpow (n : ℕ) : MemLp (fun y ↦ z y ^ n) 2 (law p) := by
      change MemLp ((fun y : ℝ ↦ y ^ n) ∘ z) 2 (law p)
      have hzmeas : AEMeasurable z (law p) := by unfold z standardized; fun_prop
      rw [← memLp_map_measure_iff (by fun_prop) hzmeas, normal_standardize hp hq]
      rw [memLp_two_iff_integrable_sq (by fun_prop)]
      simp_rw [← pow_mul]
      exact integrable_pow_of_mem_interior_integrableExpSet
        (X := id) (by simp : (0 : ℝ) ∈ _root_.interior (integrableExpSet id (gaussianReal 0 1))) _
    fin_cases i
    · simpa [score, hq, z, standardized, div_eq_mul_inv] using (hpow 1).mul_const (p 1)⁻¹
    · simpa [score, hq, z, standardized, div_eq_mul_inv] using
        ((hpow 2).sub (memLp_const 1)).mul_const (p 1)⁻¹
    · simpa [score, hq, z, standardized, div_eq_mul_inv, neg_mul] using
        ((hpow 3).neg.mul_const (6 : ℝ)⁻¹)
  let q := p 2
  let w := logGammaResidual p
  let e := fun y ↦ Real.exp (w y)
  have hk : 0 < 1 / q^2 := one_div_pos.mpr (sq_pos_of_ne_zero hq)
  have hw : MemLp w 2 (law p) :=
    memLp_of_mem_interior_integrableExpSet
      (residual_interior hp hq (by linarith : 0 < 1 / q^2 + 0)) 2
  have hz : MemLp z 2 (law p) := by
    convert hw.mul_const q⁻¹ using 1
    funext y
    dsimp only [w]
    rw [residual_eq]
    change z y = q * z y * q⁻¹
    field_simp [show q ≠ 0 from hq]
  have he : MemLp e 2 (law p) := by
    rw [memLp_two_iff_integrable_sq (by unfold e w logGammaResidual; fun_prop)]
    change Integrable (fun y ↦ Real.exp (w y) ^ 2) (law p)
    simp_rw [← Real.exp_nat_mul]
    norm_num only [Nat.cast_ofNat]
    exact integrable_exp_residual hp hq (by linarith : 0 < 1 / q^2 + 2)
  have hwe : MemLp (fun y ↦ w y * e y) 2 (law p) := by
    rw [memLp_two_iff_integrable_sq (by unfold e w logGammaResidual; fun_prop)]
    change Integrable (fun y ↦ (w y * Real.exp (w y)) ^ 2) (law p)
    simp_rw [mul_pow, ← Real.exp_nat_mul]
    norm_num only [Nat.cast_ofNat]
    exact integrable_pow_mul_exp_of_mem_interior_integrableExpSet
      (residual_interior hp hq (by linarith : 0 < 1 / q^2 + 2)) 2
  have hze : MemLp (fun y ↦ z y * e y) 2 (law p) := by
    convert hwe.mul_const q⁻¹ using 1
    funext y
    dsimp only [w]
    rw [residual_eq]
    change z y * e y = q * z y * e y * q⁻¹
    field_simp [show q ≠ 0 from hq]
  have hdiff : MemLp (fun y ↦ z y * (e y - 1)) 2 (law p) := by
    convert hze.sub hz using 1
    funext y
    change z y * (e y - 1) = z y * e y - z y
    ring
  have heq (y : ℝ) : Real.exp (p 2 * ((y - p 0) / p 1)) = e y :=
    congrArg Real.exp (residual_eq p y).symm
  have h0 (y : ℝ) : score y p 0 = (e y - 1) / (p 1 * q) := by
    simp [score, hq, heq, q]
  have h1 (y : ℝ) : score y p 1 = (z y * (e y - 1) / q - 1) / p 1 := by
    simp [score, hq, heq, q, z, standardized]
  have h2 (y : ℝ) : score y p 2 = deriv peak q + 2 * (e y - 1 - q * z y) / q^3 -
      z y * (e y - 1) / q^2 := by
    simp [score, hq, heq, q, z, standardized]
  fin_cases i
  · change MemLp (fun y ↦ score y p 0) 2 (law p)
    simpa only [h0, div_eq_mul_inv, Pi.sub_apply] using
      (he.sub (memLp_const 1)).mul_const ((p 1 * q)⁻¹)
  · change MemLp (fun y ↦ score y p 1) 2 (law p)
    simpa only [h1, div_eq_mul_inv, Pi.sub_apply] using
      ((hdiff.mul_const q⁻¹).sub (memLp_const 1)).mul_const (p 1)⁻¹
  · change MemLp (fun y ↦ score y p 2) 2 (law p)
    refine MemLp.ae_eq ?_ (MemLp.sub ((memLp_const (deriv peak q)).add
      (((he.sub (memLp_const 1)).sub (hz.const_mul q)).const_mul 2 |>.mul_const (q^3)⁻¹))
      (hdiff.mul_const (q^2)⁻¹))
    exact Filter.Eventually.of_forall fun y ↦ (h2 y).symm

private def normalMgfFactor : ℕ → Polynomial ℝ
  | 0 => 1
  | n + 1 => (normalMgfFactor n).derivative + Polynomial.X * normalMgfFactor n

private theorem gaussian_moment (n : ℕ) :
    (∫ y : ℝ, y^n ∂gaussianReal 0 1) = (normalMgfFactor n).eval 0 := by
  have hm : mgf id (gaussianReal 0 1) = fun t ↦ Real.exp (t^2 / 2) := by
    funext t
    simpa using mgf_gaussianReal (μ := 0) (v := 1) (X := id) (by simp) t
  have hiter (n : ℕ) : iteratedDeriv n (fun t : ℝ ↦ Real.exp (t^2 / 2)) =
      fun t ↦ (normalMgfFactor n).eval t * Real.exp (t^2 / 2) := by
    induction n with
    | zero => simp [normalMgfFactor]
    | succ n ih =>
      rw [iteratedDeriv_succ, ih]
      funext t
      have hd : HasDerivAt (fun u : ℝ ↦ Real.exp (u^2 / 2)) (t * Real.exp (t^2 / 2)) t := by
        convert (((hasDerivAt_id t).pow 2).div_const 2).exp using 1
        · rfl
        · change t * Real.exp (t^2 / 2) = Real.exp (t^2 / 2) * ((2 * t ^ 1 * 1) / 2)
          ring
      have h := ((normalMgfFactor n).hasDerivAt t).mul hd
      change HasDerivAt (fun t ↦ (normalMgfFactor n).eval t * Real.exp (t^2 / 2)) _ t at h
      rw [h.deriv]
      simp [normalMgfFactor]
      ring
  have h := iteratedDeriv_mgf_zero (X := id)
    (by simp : (0 : ℝ) ∈ _root_.interior (integrableExpSet id (gaussianReal 0 1))) n
  rw [hm, hiter] at h
  simpa [id] using h.symm

private theorem normal_moment {p : Parameter} (hp : p ∈ domain) (hq : p 2 = 0) (n : ℕ) :
    (∫ y, standardized p y ^ n ∂law p) = (normalMgfFactor n).eval 0 := by
  have hm : AEStronglyMeasurable (fun y : ℝ ↦ y ^ n)
      ((law p).map (standardized p)) := by fun_prop
  have hs : AEMeasurable (standardized p) (law p) := by unfold standardized; fun_prop
  rw [← integral_map hs hm, normal_standardize hp hq, gaussian_moment]

private theorem normal_power_integrable {p : Parameter} (hp : p ∈ domain) (hq : p 2 = 0)
    (n : ℕ) : Integrable (fun y ↦ standardized p y ^ n) (law p) := by
  have hm : AEStronglyMeasurable (fun y : ℝ ↦ y ^ n)
      ((law p).map (standardized p)) := by fun_prop
  have hs : AEMeasurable (standardized p) (law p) := by unfold standardized; fun_prop
  change Integrable ((fun y : ℝ ↦ y^n) ∘ standardized p) (law p)
  rw [← integrable_map_measure hm hs, normal_standardize hp hq]
  exact integrable_pow_of_mem_interior_integrableExpSet
    (X := id) (by simp : (0 : ℝ) ∈ _root_.interior (integrableExpSet id (gaussianReal 0 1))) n

private theorem normal_score_mean {p : Parameter} (hp : p ∈ domain) (hq : p 2 = 0)
    (i : Fin 3) : (∫ y, score y p i ∂law p) = 0 := by
  let := law_isProbabilityMeasure hp
  let z := standardized p
  fin_cases i
  · change (∫ y, score y p 0 ∂law p) = 0
    have he (y : ℝ) : score y p 0 = z y ^ 1 / p 1 := by simp [score, hq, z, standardized]
    rw [show (fun y ↦ score y p 0) = _ from funext he]
    simp only [div_eq_mul_inv, integral_mul_const]
    rw [show (∫ y, z y ^ 1 ∂law p) = _ from normal_moment hp hq 1]
    simp [normalMgfFactor]
  · change (∫ y, score y p 1 ∂law p) = 0
    have he (y : ℝ) : score y p 1 = (z y ^ 2 - 1) / p 1 := by simp [score, hq, z, standardized]
    rw [show (fun y ↦ score y p 1) = _ from funext he]
    simp only [div_eq_mul_inv, integral_mul_const]
    have hh := integral_sub (normal_power_integrable hp hq 2) (integrable_const (1 : ℝ))
    change (∫ y, z y ^ 2 - 1 ∂law p) =
      (∫ y, z y ^ 2 ∂law p) - (∫ _ : ℝ, (1 : ℝ) ∂law p) at hh
    rw [hh, show (∫ y, z y ^ 2 ∂law p) = _ from normal_moment hp hq 2]
    simp [normalMgfFactor]
  · change (∫ y, score y p 2 ∂law p) = 0
    have he (y : ℝ) : score y p 2 = -(z y ^ 3) / 6 := by simp [score, hq, z, standardized]
    rw [show (fun y ↦ score y p 2) = _ from funext he]
    simp only [div_eq_mul_inv, integral_mul_const, integral_neg]
    rw [show (∫ y, z y ^ 3 ∂law p) = _ from normal_moment hp hq 3]
    simp [normalMgfFactor]

private theorem signed_residual_means {p : Parameter} (hp : p ∈ domain) (hq : p 2 ≠ 0) :
    let k := 1 / (p 2)^2
    let w := logGammaResidual p
    (∫ y, Real.exp (w y) ∂law p) = 1 ∧
    (∫ y, w y ∂law p) = deriv Real.Gamma k / Real.Gamma k - Real.log k ∧
    (∫ y, w y * Real.exp (w y) ∂law p) = 1 / k + (∫ y, w y ∂law p) := by
  let := law_isProbabilityMeasure hp
  let k := 1 / (p 2)^2
  let w := logGammaResidual p
  let M := mgf w (law p)
  have hk : 0 < k := one_div_pos.mpr (sq_pos_of_ne_zero hq)
  have hG : 0 < Real.Gamma k := Real.Gamma_pos_of_pos hk
  have hM1 : M 1 = 1 := by
    rw [show M 1 = Real.Gamma (k + 1) / (Real.Gamma k * k ^ (1 : ℝ)) from
      mgf_residual hp hq (by linarith : 0 < k + 1)]
    rw [Real.Gamma_add_one hk.ne', Real.rpow_one, mul_comm k, div_self (mul_ne_zero hG.ne' hk.ne')]
  have h0 := hasDerivAt_mgf (residual_interior hp hq (by simpa using hk : 0 < k + 0))
  have h1 := hasDerivAt_mgf (residual_interior hp hq (by linarith : 0 < k + 1))
  have hderiv : HasDerivAt M (∫ y, w y ∂law p) 0 := by simpa [M, w] using h0
  have hderiv1 : HasDerivAt (fun t ↦ M (t + 1)) (∫ y, w y * Real.exp (w y) ∂law p) 0 := by
    have h := h1.comp_of_eq 0 ((hasDerivAt_id (0 : ℝ)).add_const 1) (by simp [id])
    simpa [M, w, id, Function.comp_def] using h
  have hr : (fun t ↦ M (t + 1)) =ᶠ[𝓝 0] (fun t ↦ ((k + t) / k) * M t) := by
    have ho : IsOpen {t : ℝ | 0 < k + t} := isOpen_lt continuous_const (by fun_prop)
    filter_upwards [ho.mem_nhds (show 0 < k + 0 by simpa using hk)] with t (ht : 0 < k + t)
    rw [show M (t + 1) = Real.Gamma (k + (t + 1)) / (Real.Gamma k * k^(t+1)) from
      mgf_residual hp hq (by linarith : 0 < k + (t + 1)),
      show M t = Real.Gamma (k + t) / (Real.Gamma k * k^t) from mgf_residual hp hq ht,
      ← add_assoc, Real.Gamma_add_one ht.ne', Real.rpow_add hk, Real.rpow_one]
    field_simp [(Real.rpow_pos_of_pos hk t).ne']
  have hD := (((hasDerivAt_id (0 : ℝ)).const_add k).div_const k).mul hderiv
  have hd := (hD.congr_of_eventuallyEq hr).unique hderiv1
  have hm0 : M 0 = 1 := by simp [M]
  have hh : (∫ y, w y * Real.exp (w y) ∂law p) = 1 / k + (∫ y, w y ∂law p) := by
    simpa [M, id, hm0, show mgf w (law p) 0 = 1 from hm0, hk.ne'] using hd.symm
  have hGamma : HasDerivAt Real.Gamma (deriv Real.Gamma k) k := by
    have h := Real.hasDerivAt_Gamma_of_pos hk
    rw [h.deriv]
    exact h
  have hgamma0 : HasDerivAt (fun t ↦ Real.Gamma (k + t)) (deriv Real.Gamma k) 0 := by
    have h := hGamma.comp_of_eq 0 ((hasDerivAt_id (0 : ℝ)).const_add k) (by simp [id])
    simpa [id, Function.comp_def] using h
  have hpow := ((hasDerivAt_id (0 : ℝ)).const_rpow hk).const_mul (Real.Gamma k)
  have he : M =ᶠ[𝓝 0] fun t ↦ Real.Gamma (k+t) / (Real.Gamma k * k^t) := by
    have ho : IsOpen {t : ℝ | 0 < k + t} := isOpen_lt continuous_const (by fun_prop)
    filter_upwards [ho.mem_nhds (show 0 < k + 0 by simpa using hk)] with t (ht : 0 < k + t)
    exact mgf_residual hp hq ht
  have hden : HasDerivAt (fun t : ℝ ↦ Real.Gamma k * k^t)
      (Real.Gamma k * Real.log k) 0 := by simpa [id] using hpow
  have hquot := hgamma0.div hden (by simpa using hG.ne')
  have hw := hderiv.unique (hquot.congr_of_eventuallyEq he)
  have hh0 : (∫ y, w y ∂law p) = deriv Real.Gamma k / Real.Gamma k - Real.log k := by
    rw [hw]
    simp only [add_zero, Real.rpow_zero, mul_one]
    field_simp
  exact ⟨by simpa [M, mgf] using hM1, hh0, hh⟩

private theorem signed_score_mean {p : Parameter} (hp : p ∈ domain) (hq : p 2 ≠ 0)
    (i : Fin 3) : (∫ y, score y p i ∂law p) = 0 := by
  let := law_isProbabilityMeasure hp
  let q := p 2
  let k := 1 / q^2
  let w := logGammaResidual p
  let e := fun y ↦ Real.exp (w y)
  let a := fun y ↦ e y - 1
  let b := fun y ↦ w y * e y - w y
  have hk : 0 < k := one_div_pos.mpr (sq_pos_of_ne_zero hq)
  have hr (y : ℝ) : standardized p y = w y / q := by
    dsimp only [w]
    rw [residual_eq, mul_comm, mul_div_cancel_right₀ _ hq]
  have heq (y : ℝ) : Real.exp (p 2 * standardized p y) = e y :=
    congrArg Real.exp (residual_eq p y).symm
  obtain ⟨he, hw, hwe⟩ := signed_residual_means hp hq
  have hIe : Integrable e (law p) := by
    simpa [e, w] using integrable_exp_residual hp hq (by linarith : 0 < k + 1)
  have hIw : Integrable w (law p) :=
    integrable_of_mem_interior_integrableExpSet
      (residual_interior hp hq (by simpa using hk : 0 < k + 0))
  have hIwe : Integrable (fun y ↦ w y * e y) (law p) := by
    simpa [e, w] using integrable_pow_mul_exp_of_mem_interior_integrableExpSet
      (residual_interior hp hq (by linarith : 0 < k + 1)) 1
  have hIa : Integrable a (law p) := hIe.sub (integrable_const _)
  have hIb : Integrable b (law p) := hIwe.sub hIw
  have ha : (∫ y, a y ∂law p) = 0 := by
    unfold a
    rw [integral_sub hIe (integrable_const _), he]
    simp
  have hb : (∫ y, b y ∂law p) = 1 / k := by
    unfold b
    rw [integral_sub hIwe hIw, hwe, add_sub_cancel_right]
  fin_cases i
  · change (∫ y, score y p 0 ∂law p) = 0
    have hh (y : ℝ) : score y p 0 = a y / (p 1 * q) := by
      simp [score, hq, a, q, ← heq, standardized]
    rw [show (fun y ↦ score y p 0) = _ from funext hh, integral_div, ha, zero_div]
  · change (∫ y, score y p 1 ∂law p) = 0
    have hh (y : ℝ) : score y p 1 = (b y / q^2 - 1) / p 1 := by
      simp only [score, hq, ite_false]
      change (standardized p y * (Real.exp (p 2 * standardized p y) - 1) / q - 1) / p 1 = _
      rw [heq, hr]
      unfold b
      ring
    rw [show (fun y ↦ score y p 1) = _ from funext hh, integral_div,
      integral_sub (hIb.div_const _) (integrable_const _), integral_div, hb]
    simp only [k, one_div_div, div_one, integral_const, probReal_univ, one_smul]
    rw [div_self (show q^2 ≠ 0 from pow_ne_zero 2 hq), sub_self, zero_div]
  · change (∫ y, score y p 2 ∂law p) = 0
    have hh (y : ℝ) : score y p 2 = deriv peak q + 2 * (a y - w y) / q^3 - b y / q^3 := by
      simp only [score, hq, ite_false]
      change deriv peak q + 2 * (Real.exp (p 2 * standardized p y) - 1 -
        q * standardized p y) / q^3 -
        standardized p y * (Real.exp (p 2 * standardized p y) - 1) / q^2 = _
      rw [heq, ← residual_eq, hr]
      unfold a b
      ring
    let f : ℝ → ℝ := fun y ↦ 2 * (a y - w y) / q^3
    let g : ℝ → ℝ := fun y ↦ b y / q^3
    have hIf : Integrable f (law p) := ((hIa.sub hIw).const_mul 2).div_const _
    have hIg : Integrable g (law p) := hIb.div_const _
    have hconst : Integrable (fun _ : ℝ ↦ deriv peak q) (law p) := integrable_const _
    have hIf' : Integrable (fun y ↦ deriv peak q + f y) (law p) := hconst.add hIf
    have hF : (∫ y, f y ∂law p) = 2 * (0 - (∫ y, w y ∂law p)) / q^3 := by
      unfold f
      rw [integral_div, integral_const_mul, integral_sub hIa hIw, ha]
    have hG : (∫ y, g y ∂law p) = (1 / k) / q^3 := by
      unfold g
      rw [integral_div, hb]
    have hh' : (fun y ↦ score y p 2) = fun y ↦ deriv peak q + f y - g y := funext hh
    rw [hh', integral_sub hIf' hIg, integral_add hconst hIf, hF, hG, hw]
    simp only [integral_const, probReal_univ, one_smul]
    rw [(peak_derivative hq).deriv]
    change 1 / q + 2 / q^3 * (deriv Real.Gamma k / Real.Gamma k - Real.log k) +
      2 * (0 - (deriv Real.Gamma k / Real.Gamma k - Real.log k)) / q^3 -
      (1 / k) / q^3 = 0
    dsimp only [k]
    simp only [one_div_div, div_one]
    field_simp [show q ≠ 0 from hq]
    ring

theorem score_mean {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    (∫ y, ⟪score y p, v⟫_ℝ ∂law p) = 0 := by
  let := law_isProbabilityMeasure hp
  have hm (i : Fin 3) : (∫ y, score y p i ∂law p) = 0 := by
    by_cases hq : p 2 = 0
    · exact normal_score_mean hp hq i
    · exact signed_score_mean hp hq i
  simp only [PiLp.inner_apply, Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((score_memLp hp i).integrable (by norm_num)).mul_const _)]
  simp [integral_mul_const, hm]

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

/-- At a nonzero signed shape the covariance is formed from the actual
Fréchet score in the dossier's coordinates. -/
theorem hasFDerivAt_logDensity_of_ne_zero {p : Parameter} (hp : p ∈ domain)
    (hq : p 2 ≠ 0) (y : ℝ) : HasFDerivAt (logDensity y) (innerSL ℝ (score y p)) p := by
  have hs : 0 < p 1 := hp
  let z (r : Parameter) : ℝ := (y - r 0) / r 1
  let w (r : Parameter) : ℝ := r 2 * z r
  have hμ := (pr 0).hasFDerivAt (x := p)
  have hσ := (pr 1).hasFDerivAt (x := p)
  have hQ := (pr 2).hasFDerivAt (x := p)
  have hsInv := (hasDerivAt_inv hs.ne').comp_hasFDerivAt p hσ
  have hz := ((hasFDerivAt_const y p).sub hμ).mul hsInv
  have hw := hQ.mul hz
  have hdefect := (hw.exp.sub_const 1).sub hw
  have hqInv := (hasDerivAt_inv (pow_ne_zero 2 hq)).comp_hasFDerivAt p (hQ.pow 2)
  have hloss := hdefect.mul hqInv
  have hpeak' := peak_derivative hq
  have hpeak : HasDerivAt peak (deriv peak (p 2)) (p 2) := hpeak'.deriv ▸ hpeak'
  have hpeak := hpeak.comp_hasFDerivAt p hQ
  have h := ((hσ.log hs.ne').neg.add hpeak).sub hloss
  have he : logDensity y =ᶠ[𝓝 p]
      (fun r ↦ -Real.log (r 1) + peak (r 2) -
        (Real.exp (w r) - 1 - w r) * ((r 2)^2)⁻¹) := by
    have U : IsOpen {r : Parameter | 0 < r 1} :=
      isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)
    have V : IsOpen {r : Parameter | r 2 ≠ 0} :=
      isOpen_ne_fun (PiLp.continuous_apply 2 _ 2) continuous_const
    filter_upwards [U.mem_nhds hs, V.mem_nhds hq] with r (hr : 0 < r 1) (hqr : r 2 ≠ 0)
    simp only [logDensity, UnivariateML.GenGammaTwoPoint.logDensity, peak, hqr, ite_false,
      div_one, mul_zero, sub_zero, Real.exp_zero, sub_self]
    rw [Real.log_div (abs_ne_zero.mpr hqr) hr.ne',
      show r 2 / r 1 * (y - r 0) = w r by dsimp [w, z]; ring]
    ring
  have h' := h.congr_of_eventuallyEq (he.trans (Filter.Eventually.of_forall fun r ↦ by
    simp [w, z, div_eq_mul_inv]))
  refine h'.congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [score, hq, PiLp.inner_apply, Fin.sum_univ_three]
  field_simp [hs.ne', hq]
  ring

/-- The closed form information at zero signed shape. -/
def normalInformation (σ : ℝ) : Matrix (Fin 3) (Fin 3) ℝ :=
  !![1 / σ^2, 0, -1 / (2 * σ); 0, 2 / σ^2, 0; -1 / (2 * σ), 0, 5 / 12]

theorem normalInformation_posDef {σ : ℝ} (hσ : 0 < σ) :
    (normalInformation σ).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_, ?_⟩
  · ext i j
    fin_cases i <;> fin_cases j <;> rfl
  · intro x hx
    have h : star x ⬝ᵥ (normalInformation σ *ᵥ x) =
        (x 0 / σ - x 2 / 2)^2 + 2 * (x 1 / σ)^2 + (x 2)^2 / 6 := by
      simp [normalInformation, Matrix.mulVec, dotProduct, Fin.sum_univ_three]
      field_simp
      ring
    rw [h]
    by_contra! hn
    have h2 : x 2 = 0 := by nlinarith [sq_nonneg (x 0 / σ - x 2 / 2), sq_nonneg (x 1 / σ)]
    rw [h2] at hn
    simp only [zero_div, sub_zero, zero_pow (by decide : 2 ≠ 0), add_zero] at hn
    have h0 : x 0 / σ = 0 := by nlinarith [sq_nonneg (x 1 / σ)]
    have h1 : x 1 / σ = 0 := by nlinarith [sq_nonneg (x 0 / σ)]
    apply hx
    ext i
    fin_cases i
    · exact (div_eq_zero_iff.mp h0).resolve_right hσ.ne'
    · exact (div_eq_zero_iff.mp h1).resolve_right hσ.ne'
    · exact h2

private theorem exp_affine_unique {q a b c d : ℝ} (hq : q ≠ 0)
    (h : ∀ z : ℝ, (a + b * z) * Real.exp (q * z) + (c + d * z) = 0) :
    a = 0 ∧ b = 0 ∧ c = 0 ∧ d = 0 := by
  have diff (A B C D z : ℝ) :
      HasDerivAt (fun u : ℝ ↦ (A + B * u) * Real.exp (q * u) + (C + D * u))
        ((B + q * A + q * B * z) * Real.exp (q * z) + D) z := by
    have h₁ := (hasDerivAt_id z).const_mul B |>.const_add A
    have h₂ := ((hasDerivAt_id z).const_mul q).exp
    have h₃ := (hasDerivAt_id z).const_mul D |>.const_add C
    convert (h₁.mul h₂).add h₃ using 1
    · rfl
    · simp [id]
      ring
  have h₁ (z : ℝ) : (b + q * a + q * b * z) * Real.exp (q * z) + d = 0 := by
    rw [← (diff a b c d z).deriv, show (fun u ↦
      (a + b * u) * Real.exp (q * u) + (c + d * u)) = (fun _ ↦ 0) from funext h]
    simp
  have h₂ (z : ℝ) : q * b + q * (b + q * a) + q * (q * b) * z = 0 := by
    suffices hh : (q * b + q * (b + q * a) + q * (q * b) * z) * Real.exp (q * z) = 0 by
      exact (mul_eq_zero.mp hh).resolve_right (Real.exp_ne_zero _)
    have hd := (diff (b + q * a) (q * b) d 0 z).deriv
    have he : (fun u : ℝ ↦ (b + q * a + q * b * u) * Real.exp (q * u) + (d + 0 * u)) =
        fun _ ↦ 0 := by funext u; simpa using h₁ u
    rw [he] at hd
    simpa using hd.symm
  have hb : b = 0 := by
    have hh : q * (q * b) = 0 := by linarith [h₂ 0, h₂ 1]
    exact (mul_eq_zero.mp ((mul_eq_zero.mp hh).resolve_left hq)).resolve_left hq
  have ha : a = 0 := by
    have hh : q * (q * a) = 0 := by simpa [hb] using h₂ 0
    exact (mul_eq_zero.mp ((mul_eq_zero.mp hh).resolve_left hq)).resolve_left hq
  have hc : c = 0 := by simpa [ha, hb] using h 0
  have hd : d = 0 := by simpa [ha, hb, hc] using h 1
  exact ⟨ha, hb, hc, hd⟩

/-- No nonzero linear combination of the displayed score coordinates is
constant on the log observation line. This includes the normal seam. -/
theorem score_projection_constant {p : Parameter} (hp : p ∈ domain)
    {v : Parameter} {c : ℝ} (h : ∀ y : ℝ, ⟪score y p, v⟫_ℝ = c) : v = 0 := by
  have hs : p 1 ≠ 0 := (show 0 < p 1 from hp).ne'
  have hz (z : ℝ) : (p 0 + p 1 * z - p 0) / p 1 = z := by
    field_simp
    ring
  suffices hv : v 0 = 0 ∧ v 1 = 0 ∧ v 2 = 0 by
    apply WithLp.ofLp_injective
    funext i
    fin_cases i
    · exact hv.1
    · exact hv.2.1
    · exact hv.2.2
  by_cases hq : p 2 = 0
  · have hh (z : ℝ) := h (p 0 + p 1 * z)
    simp only [score, hz, hq, ite_true, PiLp.inner_apply, Fin.sum_univ_three,
      Matrix.cons_val_zero, Matrix.cons_val_one, Matrix.cons_val_two,
      Matrix.head_cons, Matrix.tail_cons, Real.inner_apply] at hh
    have h₂ : v 2 = 0 := by
      linear_combination -(hh 2 - 3 * hh 1 - hh (-1) + 3 * hh 0)
    have h₀ : v 0 / p 1 = 0 := by
      linear_combination (hh 1 - hh (-1)) / 2 + h₂ / 6
    have h₁ : v 1 / p 1 = 0 := by
      linear_combination (hh 1 + hh (-1)) / 2 - hh 0
    exact ⟨(div_eq_zero_iff.mp h₀).resolve_right hs,
      (div_eq_zero_iff.mp h₁).resolve_right hs, h₂⟩
  · let q := p 2
    let s := p 1
    let a := v 0 / (s * q) + 2 * v 2 / q^3
    let b := v 1 / (s * q) - v 2 / q^2
    let d := -v 1 / (s * q) - v 2 / q^2
    have he (z : ℝ) :
        (a + b * z) * Real.exp (q * z) + (-a - v 1 / s + v 2 * deriv peak q - c + d * z) = 0 := by
      have hh := h (p 0 + p 1 * z)
      simp only [score, hz, hq, ite_false, PiLp.inner_apply, Fin.sum_univ_three,
        Matrix.cons_val_zero, Matrix.cons_val_one, Matrix.cons_val_two,
        Matrix.head_cons, Matrix.tail_cons, Real.inner_apply] at hh
      rw [← sub_eq_zero] at hh
      convert hh using 1
      dsimp [a, b, d, q, s]
      field_simp [hs, hq]
      ring
    obtain ⟨ha, hb, _, hd⟩ := exp_affine_unique hq he
    have h₂ : v 2 / q^2 = 0 := by dsimp [b, d] at hb hd; linear_combination -(hb + hd) / 2
    have h₂' : v 2 = 0 := (div_eq_zero_iff.mp h₂).resolve_right (pow_ne_zero _ hq)
    exact ⟨by simpa [a, h₂', hs, hq, q, s] using ha,
      by simpa [b, h₂', hs, hq, q, s] using hb, h₂'⟩

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

def information (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ cov[fun y ↦ score y p i, fun y ↦ score y p j; law p]

theorem score_projection_memLp {p : Parameter}
    (h : ∀ i : Fin 3, MemLp (fun y ↦ score y p i) 2 (law p)) (v : Parameter) :
    MemLp (fun y ↦ ⟪score y p, v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (h i).mul_const (v i)

theorem score_variance {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    Var[fun y ↦ ⟪score y p, v⟫_ℝ; law p] = ⟪op (information p) v, v⟫_ℝ := by
  let := law_isProbabilityMeasure hp
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp h v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {p : Parameter} (hp : p ∈ domain) :
    (information p).PosDef := by
  let := law_isProbabilityMeasure hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_, ?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply, information, covariance_comm]
  intro x hx
  let v : Parameter := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪score y p, v⟫_ℝ; law p] by
    rw [score_variance hp, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp (score_memLp hp) v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := by
    apply withDensity_absolutelyContinuous'
      (measurable_logDensity p |>.exp.ennreal_ofReal.aemeasurable)
    exact Filter.Eventually.of_forall fun y ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    ((continuous_score p).inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (score_projection_constant hp (congrFun he)))

theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun y ↦ score y p) (information p) :=
  ⟨information_posDef hp, (continuous_score p).measurable,
    score_projection_memLp (score_memLp hp), score_mean hp, score_variance hp⟩

theorem information_at_zero {p : Parameter} (hp : p ∈ domain) (hq : p 2 = 0) :
    information p = normalInformation (p 1) := by
  let := law_isProbabilityMeasure hp
  let z := standardized p
  let s := p 1
  have he₀ (y : ℝ) : score y p 0 = z y / s := by simp [score, hq, z, s, standardized]
  have he₁ (y : ℝ) : score y p 1 = (z y ^ 2 - 1) / s := by
    simp [score, hq, z, s, standardized]
  have he₂ (y : ℝ) : score y p 2 = -(z y ^ 3) / 6 := by simp [score, hq, z, standardized]
  have hm (n : ℕ) : (∫ y, z y ^ n ∂law p) = (normalMgfFactor n).eval 0 := normal_moment hp hq n
  have hI (n : ℕ) : Integrable (fun y ↦ z y ^ n) (law p) := normal_power_integrable hp hq n
  have hdiff (n m : ℕ) :
      (∫ y, z y ^ n - z y ^ m ∂law p) = (normalMgfFactor n).eval 0 -
        (normalMgfFactor m).eval 0 := by
    have h := integral_sub (hI n) (hI m)
    change (∫ y, z y ^ n - z y ^ m ∂law p) =
      (∫ y, z y ^ n ∂law p) - (∫ y, z y ^ m ∂law p) at h
    rw [h, hm, hm]
  have hpoly :
      (∫ y, z y ^ 4 - 2 * z y ^ 2 + z y ^ 0 ∂law p) = 2 := by
    have hI' := (hI 4).sub ((hI 2).const_mul 2)
    have h := integral_add hI' (hI 0)
    change (∫ y, z y ^ 4 - 2 * z y ^ 2 + z y ^ 0 ∂law p) =
      (∫ y, z y ^ 4 - 2 * z y ^ 2 ∂law p) + (∫ y, z y ^ 0 ∂law p) at h
    have hsub := integral_sub (hI 4) ((hI 2).const_mul 2)
    change (∫ y, z y ^ 4 - 2 * z y ^ 2 ∂law p) = _ at hsub
    rw [h, hsub]
    simp only [integral_const_mul, hm]
    norm_num [normalMgfFactor]
  ext i j
  simp only [information, covariance_eq_sub (score_memLp hp i) (score_memLp hp j),
    normal_score_mean hp hq, mul_zero, sub_zero]
  fin_cases i <;> fin_cases j
  · change (∫ y, score y p 0 * score y p 0 ∂law p) = 1 / s^2
    rw [integral_congr_ae (Filter.Eventually.of_forall (fun y ↦ show
      score y p 0 * score y p 0 = z y ^ 2 * (1 / s^2) by rw [he₀]; ring))]
    rw [integral_mul_const, hm]
    simp [normalMgfFactor]
  · change (∫ y, score y p 0 * score y p 1 ∂law p) = 0
    rw [integral_congr_ae (Filter.Eventually.of_forall (fun y ↦ show
      score y p 0 * score y p 1 = (z y ^ 3 - z y ^ 1) * (1 / s^2) by
        rw [he₀, he₁]; ring))]
    rw [integral_mul_const, hdiff]
    simp [normalMgfFactor]
  · change (∫ y, score y p 0 * score y p 2 ∂law p) = -1 / (2 * s)
    rw [integral_congr_ae (Filter.Eventually.of_forall (fun y ↦ show
      score y p 0 * score y p 2 = z y ^ 4 * (-1 / (6 * s)) by rw [he₀, he₂]; ring))]
    rw [integral_mul_const, hm]
    norm_num [normalMgfFactor]
    ring
  · change (∫ y, score y p 1 * score y p 0 ∂law p) = 0
    rw [integral_congr_ae (Filter.Eventually.of_forall (fun y ↦ show
      score y p 1 * score y p 0 = (z y ^ 3 - z y ^ 1) * (1 / s^2) by
        rw [he₀, he₁]; ring))]
    rw [integral_mul_const, hdiff]
    simp [normalMgfFactor]
  · change (∫ y, score y p 1 * score y p 1 ∂law p) = 2 / s^2
    rw [integral_congr_ae (Filter.Eventually.of_forall (fun y ↦ show
      score y p 1 * score y p 1 =
        (z y ^ 4 - 2 * z y ^ 2 + z y ^ 0) * (1 / s^2) by rw [he₁]; ring))]
    rw [integral_mul_const, hpoly]
    ring
  · change (∫ y, score y p 1 * score y p 2 ∂law p) = 0
    rw [integral_congr_ae (Filter.Eventually.of_forall (fun y ↦ show
      score y p 1 * score y p 2 = (z y ^ 5 - z y ^ 3) * (-1 / (6 * s)) by
        rw [he₁, he₂]; ring))]
    rw [integral_mul_const, hdiff]
    simp [normalMgfFactor]
  · change (∫ y, score y p 2 * score y p 0 ∂law p) = -1 / (2 * s)
    rw [integral_congr_ae (Filter.Eventually.of_forall (fun y ↦ show
      score y p 2 * score y p 0 = z y ^ 4 * (-1 / (6 * s)) by rw [he₀, he₂]; ring))]
    rw [integral_mul_const, hm]
    norm_num [normalMgfFactor]
    ring
  · change (∫ y, score y p 2 * score y p 1 ∂law p) = 0
    rw [integral_congr_ae (Filter.Eventually.of_forall (fun y ↦ show
      score y p 2 * score y p 1 = (z y ^ 5 - z y ^ 3) * (-1 / (6 * s)) by
        rw [he₁, he₂]; ring))]
    rw [integral_mul_const, hdiff]
    simp [normalMgfFactor]
  · change (∫ y, score y p 2 * score y p 2 ∂law p) = 5 / 12
    rw [integral_congr_ae (Filter.Eventually.of_forall (fun y ↦ show
      score y p 2 * score y p 2 = z y ^ 6 * (1 / 36) by rw [he₂]; ring))]
    rw [integral_mul_const, hm]
    norm_num [normalMgfFactor]

private def observationScore (p : Parameter) (y : ℝ) : ℝ :=
  if p 2 = 0 then -(y - p 0) / (p 1)^2
  else (1 - Real.exp (logGammaResidual p y)) / (p 1 * p 2)

private theorem observationScore_eq_deriv {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    HasDerivAt (fun y ↦ logDensity y p) (observationScore p y) y := by
  have hs : p 1 ≠ 0 := (show 0 < p 1 from hp).ne'
  have hy := (hasDerivAt_id y).sub_const (p 0)
  by_cases hq : p 2 = 0
  · simp only [logDensity, UnivariateML.GenGammaTwoPoint.logDensity, observationScore, hq, ite_true]
    have h := ((((hy.div_const (p 1)).pow 2).div_const 2).const_sub
      (-Real.log (p 1) - Real.log (2 * Real.pi) / 2))
    refine h.congr_deriv ?_
    change -(2 * ((y - p 0) / p 1) ^ 1 * ((1 : ℝ) / p 1) / 2) = _
    field_simp
  · simp only [logDensity, UnivariateML.GenGammaTwoPoint.logDensity,
      observationScore, hq, ite_false]
    let k := 1 / (p 2)^2
    let w := logGammaResidual p
    have hw : HasDerivAt w (p 2 / p 1) y := by
      unfold w logGammaResidual
      simpa only [id, mul_one] using hy.const_mul (p 2 / p 1)
    have h := ((hw.exp.sub_const 1).sub hw).const_mul k |>.const_sub
      (Real.log (|p 2| / p 1) + (k * Real.log k - k - Real.log (Real.Gamma k)))
    refine h.congr_deriv ?_
    change -(k * (Real.exp (w y) * (p 2 / p 1) - p 2 / p 1)) = _
    dsimp [k]
    field_simp
    ring

private theorem observationScore_deriv {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    HasDerivAt (observationScore p)
      (-(Real.exp (logGammaResidual p y)) / (p 1)^2) y := by
  have hs : p 1 ≠ 0 := (show 0 < p 1 from hp).ne'
  have hy := (hasDerivAt_id y).sub_const (p 0)
  by_cases hq : p 2 = 0
  · rw [show observationScore p = fun u ↦ -(u - p 0) / (p 1)^2 by
      funext u; simp [observationScore, hq]]
    simp only [logGammaResidual, hq, zero_div, zero_mul, Real.exp_zero]
    simpa only [id, Pi.neg_apply] using hy.neg.div_const ((p 1)^2)
  · rw [show observationScore p = fun u ↦ (1 - Real.exp (logGammaResidual p u)) /
        (p 1 * p 2) by funext u; simp [observationScore, hq]]
    have hw : HasDerivAt (logGammaResidual p) (p 2 / p 1) y := by
      unfold logGammaResidual
      simpa only [id, mul_one] using hy.const_mul (p 2 / p 1)
    refine ((hw.exp.const_sub 1).div_const (p 1 * p 2)).congr_deriv ?_
    field_simp

/-- Equality of the log densities as functions of the observation identifies
all three coefficients, including when one of the shapes is zero. -/
theorem logDensity_identifiable {p p' : Parameter} (hp : p ∈ domain) (hp' : p' ∈ domain)
    (h : (fun y ↦ logDensity y p) = (fun y ↦ logDensity y p')) : p = p' := by
  have hs : 0 < p 1 := hp
  have hs' : 0 < p' 1 := hp'
  have h₁ : observationScore p = observationScore p' := by
    funext y
    rw [← (observationScore_eq_deriv hp y).deriv, ← (observationScore_eq_deriv hp' y).deriv, h]
  have h₂ (y : ℝ) : Real.exp (logGammaResidual p y) / (p 1)^2 =
      Real.exp (logGammaResidual p' y) / (p' 1)^2 := by
    have hh := (observationScore_deriv hp y).deriv.symm.trans
      ((congrArg (fun f ↦ deriv f y) h₁).trans (observationScore_deriv hp' y).deriv)
    simpa only [neg_div, neg_inj] using hh
  have hlog (y : ℝ) : logGammaResidual p y - Real.log ((p 1)^2) =
      logGammaResidual p' y - Real.log ((p' 1)^2) := by
    have hh := congrArg Real.log (h₂ y)
    simpa only [Real.log_div (Real.exp_ne_zero _) (pow_ne_zero 2 hs.ne'),
      Real.log_div (Real.exp_ne_zero _) (pow_ne_zero 2 hs'.ne'), Real.log_exp] using hh
  have hrate : p 2 / p 1 = p' 2 / p' 1 := by
    have hzero := hlog 0
    have hone := hlog 1
    unfold logGammaResidual at hzero hone
    linear_combination hone - hzero
  suffices hscales : p 1 = p' 1 ∧ p 0 = p' 0 by
    apply WithLp.ofLp_injective
    funext i
    fin_cases i
    · exact hscales.2
    · exact hscales.1
    · rw [← hscales.1] at hrate
      exact (div_left_inj₀ hs.ne').mp hrate
  by_cases hq : p 2 = 0
  · have hq' : p' 2 = 0 := by
      rw [hq, zero_div, eq_comm] at hrate
      exact (div_eq_zero_iff.mp hrate).resolve_right hs'.ne'
    have hs'': p 1 = p' 1 := by
      have hh := h₂ 0
      simp only [logGammaResidual, hq, hq', zero_div, zero_mul, Real.exp_zero] at hh
      have he := inv_injective (by simpa only [one_div] using hh)
      nlinarith
    have he := congrFun h₁ 0
    simp only [observationScore, hq, hq', ite_true, zero_sub, neg_neg, ← hs''] at he
    exact ⟨hs'', (div_left_inj₀ (pow_ne_zero 2 hs.ne')).mp he⟩
  · have hq' : p' 2 ≠ 0 := by
      intro hz
      rw [hz, zero_div] at hrate
      exact (div_ne_zero hq hs.ne') hrate
    have hden : p 1 * p 2 = p' 1 * p' 2 := by
      have hc (r : Parameter) (hr : 0 < r 1) (hqr : r 2 ≠ 0) :
          observationScore r 0 + (Real.exp (logGammaResidual r 0) / (r 1)^2) / (r 2 / r 1) =
            1 / (r 1 * r 2) := by
        rw [observationScore, ite_eq_right hqr]
        field_simp [hr.ne']
        ring
      have hL := hc p hs hq
      have hR := hc p' hs' hq'
      rw [congrFun h₁ 0, h₂ 0, hrate, hR] at hL
      exact (inv_injective (by simpa only [one_div] using hL)).symm
    have hsq : (p 1)^2 = (p' 1)^2 := by
      have hd (r : Parameter) (hr : r 1 ≠ 0) (hqr : r 2 ≠ 0) :
          (r 1 * r 2) / (r 2 / r 1) = (r 1)^2 := by
        field_simp
      rw [← hd p hs.ne' hq, ← hd p' hs'.ne' hq', hden, hrate]
    have hss : p 1 = p' 1 := by nlinarith
    have ha : p 0 = p' 0 := by
      have he := hlog 0
      change (p 2 / p 1) * (0 - p 0) - Real.log ((p 1)^2) =
        (p' 2 / p' 1) * (0 - p' 0) - Real.log ((p' 1)^2) at he
      rw [hrate, hss, sub_left_inj, zero_sub, zero_sub] at he
      exact neg_injective (mul_left_cancel₀ (div_ne_zero hq' hs'.ne') he)
    exact ⟨hss, ha⟩

theorem continuousOn_logDensity (y : ℝ) : ContinuousOn (logDensity y) domain := by
  let coords (p : Parameter) : ℝ × ℝ × ℝ := (p 0, p 1, p 2)
  have hc : Continuous coords := by
    unfold coords
    exact (PiLp.continuous_apply 2 _ 0).prodMk
      ((PiLp.continuous_apply 2 _ 1).prodMk (PiLp.continuous_apply 2 _ 2))
  have hm : MapsTo coords domain UnivariateML.GenGammaTwoPoint.domain := fun _ hp ↦ hp
  have h := (UnivariateML.Shape3GenGamma.likelihood_continuous
    (fun _ : Fin 1 ↦ Real.exp y)).comp hc.continuousOn hm
  refine (h.add (continuousOn_const (c := y))).congr ?_
  intro p _
  simp [logDensity, coords, UnivariateML.GenGammaTwoPoint.sampleLogLik, Real.log_exp,
    Function.comp_def]

theorem integrable_logDensity_truth {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun y ↦ logDensity y p) (law p) := by
  let := law_isProbabilityMeasure hp
  by_cases hq : p 2 = 0
  · have h := (integrable_const (-Real.log (p 1) - Real.log (2 * Real.pi) / 2)).sub
      ((normal_power_integrable hp hq 2).div_const (2 : ℝ))
    refine h.congr (Filter.Eventually.of_forall fun y ↦ ?_)
    simp [logDensity, UnivariateML.GenGammaTwoPoint.logDensity, hq, standardized]
  · let k := 1 / (p 2)^2
    let w := logGammaResidual p
    have hk : 0 < k := one_div_pos.mpr (sq_pos_of_ne_zero hq)
    have hE : Integrable (fun y ↦ Real.exp (w y)) (law p) := by
      simpa [w] using integrable_exp_residual hp hq (by linarith : 0 < k + 1)
    have hw : Integrable w (law p) :=
      integrable_of_mem_interior_integrableExpSet
        (residual_interior hp hq (by simpa using hk : 0 < k + 0))
    have hD : Integrable (fun y ↦ k * (Real.exp (w y) - 1 - w y)) (law p) :=
      ((hE.sub (integrable_const _)).sub hw).const_mul _
    have h := (integrable_const (Real.log (|p 2| / p 1) +
      (k * Real.log k - k - Real.log (Real.Gamma k)))).sub hD
    refine h.congr (Filter.Eventually.of_forall fun y ↦ ?_)
    simp [logDensity, UnivariateML.GenGammaTwoPoint.logDensity, hq, k, w, logGammaResidual]

theorem integrable_block_truth {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    Integrable (fun y ↦ finLogLikelihood logDensity y p) (Measure.pi fun _ : Fin k ↦ law p) := by
  let := law_isProbabilityMeasure hp
  unfold finLogLikelihood
  exact integrable_finsetSum _ fun i _ ↦
    (measurePreserving_eval (fun _ : Fin k ↦ law p) i).integrable_comp_of_integrable
      (integrable_logDensity_truth hp)

/-- The scale direction uses `σ * (1 + |Q|)` so finite nonzero scales
remain distinguishable at the power and Pareto faces. -/
def compactify (p : Parameter) : Fin 3 → EReal :=
  fun i ↦ ↑((![p 0, p 1 * (1 + |p 2|), p 2] : Fin 3 → ℝ) i)

private theorem compactify_nhds (p : Parameter) {ε : ℝ} (hε : 0 < ε) :
    ∃ U : Set (Fin 3 → EReal), IsOpen U ∧ compactify p ∈ U ∧
      domain ∩ compactify ⁻¹' U ⊆ Metric.ball p ε := by
  let K : Set (Fin 3 → EReal) := Set.pi univ (fun _ : Fin 3 ↦ Ioo ⊥ ⊤)
  have hK : IsOpen K := by
    exact isOpen_set_pi finite_univ fun _ _ ↦ isOpen_Ioo
  let recover (x : Fin 3 → EReal) : Parameter :=
    WithLp.toLp 2 ![(x 0).toReal, (x 1).toReal / (1 + |(x 2).toReal|), (x 2).toReal]
  have hrecover (x : Parameter) : recover (compactify x) = x := by
    apply WithLp.ofLp_injective
    funext i
    fin_cases i
    · simp [recover, compactify]
    · change (((x 1 * (1 + |x 2|) : ℝ) : EReal).toReal /
          (1 + |((x 2 : ℝ) : EReal).toReal|)) = x 1
      rw [EReal.toReal_coe, EReal.toReal_coe, mul_div_cancel_right₀ _ (by positivity)]
    · simp [recover, compactify]
  have hpK : compactify p ∈ K := by
    intro i _
    exact ⟨EReal.bot_lt_coe _, EReal.coe_lt_top _⟩
  have hco (i : Fin 3) : ContinuousOn (fun x : Fin 3 → EReal ↦ (x i).toReal) K :=
    EReal.continuousOn_toReal.comp (continuous_apply i).continuousOn (fun x hx ↦ by
      have ht := hx i (mem_univ i)
      simp [ht.1.ne', ht.2.ne])
  have hrec : ContinuousOn recover K := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
    apply continuousOn_pi.mpr
    intro i
    fin_cases i
    · exact hco 0
    · exact (hco 1).div (continuousOn_const.add (hco 2).abs) (fun _ _ ↦ by positivity)
    · exact hco 2
  refine ⟨K ∩ recover ⁻¹' Metric.ball p ε,
    hrec.isOpen_inter_preimage hK Metric.isOpen_ball, ⟨hpK, ?_⟩, ?_⟩
  · change recover (compactify p) ∈ Metric.ball p ε
    rw [hrecover]
    exact Metric.mem_ball_self hε
  · intro x hx
    have hb : recover (compactify x) ∈ Metric.ball p ε := hx.2.2
    simpa only [hrecover] using hb

/-- The consistency implication once the family-specific block envelopes
and strict population gaps have been supplied. -/
theorem consistent_of_blockWald {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain) {k : ℕ} (hk : 0 < k)
    (hW : BlockWaldCondition (law p) k compactify domain p logDensity)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) : Consistent P m.estimate p := by
  let := law_isProbabilityMeasure hp
  exact hW.consistent hk (fun _ ↦ compactify_nhds p) hp continuousOn_logDensity sample m hmax

/-- The local Gaussian implication for any measurable sequence maximizing
with probability tending to one. The remaining family-specific hypotheses
are stated explicitly. -/
theorem mle_limit_of_blockWald_local {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain) {k : ℕ} (hk : 0 < k)
    (hW : BlockWaldCondition (law p) k compactify domain p logDensity)
    {H : ℝ → Parameter → Parameter →L[ℝ] Parameter}
    (hlocal : LocalLikelihood (ν := law p) (interior p hp) logDensity score H)
    (hmean : (∫ y, H y p ∂law p) = -op (information p))
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let := law_isProbabilityMeasure hp
  have hcons := consistent_of_blockWald hp hk hW sample m hmax
  exact ⟨hcons, (hlocal.efficient (sample := sample) m (information_posDef hp) hmean
    (continuous_score p).measurable (score_projection_memLp (score_memLp hp)) (score_mean hp)
    (score_variance hp) hcons hmax.tendsto_failure_isMaxOn).2⟩

end

end Asymptotics.GenGamma
