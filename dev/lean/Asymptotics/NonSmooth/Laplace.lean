module

public import Asymptotics.LocScale.Moments
public import Asymptotics.NonSmooth.Likelihood
public import UnivariateML.Family.Laplace
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.SpecialFunctions.Gamma.Basic
public import Mathlib.MeasureTheory.Measure.Lebesgue.Integral
import Mathlib.Analysis.Calculus.Deriv.Abs
import Mathlib.Analysis.Calculus.Taylor
public import Mathlib.Probability.Distributions.Gaussian.Real
import Mathlib.Probability.CentralLimitTheorem
import Mathlib.Analysis.SpecialFunctions.ExpDeriv
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus

set_option linter.style.header false

/-! # Laplace location and scale -/

public section

open Set MeasureTheory Real

namespace Asymptotics.NonSmooth

/-- A subgradient of absolute value, with the symmetric choice at zero. -/
@[expose] noncomputable def absSlope (z : ℝ) : ℝ :=
  if 0 < z then 1 else if z < 0 then -1 else 0

/-- The error left after the linear term for a translation of the kink. -/
@[expose] noncomputable def kink (z d : ℝ) : ℝ := |z + d| - |z| - d * absSlope z

theorem abs_absSlope_le_one (z : ℝ) : |absSlope z| ≤ 1 := by
  unfold absSlope
  split <;> try simp
  split <;> norm_num

theorem kink_nonneg (z d : ℝ) : 0 ≤ kink z d := by
  unfold kink absSlope
  split_ifs with hp hn
  · rw [abs_of_pos hp, mul_one]
    linarith [le_abs_self (z + d)]
  · rw [abs_of_neg hn, mul_neg_one]
    linarith [neg_le_abs (z + d)]
  · have hz : z = 0 := le_antisymm (le_of_not_gt hp) (le_of_not_gt hn)
    simp [hz]

theorem kink_le (z d : ℝ) : kink z d ≤ 2 * |d| := by
  have h := (neg_abs_le (d * absSlope z)).trans' (neg_le_neg
    (show |d * absSlope z| ≤ |d| by
      rw [abs_mul]
      simpa using mul_le_mul_of_nonneg_left (abs_absSlope_le_one z) (abs_nonneg d)))
  unfold kink
  linarith [abs_add_le z d]

/-- Away from the crossing strip the local loss is affine. -/
theorem kink_eq_zero_of_abs_lt {z d : ℝ} (h : |d| < |z|) : kink z d = 0 := by
  unfold kink absSlope
  split_ifs with hp hn
  · rw [abs_of_pos hp] at h ⊢
    rw [abs_of_pos (by linarith [neg_abs_le d] : 0 < z + d)]
    ring
  · rw [abs_of_neg hn] at h ⊢
    rw [abs_of_neg (by linarith [le_abs_self d] : z + d < 0)]
    ring
  · have hz : z = 0 := le_antisymm (le_of_not_gt hp) (le_of_not_gt hn)
    rw [hz, abs_zero] at h
    exact (not_lt_of_ge (abs_nonneg d) h).elim

/-- Positive dilation preserves the sign and factors out of the crossing error. -/
theorem abs_affine_remainder {c : ℝ} (hc : 0 < c) (z v : ℝ) :
    |c * z + v| - |z| - ((c - 1) * z + v) * absSlope z =
      c * kink z (v / c) := by
  have hz : z * absSlope z = |z| := by
    unfold absSlope
    split_ifs with hp hn
    · simp [abs_of_pos hp]
    · simp [abs_of_neg hn]
    · have he : z = 0 := le_antisymm (le_of_not_gt hp) (le_of_not_gt hn)
      simp [he]
  rw [kink, mul_sub, mul_sub, ← abs_of_pos hc, ← abs_mul, abs_of_pos hc]
  have he : c * (z + v / c) = c * z + v := by field_simp
  rw [he]
  have hv : c * (v / c) = v := by field_simp
  linear_combination (1 - c) * hz + absSlope z * hv

theorem kink_reflect (z d : ℝ) : kink (-z) (-d) = kink z d := by
  have hs : absSlope (-z) = -absSlope z := by
    unfold absSlope
    rcases lt_trichotomy z 0 with hz | rfl | hz
    · simp [hz, neg_pos.mpr hz, not_lt_of_ge hz.le]
    · simp
    · simp [hz, neg_neg_of_pos hz, not_lt_of_ge (neg_nonpos.mpr hz.le)]
  unfold kink
  rw [← neg_add, abs_neg, abs_neg, hs, neg_mul_neg]

private theorem kink_neg_eq_indicator {r : ℝ} (hr : 0 ≤ r) {z : ℝ} (hz : z ≠ 0) :
    kink z (-r) = (Ioc 0 r).indicator (fun z ↦ 2 * (r - z)) z := by
  rcases lt_or_gt_of_ne hz with hn | hp
  · rw [indicator_of_notMem (show z ∉ Ioc 0 r from fun h ↦ (not_lt_of_ge hn.le) h.1)]
    simp [kink, absSlope, hn, not_lt_of_ge hn.le,
      abs_of_neg hn, abs_of_neg (show z + -r < 0 by linarith)]
  · by_cases hzr : z ≤ r
    · rw [indicator_of_mem (show z ∈ Ioc 0 r from ⟨hp, hzr⟩)]
      simp [kink, absSlope, hp, abs_of_pos hp, abs_of_nonpos (show z + -r ≤ 0 by linarith)]
      ring
    · rw [indicator_of_notMem (show z ∉ Ioc 0 r from fun h ↦ hzr h.2)]
      simp [kink, absSlope, hp, abs_of_pos hp, abs_of_pos (show 0 < z + -r by linarith)]

private theorem integral_kink_neg {r : ℝ} (hr : 0 ≤ r) :
    (∫ z : ℝ, (exp (-|z|) / 2) * kink z (-r)) = r + exp (-r) - 1 := by
  calc
    _ = ∫ z : ℝ, (Ioc 0 r).indicator (fun z ↦ (r - z) * exp (-z)) z := by
      apply integral_congr_ae
      filter_upwards [(volume : Measure ℝ).ae_ne (0 : ℝ)] with z hz
      rw [kink_neg_eq_indicator hr hz]
      by_cases hm : z ∈ Ioc 0 r
      · rw [indicator_of_mem hm, indicator_of_mem hm, abs_of_pos hm.1]
        ring
      · simp [indicator_of_notMem hm]
    _ = ∫ z in (0 : ℝ)..r, (r - z) * exp (-z) := by
      rw [integral_indicator measurableSet_Ioc, intervalIntegral.integral_of_le hr]
    _ = _ := by
      have h (z : ℝ) :
          HasDerivAt (fun y : ℝ ↦ ((id y + 1) - r) * exp (-id y)) ((r - z) * exp (-z)) z := by
        convert ((((hasDerivAt_id z).add_const 1).sub_const r).mul
          (hasDerivAt_id z).neg.exp) using 1
        simp [Pi.neg_apply]; ring
      rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (fun z _ ↦ h z)
        ((show Continuous (fun z : ℝ ↦ (r - z) * exp (-z)) by fun_prop).intervalIntegrable _ _)]
      simp
      ring

/-- Exact mean of the crossing loss under the standard Laplace density. -/
theorem integral_kink (d : ℝ) :
    (∫ z : ℝ, (exp (-|z|) / 2) * kink z d) = |d| + exp (-|d|) - 1 := by
  by_cases hd : d ≤ 0
  · simpa [abs_of_nonpos hd] using integral_kink_neg (r := -d) (neg_nonneg.mpr hd)
  · let f (z : ℝ) := (exp (-|z|) / 2) * kink z d
    have hm : MeasurePreserving (fun z : ℝ ↦ -z) volume volume :=
      ⟨measurable_neg, Measure.map_neg_eq_self volume⟩
    have he := hm.integral_comp (Homeomorph.neg ℝ).isClosedEmbedding.measurableEmbedding f
    change (∫ z : ℝ, (exp (-|-z|) / 2) * kink (-z) d) = _ at he
    rw [← he, abs_of_nonneg (le_of_not_ge hd)]
    have hk (z : ℝ) : kink (-z) d = kink z (-d) := by
      simpa only [neg_neg] using kink_reflect z (-d)
    simp_rw [abs_neg, hk]
    exact integral_kink_neg (le_of_not_ge hd)

end Asymptotics.NonSmooth


open Set Filter Topology MeasureTheory ProbabilityTheory Matrix RealInnerProductSpace
open scoped Matrix

namespace Asymptotics.NonSmooth.Laplace

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

@[expose] noncomputable def loss (z : ℝ) : ℝ := |z| + Real.log 2

theorem continuous_loss : Continuous loss := by
  unfold loss
  fun_prop

theorem convex_loss : ConvexOn ℝ univ loss := by
  apply ConvexOn.add_const
  refine ⟨convex_univ, fun x _ y _ a b ha hb _ ↦ ?_⟩
  simpa [smul_eq_mul, abs_mul, abs_of_nonneg ha, abs_of_nonneg hb] using abs_add_le (a * x) (b * y)

theorem baseDensity_eq (z : ℝ) : Real.exp (-loss z) = Real.exp (-|z|) / 2 := by
  rw [loss, neg_add, Real.exp_add, Real.exp_neg (Real.log 2), Real.exp_log (by norm_num)]
  ring

theorem isProbabilityMeasure_law {p : V} (hp : p ∈ LocScale.domain) :
    IsProbabilityMeasure (LocScale.law loss p) := by
  apply LocScale.isProbabilityMeasure_law hp continuous_loss
  · simp_rw [baseDensity_eq]
    have h₁ : IntegrableOn (fun z : ℝ ↦ Real.exp (-|z|)) (Ioi 0) :=
      (integrableOn_exp_neg_Ioi 0).congr_fun (fun z hz ↦ by
        rw [abs_of_pos (show 0 < z from hz)]) measurableSet_Ioi
    have h₂ : IntegrableOn (fun z : ℝ ↦ Real.exp (-|z|)) (Iic 0) :=
      (integrableOn_exp_Iic 0).congr_fun (fun z hz ↦ by
        rw [abs_of_nonpos (show z ≤ 0 from hz), neg_neg]) measurableSet_Iic
    have h := h₂.union h₁
    rw [Iic_union_Ioi, integrableOn_univ] at h
    exact h.div_const 2
  · simp_rw [baseDensity_eq, integral_div]
    rw [show (∫ z : ℝ, Real.exp (-|z|)) = 2 * ∫ z in Ioi (0 : ℝ), Real.exp (-z)
      from integral_comp_abs (f := fun z : ℝ ↦ Real.exp (-z)),
      integral_exp_neg_Ioi_zero]
    norm_num

/-- The location-scale criterion equals the family log density on its domain. -/
theorem logDensity_eq {p : V} (hp : p ∈ LocScale.domain) (x : ℝ) :
    LocScale.logDensity loss x p = UnivariateML.Laplace.logDensity (p 0) (p 1) x := by
  have hb : 0 < p 1 := hp
  rw [LocScale.logDensity, loss, UnivariateML.Laplace.logDensity, abs_div,
    abs_of_pos hb, Real.log_mul (by norm_num) hb.ne']
  ring

/-- Fisher information in dossier order (mu, sigma). -/
@[expose] noncomputable def information (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal (fun _ ↦ (p 1 ^ 2)⁻¹)

private theorem deriv_loss (z : ℝ) : deriv loss z = absSlope z := by
  rw [show loss = fun z : ℝ ↦ |z| + Real.log 2 from rfl, deriv_add_const]
  rcases lt_trichotomy z 0 with hz | rfl | hz
  · simp [absSlope, hz, not_lt_of_ge hz.le, deriv_abs_neg hz]
  · simp [absSlope, deriv_abs_zero]
  · simp [absSlope, hz, deriv_abs_pos hz]

private theorem residual_eq {p : V} (x : ℝ) :
    LocScale.toSource p 0 * x - LocScale.toSource p 1 = (x - p 0) / p 1 := by
  change (p 1)⁻¹ * x - p 0 / p 1 = _
  ring

@[expose] noncomputable def relativeScale (p h : V) (t : ℝ) : ℝ := 1 + t * (p 1 * h 0)

@[expose] noncomputable def shift (p h : V) (t : ℝ) : ℝ :=
  t * (p 0 * h 0 - h 1) / relativeScale p h t

@[expose] noncomputable def smoothRemainder (p h : V) (t : ℝ) : ℝ :=
  t * (p 1 * h 0) - Real.log (relativeScale p h t)

private theorem remainder_split {p h : V} (hp : p ∈ LocScale.domain) {t : ℝ}
    (hc : 0 < relativeScale p h t) (x : ℝ) :
    likelihoodRemainder (LocScale.sourceLogDensity loss)
      (LocScale.sourceScore loss (LocScale.toSource p)) (LocScale.toSource p) (t • h) x =
      smoothRemainder p h t + relativeScale p h t * kink ((x - p 0) / p 1) (shift p h t) := by
  have hb : 0 < p 1 := hp
  let q := LocScale.toSource p
  let z := (x - p 0) / p 1
  let v := t * (p 0 * h 0 - h 1)
  have hq : q 0 = (p 1)⁻¹ := rfl
  have hr : q 0 * x - q 1 = z := residual_eq x
  have hu : (relativeScale p h t - 1) * z + v = t * (h 0 * x - h 1) := by
    dsimp [relativeScale, z, v]
    field_simp [hb.ne']
    ring
  have hscale : q 0 + t * h 0 = q 0 * relativeScale p h t := by
    rw [hq]
    unfold relativeScale
    field_simp [hb.ne']
  have hres : (q 0 + t * h 0) * x - (q 1 + t * h 1) =
      relativeScale p h t * z + v := by
    linear_combination hr - hu
  have habs := abs_affine_remainder hc z v
  change _ = smoothRemainder p h t + relativeScale p h t * kink z (v / relativeScale p h t)
  simp only [likelihoodRemainder, LocScale.sourceLogDensity, LocScale.sourceScore,
    PiLp.add_apply, PiLp.smul_apply, smul_eq_mul, PiLp.inner_apply,
    Fin.sum_univ_two, RCLike.inner_apply, RCLike.conj_to_real, Matrix.cons_val_zero,
    Matrix.cons_val_one, loss, deriv_loss]
  change (Real.log (q 0) - (|q 0 * x - q 1| + Real.log 2)) -
    (Real.log (q 0 + t * h 0) -
      (|(q 0 + t * h 0) * x - (q 1 + t * h 1)| + Real.log 2)) +
    (t * h 0 * ((q 0)⁻¹ - x * absSlope (q 0 * x - q 1)) +
      t * h 1 * absSlope (q 0 * x - q 1)) = _
  rw [hscale, Real.log_mul (by rw [hq]; positivity) hc.ne', ← hscale, hres, hr, hq, inv_inv,
    smoothRemainder]
  linear_combination habs + absSlope z * hu

private theorem measurable_absSlope : Measurable absSlope := by
  unfold absSlope
  exact Measurable.ite measurableSet_Ioi measurable_const
    (Measurable.ite measurableSet_Iio measurable_const measurable_const)

private theorem kink_memLp {p : V} (hp : p ∈ LocScale.domain) (d : ℝ) :
    MemLp (fun x : ℝ ↦ kink ((x - p 0) / p 1) d) 2 (LocScale.law loss p) := by
  let :=  isProbabilityMeasure_law hp
  have hz : Measurable (fun x : ℝ ↦ (x - p 0) / p 1) := by fun_prop
  have ht : Measurable (fun x : ℝ ↦ (x - p 0) / p 1 + d) := by fun_prop
  have hk : Measurable (fun x : ℝ ↦ kink ((x - p 0) / p 1) d) :=
    ((continuous_abs.measurable.comp ht).sub (continuous_abs.measurable.comp hz)).sub
      (measurable_const.mul (measurable_absSlope.comp hz))
  apply MemLp.of_bound hk.aestronglyMeasurable (2 * |d|)
  exact ae_of_all _ fun x ↦ by
    rw [Real.norm_eq_abs, abs_of_nonneg (kink_nonneg _ _)]
    exact kink_le _ _

/-- Exact expected local remainder for any displacement with positive inverse scale. -/
theorem integral_remainder {p h : V} (hp : p ∈ LocScale.domain) {t : ℝ}
    (hc : 0 < relativeScale p h t) :
    (∫ x, likelihoodRemainder (LocScale.sourceLogDensity loss)
      (LocScale.sourceScore loss (LocScale.toSource p)) (LocScale.toSource p)
      (t • h) x ∂LocScale.law loss p) =
      smoothRemainder p h t + relativeScale p h t *
        (|shift p h t| + Real.exp (-|shift p h t|) - 1) := by
  let :=  isProbabilityMeasure_law hp
  simp_rw [remainder_split hp hc]
  rw [integral_add (integrable_const _) (((kink_memLp hp _).integrable (by norm_num)).const_mul _),
    integral_const, integral_const_mul]
  simp only [probReal_univ, smul_eq_mul, one_mul]
  rw [LocScale.integral_standardized hp continuous_loss (fun z ↦ kink z (shift p h t))]
  simp_rw [baseDensity_eq]
  rw [integral_kink]

/-- The variance of the local remainder is bounded by its crossing height
times its expected crossing loss, with the inverse-scale dilation factored out. -/
theorem variance_remainder_le {p h : V} (hp : p ∈ LocScale.domain) {t : ℝ}
    (hc : 0 < relativeScale p h t) :
    Var[likelihoodRemainder (LocScale.sourceLogDensity loss)
      (LocScale.sourceScore loss (LocScale.toSource p)) (LocScale.toSource p)
      (t • h); LocScale.law loss p] ≤
      relativeScale p h t ^ 2 * (2 * |shift p h t|) *
        (|shift p h t| + Real.exp (-|shift p h t|) - 1) := by
  let := isProbabilityMeasure_law hp
  let d := shift p h t
  let K := fun x : ℝ ↦ kink ((x - p 0) / p 1) d
  let μ := LocScale.law loss p
  have hK : MemLp K 2 μ := kink_memLp hp d
  have hMean : (∫ x, K x ∂μ) = |d| + Real.exp (-|d|) - 1 := by
    rw [show (∫ x, K x ∂μ) = ∫ z, Real.exp (-loss z) * kink z d from
      LocScale.integral_standardized hp continuous_loss (fun z ↦ kink z d)]
    simp_rw [baseDensity_eq]
    exact integral_kink d
  have hBound : Var[K; μ] ≤ (2 * |d|) * ∫ x, K x ∂μ := by
    refine (variance_le_expectation_sq hK.aestronglyMeasurable).trans ?_
    rw [← integral_const_mul]
    apply integral_mono hK.integrable_sq ((hK.integrable (by norm_num)).const_mul _)
    intro x
    change K x ^ 2 ≤ (2 * |d|) * K x
    rw [pow_two]
    exact mul_le_mul_of_nonneg_right (kink_le _ _) (kink_nonneg _ _)
  have hEq : likelihoodRemainder (LocScale.sourceLogDensity loss)
      (LocScale.sourceScore loss (LocScale.toSource p)) (LocScale.toSource p)
      (t • h) = fun x ↦ smoothRemainder p h t + relativeScale p h t * K x :=
    funext (remainder_split hp hc)
  rw [hEq, variance_const_add ((hK.const_mul _).aestronglyMeasurable), variance_const_mul]
  rw [hMean] at hBound
  rw [mul_assoc]
  exact mul_le_mul_of_nonneg_left hBound (sq_nonneg _)

private theorem absMoment (k : ℕ) :
    (∫ z : ℝ, (Real.exp (-loss z)) * |z| ^ k) = (k.factorial : ℝ) := by
  simp_rw [baseDensity_eq]
  rw [show (∫ z : ℝ, Real.exp (-|z|) / 2 * |z| ^ k) =
    2 * ∫ z in Ioi (0 : ℝ), Real.exp (-z) / 2 * z ^ k from integral_comp_abs
      (f := fun z : ℝ ↦ Real.exp (-z) / 2 * z ^ k)]
  have he (z : ℝ) : Real.exp (-z) / 2 * z ^ k =
      (z ^ ((k : ℝ) + 1 - 1) * Real.exp (-(1 * z))) / 2 := by
    rw [add_sub_cancel_right, Real.rpow_natCast, one_mul]
    ring
  simp_rw [he, integral_div]
  rw [Real.integral_rpow_mul_exp_neg_mul_Ioi (by positivity : 0 < (k : ℝ) + 1)
    (by norm_num : (0 : ℝ) < 1), Real.Gamma_nat_eq_factorial]
  norm_num
  ring

private theorem absMoment_integrable (k : ℕ) :
    Integrable (fun z : ℝ ↦ (Real.exp (-loss z)) * |z| ^ k) :=
  Integrable.of_integral_ne_zero (by rw [absMoment]; positivity)

private theorem absSlope_odd (z : ℝ) : absSlope (-z) = -absSlope z := by
  unfold absSlope
  rcases lt_trichotomy z 0 with hz | rfl | hz
  · simp [hz, neg_pos.mpr hz, not_lt_of_ge hz.le]
  · simp
  · simp [hz, neg_neg_of_pos hz, not_lt_of_ge (neg_nonpos.mpr hz.le)]

private theorem integral_odd_zero {f : ℝ → ℝ} (hf : ∀ z, f (-z) = -f z) :
    (∫ z, f z) = 0 := by
  have hm : MeasurePreserving (fun z : ℝ ↦ -z) volume volume :=
    ⟨measurable_neg, Measure.map_neg_eq_self volume⟩
  have h := hm.integral_comp (Homeomorph.neg ℝ).isClosedEmbedding.measurableEmbedding f
  simp_rw [hf, integral_neg] at h
  linarith

private theorem slope_sq {z : ℝ} (hz : z ≠ 0) : absSlope z ^ 2 = 1 := by
  rcases lt_or_gt_of_ne hz with hn | hp
  · simp [absSlope, hn, not_lt_of_ge hn.le]
  · simp [absSlope, hp]

private theorem mul_slope_eq_abs (z : ℝ) : z * absSlope z = |z| := by
  rcases lt_trichotomy z 0 with hn | rfl | hp
  · simp [absSlope, hn, not_lt_of_ge hn.le, abs_of_neg hn]
  · simp
  · simp [absSlope, hp, abs_of_pos hp]

private noncomputable def scaleScore (z : ℝ) : ℝ := 1 - |z|

private theorem score_basis_moments :
    (∫ z, Real.exp (-loss z) * scaleScore z) = 0 ∧
    (∫ z, Real.exp (-loss z) * absSlope z) = 0 ∧
    (∫ z, Real.exp (-loss z) * scaleScore z ^ 2) = 1 ∧
    (∫ z, Real.exp (-loss z) * absSlope z ^ 2) = 1 ∧
    (∫ z, Real.exp (-loss z) * (scaleScore z * absSlope z)) = 0 := by
  have h₀ := absMoment_integrable 0
  have h₁ := absMoment_integrable 1
  have h₂ := absMoment_integrable 2
  simp only [pow_zero, mul_one] at h₀
  simp only [pow_one] at h₁
  have hE₀ := absMoment 0
  have hE₁ := absMoment 1
  have hE₂ := absMoment 2
  norm_num [Nat.factorial] at hE₀ hE₁ hE₂
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · simp_rw [scaleScore, mul_sub, mul_one]
    rw [integral_sub h₀ h₁, hE₀, hE₁, sub_self]
  · exact integral_odd_zero (fun z ↦ by simp [loss, absSlope_odd, abs_neg])
  · have he (z : ℝ) : Real.exp (-loss z) * scaleScore z ^ 2 =
        (Real.exp (-loss z) - 2 * (Real.exp (-loss z) * |z|)) +
          Real.exp (-loss z) * |z| ^ 2 := by unfold scaleScore; ring
    simp_rw [he]
    have hS := integral_sub h₀ (h₁.const_mul 2)
    have hA := integral_add (h₀.sub (h₁.const_mul 2)) h₂
    simp only [Pi.sub_apply] at hA
    rw [hA, hS, integral_const_mul, hE₀, hE₁]
    simp only [sq_abs, hE₂]
    norm_num
  · rw [← hE₀]
    apply integral_congr_ae
    filter_upwards [(volume : Measure ℝ).ae_ne (0 : ℝ)] with z hz
    rw [slope_sq hz, mul_one]
  · exact integral_odd_zero (fun z ↦ by simp [loss, scaleScore, absSlope_odd, abs_neg])

private noncomputable def basis (a b z : ℝ) : ℝ :=
  a * scaleScore z + b * absSlope z

private theorem basis_moments (a b c d : ℝ) :
    (∫ z, Real.exp (-loss z) * basis a b z) = 0 ∧
    (∫ z, Real.exp (-loss z) * (basis a b z * basis c d z)) = a * c + b * d := by
  let W (z : ℝ) := Real.exp (-loss z)
  let F (z : ℝ) := W z * scaleScore z
  let G (z : ℝ) := W z * absSlope z
  let FF (z : ℝ) := W z * scaleScore z ^ 2
  let GG (z : ℝ) := W z * absSlope z ^ 2
  let FG (z : ℝ) := W z * (scaleScore z * absSlope z)
  obtain ⟨hF, hG, hFF, hGG, hFG⟩ := score_basis_moments
  change (∫ z, F z) = 0 at hF
  change (∫ z, G z) = 0 at hG
  change (∫ z, FF z) = 1 at hFF
  change (∫ z, GG z) = 1 at hGG
  change (∫ z, FG z) = 0 at hFG
  have hW : Integrable W := by simpa [W] using absMoment_integrable 0
  have hW₁ : Integrable (fun z ↦ W z * |z|) := by simpa [W] using absMoment_integrable 1
  have hFi : Integrable F := by
    convert hW.sub hW₁ using 1
    funext z
    simp [F, scaleScore, mul_sub]
  have hGi : Integrable G := by
    apply hW.mono'
      ((Real.continuous_exp.comp continuous_loss.neg).measurable.mul
        measurable_absSlope).aestronglyMeasurable
    exact ae_of_all _ fun z ↦ by
      change ‖W z * absSlope z‖ ≤ W z
      rw [Real.norm_eq_abs, abs_mul,
        abs_of_pos (Real.exp_pos _)]
      exact mul_le_of_le_one_right (Real.exp_pos _).le (abs_absSlope_le_one z)
  have hFFi : Integrable FF := Integrable.of_integral_ne_zero (by rw [hFF]; norm_num)
  have hGGi : Integrable GG := Integrable.of_integral_ne_zero (by rw [hGG]; norm_num)
  have hFGi : Integrable FG := by
    have hscale : Measurable scaleScore := (continuous_const.sub continuous_abs).measurable
    have hweight := (Real.continuous_exp.comp continuous_loss.neg).measurable
    apply (hFi.norm).mono' (hweight.mul (hscale.mul measurable_absSlope)).aestronglyMeasurable
    exact ae_of_all _ fun z ↦ by
      change ‖FG z‖ ≤ ‖F z‖
      rw [show FG z = F z * absSlope z by dsimp [FG, F]; ring,
        Real.norm_eq_abs, Real.norm_eq_abs, abs_mul]
      exact mul_le_of_le_one_right (abs_nonneg _) (abs_absSlope_le_one z)
  constructor
  · calc
      _ = ∫ z, a * F z + b * G z := integral_congr_ae (ae_of_all _ fun z ↦ by
        dsimp [basis, F, G, W]
        ring)
      _ = _ := by
        rw [integral_add (hFi.const_mul _) (hGi.const_mul _), integral_const_mul,
          integral_const_mul, hF, hG]
        ring
  · calc
      _ = ∫ z, (a * c * FF z + b * d * GG z) + (a * d + b * c) * FG z :=
        integral_congr_ae (ae_of_all _ fun z ↦ by dsimp [basis, FF, GG, FG, W]; ring)
      _ = _ := by
        have h := integral_add ((hFFi.const_mul (a * c)).add (hGGi.const_mul (b * d)))
          (hFGi.const_mul (a * d + b * c))
        simp only [Pi.add_apply] at h
        rw [h, integral_add (hFFi.const_mul _) (hGGi.const_mul _)]
        simp only [integral_const_mul, hFF, hGG, hFG, mul_one, mul_zero, add_zero]

private theorem sourceScore_apply {p : V} (hp : p ∈ LocScale.domain) (x : ℝ) :
    LocScale.sourceScore loss (LocScale.toSource p) x =
      !₂[basis (p 1) (-p 0) ((x - p 0) / p 1), absSlope ((x - p 0) / p 1)] := by
  have hb : 0 < p 1 := hp
  let z := (x - p 0) / p 1
  have hx : x = p 0 + p 1 * z := by dsimp [z]; field_simp [hb.ne']; ring
  have he := mul_slope_eq_abs z
  ext i
  fin_cases i
  · change (((p 1)⁻¹)⁻¹ - x * deriv loss
      (LocScale.toSource p 0 * x - LocScale.toSource p 1)) = basis (p 1) (-p 0) z
    rw [residual_eq, inv_inv, deriv_loss]
    change p 1 - x * absSlope z = _
    conv_lhs => rw [hx]
    unfold basis scaleScore
    linear_combination -(p 1) * he
  · change deriv loss (LocScale.toSource p 0 * x - LocScale.toSource p 1) = absSlope z
    rw [residual_eq, deriv_loss]

private theorem sourceInformation_eq {p : V} (hp : p ∈ LocScale.domain) :
    LocScale.sourceInformation loss p =
      (LocScale.jacobian (LocScale.toSource p))ᵀ * information p *
        LocScale.jacobian (LocScale.toSource p) := by
  have hb : 0 < p 1 := hp
  have hs (z : ℝ) : absSlope z = basis 0 1 z := by simp [basis]
  have hm (a b c d : ℝ) :
      (∫ x, basis a b ((x - p 0) / p 1) * basis c d ((x - p 0) / p 1)
        ∂LocScale.law loss p) = a * c + b * d :=
    (LocScale.integral_standardized hp continuous_loss
      (fun z ↦ basis a b z * basis c d z)).trans (basis_moments a b c d).2
  ext i j
  unfold LocScale.sourceInformation
  simp_rw [sourceScore_apply hp]
  fin_cases i <;> fin_cases j <;>
    simp only [Matrix.cons_val_zero, Matrix.cons_val_one,
      Matrix.cons_val_fin_one, Fin.reduceFinMk, Fin.isValue, hs] <;>
    rw [hm] <;>
    simp [information, LocScale.jacobian, LocScale.toSource, Matrix.mul_apply, Fin.sum_univ_two] <;>
    field_simp [hb.ne']
  ring

theorem information_eq {p : V} (hp : p ∈ LocScale.domain) :
    LocScale.information loss p = information p := by
  let A := LocScale.jacobian (LocScale.toSource p)
  have hA := LocScale.jacobian_isUnit (LocScale.toSource_mapsTo hp)
  change IsUnit A at hA
  have hdet := (Matrix.isUnit_iff_isUnit_det A).mp hA
  have hdetT : IsUnit Aᵀ.det := by simpa only [Matrix.det_transpose] using hdet
  rw [LocScale.information, sourceInformation_eq hp, Reparam.targetInformation]
  change (A⁻¹)ᵀ * (Aᵀ * information p * A) * A⁻¹ = _
  rw [Matrix.transpose_nonsing_inv, ← mul_assoc, ← mul_assoc,
    Matrix.nonsing_inv_mul Aᵀ hdetT, one_mul, mul_assoc, Matrix.mul_nonsing_inv _ hdet, mul_one]

private theorem measurable_basis (a b : ℝ) : Measurable (basis a b) :=
  (measurable_const.mul ((continuous_const.sub continuous_abs).measurable)).add
    (measurable_const.mul measurable_absSlope)

private theorem score_projection {p : V} (hp : p ∈ LocScale.domain) (h : V) (x : ℝ) :
    ⟪LocScale.sourceScore loss (LocScale.toSource p) x, h⟫ =
      basis (p 1 * h 0) (h 1 - p 0 * h 0) ((x - p 0) / p 1) := by
  rw [sourceScore_apply hp]
  simp [PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply, basis]
  ring

private theorem source_quadratic {p : V} (hp : p ∈ LocScale.domain) (h : V) :
    ⟪op (LocScale.sourceInformation loss p) h, h⟫ =
      (p 1 * h 0) ^ 2 + (h 1 - p 0 * h 0) ^ 2 := by
  have hb : 0 < p 1 := hp
  rw [real_inner_comm, Matrix.inner_toEuclideanCLM, sourceInformation_eq hp]
  simp [Matrix.mulVec, dotProduct, Matrix.mul_apply, Fin.sum_univ_two,
    LocScale.jacobian, LocScale.toSource, information]
  field_simp [hb.ne']
  ring

private theorem score_moments {p : V} (hp : p ∈ LocScale.domain) :
    ScoreMoments (LocScale.law loss p) (LocScale.sourceScore loss (LocScale.toSource p))
      (LocScale.sourceInformation loss p) := by
  let := isProbabilityMeasure_law hp
  have hb : 0 < p 1 := hp
  have hz : Measurable (fun x : ℝ ↦ (x - p 0) / p 1) := by fun_prop
  have hmeas (h : V) :
      Measurable (fun x ↦ ⟪LocScale.sourceScore loss (LocScale.toSource p) x, h⟫) := by
    simp_rw [score_projection hp]
    exact (measurable_basis _ _).comp hz
  have hmean (h : V) :
      (∫ x, ⟪LocScale.sourceScore loss (LocScale.toSource p) x, h⟫ ∂LocScale.law loss p) = 0 := by
    simp_rw [score_projection hp]
    rw [LocScale.integral_standardized hp continuous_loss]
    exact (basis_moments _ _ 0 0).1
  have hsq (h : V) :
      (∫ x, ⟪LocScale.sourceScore loss (LocScale.toSource p) x, h⟫ ^ 2
        ∂LocScale.law loss p) = (p 1 * h 0) ^ 2 + (h 1 - p 0 * h 0) ^ 2 := by
    simp_rw [score_projection hp, pow_two]
    rw [LocScale.integral_standardized hp continuous_loss
      (fun z ↦ basis (p 1 * h 0) (h 1 - p 0 * h 0) z * basis (p 1 * h 0) (h 1 - p 0 * h 0) z)]
    exact (basis_moments _ _ _ _).2
  refine ⟨?_, ?_, ?_, hmean, ?_⟩
  · rw [sourceInformation_eq hp, ← Matrix.conjTranspose_eq_transpose_of_trivial]
    have hI : (information p).PosDef := Matrix.posDef_diagonal_iff.mpr (fun _ ↦ by positivity)
    exact hI.conjTranspose_mul_mul_same (Matrix.mulVec_injective_iff_isUnit.mpr
      (LocScale.jacobian_isUnit (LocScale.toSource_mapsTo hp)))
  · change Measurable (fun x ↦ LocScale.sourceScore loss (LocScale.toSource p) x)
    simp_rw [sourceScore_apply hp]
    apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · exact (measurable_basis _ _).comp hz
    · exact measurable_absSlope.comp hz
  · intro h
    by_cases h0 : h = 0
    · simp [h0]
    apply (memLp_two_iff_integrable_sq (hmeas h).aestronglyMeasurable).2
    apply Integrable.of_integral_ne_zero
    rw [hsq]
    intro he
    have ha : p 1 * h 0 = 0 := by nlinarith [sq_nonneg (p 1 * h 0), sq_nonneg (h 1 - p 0 * h 0)]
    have h0' := (mul_eq_zero.mp ha).resolve_left hb.ne'
    have h1' := he
    simp only [h0', mul_zero, zero_pow (by decide : (2 : ℕ) ≠ 0), sub_zero, zero_add] at h1'
    apply h0
    ext i
    fin_cases i
    · exact h0'
    · exact sq_eq_zero_iff.mp h1'
  · intro h
    rw [variance_of_integral_eq_zero (hmeas h).aemeasurable (hmean h), hsq, source_quadratic hp]

private theorem scaled_taylor {f : ℝ → ℝ} {s : Set ℝ}
    (hs : IsOpen s) (hsc : Convex ℝ s) (h0 : (0 : ℝ) ∈ s)
    (hf : ContDiffOn ℝ 2 f s) (hf0 : f 0 = 0) (hf1 : deriv f 0 = 0)
    (hf2 : iteratedDeriv 2 f 0 = 1) {u : ℕ → ℝ} {A : ℝ}
    (hu : Tendsto u atTop (𝓝 0))
    (hu2 : Tendsto (fun n : ℕ ↦ (n : ℝ) * u n ^ 2) atTop (𝓝 A)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * f (u n)) atTop (𝓝 (A / 2)) := by
  have ht (x : ℝ) : taylorWithinEval f 2 s 0 x = x ^ 2 / 2 := by
    rw [taylorWithinEval_succ f 1 s 0 x, taylorWithinEval_succ f 0 s 0 x, taylor_within_zero_eval]
    norm_num only [Nat.cast_zero, Nat.cast_one, Nat.factorial_zero, Nat.factorial_one, zero_add,
      mul_one, pow_one, inv_one, one_mul, sub_zero, smul_eq_mul, iteratedDerivWithin_one]
    rw [derivWithin_of_isOpen hs h0, iteratedDerivWithin_eq_iteratedDeriv hs.uniqueDiffOn
      (hf.contDiffAt (hs.mem_nhds h0)) h0, hf0, hf1, hf2]
    ring
  have hT := Real.taylor_tendsto hsc h0 hf
  simp_rw [ht, sub_zero] at hT
  have htu : Tendsto u atTop (𝓝[s] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hu, hu.eventually (hs.mem_nhds h0)⟩
  have hlim := hu2.mul ((hT.comp htu).add_const (1 / 2))
  simp only [zero_add] at hlim
  rw [show A * (1 / 2) = A / 2 by ring] at hlim
  apply hlim.congr
  intro n
  simp only [Function.comp_apply]
  by_cases hz : u n = 0
  · simp [hz, hf0]
  · field_simp [hz]
    ring

private noncomputable def crossingMean (x : ℝ) : ℝ := x + Real.exp (-x) - 1

private noncomputable def logRemainder (x : ℝ) : ℝ := x - Real.log (1 + x)

private theorem scaled_crossingMean {u : ℕ → ℝ} {A : ℝ}
    (hu : Tendsto u atTop (𝓝 0))
    (hu2 : Tendsto (fun n : ℕ ↦ (n : ℝ) * u n ^ 2) atTop (𝓝 A)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * crossingMean (u n)) atTop (𝓝 (A / 2)) := by
  have hD (x : ℝ) : HasDerivAt crossingMean (1 - Real.exp (-x)) x := by
    convert (((hasDerivAt_id x).add (hasDerivAt_id x).neg.exp).sub_const 1) using 1
    · rfl
    · simp [Pi.neg_apply, sub_eq_add_neg]
  have hDD (x : ℝ) : HasDerivAt (fun x : ℝ ↦ 1 - Real.exp (-x)) (Real.exp (-x)) x := by
    convert ((hasDerivAt_id x).neg.exp.const_sub 1) using 1
    · rfl
    · change Real.exp (-x) = -(Real.exp (-x) * -1)
      ring
  apply scaled_taylor isOpen_univ convex_univ (mem_univ _) ?_ ?_ ?_ ?_ hu hu2
  · exact (show ContDiff ℝ 2 crossingMean by unfold crossingMean; fun_prop).contDiffOn
  · simp [crossingMean]
  · rw [(hD 0).deriv]; simp
  · rw [iteratedDeriv_succ, iteratedDeriv_one,
      show deriv crossingMean = fun x ↦ 1 - Real.exp (-x) from funext fun x ↦ (hD x).deriv,
      (hDD 0).deriv]
    simp

private theorem scaled_logRemainder {u : ℕ → ℝ} {A : ℝ}
    (hu : Tendsto u atTop (𝓝 0))
    (hu2 : Tendsto (fun n : ℕ ↦ (n : ℝ) * u n ^ 2) atTop (𝓝 A)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * logRemainder (u n)) atTop (𝓝 (A / 2)) := by
  have hD {x : ℝ} (hx : 0 < 1 + x) : HasDerivAt logRemainder (1 - (1 + x)⁻¹) x := by
    convert ((hasDerivAt_id x).sub (((hasDerivAt_id x).const_add 1).log hx.ne')) using 1
    · rfl
    · simp [one_div, id]
  have hDD : HasDerivAt (fun x : ℝ ↦ 1 - (1 + x)⁻¹) 1 0 := by
    convert ((((hasDerivAt_id (0 : ℝ)).const_add 1).inv (by norm_num)).const_sub 1) using 1
    · rfl
    · change (1 : ℝ) = -(-1 / (1 + 0) ^ 2)
      norm_num
  apply scaled_taylor (s := Ioi (-1)) isOpen_Ioi (convex_Ioi _) (by norm_num) ?_ ?_ ?_ ?_ hu hu2
  · have hA : ContDiff ℝ 2 (fun x : ℝ ↦ 1 + x) := by fun_prop
    exact contDiff_id.contDiffOn.sub (hA.contDiffOn.log fun x hx ↦ by
      have hx' : -1 < x := hx
      linarith)
  · simp [logRemainder]
  · rw [(hD (x := 0) (by norm_num)).deriv]; norm_num
  · have he : deriv logRemainder =ᶠ[𝓝 0] fun x ↦ 1 - (1 + x)⁻¹ := by
      filter_upwards [isOpen_Ioi.mem_nhds (show (0 : ℝ) ∈ Ioi (-1) by norm_num)] with x hx
      have hx' : -1 < x := hx
      exact (hD (by linarith)).deriv
    rw [iteratedDeriv_succ, iteratedDeriv_one, he.deriv_eq, hDD.deriv]

private noncomputable def rootStep (n : ℕ) : ℝ := (Real.sqrt (n : ℝ))⁻¹

private theorem rootStep_limit : Tendsto rootStep atTop (𝓝 0) :=
  tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)

private theorem rootStep_square (n : ℕ) (hn : 0 < n) : (n : ℝ) * rootStep n ^ 2 = 1 := by
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  rw [rootStep, inv_pow, Real.sq_sqrt (Nat.cast_nonneg _), mul_inv_cancel₀ hn']

private theorem scaled_remainders (p h : V) :
    let c := fun n ↦ relativeScale p h (rootStep n)
    let d := fun n ↦ shift p h (rootStep n)
    Tendsto c atTop (𝓝 1) ∧ Tendsto d atTop (𝓝 0) ∧
    Tendsto (fun n : ℕ ↦ (n : ℝ) * smoothRemainder p h (rootStep n))
      atTop (𝓝 ((p 1 * h 0) ^ 2 / 2)) ∧
    Tendsto (fun n : ℕ ↦ (n : ℝ) * crossingMean |d n|)
      atTop (𝓝 ((p 0 * h 0 - h 1) ^ 2 / 2)) := by
  dsimp only
  let a := p 1 * h 0
  let b := p 0 * h 0 - h 1
  have hc : Tendsto (fun n ↦ relativeScale p h (rootStep n)) atTop (𝓝 1) := by
    simpa [relativeScale, a] using (rootStep_limit.mul_const a).const_add 1
  have hd : Tendsto (fun n ↦ shift p h (rootStep n)) atTop (𝓝 0) := by
    have hl := (rootStep_limit.mul_const b).div hc one_ne_zero
    simp only [zero_mul, zero_div] at hl
    exact hl.congr (fun _ ↦ rfl)
  refine ⟨hc, hd, ?_, ?_⟩
  · have ha : Tendsto (fun n ↦ rootStep n * a) atTop (𝓝 0) := by
      simpa only [zero_mul] using rootStep_limit.mul_const a
    apply scaled_logRemainder ha
    exact (tendsto_const_nhds (x := a ^ 2)).congr' (by
        filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
        change a ^ 2 = (n : ℝ) * (rootStep n * a) ^ 2
        linear_combination -a ^ 2 * rootStep_square n hn)
  · apply scaled_crossingMean (by simpa using hd.abs)
    have hbc : Tendsto (fun n ↦ b / relativeScale p h (rootStep n)) atTop (𝓝 b) := by
      have hl := (tendsto_const_nhds (x := b)).div hc (one_ne_zero : (1 : ℝ) ≠ 0)
      simp only [div_one] at hl
      exact hl.congr (fun _ ↦ rfl)
    apply (hbc.pow 2).congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    rw [sq_abs]
    change (b / relativeScale p h (rootStep n)) ^ 2 =
      (n : ℝ) * (rootStep n * b / relativeScale p h (rootStep n)) ^ 2
    rw [mul_div_assoc, mul_pow]
    linear_combination -(b / relativeScale p h (rootStep n)) ^ 2 * rootStep_square n hn

private theorem nonSmooth {p : V} (hp : p ∈ LocScale.domain) :
    NonSmoothConcaveLikelihood (ν := LocScale.law loss p)
      (LocScale.sourcePoint (LocScale.toSource p) (LocScale.toSource_mapsTo hp))
      (LocScale.sourceLogDensity loss) (LocScale.sourceScore loss (LocScale.toSource p))
      (LocScale.sourceInformation loss p) := by
  let := isProbabilityMeasure_law hp
  have hs := score_moments hp
  have hzCont : Continuous (fun x : ℝ ↦ (x - p 0) / p 1) := by fun_prop
  have hz : MemLp (fun x : ℝ ↦ (x - p 0) / p 1) 2 (LocScale.law loss p) := by
    apply (memLp_two_iff_integrable_sq hzCont.aestronglyMeasurable).2
    apply LocScale.integrable_standardized_of_weighted hp continuous_loss (F := fun z ↦ z ^ 2)
    simpa only [sq_abs, LocScale.baseDensity] using absMoment_integrable 2
  have hb : 0 < p 1 := hp
  have hX : MemLp (fun x : ℝ ↦ x) 2 (LocScale.law loss p) := by
    refine ((hz.const_mul (p 1)).add (memLp_const (p 0))).ae_eq (ae_of_all _ fun x ↦ ?_)
    change p 1 * ((x - p 0) / p 1) + p 0 = x
    field_simp [hb.ne']
    ring
  have habs (q : V) : MemLp (fun x : ℝ ↦ |q 0 * x - q 1|) 2 (LocScale.law loss p) := by
    simpa only [Real.norm_eq_abs, Pi.sub_apply] using
      ((hX.const_mul (q 0)).sub (memLp_const (q 1))).norm
  have hmem (v : V) : MemLp (likelihoodRemainder (LocScale.sourceLogDensity loss)
      (LocScale.sourceScore loss (LocScale.toSource p)) (LocScale.toSource p) v) 2
      (LocScale.law loss p) := by
    let q := LocScale.toSource p
    let q' := q + v
    refine ((((memLp_const (Real.log (q 0) - Real.log (q' 0))).sub (habs q)).add
      (habs q')).add (hs.square_integrable v)).ae_eq (ae_of_all _ fun x ↦ ?_)
    change Real.log (q 0) - Real.log (q' 0) - |q 0 * x - q 1| + |q' 0 * x - q' 1| +
      ⟪LocScale.sourceScore loss q x, v⟫ = _
    simp only [likelihoodRemainder, LocScale.sourceLogDensity, loss, q, q']
    ring
  refine ⟨hs, LocScale.sourceLogDensity_concave convex_loss,
    ?_, fun h n ↦ hmem (rootStep n • h), ?_, ?_⟩
  · intro h n
    unfold likelihoodRemainder
    have hlog (q : V) : Measurable (fun x : ℝ ↦ LocScale.sourceLogDensity loss x q) :=
      measurable_const.sub (continuous_loss.measurable.comp (by fun_prop))
    have hproj : Measurable (fun x ↦
        ⟪LocScale.sourceScore loss (LocScale.toSource p) x, rootStep n • h⟫) := by
      simp_rw [score_projection hp]
      exact (measurable_basis _ _).comp hzCont.measurable
    exact ((hlog _).sub (hlog _)).add hproj
  · intro h
    obtain ⟨hc, _, hlog, hkink⟩ := scaled_remainders p h
    have ht := hlog.add (hc.mul hkink)
    rw [source_quadratic hp]
    rw [show (p 1 * h 0) ^ 2 / 2 + 1 * ((p 0 * h 0 - h 1) ^ 2 / 2) =
      ((p 1 * h 0) ^ 2 + (h 1 - p 0 * h 0) ^ 2) / 2 by ring] at ht
    apply ht.congr'
    filter_upwards [hc.eventually (Ioi_mem_nhds zero_lt_one)] with n hn
    change 0 < relativeScale p h (rootStep n) at hn
    change _ = (n : ℝ) * ∫ x, likelihoodRemainder (LocScale.sourceLogDensity loss)
      (LocScale.sourceScore loss (LocScale.toSource p)) (LocScale.toSource p)
      (rootStep n • h) x ∂LocScale.law loss p
    rw [integral_remainder hp hn]
    unfold crossingMean
    ring
  · intro h
    obtain ⟨hc, hd, _, hkink⟩ := scaled_remainders p h
    have ht := ((hc.pow 2).mul (hd.abs.const_mul 2)).mul hkink
    simp only [abs_zero, mul_zero, zero_mul] at ht
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    · exact Eventually.of_forall fun n ↦ mul_nonneg (Nat.cast_nonneg n) (variance_nonneg _ _)
    filter_upwards [hc.eventually (Ioi_mem_nhds zero_lt_one)] with n hn
    change 0 < relativeScale p h (rootStep n) at hn
    have hbound := mul_le_mul_of_nonneg_left (variance_remainder_le hp hn) (Nat.cast_nonneg n)
    calc
      _ ≤ (n : ℝ) * (relativeScale p h (rootStep n) ^ 2 * (2 * |shift p h (rootStep n)|) *
          (|shift p h (rootStep n)| + Real.exp (-|shift p h (rootStep n)|) - 1)) := hbound
      _ = _ := by unfold crossingMean; ring

/-- Joint consistency and efficiency for every measurable maximizing sequence,
including any choice from the median interval. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ LocScale.domain) (sample : IIDSample P (LocScale.law loss p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample
      (fun x q ↦ UnivariateML.Laplace.logDensity (q 0) (q 1) x) LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  rw [← information_eq hp]
  apply LocScale.mle_limit_of_regular hp sample ((nonSmooth hp).toRegular sample) m
  apply hmax.congr
  intro n
  congr 1
  ext ω
  have hEq (q : V) (hq : q ∈ LocScale.domain) :
      sampleLogLikelihood sample (LocScale.logDensity loss) n ω q =
        sampleLogLikelihood sample
          (fun x q ↦ UnivariateML.Laplace.logDensity (q 0) (q 1) x) n ω q :=
    Finset.sum_congr rfl fun _ _ ↦ logDensity_eq hq _
  apply not_congr
  apply and_congr_right
  intro hm
  exact ⟨fun hf q hq ↦ (hEq q hq).trans_le ((hf hq).trans_eq (hEq _ hm).symm),
    fun hf q hq ↦ (hEq q hq).symm.trans_le ((hf hq).trans_eq (hEq _ hm))⟩

private noncomputable def heldLocationMean {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℝ} (sample : IIDSample P ν) (location : ℝ)
    (n : ℕ) (ω : Ω) : ℝ :=
  (∑ i ∈ Finset.range n, |sample.obs i ω - location|) / (n : ℝ)

private theorem heldLocation_mean_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) :
    TendstoInDistribution (rootNError (heldLocationMean sample (p 0)) (p 1)) atTop id
      (fun _ ↦ P) (gaussianReal 0 (p 1 ^ 2).toNNReal) := by
  let := isProbabilityMeasure_law hp
  let μ := LocScale.law loss p
  let b := p 1
  let v (x : ℝ) := |x - p 0|
  let X (i : ℕ) := v ∘ sample.obs i
  have hb : 0 < b := hp
  have hv : Measurable v := (continuous_abs.comp (continuous_id.sub continuous_const)).measurable
  have hve (x : ℝ) : v x = b * |(x - p 0) / p 1| := by
    unfold v
    rw [abs_div, abs_of_pos hb]
    change |x - p 0| = b * (|x - p 0| / b)
    field_simp
  have hmoment (k : ℕ) : (∫ x, v x ^ k ∂μ) = b ^ k * (k.factorial : ℝ) := by
    simp_rw [hve, mul_pow, integral_const_mul]
    rw [LocScale.integral_standardized hp continuous_loss (fun z ↦ |z| ^ k), absMoment]
  have hv2 : MemLp v 2 μ := by
    apply (memLp_two_iff_integrable_sq hv.aestronglyMeasurable).2
    apply Integrable.of_integral_ne_zero
    rw [hmoment]
    positivity
  have hvMean : (∫ x, v x ∂μ) = b := by simpa using hmoment 1
  have hvVar : Var[v; μ] = b ^ 2 := by
    rw [variance_eq_sub hv2, hvMean]
    simp only [Pi.pow_apply]
    rw [hmoment 2]
    norm_num [Nat.factorial]
    ring
  have hXmean : (∫ ω, X 0 ω ∂P) = b :=
    ((sample.law 0).integral_comp hv.aestronglyMeasurable).trans hvMean
  have hXvar : Var[X 0; P] = b ^ 2 := by
    have hm := hv.comp_aemeasurable (sample.law 0).aemeasurable
    change Var[v ∘ sample.obs 0; P] = _
    rw [← covariance_self hm,
      show cov[v ∘ sample.obs 0, v ∘ sample.obs 0; P] = cov[v, v; μ] from
        (sample.law 0).covariance_fun_comp hv.aemeasurable hv.aemeasurable,
      covariance_self hv.aemeasurable, hvVar]
  have hY : HasLaw id (gaussianReal 0 Var[X 0; P].toNNReal)
      (gaussianReal 0 (b ^ 2).toNNReal) := hXvar ▸ HasLaw.id
  have hCLT := tendstoInDistribution_inv_sqrt_mul_sum_sub hY ((sample.law 0).memLp_comp hv2)
    (sample.independent.comp (fun _ ↦ v) (fun _ ↦ hv))
    (fun i ↦ (sample.identDistrib i 0).comp hv)
  rw [hXmean] at hCLT
  have hAvg : TendstoInDistribution (rootNError (heldLocationMean sample (p 0)) b) atTop id
      (fun _ ↦ P) (gaussianReal 0 (b ^ 2).toNNReal) := by
    apply hCLT.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    by_cases hn : n = 0
    · subst n
      simp [rootNError, heldLocationMean]
    have hr : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.2 (by exact_mod_cast Nat.pos_of_ne_zero hn)
    have hsq := Real.sq_sqrt (Nat.cast_nonneg (α := ℝ) n)
    change (Real.sqrt (n : ℝ))⁻¹ * ((∑ i ∈ Finset.range n, X i ω) - (n : ℝ) * b) =
      Real.sqrt (n : ℝ) * (heldLocationMean sample (p 0) n ω - b)
    unfold heldLocationMean
    change (Real.sqrt (n : ℝ))⁻¹ * ((∑ i ∈ Finset.range n, X i ω) - (n : ℝ) * b) =
      Real.sqrt (n : ℝ) * ((∑ i ∈ Finset.range n, X i ω) / (n : ℝ) - b)
    rw [← hsq]
    rw [Real.sqrt_sq hr.le]
    field_simp [hr.ne']
  exact hAvg

private theorem heldLocation_eq_mean {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (sample : IIDSample P (LocScale.law loss p)) (m : EstimatorSequence Ω ℝ)
    (n : ℕ) (hn : 0 < n) (ω : Ω)
      (hm : m.estimate n ω ∈ Ioi 0 ∧ IsMaxOn
        (sampleLogLikelihood sample (fun x b ↦ UnivariateML.Laplace.logDensity (p 0) b x) n ω)
        (Ioi 0) (m.estimate n ω)) : m.estimate n ω = heldLocationMean sample (p 0) n ω := by
  let data : Fin n → ℝ := fun i ↦ sample.obs i ω
  let D := UnivariateML.Laplace.meanAbsDev data (p 0)
  have hEq (a : ℝ) : sampleLogLikelihood sample
      (fun x b ↦ UnivariateML.Laplace.logDensity (p 0) b x) n ω a =
        UnivariateML.Laplace.logLik data (p 0) a := sampleLogLikelihood_eq_fin sample _ _ _ _
  have hAvgEq : D = heldLocationMean sample (p 0) n ω := by
    unfold D UnivariateML.Laplace.meanAbsDev heldLocationMean
    rw [Fin.sum_univ_eq_sum_range (fun i ↦ |sample.obs i ω - p 0|) n]
  have hd : 0 < D := by
    have hnonneg : 0 ≤ D :=
      div_nonneg (Finset.sum_nonneg fun _ _ ↦ abs_nonneg _) (Nat.cast_nonneg _)
    by_contra! hc
    obtain ⟨a, ha, hlt⟩ := UnivariateML.Laplace.heldLocation_unbounded hn
      (le_antisymm hc hnonneg) (UnivariateML.Laplace.logLik data (p 0) (m.estimate n ω))
    rw [← hEq, ← hEq] at hlt
    exact (not_lt_of_ge (hm.2 ha)) hlt
  have hmem : m.estimate n ω ∈ {a ∈ Ioi 0 | IsMaxOn
      (UnivariateML.Laplace.logLik data (p 0)) (Ioi 0) a} :=
    ⟨hm.1, fun a ha ↦ (hEq a).symm.trans_le ((hm.2 ha).trans_eq (hEq _))⟩
  rw [UnivariateML.Laplace.heldLocation hn hd] at hmem
  exact (show m.estimate n ω = D from hmem).trans hAvgEq

/-- With the true location held fixed, the scale estimator is consistent and
its root-sample-size error has Gaussian variance equal to the squared true scale. -/
theorem heldLocation_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun x b ↦ UnivariateML.Laplace.logDensity (p 0) b x)
      (Ioi 0) m) :
    Consistent P m.estimate (p 1) ∧
      TendstoInDistribution (rootNError m.estimate (p 1)) atTop id (fun _ ↦ P)
        (gaussianReal 0 (p 1 ^ 2).toNNReal) := by
  let avg := heldLocationMean sample (p 0)
  have hAvg : TendstoInDistribution (rootNError avg (p 1)) atTop id
      (fun _ ↦ P) (gaussianReal 0 (p 1 ^ 2).toNNReal) := heldLocation_mean_clt hp sample
  have herr : TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate (p 1) n ω - rootNError avg (p 1) n ω)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    unfold MaximizesInProbability at hmax
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    apply measure_mono
    intro ω hw
    change ε ≤ ‖(rootNError m.estimate (p 1) n ω - rootNError avg (p 1) n ω) - 0‖ at hw
    change ¬ (m.estimate n ω ∈ Ioi 0 ∧ IsMaxOn
      (sampleLogLikelihood sample (fun x b ↦ UnivariateML.Laplace.logDensity (p 0) b x) n ω)
      (Ioi 0) (m.estimate n ω))
    intro hm
    have he : m.estimate n ω = avg n ω := heldLocation_eq_mean sample m n hn ω hm
    have hz : rootNError m.estimate (p 1) n ω = rootNError avg (p 1) n ω := by
      simp only [rootNError, he]
    rw [hz, sub_self, sub_zero, norm_zero] at hw
    exact (not_le_of_gt hε) hw
  have hmeas (n : ℕ) : AEMeasurable (rootNError m.estimate (p 1) n) P := by
    change AEMeasurable (fun ω ↦ Real.sqrt (n : ℝ) * (m.estimate n ω - p 1)) P
    exact (measurable_const.mul ((m.measurable_estimate n).sub_const (p 1))).aemeasurable
  have hdist : TendstoInDistribution (rootNError m.estimate (p 1)) atTop id
      (fun _ ↦ P) (gaussianReal 0 (p 1 ^ 2).toNNReal) :=
    limit_of_sub_tendstoInMeasure hAvg hmeas herr
  exact ⟨consistent_of_rootN_limit (m := m) hdist, hdist⟩

end Asymptotics.NonSmooth.Laplace

end
