module

public import Asymptotics.Families.HuberNormalLAN
import Asymptotics.Families.GB2CubicLocal
import all Asymptotics.Families.HuberEndpointConsistency

set_option linter.style.header false

/-! # Quadratic upper bounds near the two Huber faces

At the Laplace face use the equal-rate restriction of the two-sided
exponential likelihood. At the normal face bound the exact contrast
using the two components of the score. In both cases the radius and
the quadratic loss coefficient are fixed before choosing a failure
probability.

## Deviations

Standardized truth. Both bounds concern a fixed neighborhood of
location zero and scale one.
-/

public section
open Real Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics
open HuberFaceScore (sharpGain normalScore normalMoments)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

namespace HuberCore
open LeftHuberLaplaceMoments GB2Cubic GB2DoubleParetoEnvelope

private theorem equal_rates {σ : ℝ} (hσ : 0 < σ) (m x : ℝ) :
    limitLog σ⁻¹ σ⁻¹ m x = -log σ - NonSmooth.Laplace.loss ((x-m)/σ) := by
  have h : σ⁻¹ * σ⁻¹ / (σ⁻¹ + σ⁻¹) = σ⁻¹ / 2 := by field_simp; ring
  rw [limitLog, h, log_div (inv_pos.mpr hσ).ne' (by norm_num), log_inv,
    NonSmooth.Laplace.loss, abs_div, abs_of_pos hσ]
  rcases le_total m x with hm|hm
  · rw [max_eq_right (sub_nonpos.mpr hm),max_eq_left (sub_nonneg.mpr hm),
      abs_of_nonneg (sub_nonneg.mpr hm)]
    ring
  · rw [max_eq_left (sub_nonneg.mpr hm),max_eq_right (sub_nonpos.mpr hm),
      abs_of_nonpos (sub_nonpos.mpr hm)]
    ring

private theorem law_equal_rates : law = LeftGB2DoubleParetoDrift.law 1 1 := by
  unfold law HuberEndpointConsistency.chartLaw LeftGB2DoubleParetoDrift.law
  congr 1
  funext x
  have h := equal_rates one_pos 0 x
  simp only [inv_one, log_one, neg_zero, zero_sub, sub_zero, div_one] at h
  rw [truth_density, h, NonSmooth.Laplace.baseDensity_eq]

private noncomputable def point (m σ : ℝ) : Triple := WithLp.toLp 2 ![m, σ⁻¹, σ⁻¹]

omit [IsProbabilityMeasure P] in
private theorem sharp_equal_rates (s : IIDSample P (LeftGB2DoubleParetoDrift.law 1 1))
    (n : ℕ) (ω : Ω) (m : ℝ) {σ : ℝ} (hσ : 0 < σ) :
    jointLog n (data s ω) 0 (regular 1 1 (point m σ)) -
      jointLog n (data s ω) 0 (0,1,1) = sharpGain NonSmooth.Laplace.loss s n ω m σ := by
  rw [jointLog_sharp, jointLog_sharp, ← Finset.sum_sub_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  have h := equal_rates one_pos 0 (s.obs i ω)
  simp only [inv_one, log_one, neg_zero, zero_sub, sub_zero, div_one] at h
  simp [data, regular, point, equal_rates hσ, h]

private theorem distance {m σ δ : ℝ} (hd : δ ≤ 1 / 2) (hm : |m| ≤ δ) (hs : |σ - 1| ≤ δ) :
    0 < σ ∧ (m^2 + (σ-1)^2)/2 ≤ ‖point m σ - center‖^2 ∧
      ‖point m σ - center‖^2 ≤ 9*δ^2 := by
  have hp : 0 < σ := by linarith [(abs_le.mp hs).1]
  have h₁ : (1:ℝ)/2 ≤ σ := by linarith [(abs_le.mp hs).1]
  have h₂ : σ ≤ 2 := by linarith [(abs_le.mp hs).2]
  have he : |σ⁻¹-1| * σ = |σ-1| := by
    rw [← abs_of_pos hp, ← abs_mul, abs_of_pos hp, sub_mul,
      inv_mul_cancel₀ hp.ne', one_mul, abs_sub_comm]
  have ha : |σ⁻¹-1| ≤ 2*δ := by
    linarith only [hs, he, mul_le_mul_of_nonneg_left h₁ (abs_nonneg (σ⁻¹-1))]
  have hb : |σ-1| ≤ 2*|σ⁻¹-1| := by
    linarith only [he, mul_le_mul_of_nonneg_left h₂ (abs_nonneg (σ⁻¹-1))]
  rw [EuclideanSpace.norm_eq, sq_sqrt (by positivity)]
  simp only [point, center, PiLp.sub_apply, norm_eq_abs, sq_abs, Fin.sum_univ_three,
    Fin.isValue, Matrix.cons_val_zero, sub_zero, Matrix.cons_val_one, Matrix.cons_val]
  refine ⟨hp, ?_, ?_⟩
  · have h := pow_le_pow_left₀ (abs_nonneg _) hb 2
    rw [mul_pow, sq_abs, sq_abs] at h
    nlinarith only [h, sq_nonneg m]
  · have h := pow_le_pow_left₀ (abs_nonneg _) ha 2
    have h' := pow_le_pow_left₀ (abs_nonneg _) hm 2
    rw [sq_abs] at h h'
    nlinarith only [h,h']

/-- Uniform Laplace likelihood loss in location and effective scale. -/
theorem sharp_upper (s : IIDSample P law) :
    ∃ δ c : ℝ, 0 < δ ∧ 0 < c ∧ ∀ η : ℝ≥0∞, 0 < η →
      ∃ K : ℝ, 0 ≤ K ∧ ∀ᶠ n : ℕ in atTop,
        P {ω | ∃ m σ : ℝ, |m| ≤ δ ∧ |σ-1| ≤ δ ∧
          K - c * (n * (m^2 + (σ-1)^2)) ≤ sharpGain NonSmooth.Laplace.loss s n ω m σ} < η := by
  revert s
  rw [law_equal_rates]
  intro s
  obtain ⟨b,k,hb,hk,h⟩ := GB2Cubic.sharp_upper one_pos one_pos s
  let δ := min (1/2) (sqrt b / 3)
  have hd : 0 < δ := by unfold δ; positivity
  have hδ : 9 * δ^2 ≤ b := by
    nlinarith only [pow_le_pow_left₀ hd.le (show δ ≤ sqrt b / 3 from min_le_right _ _) 2,
      sq_sqrt hb.le]
  refine ⟨δ,k/2,hd,half_pos hk,?_⟩
  intro η hη
  obtain ⟨K,hK,hN⟩ := h η hη
  refine ⟨K,hK,?_⟩
  filter_upwards [hN] with n hn
  refine lt_of_le_of_lt (measure_mono ?_) hn
  rintro ω ⟨m,σ,hm,hσ,he⟩
  obtain ⟨hp,hl,hu⟩ := distance (min_le_left _ _) hm hσ
  refine ⟨point m σ, ⟨inv_pos.mpr hp,inv_pos.mpr hp⟩, hu.trans hδ, ?_⟩
  rw [sharp_equal_rates s n ω m hp]
  refine le_trans (sub_le_sub_left ?_ _) he
  rw [show k/2 * (n * (m^2 + (σ-1)^2)) = k * (n * ((m^2 + (σ-1)^2)/2)) by ring]
  exact mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hl (Nat.cast_nonneg n)) hk.le

end HuberCore

namespace HuberTail
local notation "N" => gaussianReal 0 1
local notation "V" => EuclideanSpace ℝ (Fin 2)

private theorem single_upper (m x : ℝ) {σ : ℝ} (hσ : 0 < σ) :
    σ^2 * (-log σ - LocScale.Normal.loss ((x-m)/σ) + LocScale.Normal.loss x) ≤
      -(m^2 + (σ-1)^2)/2 + m * normalScore x 0 + (σ^2-1)/2 * normalScore x 1 := by
  have h := log_le_sub_one_of_pos (inv_pos.mpr hσ)
  rw [log_inv] at h
  have hl := mul_le_mul_of_nonneg_left h (sq_nonneg σ)
  rw [mul_sub, show σ^2 * σ⁻¹ = σ by field_simp] at hl
  have he : σ^2 * ((x-m)/σ)^2 = (x-m)^2 := by field_simp
  simp [LocScale.Normal.loss, normalScore]
  linarith only [hl, he]

omit [IsProbabilityMeasure P] in
private theorem score_upper (s : IIDSample P N) {n : ℕ} (hn : 0 < n) (ω : Ω)
    (m : ℝ) {σ : ℝ} (hσ : 0 < σ) :
    σ^2 * sharpGain LocScale.Normal.loss s n ω m σ ≤
      -(n * (m^2 + (σ-1)^2))/2 + (sqrt n * m) * normalizedScore s normalScore n ω 0 +
        (sqrt n * (σ-1)) * ((σ+1)/2 * normalizedScore s normalScore n ω 1) := by
  have hs (i : Fin 2) :
      ∑ j ∈ Finset.range n, normalScore (s.obs j ω) i =
        sqrt n * normalizedScore s normalScore n ω i := by
    simp only [normalizedScore, PiLp.smul_apply, WithLp.ofLp_sum, Finset.sum_apply,
      smul_eq_mul, mul_inv_cancel_left₀ (show sqrt n ≠ 0 by positivity)]
  rw [sharpGain, Finset.mul_sum]
  refine (Finset.sum_le_sum (fun i _ ↦ single_upper m (s.obs i ω) hσ)).trans_eq ?_
  rw [Finset.sum_add_distrib, Finset.sum_add_distrib, Finset.sum_const, Finset.card_range,
    nsmul_eq_mul, ← Finset.mul_sum, ← Finset.mul_sum, hs, hs]
  ring

private theorem scalar_upper (u z : ℝ) : -u^2/2 + u*z ≤ z^2 - u^2/4 := by
  nlinarith only [sq_nonneg (u - 2*z)]

omit [IsProbabilityMeasure P] in
private theorem normal_upper (s : IIDSample P N) {n : ℕ} (hn : 0 < n) (ω : Ω)
    {K : ℝ} (hz : ‖normalizedScore s normalScore n ω‖ ≤ K)
    (m : ℝ) {σ : ℝ} (hσ : |σ - 1| ≤ 1 / 2) :
    sharpGain LocScale.Normal.loss s n ω m σ ≤
      20*K^2 - 1/16 * (n * (m^2 + (σ-1)^2)) := by
  let z := normalizedScore s normalScore n ω
  have hK : 0 ≤ K := (norm_nonneg _).trans hz
  have h0 : |z 0| ≤ K := (PiLp.norm_apply_le z 0).trans hz
  have h1 : |z 1| ≤ K := (PiLp.norm_apply_le z 1).trans hz
  have hp : 0 < σ := by linarith [(abs_le.mp hσ).1]
  have hσ₁ : 1/2 ≤ σ := by linarith [(abs_le.mp hσ).1]
  have hσ₂ : σ ≤ 2 := by linarith [(abs_le.mp hσ).2]
  have h2 : |(σ+1)/2 * z 1| ≤ 2*K := by
    rw [abs_mul, abs_of_pos (by positivity : 0 < (σ+1)/2)]
    exact mul_le_mul (by linarith) h1 (abs_nonneg _) (by norm_num)
  have h3 := pow_le_pow_left₀ (abs_nonneg _) h0 2
  have h4 := pow_le_pow_left₀ (abs_nonneg _) h2 2
  rw [sq_abs] at h3 h4
  have ha := scalar_upper (sqrt n * m) (z 0)
  have hb := scalar_upper (sqrt n * (σ-1)) ((σ+1)/2 * z 1)
  rw [mul_pow, sq_sqrt (Nat.cast_nonneg n)] at ha hb
  have hg : σ^2 * sharpGain LocScale.Normal.loss s n ω m σ ≤
      5*K^2 - n * (m^2 + (σ-1)^2)/4 := by
    apply (score_upper s hn ω m hp).trans
    unfold z at ha hb h3 h4
    linarith only [ha,hb,h3,h4]
  apply le_of_mul_le_mul_left _ (pow_pos hp 2)
  apply hg.trans
  have hl := mul_le_mul_of_nonneg_right
    (pow_le_pow_left₀ (by norm_num) hσ₁ 2) (sq_nonneg K)
  have hu := mul_le_mul_of_nonneg_right
    (pow_le_pow_left₀ hp.le hσ₂ 2) (show 0 ≤ n * (m^2 + (σ-1)^2) by positivity)
  linarith only [hl,hu]

/-- Uniform normal likelihood loss in location and standard deviation. -/
theorem sharp_upper (s : IIDSample P N) :
    ∃ δ c : ℝ, 0 < δ ∧ 0 < c ∧ ∀ η : ℝ≥0∞, 0 < η →
      ∃ K : ℝ, 0 ≤ K ∧ ∀ᶠ n : ℕ in atTop,
        P {ω | ∃ m σ : ℝ, |m| ≤ δ ∧ |σ-1| ≤ δ ∧
          K - c * (n * (m^2 + (σ-1)^2)) ≤ sharpGain LocScale.Normal.loss s n ω m σ} < η := by
  refine ⟨1/2,1/16,by norm_num,by norm_num,?_⟩
  intro η hη
  obtain ⟨K,_,hK⟩ := exists_eventually_norm_tail (normalMoments.clt s) hη
  refine ⟨20*K^2 + 1,by positivity,?_⟩
  filter_upwards [hK, eventually_gt_atTop (0:ℕ)] with n h hn
  refine lt_of_le_of_lt (measure_mono ?_) h
  rintro ω ⟨m,σ,_,hσ,he⟩
  change K ≤ ‖normalizedScore s normalScore n ω‖
  apply le_of_not_gt
  intro hz
  linarith only [he.trans (normal_upper s hn ω hz.le m hσ)]

end HuberTail

end Asymptotics
end
