module

public import Asymptotics.Families.GenBetaGammaDensity
public import Asymptotics.Families.GenBetaGammaEmpirical
import TauCeti.Probability.Distributions.Gamma.Basic

set_option linter.style.header false

/-! # Uniform comparison of shifted exponentials with gamma trials

Every feasible shift is at most the sample minimum. With high
probability this is small relative to the sample mean, so reducing
the rate by a fixed factor offsets the shift simultaneously at all
positive rates, up to an arbitrarily small cost per observation.

## Deviations

The comparison uses a gamma trial of shape one. It is available when
the shape can vary. A shifted exponential is feasible only if its
lower endpoint does not exceed any observation.
-/

public section
open MeasureTheory ProbabilityTheory Real Set Filter Topology TauCeti.Probability
namespace Asymptotics.GenBetaGamma

variable {q r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "μ" => gammaMeasure q r

theorem feasible_shift_small (hq : 0 < q) (hr : 0 < r) (s : IIDSample P μ)
    {a : ℝ} (ha : 0 < a) :
    ∀ᶠ i in Face.highProbability P, ∀ c : ℝ, (∀ j < i.1, c ≤ s.obs j i.2) → c < a := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  let f (x : ℝ) := max (a - x) 0
  have hc : Continuous f := by unfold f; fun_prop
  have hi : Integrable f μ := by
    refine (integrable_const a).mono' hc.aestronglyMeasurable ?_
    filter_upwards [ae_pos_gammaMeasure q r] with x hx
    rw [Real.norm_eq_abs, abs_of_nonneg (show 0 ≤ f x from le_max_right _ _)]
    exact max_le (by linarith) ha.le
  have hn (x : ℝ) : 0 ≤ f x := le_max_right _ _
  have hp : 0 < ∫ x, f x ∂μ := by
    refine (integral_nonneg hn).lt_of_ne' ?_
    intro he
    have hz := (integral_eq_zero_iff_of_nonneg hn hi).mp he
    have hh := GenBetaGammaScore.gamma_eq_of_ae hq hr hc.continuousOn
      (c := 0) hz (a / 2) (half_pos ha)
    exact (show 0 < f (a / 2) from lt_max_of_lt_left (by linarith)).ne' hh
  filter_upwards [s.empiricalMean_highProbability hc.measurable hi hp] with i hi c h
  by_contra! hh
  have he : empiricalMean s f i.1 i.2 = 0 := by
    have hz : ∀ j ∈ Finset.range i.1, f (s.obs j i.2) = 0 := fun j hj ↦
      max_eq_right (sub_nonpos.mpr (hh.trans (h j (Finset.mem_range.mp hj))))
    rw [empiricalMean, Finset.sum_eq_zero hz, smul_zero]
  rw [he, zero_sub, abs_neg, abs_of_pos hp] at hi
  exact lt_irrefl _ hi

theorem shift_cover (hq : 0 < q) (hr : 0 < r) (s : IIDSample P μ)
    {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in Face.highProbability P, ∀ c t : ℝ, 0 ≤ c → 0 < t → (∀ j < i.1, c ≤ s.obs j i.2) →
      ∃ u > 0, (∑ j ∈ Finset.range i.1, (log t - t * (s.obs j i.2 - c))) ≤
        (∑ j ∈ Finset.range i.1, log (gammaPDFReal 1 u (s.obs j i.2))) + i.1 * δ := by
  have hp : 0 < 1 - exp (-δ) :=
    sub_pos.mpr (by simpa using exp_lt_exp.mpr (neg_lt_zero.mpr hd))
  have hmean : 0 < q / r / 2 := by positivity
  have hi : Integrable (fun x : ℝ ↦ x) μ := by simpa using integrable_pow_gammaMeasure hq hr 1
  have hx : ∀ᵐ ω ∂P, ∀ j : ℕ, 0 < s.obs j ω := ae_all_iff.mpr fun j ↦
    ((s.law j).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioi)).mpr
      (ae_pos_gammaMeasure q r)
  have hx' : ∀ᶠ i in Face.highProbability P, ∀ j : ℕ, 0 < s.obs j i.2 :=
    Face.highProbability_iff.mpr (tendsto_const_nhds.congr fun _ ↦ (ae_iff.mp hx).symm)
  filter_upwards [feasible_shift_small hq hr s (mul_pos hp hmean),
    s.empiricalMean_highProbability measurable_id hi hmean, hx',
    Face.highProbability_atTop P (eventually_gt_atTop 0)] with i hc hm hy hn c t _ ht h
  have hu := mul_pos ht (exp_pos (-δ))
  refine ⟨t * exp (-δ), hu, ?_⟩
  have hlog (j : ℕ) : log (gammaPDFReal 1 (t * exp (-δ)) (s.obs j i.2)) =
      log t - δ - t * exp (-δ) * s.obs j i.2 := by
    rw [gamma_log one_pos hu (hy j)]
    simp [log_mul ht.ne' (exp_ne_zero _), sub_eq_add_neg]
  change |empiricalMean s (fun x ↦ x) i.1 i.2 - ∫ x, x ∂μ| < _ at hm
  rw [integral_id_gammaMeasure hq hr] at hm
  have hbound : q / r / 2 ≤ empiricalMean s (fun x ↦ x) i.1 i.2 := by
    linarith [(abs_lt.mp hm).1]
  rw [empiricalMean, smul_eq_mul, ← div_eq_inv_mul, le_div_iff₀ (by positivity)] at hbound
  have hdiff : c * i.1 ≤ (1 - exp (-δ)) * (∑ j ∈ Finset.range i.1, s.obs j i.2) :=
    (mul_le_mul_of_nonneg_right (hc c h).le (Nat.cast_nonneg i.1)).trans
      (by rw [mul_assoc]; exact mul_le_mul_of_nonneg_left hbound hp.le)
  simp only [hlog, Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const,
    Finset.card_range, nsmul_eq_mul]
  linarith only [mul_le_mul_of_nonneg_left hdiff ht.le]

end Asymptotics.GenBetaGamma
end
