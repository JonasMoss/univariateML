module

public import Asymptotics.Families.PowbendProfileTest

set_option linter.style.header false

/-!
# Cutoff localization with a free exponent

Test at the deterministic cutoff whose β power equals ε divided by
root n. Below the critical exponent, a block of large ranks gives
enough separation. At the critical exponent use the divergence of the
second moment. The probability that the MLE exceeds this cutoff tends
to zero for each positive ε.

## Deviations

The theorem controls the cutoff and its effect on the exponent score.
It does not identify a nondegenerate limit at a faster scale.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Singular

noncomputable section

variable {s t q β : ℝ} {n : ℕ}

open Heavy

namespace Control

variable (c : Control s) {ε : ℝ}

def threshold (ε : ℝ) (n : ℕ) := (ε / sqrt (n:ℝ)) ^ (c.β⁻¹)

theorem threshold_pos (hε : 0 < ε) (hn : 0 < n) : 0 < c.threshold ε n := by
  unfold threshold
  positivity

theorem threshold_pow (hε : 0 < ε) (n : ℕ) :
    c.threshold ε n ^ c.β = ε / sqrt (n:ℝ) := by
  rw [threshold, ← rpow_mul (by positivity), inv_mul_cancel₀ c.pos.ne', rpow_one]

theorem threshold_scale (hε : 0 < ε) (hn : 0 < n) :
    sqrt (n:ℝ) * c.threshold ε n ^ c.β = ε := by
  rw [c.threshold_pow hε, mul_div_cancel₀ _ (by positivity : sqrt (n:ℝ) ≠ 0)]

theorem threshold_zero (hε : 0 < ε) : Tendsto (c.threshold ε) atTop (𝓝[>] 0) := by
  have h : Tendsto (fun n : ℕ ↦ ε / sqrt (n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  exact tendsto_nhdsWithin_iff.mpr ⟨h.rpow_const_nhds_zero (inv_pos.mpr c.pos),
    (eventually_gt_atTop (0:ℕ)).mono fun _ hn ↦ c.threshold_pos hε hn⟩

theorem divergence (hε : 0 < ε) :
    Tendsto (fun n : ℕ ↦ (n:ℝ) * (1 - A s (c.threshold ε n))) atTop atTop := by
  have h0 := c.threshold_zero hε
  rcases c.gap with hg|⟨hb, hu⟩
  · have hpow := (tendsto_rpow_neg_nhdsGT_zero (sub_neg.mpr hg)).comp h0
    have hc := cost_pos c.shape
    refine tendsto_atTop_mono' atTop ?_ (hpow.const_mul_atTop
      (show 0 < ε^2 / cost s by positivity))
    filter_upwards [eventually_gt_atTop (0:ℕ), h0.eventually
      (mem_nhdsWithin_of_mem_nhds (Iic_mem_nhds (by norm_num : (0:ℝ) < 1/2)))] with n hn hr
    have hp := c.threshold_pos hε hn
    have hh := mul_le_mul_of_nonneg_left (polynomial c.shape hp hr) (Nat.cast_nonneg n)
    refine le_trans (le_of_eq ?_) hh
    simp only [Function.comp_apply]
    rw [rpow_sub hp, mul_comm 2 c.β, rpow_mul hp.le, rpow_ofNat,
      c.threshold_pow hε, div_pow, sq_sqrt (Nat.cast_nonneg n)]
    field_simp
  · have hl := (separation c.shape hu).comp h0
    refine (hl.const_mul_atTop (by positivity : 0 < ε^2)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have h := c.threshold_pow hε n
    rw [hb, rpow_one] at h
    simp only [Function.comp_apply, h, div_pow, sq_sqrt (Nat.cast_nonneg n)]
    field_simp

end Control

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (sample : IIDSample P (law (s, 0))) (m : EstimatorSequence Ω Param)

theorem small_cutoff (c : Control s) (hm : MaximizesInProbability sample logMass domain m)
    {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | c.threshold ε n ≤ (m.estimate n ω).2}) atTop (𝓝 0) := by
  refine profile_test sample m c hm (ε := ε) ?_ ?_ ?_ (c.divergence hε)
  · exact (eventually_gt_atTop (0:ℕ)).mono fun _ hn ↦ c.threshold_pos hε hn
  · exact (c.threshold_zero hε).eventually
      (mem_nhdsWithin_of_mem_nhds (Iic_mem_nhds zero_lt_one))
  · exact (eventually_gt_atTop (0:ℕ)).mono fun _ hn ↦ (c.threshold_scale hε hn).le

/-- To control a rare event, work at a bounded score and near truth
with an arbitrarily small upper bound on the scaled cutoff power. -/
theorem localized (c : Control s) (hm : MaximizesInProbability sample logMass domain m)
    (E : ℕ → Set Ω)
    (h : ∀ R : ℝ, 0 ≤ R → ∃ δ : ℝ, 0 < δ ∧ ∃ ε : ℝ, 0 < ε ∧
      ∀ n : ℕ, 0 < n → ∀ ω,
        |(m.estimate n ω).1 - s| < δ → 0 ≤ (m.estimate n ω).2 →
        (m.estimate n ω).2 ≤ 1 →
        IsMaxOn (logLik (data sample n ω)) domain (m.estimate n ω) →
        |score sample n ω| ≤ R →
        sqrt (n : ℝ) * (m.estimate n ω).2 ^ c.β ≤ ε → ω ∉ E n) :
    Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) := by
  apply sieve sample m c.shape hm
  intro R hR
  obtain ⟨δ, hδ, ε, hε, hx⟩ := h R hR
  refine ⟨δ, hδ, _, small_cutoff sample m c hm hε, ?_⟩
  have ht := (c.threshold_zero hε).eventually
    (mem_nhdsWithin_of_mem_nhds (Iic_mem_nhds zero_lt_one))
  filter_upwards [ht, eventually_gt_atTop (0:ℕ)] with n ht' hn
  intro ω hq hw hmax hz ho
  have hu : (m.estimate n ω).2 ≤ c.threshold ε n := (lt_of_not_ge ho).le
  apply hx n hn ω hq hw (hu.trans ht') hmax hz
  exact le_trans (mul_le_mul_of_nonneg_left (rpow_le_rpow hw hu c.pos.le)
    (sqrt_nonneg _)) (c.threshold_scale hε hn).le

theorem scaled_le (c : Control s) (ht : 0 ≤ t) (ht' : t ≤ 1) {ε : ℝ}
    (he : sqrt (n : ℝ) * t ^ c.β ≤ ε) : sqrt (n : ℝ) * t ≤ ε := by
  rcases ht.eq_or_lt with h|h
  · simpa [← h, zero_rpow c.pos.ne'] using he
  have hl := rpow_le_rpow_of_exponent_ge h ht' c.le
  rw [rpow_one] at hl
  exact le_trans (mul_le_mul_of_nonneg_left hl (sqrt_nonneg _)) he

theorem joint_cutoff (hs : 1 < s) (hu : s ≤ 3)
    (hm : MaximizesInProbability sample logMass domain m) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ sqrt (n:ℝ) * (m.estimate n ω).2)
      atTop (fun _ ↦ 0) := by
  obtain ⟨c⟩ := has_control hs hu
  rw [tendstoInMeasure_iff_dist]
  intro η hη
  apply localized sample m c hm
  intro _ _
  refine ⟨1, zero_lt_one, η/2, half_pos hη, ?_⟩
  intro n _ ω _ hw hw' _ _ he
  change ¬ η ≤ dist (sqrt (n:ℝ) * (m.estimate n ω).2) 0
  rw [Real.dist_eq, sub_zero, abs_of_nonneg (mul_nonneg (sqrt_nonneg _) hw)]
  exact not_le.mpr ((scaled_le c hw hw' he).trans_lt (half_lt_self hη))

end
end Asymptotics.Powbend.Singular

end
