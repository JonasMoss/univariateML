module

public import Asymptotics.Families.Supp3STSymmetric
public import Asymptotics.Families.EMGNormalMomentsSign
public import Asymptotics.Face.BoundProbability
import all Asymptotics.Families.Supp3BhattVarianceChart

set_option linter.style.header false

/-! # The empirical kurtosis sign at normal truth

The fourth efficient skew-t score is minus 45 times the Bhattacharjee
normal-face score. The existing fourth cumulant comparison therefore
applies to the same sample, with the sign reversed.

## Deviations

The sample is standard normal. A zero empirical variance is assigned
kurtosis zero. The sign equivalence holds with probability tending to one.
-/

@[expose] public section
open Filter Topology MeasureTheory Real
open ProbabilityTheory (gaussianReal)
open scoped ENNReal
namespace Asymptotics.SkewTSym

open EMGNormalMoments (moment centre excess scaled quartic_sign quartic_strip)
open Supp3STSymmetric (efficientScore)
open Face (highProbability highProbability_iff)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Fourth central moment divided by the squared second central moment.
Both use divisor n. -/
noncomputable def sampleKurtosis {n : ℕ} (x : Fin n → ℝ) : ℝ :=
  moment x (centre x false) 4 / (moment x (centre x false) 2) ^ 2

theorem kurtosis_gt_iff {n : ℕ} (x : Fin n → ℝ) :
    3 < sampleKurtosis x ↔ 0 < excess x false := by
  unfold sampleKurtosis excess
  by_cases h : moment x (centre x false) 2 = 0
  · have he : moment x (centre x false) 4 = 0 := by
      unfold moment at h ⊢
      rcases div_eq_zero_iff.mp h with h | h
      · have hs := (Finset.sum_eq_zero_iff_of_nonneg
          (fun i (_ : i ∈ Finset.univ) ↦ sq_nonneg (x i - centre x false))).mp h
        rw [Finset.sum_eq_zero (fun i hi ↦ by rw [sq_eq_zero_iff.mp (hs i hi)]; norm_num)]
        exact zero_div _
      rw [h, div_zero]
    norm_num [h, he]
  rw [lt_div_iff₀ (sq_pos_of_ne_zero h), sub_pos]

omit [IsProbabilityMeasure P] in
theorem quartic_eq (s : IIDSample P (gaussianReal 0 1)) (n : ℕ) (ω : Ω) :
    normalizedScore s efficientScore n ω 3 =
      -45 * scaled (fun j : Fin n ↦ s.obs j ω) Supp3BhattVarianceChart.score := by
  have h (x : ℝ) : efficientScore x 3 = -45 * Supp3BhattVarianceChart.score x := by
    simp [efficientScore, Supp3BhattVarianceChart.score]
    ring
  rw [normalizedScore_eq_fin]
  simp only [finNormalizedScore, scaled, PiLp.smul_apply, WithLp.ofLp_sum, Finset.sum_apply,
    smul_eq_mul, h, ← Finset.mul_sum]
  by_cases hn : n = 0
  · simp [hn]
  have hp : 0 < (n : ℝ) := by positivity
  have hs := sqrt_pos.mpr hp
  field_simp
  rw [sq_sqrt hp.le]
  ring

theorem kurtosis_sign (s : IIDSample P (gaussianReal 0 1)) :
    ∀ᶠ i in highProbability P, 3 < sampleKurtosis (fun j : Fin i.1 ↦ s.obs j i.2) ↔
      0 < normalizedScore s efficientScore i.1 i.2 3 := by
  let z (n : ℕ) (ω : Ω) := scaled (fun j : Fin n ↦ s.obs j ω) Supp3BhattVarianceChart.score
  have hn : ∀ᶠ i in highProbability P, z i.1 i.2 ≠ 0 := by
    rw [highProbability_iff]
    refine tendsto_order.mpr ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le zero_le, ?_⟩
    intro η hη
    obtain ⟨γ, hγ, hg⟩ := quartic_strip s hη
    filter_upwards [hg] with n h
    refine lt_of_le_of_lt (measure_mono ?_) h
    intro ω hw
    change |z n ω| ≤ γ
    rw [not_not.mp hw, abs_zero]
    exact hγ.le
  have hq : ∀ᶠ i in highProbability P, 0 < excess (fun j : Fin i.1 ↦ s.obs j i.2) false ↔
      z i.1 i.2 ≤ 0 := quartic_sign s false
  filter_upwards [hn, hq] with i hi he
  rw [kurtosis_gt_iff, he, quartic_eq]
  change z i.1 i.2 ≤ 0 ↔ 0 < -45 * z i.1 i.2
  rw [le_iff_lt_or_eq, or_iff_left hi]
  constructor <;> intro h <;> linarith

end Asymptotics.SkewTSym
end
