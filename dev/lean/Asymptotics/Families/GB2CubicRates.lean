module

public import Asymptotics.Families.GB2CubicLocal

set_option linter.style.header false

/-! # Simultaneous root-n and cube-root bounds

Inside one fixed neighborhood every fit competitive with truth to
bounded total error lies in a tight rescaled window. A uniform
consistency assumption removes the neighborhood restriction.

## Deviations

Global consistency is a hypothesis of the second result only. There
is no assumption on how competitors are selected or on uniqueness.
-/

public section
open Real Filter Topology MeasureTheory Set
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B : ℝ}

theorem competitor_rates (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∃ b : ℝ, 0 < b ∧ ∀ W : ℝ, 0 ≤ W → ∀ η : ℝ≥0∞, 0 < η →
      ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop,
        P {ω | ∃ q ∈ fixedRateDomain, ∃ t : ℝ, 0 ≤ t ∧ energy q t ≤ b ∧
          jointLog n (data s ω) 0 (0,A,B) ≤ jointLog n (data s ω) t (regular A B q) + W ∧
          ¬ (‖q-center‖ ≤ M / sqrt (n:ℝ) ∧ t ≤ step n*M)} < η := by
  obtain ⟨b,k,hb,hk,h⟩ := joint_upper hA hB s
  refine ⟨b,hb,?_⟩
  intro W hW η hη
  obtain ⟨K,hK,h'⟩ := h _ hη
  let M := max 1 ((K+W)/k)
  have hM : 1 ≤ M := le_max_left _ _
  have hM' := one_pos.trans_le hM
  refine ⟨M,hM',?_⟩
  filter_upwards [h',eventually_gt_atTop 0] with n hn hn'
  have hp : 0 < (n:ℝ) := by exact_mod_cast hn'
  refine lt_of_le_of_lt (measure_mono ?_) hn
  rintro ω ⟨q,hq,t,ht,he,hw,hout⟩
  refine ⟨q,hq,t,ht,he,le_of_not_gt fun hh ↦ hout ?_⟩
  have hx : n * energy q t ≤ M := le_trans ((le_div_iff₀ hk).mpr
    (by linarith only [hh,hw])) (le_max_right _ _)
  constructor
  · rw [le_div_iff₀ (sqrt_pos.mpr hp)]
    apply le_of_sq_le_sq _ hM'.le
    rw [mul_pow,sq_sqrt hp.le,mul_comm]
    exact (mul_le_mul_of_nonneg_left (show ‖q-center‖^2 ≤ energy q t from
      le_add_of_nonneg_right (by positivity)) hp.le).trans (hx.trans (by nlinarith))
  · have ht' : n * t^3 ≤ M := (mul_le_mul_of_nonneg_left
      (show t^3 ≤ energy q t from le_add_of_nonneg_left (sq_nonneg _)) hp.le).trans hx
    have hy : n * (step n*M)^3 = M^3 := by rw [mul_pow,← mul_assoc,step_cube hn',one_mul]
    have hm3 : M ≤ M^3 := by nlinarith [mul_le_mul_of_nonneg_left hM (sq_nonneg M)]
    exact le_of_not_gt fun hh ↦ (not_lt_of_ge (ht'.trans (hm3.trans hy.ge)))
      (mul_lt_mul_of_pos_left (pow_lt_pow_left₀ hh
        (mul_pos (step_pos hn') hM').le (by decide)) hp)

theorem consistent_rates (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {S : ℕ → Ω → Set (Triple × ℝ)} {W : ℝ} (hW : 0 ≤ W)
    (hfit : ∀ b : ℝ, 0 < b → Tendsto (fun n ↦ P {ω | ¬ ∀ z ∈ S n ω,
      z.1 ∈ fixedRateDomain ∧ 0 ≤ z.2 ∧ energy z.1 z.2 ≤ b ∧
      jointLog n (data s ω) 0 (0,A,B) ≤ jointLog n (data s ω) z.2 (regular A B z.1) + W})
      atTop (𝓝 0)) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop, P {ω | ¬ ∀ z ∈ S n ω,
      ‖z.1-center‖ ≤ M / sqrt (n:ℝ) ∧ z.2 ≤ step n*M} < η := by
  obtain ⟨b,hb,h⟩ := competitor_rates hA hB s
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨M,hM,hm⟩ := h W hW _ hη'
  refine ⟨M,hM,?_⟩
  filter_upwards [hm,(hfit b hb).eventually (gt_mem_nhds hη')] with n hn hn'
  have hh := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hh
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hh
  intro ω hw
  refine or_iff_not_imp_left.mpr fun hnothing ↦ ?_
  -- A failure of either rate at a valid competitor is in the first event.
  intro hgood
  apply hw
  intro z hz
  obtain ⟨hq,ht,he,hw⟩ := hgood z hz
  exact of_not_not fun hbad ↦ hnothing ⟨z.1,hq,z.2,ht,he,hw,hbad⟩

end Asymptotics.GB2Cubic
end
