module

public import Asymptotics.Families.GB2CubicShiftMoment
public import Asymptotics.Families.GB2CubicWindow

set_option linter.style.header false

/-! # Uniform stochastic bounds for moving joins

The fourth moment modulus holds on rectangles of any size. On the
cube-root width scale, any shift that is little-oh of that scale has
a negligible effect on the centered layer sum, uniformly in the width.

## Deviations

This controls the centered term. The mean requires cancellation under
translation and is treated separately.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
open scoped NNReal ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift Chaining
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B T : ℝ}

def moment (A B r : ℝ) (n : ℕ) : ℝ :=
  16 * n * (r^5 * (lip^2 * varianceBound A B)) +
    3 * (n : ℝ)^2 * (r^3 * varianceBound A B)^2

theorem moving_tail (hA : 0 < A) (hB : 0 < B) (sample : IIDSample P (law A B)) :
    ∃ C : ℝ≥0∞, C ≠ ∞ ∧ ∀ (n : ℕ) (r : ℝ), 0 < r → ∀ δ : ℝ, 0 ≤ δ → ∀ a : ℝ, 0 < a →
      P {ω | ∃ p q : Box, dist p q ≤ δ ∧ a ≤
        |localEmpiricalSum sample (moving r) n p ω - localEmpiricalSum sample (moving r) n q ω|} ≤
          ENNReal.ofReal δ * (ENNReal.ofReal (moment A B r n) * C) / ENNReal.ofReal (a^4) := by
  let _ := probability hA hB
  obtain ⟨C, hC, h⟩ := planar_modulus compact_rectangle P
  refine ⟨C, hC, ?_⟩
  intro n r hr
  have hb := vb_nonneg hA hB
  exact h _ _ (sum_kolmogorov sample (moving r) (moving_meas r)
    (moving_four hA hB hr) (by positivity) (moving_second hA hB hr) (moving_fourth hA hB hr) n)
    (moving_continuous hA hB hr sample n)

theorem moment_limit (A B T : ℝ) :
    Tendsto (fun n ↦ moment A B (step n * T) n) atTop
      (𝓝 (3 * (T^3 * varianceBound A B)^2)) := by
  have hs := (tendsto_nhdsWithin_iff.mp step_limit).1
  have h := ((hs.pow 2).mul_const (16 * T^5 * (lip^2 * varianceBound A B))).add_const
    (3 * (T^3 * varianceBound A B)^2)
  simp only [zero_pow (by decide : 2 ≠ 0), zero_mul, zero_add] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  unfold moment
  calc
    _ = step n ^ 2 * (16 * T^5 * (lip^2 * varianceBound A B)) * ((n:ℝ)*step n^3) +
        3 * (T^3 * varianceBound A B)^2 * ((n:ℝ)*step n^3)^2 := by rw [step_cube hn]; ring
    _ = _ := by ring

def fluctuation (sample : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (m u : ℝ) :=
  ∑ i ∈ Finset.range n, (layer u (sample.obs i ω - m) - ∫ x, layer u (x-m) ∂law A B)

omit [IsProbabilityMeasure P] in
theorem represent {r m u : ℝ} (sample : IIDSample P (law A B)) (n : ℕ) (ω : Ω)
    (hr : 0 < r) (hm : |m| / r ≤ 1) (hu : u ∈ Icc 0 r) :
    ∃ p q : Box, dist p q = |m|/r ∧
      localEmpiricalSum sample (moving r) n p ω = fluctuation sample n ω m u ∧
      localEmpiricalSum sample (moving r) n q ω = fluctuation sample n ω 0 u := by
  have hw : u/r ∈ Icc 0 1 := ⟨div_nonneg hu.1 hr.le, (div_le_one hr).mpr hu.2⟩
  have hx : |m/r| ≤ 1 := by rwa [abs_div, abs_of_pos hr]
  refine ⟨point (m/r) (u/r) hx hw, point 0 (u/r) (by norm_num) hw, ?_, ?_, ?_⟩
  · rw [point_dist, sub_zero, abs_div, abs_of_pos hr]
  · simp [localEmpiricalSum, moving, point, wid, loc, pair, fluctuation, mul_div_cancel₀ _ hr.ne']
  · simp [localEmpiricalSum, moving, point, wid, loc, pair, fluctuation, mul_div_cancel₀ _ hr.ne']

theorem negligible_centered (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (sample : IIDSample P (law A B)) {d : ℕ → ℝ} (hd : Tendsto d atTop (𝓝 0))
    (hd0 : ∀ n, 0 ≤ d n) {a : ℝ} (ha : 0 < a) :
    Tendsto (fun n ↦ P {ω | ∃ m u, |m| ≤ step n * T * d n ∧ u ∈ Icc 0 (step n * T) ∧
      a ≤ |fluctuation sample n ω m u - fluctuation sample n ω 0 u|}) atTop (𝓝 0) := by
  obtain ⟨C, hC, h⟩ := moving_tail hA hB sample
  have hf := (moment_limit A B T).eventually
    (gt_mem_nhds (lt_add_one (3 * (T^3 * varianceBound A B)^2)))
  let U := 3 * (T^3 * varianceBound A B)^2 + 1
  have hc : Continuous (fun x ↦ ENNReal.ofReal x * (ENNReal.ofReal U * C) /
      ENNReal.ofReal (a^4)) :=
    (ENNReal.continuous_div_const _ (by positivity)).comp
      ((ENNReal.continuous_mul_const (by finiteness)).comp ENNReal.continuous_ofReal)
  have ht := (hc.tendsto 0).comp hd
  simp only [ENNReal.ofReal_zero, zero_mul, ENNReal.zero_div, Function.comp_def] at ht
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0, hd.eventually (gt_mem_nhds one_pos), hf]
    with n hn hdn hfn
  have hr := mul_pos (step_pos hn) hT
  refine (measure_mono ?_).trans ((h n _ hr _ (hd0 n) _ ha).trans ?_)
  · rintro ω ⟨m, u, hm, hu, he⟩
    have hmr := (div_le_iff₀ hr).mpr (hm.trans_eq (mul_comm _ _))
    obtain ⟨p, q, hp, h₁, h₂⟩ := represent sample n ω hr (hmr.trans hdn.le) hu
    exact ⟨p, q, hp.le.trans hmr, by rwa [h₁, h₂]⟩
  · exact ENNReal.div_le_div (mul_le_mul' le_rfl
      (mul_le_mul' (ENNReal.ofReal_le_ofReal hfn.le) le_rfl)) le_rfl

end
end Asymptotics.GB2Cubic
end
