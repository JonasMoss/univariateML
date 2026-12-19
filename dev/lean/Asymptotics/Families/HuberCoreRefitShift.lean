module

public import Asymptotics.Families.HuberCoreRefitMoment
public import Asymptotics.Families.GB2CubicWindow

set_option linter.style.header false

/-! # Uniform stochastic bounds for translated Huber cores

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
namespace Asymptotics.HuberCore
open HuberLaplaceWindow LeftHuberLaplaceMoments Chaining
open GB2Cubic (Box compact_rectangle point point_dist wid loc pair step step_limit
  step_cube step_pos)

attribute [local instance] LeftHuberLaplaceMoments.probability
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {T : ℝ}

def movingMoment (r : ℝ) (n : ℕ) : ℝ :=
  16 * n * (2*r)^5 +
    3 * (n : ℝ)^2 * ((2*r)^3)^2

theorem moving_tail (sample : IIDSample P law) :
    ∃ C : ℝ≥0∞, C ≠ ∞ ∧ ∀ (n : ℕ) (r : ℝ), 0 < r → ∀ δ : ℝ, 0 ≤ δ → ∀ a : ℝ, 0 < a →
      P {ω | ∃ p q : Box, dist p q ≤ δ ∧ a ≤
        |localEmpiricalSum sample (moving r) n p ω - localEmpiricalSum sample (moving r) n q ω|} ≤
          ENNReal.ofReal δ * (ENNReal.ofReal (movingMoment r n) * C) / ENNReal.ofReal (a^4) := by
  obtain ⟨C, hC, h⟩ := planar_modulus compact_rectangle P
  refine ⟨C, hC, ?_⟩
  intro n r hr
  have h₂ (p q : Box) : (∫ x, (moving r p x - moving r q x)^2 ∂law) ≤
      (2*r)^3 * dist p q ^ 2 := by
    simpa only [sq_abs] using moving_moment hr p q (k := 2) (by decide)
  have h₄ (p q : Box) : (∫ x, (moving r p x - moving r q x)^4 ∂law) ≤
      (2*r)^5 * dist p q ^ 4 := by
    simpa only [Even.pow_abs (by decide : Even 4)] using moving_moment hr p q (k := 4) (by decide)
  exact h _ _ (sum_kolmogorov sample (moving r) (moving_meas hr)
    (moving_four hr) (by positivity) h₂ h₄ n)
    (moving_continuous hr sample n)

theorem movingMoment_limit (T : ℝ) :
    Tendsto (fun n ↦ movingMoment (step n * T) n) atTop
      (𝓝 (3 * ((2*T)^3)^2)) := by
  have hs := (tendsto_nhdsWithin_iff.mp step_limit).1
  have h := ((hs.pow 2).mul_const (16 * (2*T)^5)).add_const
    (3 * ((2*T)^3)^2)
  simp only [zero_pow (by decide : 2 ≠ 0), zero_mul, zero_add] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  unfold movingMoment
  calc
    _ = step n ^ 2 * (16 * (2*T)^5) * ((n:ℝ)*step n^3) +
        3 * ((2*T)^3)^2 * ((n:ℝ)*step n^3)^2 := by rw [step_cube hn]; ring
    _ = _ := by ring

def fluctuation (sample : IIDSample P law) (n : ℕ) (ω : Ω) (m u : ℝ) :=
  ∑ i ∈ Finset.range n, (bump u (sample.obs i ω - m) - ∫ x, bump u (x-m) ∂law)

omit [IsProbabilityMeasure P] in
theorem represent {r m u : ℝ} (sample : IIDSample P law) (n : ℕ) (ω : Ω)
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

theorem negligible_centered (hT : 0 < T)
    (sample : IIDSample P law) {d : ℕ → ℝ} (hd : Tendsto d atTop (𝓝 0))
    (hd0 : ∀ n, 0 ≤ d n) {a : ℝ} (ha : 0 < a) :
    Tendsto (fun n ↦ P {ω | ∃ m u, |m| ≤ step n * T * d n ∧ u ∈ Icc 0 (step n * T) ∧
      a ≤ |fluctuation sample n ω m u - fluctuation sample n ω 0 u|}) atTop (𝓝 0) := by
  obtain ⟨C, hC, h⟩ := moving_tail sample
  have hf := (movingMoment_limit T).eventually
    (gt_mem_nhds (lt_add_one (3 * ((2*T)^3)^2)))
  let U := 3 * ((2*T)^3)^2 + 1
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
end Asymptotics.HuberCore
end
