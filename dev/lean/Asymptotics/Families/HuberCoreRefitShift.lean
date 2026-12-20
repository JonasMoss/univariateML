module

public import Asymptotics.Families.HuberCoreRefitMoment
public import Asymptotics.Families.CubicMovingKernel

set_option linter.style.header false

/-! # Uniform stochastic bounds for translated Huber cores

The fourth moment modulus holds on rectangles of any size. On the
cube-root width scale, any shift that is little-oh of that scale has
a negligible effect on the centered layer sum, uniformly in the width.
On the ball m² + t³ ≤ U/n the same bound peels over dyadic losses.

## Deviations

This controls the centered term. The mean requires cancellation under
translation and is treated separately.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal
namespace Asymptotics.HuberCore
open HuberLaplaceWindow LeftHuberLaplaceMoments
open GB2Cubic (MovingKernel step)

attribute [local instance] LeftHuberLaplaceMoments.probability
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {T : ℝ}

def fluctuation (sample : IIDSample P law) (n : ℕ) (ω : Ω) (m u : ℝ) :=
  ∑ i ∈ Finset.range n, (bump u (sample.obs i ω - m) - ∫ x, bump u (x-m) ∂law)

omit [IsProbabilityMeasure P] in
theorem moving_kernel (sample : IIDSample P law) : MovingKernel sample bump 8 32 where
  nonneg := by norm_num
  zero x := by simp [bump]
  meas _ hr := moving_meas hr
  four _ hr := moving_four hr
  second r hr p q := by
    have h := moving_moment hr p q (k := 2) (by decide)
    rw [show (2*r)^(2+1) = r^3*8 by ring] at h
    simp only [sq_abs] at h
    exact h
  fourth r hr p q := by
    have h := moving_moment hr p q (k := 4) (by decide)
    rw [show (2*r)^(4+1) = r^5*32 by ring] at h
    simp only [Even.pow_abs (by decide : Even 4)] at h
    exact h
  cont _ hr := moving_continuous hr sample

theorem negligible_centered (hT : 0 < T)
    (sample : IIDSample P law) {d : ℕ → ℝ} (hd : Tendsto d atTop (𝓝 0))
    (hd0 : ∀ n, 0 ≤ d n) {a : ℝ} (ha : 0 < a) :
    Tendsto (fun n ↦ P {ω | ∃ m u, |m| ≤ step n * T * d n ∧ u ∈ Icc 0 (step n * T) ∧
      a ≤ |fluctuation sample n ω m u - fluctuation sample n ω 0 u|}) atTop (𝓝 0) :=
  (moving_kernel sample).negligible hT hd hd0 ha

theorem layer_bound (s : IIDSample P law)
    {c : ℝ} (hc : 0 < c) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop,
      P {ω | ∃ z : ℝ × Ici (0:ℝ), z.1^2 + (z.2:ℝ)^3 ≤ 1/2 ∧
        2*c * max M (n*(z.1^2 + (z.2:ℝ)^3)) ≤ |fluctuation s n ω z.1 z.2|} < η :=
  (moving_kernel s).layer_bound hc hη

end
end Asymptotics.HuberCore
end
