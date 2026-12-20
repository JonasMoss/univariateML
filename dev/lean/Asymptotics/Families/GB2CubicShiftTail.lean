module

public import Asymptotics.Families.GB2CubicShiftMoment
public import Asymptotics.Families.CubicMovingKernel

set_option linter.style.header false

/-! # Uniform stochastic bounds for moving joins

The fourth moment modulus holds on rectangles of any size. On the
cube-root width scale, any shift that is little-oh of that scale has
a negligible effect on the centered layer sum, uniformly in the width.
On the ball m² + t³ ≤ U/n both the join shift and the width fit in the
moving rectangle of radius (U/n)^(1/3), which gives a peeling bound.

## Deviations

This controls the centered term. The mean requires cancellation under
translation and is treated separately.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B T : ℝ}

def fluctuation (sample : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (m u : ℝ) :=
  ∑ i ∈ Finset.range n, (layer u (sample.obs i ω - m) - ∫ x, layer u (x-m) ∂law A B)

omit [IsProbabilityMeasure P] in
theorem moving_kernel (hA : 0 < A) (hB : 0 < B) (sample : IIDSample P (law A B)) :
    MovingKernel sample layer (varianceBound A B) (lip^2 * varianceBound A B) where
  nonneg := by have := vb_nonneg hA hB; positivity
  zero := layer_zero
  meas r _ := moving_meas r
  four _ hr := moving_four hA hB hr
  second _ hr := moving_second hA hB hr
  fourth _ hr := moving_fourth hA hB hr
  cont _ hr := moving_continuous hA hB hr sample

theorem negligible_centered (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (sample : IIDSample P (law A B)) {d : ℕ → ℝ} (hd : Tendsto d atTop (𝓝 0))
    (hd0 : ∀ n, 0 ≤ d n) {a : ℝ} (ha : 0 < a) :
    Tendsto (fun n ↦ P {ω | ∃ m u, |m| ≤ step n * T * d n ∧ u ∈ Icc 0 (step n * T) ∧
      a ≤ |fluctuation sample n ω m u - fluctuation sample n ω 0 u|}) atTop (𝓝 0) := by
  let _ := probability hA hB
  exact (moving_kernel hA hB sample).negligible hT hd hd0 ha

theorem layer_bound (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {c : ℝ} (hc : 0 < c) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop,
      P {ω | ∃ z : ℝ × Ici (0:ℝ), z.1^2 + (z.2:ℝ)^3 ≤ 1/2 ∧
        2*c * max M (n*(z.1^2 + (z.2:ℝ)^3)) ≤ |fluctuation s n ω z.1 z.2|} < η := by
  let _ := probability hA hB
  exact (moving_kernel hA hB s).layer_bound hc hη

end
end Asymptotics.GB2Cubic
end
