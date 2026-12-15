module

public import Asymptotics.Local.Likelihood

set_option linter.style.header false

/-!
# Score inequality under a single affine bound

When the fitted domain agrees locally with a half-space, the line from
the fit towards any feasible local parameter starts in a feasible
direction. At a maximum the directional derivative is nonpositive.
The event on which this works is common to every comparison direction.

## Deviations

The estimator is assumed consistent and exactly maximizing with
probability tending to one. Only the fitting domain near truth has
to agree with the half-space.
-/

public section

open Set Filter Topology MeasureTheory RealInnerProductSpace

namespace Asymptotics.LocalLikelihood

variable {Ω X E : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  {P : Measure Ω} {ν : Measure X} {D : Set E}

private theorem bound_tangent {z p v y : E} {a : ℝ}
    (hd : ∀ᶠ u in 𝓝 z, u ∈ D ↔ 0 ≤ ⟪v, u - p⟫)
    (hz : z ∈ D) (hy : 0 ≤ ⟪v, y⟫) :
    y - a • (z - p) ∈ posTangentConeAt D z := by
  let w := y - a • (z - p)
  have ht : Tendsto (fun t : ℝ ↦ z + t • w) (𝓝[>] 0) (𝓝 z) := by
    simpa using ((show Continuous (fun t : ℝ ↦ z + t • w) by fun_prop).continuousWithinAt
      (x := 0) (s := Ioi 0)).tendsto
  have ha : ∀ᶠ t in 𝓝[>] (0 : ℝ), t * a < 1 :=
    ((continuous_id.mul continuous_const).tendsto' (0 : ℝ) 0 (zero_mul a)).mono_left
      nhdsWithin_le_nhds |>.eventually (gt_mem_nhds zero_lt_one)
  have hx := hd.self_of_nhds.mp hz
  apply mem_posTangentConeAt_of_frequently_mem
  apply Eventually.frequently
  filter_upwards [ht.eventually hd, ha, self_mem_nhdsWithin] with t h hta ht0
  apply h.mpr
  rw [add_sub_right_comm, inner_add_right, real_inner_smul_right]
  unfold w
  rw [inner_sub_right v y, real_inner_smul_right]
  linarith only [mul_nonneg (sub_nonneg.mpr hta.le) hx, mul_nonneg (mem_Ioi.mp ht0).le hy]

/-- The normalized gradient at the fit is in the normal cone of the
local half-space at the scaled estimation error, with probability
tending to one. -/
theorem bound_variational [MeasurableSpace E] {p : InteriorPoint E}
    {L : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p L g H)
    (s : IIDSample P ν) (m : EstimatorSequence Ω E) (v : E)
    (hd : ∀ᶠ z in 𝓝 p.truth, z ∈ D ↔ 0 ≤ ⟪v, z - p.truth⟫)
    (hcons : Consistent P m.estimate p.truth) (hm : MaximizesInProbability s L D m) :
    Tendsto (fun n ↦ P {ω | ¬ (0 ≤ ⟪v, rootNError m.estimate p.truth n ω⟫ ∧
      ∀ y : E, 0 ≤ ⟪v, y⟫ →
        ⟪normalizedScore s (fun t ↦ g t (m.estimate n ω)) n ω,
          y - rootNError m.estimate p.truth n ω⟫ ≤ 0)}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp
    (hd.eventually_nhds.and (Metric.closedBall_mem_nhds p.truth h.radius_pos))
  have hprob := ((tendstoInMeasure_iff_dist.mp hcons) r hr).add hm
  rw [zero_add] at hprob
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hprob
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hω
  by_contra hb
  obtain ⟨hn,hf⟩ := not_or.mp hb
  have hnear := hsub (show m.estimate n ω ∈ Metric.ball p.truth r from
    Metric.mem_ball.mpr (lt_of_not_ge hn))
  obtain ⟨hz,hmax⟩ := not_not.mp hf
  apply hω
  constructor
  · rw [rootNError, real_inner_smul_right]
    exact mul_nonneg (Real.sqrt_nonneg _) (hnear.1.self_of_nhds.mp hz)
  intro y hy
  have hder : HasFDerivAt (sampleLogLikelihood s L n ω)
      (innerSL ℝ (∑ i ∈ Finset.range n, g (s.obs i ω) (m.estimate n ω))) (m.estimate n ω) := by
    rw [map_sum]
    exact HasFDerivAt.fun_sum fun _ _ ↦ h.deriv_log _ _ hnear.2
  rw [normalizedScore, real_inner_smul_left]
  exact mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr (Real.sqrt_nonneg _))
    (hmax.isLocalMaxOn.hasFDerivWithinAt_nonpos hder.hasFDerivWithinAt
      (bound_tangent hnear.1 hz hy))

end Asymptotics.LocalLikelihood
end
