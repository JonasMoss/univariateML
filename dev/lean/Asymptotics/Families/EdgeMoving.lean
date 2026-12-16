module

public import Asymptotics.Families.EdgeIntegral

set_option linter.style.header false

/-!
# A common integrated loss bound for nearby shapes

On a fixed initial interval, uniform continuity changes the integrated loss
by at most a small multiple of the interval length. Once the loss at the
cutoff exceeds the desired slope, monotonicity gives the same lower bound
at every larger argument.

## Deviations

The unit mass normalization and divergence at infinity are assumed only
at the reference shape. The monotonicity hypothesis applies to all
positive shapes.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.ThinEdge

theorem moving_gain {L : ℝ → ℝ → ℝ} {v : ℝ} (hv : 0 < v)
    (hc : ContinuousOn (Function.uncurry L) (Ioi 0 ×ˢ Ici 0))
    (hm : ∀ u : ℝ, 0 < u → MonotoneOn (L u) (Ici 0))
    (ht : Tendsto (L v) atTop atTop)
    (hmass : (∫ x in Ioi (0 : ℝ), Real.exp (-L v x)) = 1) :
    ∃ b : ℝ, 1 < b ∧ ∀ᶠ u in 𝓝 v, ∀ x : ℝ, 0 ≤ x →
      b * x - 1 ≤ ∫ t in (0 : ℝ)..x, L u t := by
  have hc' (u : ℝ) (hu : 0 < u) : ContinuousOn (L u) (Ici 0) :=
    hc.comp (continuous_const.prodMk continuous_id).continuousOn (fun _ ht ↦ ⟨hu, ht⟩)
  have hi {u x y : ℝ} (hu : 0 < u) (hx : 0 ≤ x) (hxy : x ≤ y) :
      IntervalIntegrable (L u) volume x y :=
    ((hc' u hu).mono (Icc_subset_Ici_self.trans
      (Ici_subset_Ici.mpr hx))).intervalIntegrable_of_Icc hxy
  obtain ⟨a, ha, hgain⟩ := integral_gain (hc' v hv) ht hmass
  obtain ⟨b, hb, hba⟩ := exists_between ha
  obtain ⟨T, hT, hLT⟩ := ((eventually_gt_atTop (0 : ℝ)).and
    (ht.eventually (eventually_ge_atTop a))).exists
  let K := Icc (v / 2) (v + 1) ×ˢ Icc 0 T
  have hK : IsCompact K := isCompact_Icc.prod isCompact_Icc
  have hsub : K ⊆ Ioi 0 ×ˢ Ici 0 :=
    fun _ hz ↦ ⟨(half_pos hv).trans_le hz.1.1, hz.2.1⟩
  obtain ⟨δ, hδ, hclose⟩ := Metric.uniformContinuousOn_iff.mp
    (hK.uniformContinuousOn_of_continuous (hc.mono hsub)) (a - b) (sub_pos.mpr hba)
  have hvK : v ∈ Icc (v / 2) (v + 1) := ⟨by linarith, by linarith⟩
  refine ⟨b, hb, ?_⟩
  filter_upwards [Icc_mem_nhds (half_lt_self hv) (lt_add_one v),
    Metric.ball_mem_nhds v hδ] with u huK huδ
  have hu := (half_pos hv).trans_le huK.1
  have hcmp (t : ℝ) (ht' : t ∈ Icc 0 T) : L v t ≤ L u t + (a - b) := by
    have hd : dist (u, t) (v, t) < δ := by
      rw [Prod.dist_eq, dist_self, max_lt_iff]
      exact ⟨huδ, hδ⟩
    have h : dist (L u t) (L v t) < a - b :=
      hclose _ ⟨huK, ht'⟩ _ ⟨hvK, ht'⟩ hd
    rw [Real.dist_eq] at h
    linarith only [(abs_lt.mp h).1]
  have hsmall (x : ℝ) (hx : 0 ≤ x) (hxT : x ≤ T) :
      b * x - 1 ≤ ∫ t in (0 : ℝ)..x, L u t := by
    have he := intervalIntegral.integral_mono_on hx (hi hv le_rfl hx)
      ((hi hu le_rfl hx).add (intervalIntegrable_const (c := a - b)))
      (fun t ht' ↦ hcmp t ⟨ht'.1, ht'.2.trans hxT⟩)
    rw [intervalIntegral.integral_add (hi hu le_rfl hx) intervalIntegrable_const,
      intervalIntegral.integral_const, smul_eq_mul, sub_zero] at he
    linarith only [he, hgain x hx]
  intro x hx
  rcases le_total x T with hxT | hTx
  · exact hsmall x hx hxT
  have hbT : b ≤ L u T := by
    linarith only [hLT, hcmp T ⟨hT.le, le_rfl⟩]
  have he := intervalIntegral.integral_mono_on hTx
    (intervalIntegrable_const (c := b)) (hi hu hT.le hTx)
    (fun t ht' ↦ hbT.trans (hm u hu hT.le (hT.le.trans ht'.1) ht'.1))
  rw [intervalIntegral.integral_const, smul_eq_mul] at he
  rw [← intervalIntegral.integral_add_adjacent_intervals (hi hu le_rfl hT.le) (hi hu hT.le hTx)]
  linarith only [hsmall T hT.le le_rfl, he]

end Asymptotics.ThinEdge

end
