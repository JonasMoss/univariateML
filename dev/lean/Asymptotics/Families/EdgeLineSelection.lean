module

public import Asymptotics.Families.EdgeLineGap
public import Asymptotics.Families.EdgeJoinUniform

set_option linter.style.header false

/-! # Exact width selection with one held moment and free shape

Common slope control over nearby trial shapes lets the first-observation
comparison apply to a fitted shape. The comparison preserves that shape,
so the same argument applies at the shape bound and in the interior.

## Deviations

Only bounded scaled windows are covered. The hypotheses include local
representation by a smooth log-scale graph and uniform empirical slope
bounds at the fixed truth.
-/

public section

open MeasureTheory Set Filter Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {c v m : ℝ}
    {S : ℝ → ℝ → JointParam → Prop} {G : LinePoint → ℝ}

theorem Family.line_selection (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hchart : LineChart v S G) (hpos : ∀ t > 0, 0 < L v t)
    (henv : ∀ ρ > 0, ∃ H, Integrable H (halfLaw (L v) c) ∧
      ∀ u ∈ Icc (v / 2) (2 * v), JoinEnvelope (φ u) ρ H)
    (hj : LineJoinSlope s φ v) (hs : LineScaleFlat s φ v) :
    LineSelection s L N φ v c m S := by
  intro B hB ε hε
  let p := ε / 3
  have hp : 0 < p := by unfold p; positivity
  have hpr := ENNReal.ofReal_pos.mpr hp
  obtain ⟨k, hk, d, hd, hjoin⟩ := hj
  obtain ⟨a, ha, hgap⟩ := h.line_gap (N := N) (m := m) (φ := φ) hchart hpos hk hd
  obtain ⟨e, he, hscale⟩ := hs a ha
  obtain ⟨ρ, hr, hcontrol⟩ := h.join_control s hp
  obtain ⟨H, hi, hg⟩ := henv ρ hr
  have hv : v ∈ Icc (v / 2) (2 * v) := by constructor <;> linarith [h.shape]
  obtain ⟨K, hK, havg⟩ := hcontrol H hi (hg v hv).nonneg
  obtain ⟨δ, hδ, hbound⟩ := hgap e he ρ H hg K hK B hB
  refine ⟨δ, hδ, ?_⟩
  filter_upwards [hbound, havg, hjoin.eventually (gt_mem_nhds hpr),
    hscale.eventually (gt_mem_nhds hpr)] with n hm hc hj' hs'
  have hu := (measure_union_le _ _).trans (add_le_add
    ((measure_union_le _ _).trans (add_le_add hc hj'.le)) hs'.le)
  rw [← ENNReal.ofReal_add hp.le hp.le, ← ENNReal.ofReal_add (by positivity) hp.le,
    show p + p + p = ε by unfold p; ring] at hu
  refine le_trans (measure_mono ?_) hu
  intro ω hw
  simp only [Set.mem_union, Set.mem_ofPred_eq]
  by_contra! hgood
  exact hw (hm _ hgood.1.1 hgood.1.2 hgood.2)

end Asymptotics.ThinEdge
