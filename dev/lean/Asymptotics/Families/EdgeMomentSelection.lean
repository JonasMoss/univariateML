module

public import Asymptotics.Families.EdgeMomentMargin

set_option linter.style.header false

/-! # Exact hard selection with mean and shape held

The relative spacing event controls the right side of the first
observation. Local slopes of the broad likelihood control the cost of
moving the scale and the gain from advancing a join on the left.

## Deviations

The bound is uniform over a fixed scaled window at a fixed truth.
It does not assert a deterministic sample-size cutoff.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L : ℝ → ℝ → ℝ} {φ f : ℝ → ℝ} {c H v I : ℝ}
    {s : IIDSample P (halfLaw (L v) c)} {D A r : ℕ → Ω → ℝ}
    {b : ℕ → ℝ → ℝ → ℝ} {e : ℕ → ℝ}

theorem Family.moment_selection (h : Family L c v) (hH : 0 < H)
    (s : IIDSample P (halfLaw (L v) c))
    (hpos : ∀ t > 0, 0 < L v t)
    (henv : ∀ ρ > 0, ∃ G, Integrable G (halfLaw (L v) c) ∧ JoinEnvelope φ ρ G)
    (hj : JoinSlopeLaw s φ) (hs : ScaleFlat s φ) :
    MomentSelection s (L v) φ c (meanScale c H) := by
  intro B hB ε hε
  let p := ε / 3
  have hp : 0 < p := by unfold p; positivity
  have hpr := ENNReal.ofReal_pos.mpr hp
  obtain ⟨k, hk, d, hd, hjoin⟩ := hj
  obtain ⟨e, he, hscale⟩ := hs (min (1 / 16) (k * H / 4)) (by positivity)
  obtain ⟨ρ, hr, hcontrol⟩ := h.join_control s hp
  obtain ⟨G, hi, hg⟩ := henv ρ hr
  obtain ⟨K, hK, havg⟩ := hcontrol G hi hg.nonneg
  obtain ⟨δ, hδ, hbound⟩ := h.mean_margin hH hpos hg hK hk hd he B hB
  refine ⟨δ, hδ, ?_⟩
  filter_upwards [hbound, havg, hjoin.eventually (gt_mem_nhds hpr),
    hscale.eventually (gt_mem_nhds hpr)] with n hm hc hj' hs'
  have ha := (measure_union_le _ _).trans (add_le_add
    ((measure_union_le _ _).trans (add_le_add hc hj'.le)) hs'.le)
  rw [← ENNReal.ofReal_add hp.le hp.le, ← ENNReal.ofReal_add (by positivity) hp.le,
    show p + p + p = ε by unfold p; ring] at ha
  refine le_trans (measure_mono ?_) ha
  intro ω hw
  simp only [Set.mem_union, Set.mem_ofPred_eq]
  by_contra! hgood
  exact hw (hm _ hgood.1.1 hgood.1.2 hgood.2)

end Asymptotics.ThinEdge
