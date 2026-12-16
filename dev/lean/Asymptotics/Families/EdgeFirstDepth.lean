module

public import Asymptotics.Families.EdgeSample

set_option linter.style.header false

/-! # Tightness of the first scaled depth

For a count deficit B and slope one half, the count at 2 (B + 1) is at
least one. For large sample sizes this threshold lies inside the region
controlled by the edge count estimate.

## Deviations

Only the upper tail is needed. Its bound is in outer measure and does
not require choosing a measurable observation attaining the minimum.
-/

public section

open Filter MeasureTheory Set

namespace Asymptotics.ThinEdge

theorem Family.first_tight {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {L : ℝ → ℝ → ℝ} {c v : ℝ} (h : Family L c v)
    (s : IIDSample P (halfLaw (L v) c)) {ε : ℝ} (he : 0 < ε) :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop,
      P {ω | ¬ ∀ Y, IsLeast (range (fun i : Fin n ↦ c * n * s.obs i ω)) Y → Y ≤ M} ≤
        ENNReal.ofReal ε := by
  let _ := h.probability
  obtain ⟨δ, hδ, C, hC, hp⟩ := count_probability h.edge (by norm_num : (1 : ℝ) < 2) s
  let B := C / ε
  let M := 2 * (B + 1)
  have hB : 0 < B := div_pos hC he
  have hM : 0 < M := by unfold M; positivity
  have hb : C / B ≤ ε := (div_le_iff₀' hB).mpr (le_of_eq (div_mul_cancel₀ C he.ne').symm)
  refine ⟨M, hM, ?_⟩
  filter_upwards [eventually_gt_atTop (0 : ℕ),
    tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (M / δ))] with n hn hn'
  refine (measure_mono ?_).trans ((hp hn hB).trans (ENNReal.ofReal_le_ofReal hb))
  intro ω hw hgood
  apply hw
  intro Y hY
  have hcount := hgood M ⟨hM, (div_lt_iff₀' hδ).mp hn'⟩
  have hpos : 0 < M / 2 - B := by unfold M; linarith
  obtain ⟨j, hj⟩ := min_bound _ (hpos.trans_le hcount)
  exact (hY.2 (mem_range_self j)).trans hj

end Asymptotics.ThinEdge
