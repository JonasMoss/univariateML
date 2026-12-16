module

public import Asymptotics.Families.EdgeMargin
public import Asymptotics.Families.EdgeJoinBound
public import Asymptotics.Families.EdgeHeld

set_option linter.style.header false

/-! # Exact exclusion of positive widths near the first observation

For a first depth Y, a hard trial at min D Y is feasible. If the excess
over Y is at most A / (4 K), the width normalizer pays for the change in
the bulk term and leaves a margin A / 4. Otherwise, the first observation
alone incurs a loss bounded away from zero, which pays for any sufficiently
small excess. For bounded larger excess, sufficiently small widths
force this loss past the entire possible bulk improvement. This
comparison allows ties for the first observation.

## Deviations

The held-shape application requires a relative gap after the first
observation and a bound on the sample average of the join envelope.
Besides the properties in Family, strict positivity of the reference
loss on positive residuals is used.
The conclusion is local and does not establish global attainment.
-/

public section

open Set Filter Topology

namespace Asymptotics.ThinEdge

variable {n : ℕ} {x : Fin n → ℝ} {D Y A K b bulk hard : ℝ}

theorem sampleGain_zero {L : ℝ → ℝ} (h0 : L 0 = 0) (x : Fin n → ℝ) (D b bulk : ℝ) :
    sampleGain L x D 0 b bulk = bulk := by
  simp [sampleGain, h0]

/-- A quantitative comparison at a fixed loss. Only first residuals
at least 1 / (4 K) require a lower bound on the loss. -/
theorem first_gap_of_normalizer {L : ℝ → ℝ}
    (hm : MonotoneOn L (Ici 0)) (h0 : L 0 = 0) (hK : 0 < K)
    (hy : IsLeast (range x) Y) (hA : 0 < A)
    (hw : A / 2 ≤ n * Real.log (1 + A / (n * b)))
    (hD : 1 / (4 * K) ≤ (D - Y) / A → K * (D - Y) ≤ L ((D - Y) / A))
    (hbulk : bulk - hard ≤ K * max (D - Y) 0) :
    Admissible x (min D Y) 0 ∧
      sampleGain L x D A b bulk + A / 4 ≤ sampleGain L x (min D Y) 0 b hard := by
  refine ⟨⟨le_rfl, fun _ j ↦ (min_le_right _ _).trans (hy.2 (mem_range_self j))⟩, ?_⟩
  rw [sampleGain_zero h0, sampleGain]
  let P := fun j ↦ L (max ((D - x j) / A) 0)
  have hp (j : Fin n) : 0 ≤ P j := h0.ge.trans (hm le_rfl (le_max_right _ _) (le_max_right _ _))
  change bulk - _ - ∑ j, P j + A / 4 ≤ hard
  rcases le_or_gt (K * max (D - Y) 0) (A / 4) with hsmall | hbig
  · have hsum : 0 ≤ ∑ j, P j := Finset.sum_nonneg fun j _ ↦ hp j
    linarith only [hw, hsmall, hbulk, hsum]
  have hdy : 0 < D - Y := by
    by_contra! he
    rw [max_eq_right he, mul_zero] at hbig
    linarith
  rw [max_eq_left hdy.le] at hbig hbulk
  have hr : 1 / (4 * K) ≤ (D - Y) / A :=
    (div_le_div_iff₀ (by positivity) hA).mpr (by linarith)
  obtain ⟨i, hi⟩ := hy.1
  have hcost : K * (D - Y) ≤ P i := by
    rw [show P i = L (max ((D - Y) / A) 0) by unfold P; rw [hi]]
    rw [max_eq_left (div_pos hdy hA).le]
    exact hD hr
  have hsum : P i ≤ ∑ j, P j :=
    Finset.single_le_sum (fun j _ ↦ hp j) (Finset.mem_univ i)
  linarith only [hcost, hsum, hA, hw, hbulk]

variable {L : ℝ → ℝ → ℝ} {c v : ℝ}

/-- A common radius for all sample sizes and all nearby shapes, allowing
an arbitrary bulk term satisfying the indicated one-sided bound. The
comparison applies near the first mark or at any bounded excess when
the scaled width is small enough. -/
theorem Family.first_gap (h : Family L c v) (hpos : ∀ t > 0, 0 < L v t)
    {K : ℝ} (hK : 0 < K) (M : ℝ) :
    ∃ δ > 0, ∀ {n : ℕ} {x : Fin n → ℝ} {Y D A b u bulk hard : ℝ},
      IsLeast (range x) Y → |u - v| < δ → (D - Y ≤ δ ∨ (D - Y ≤ M ∧ A ≤ δ)) →
      0 < b → b ≤ 1 + δ →
      0 < A → A ≤ δ * n → bulk - hard ≤ K * max (D - Y) 0 →
      Admissible x (min D Y) 0 ∧
        sampleGain (L u) x D A b bulk + A / 4 ≤ sampleGain (L u) x (min D Y) 0 b hard := by
  let t := 1 / (4 * K)
  have ht : 0 < t := by unfold t; positivity
  have hp := hpos t ht
  let d := L v t / 2 / K
  have hd : 0 < d := by unfold d; positivity
  obtain ⟨T,hT,hlarge⟩ := ((eventually_gt_atTop (0 : ℝ)).and
    (h.growth.eventually (eventually_gt_atTop (K * M)))).exists
  have hnear (z : ℝ) (hz : 0 < z) {m : ℝ} (hm : m < L v z) :
      ∀ᶠ u in 𝓝 v, m < L u z := by
    have hc : ContinuousOn (fun u ↦ L u z) (Ioi 0) :=
      h.joint.comp (continuous_id.prodMk continuous_const).continuousOn (fun _ hu ↦ ⟨hu,hz.le⟩)
    exact (hc.continuousAt (isOpen_Ioi.mem_nhds h.shape)).eventually (lt_mem_nhds hm)
  obtain ⟨a, ha, hclose⟩ := Metric.eventually_nhds_iff.mp ((lt_mem_nhds h.shape).and
    ((hnear t ht (half_lt_self hp)).and (hnear T hT hlarge)))
  obtain ⟨w, hw, hlog⟩ := log_width (by norm_num : (0 : ℝ) < 1 / 2)
  let δ := min (min a w) (min d (d / T))
  refine ⟨δ, by unfold δ; positivity, ?_⟩
  intro n x Y D A b u bulk hard hy hu hD hb hb' hA hA' hbulk
  have hw' : δ ≤ w := (min_le_left _ _).trans (min_le_right _ _)
  have hd' : δ ≤ d := (min_le_right _ _).trans (min_le_left _ _)
  have ht' : δ ≤ d / T := (min_le_right _ _).trans (min_le_right _ _)
  obtain ⟨hu0,hu',huT⟩ := hclose (y := u) (by
    rw [Real.dist_eq]
    exact hu.trans_le ((min_le_left _ _).trans (min_le_left _ _)))
  have hn : 0 < n := (Classical.choose hy.1).isLt.trans_le' (Nat.zero_le _)
  have hwidth := hlog hn hb (hb'.trans (by linarith)) hA.le
    (hA'.trans (mul_le_mul_of_nonneg_right hw' (Nat.cast_nonneg n)))
  refine first_gap_of_normalizer (h.mono u hu0) (h.zero u hu0) hK hy hA
    (by linarith only [hwidth]) ?_ hbulk
  intro hr
  by_cases hsmall : D - Y ≤ d
  · exact ((le_div_iff₀' hK).mp hsmall).trans (hu'.le.trans
      (h.mono u hu0 ht.le (ht.le.trans hr) hr))
  obtain ⟨hM,hδ⟩ := hD.resolve_left (fun hle ↦ hsmall (hle.trans hd'))
  have hratio : T ≤ (D - Y) / A := (le_div_iff₀ hA).mpr
    (((le_div_iff₀' hT).mp (hδ.trans ht')).trans (le_of_not_ge hsmall))
  exact (mul_le_mul_of_nonneg_left hM hK.le).trans (huT.le.trans
    (h.mono u hu0 hT.le (hT.le.trans hratio) hratio))

/-- With a relative gap after the first observation and an empirical
envelope bound, every local positive-width trial loses to a feasible
zero-width trial at the same broad scale. -/
theorem Family.held_gap (h : Family L c v) (hpos : ∀ t > 0, 0 < L v t)
    {φ H : ℝ → ℝ} {ρ K : ℝ} (he : JoinEnvelope φ ρ H) (hK : 0 < K) (M : ℝ) :
    ∃ δ > 0, ∀ {n : ℕ} {x : Fin n → ℝ} {Y D A r : ℝ},
      (∀ i, 0 < x i) → IsLeast (range fun i ↦ c * n * x i) Y →
      (∀ i, x i ≤ Y / (n * c) ∨ ρ * x i ≤ x i - Y / (n * c)) →
      (∑ i, H (x i)) ≤ n * c * K →
      1 / 2 ≤ Real.exp (r / Real.sqrt n) → Real.exp (r / Real.sqrt n) ≤ 1 + δ →
      (D - Y ≤ δ ∨ (D - Y ≤ M ∧ A ≤ δ)) → 0 < A → A ≤ δ * n →
      Admissible (fun i ↦ c * n * x i) (min D Y) 0 ∧
        heldGain (L v) φ c x D A r + A / 4 ≤ heldGain (L v) φ c x (min D Y) 0 r := by
  obtain ⟨δ, hδ, hbound⟩ := h.first_gap hpos hK M
  refine ⟨δ, hδ, ?_⟩
  intro n x Y D A r hx hy hgap havg hr hr' hD hA hA'
  obtain ⟨i, hi⟩ := hy.1
  have hn : 0 < n := (Nat.zero_le _).trans_lt i.isLt
  have hY : 0 ≤ Y := by
    rw [← hi]
    exact mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg n)) (hx i).le
  exact hbound hy (by simpa only [sub_self, abs_zero] using hδ : |v - v| < δ)
    hD (Real.exp_pos _) hr' hA hA' (he.bound hn h.peak hx hY hr hgap havg D)

end Asymptotics.ThinEdge
end
