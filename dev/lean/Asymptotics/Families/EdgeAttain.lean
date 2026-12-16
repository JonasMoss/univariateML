module

public import Asymptotics.Families.EdgeContinuous

set_option linter.style.header false

/-!
# Attainment in the finite half-face window

If any trial improves strictly on the hard trial, all trials matching
that improvement have their joins separated from the first mark. Growth
of the loss bounds the residual there, which keeps the widths away from
zero. The search therefore reduces to a compact rectangle.

## Deviations

This is a deterministic result for the finite profile. The additional
growth hypothesis requires the loss to tend to infinity at infinity.
-/

public section

open Set Filter Topology

namespace Asymptotics.ThinEdge

variable {loss d : ℝ → ℝ} {s u : ℝ}

private theorem competitive_rectangle (h : IdentifyingLoss loss d)
    (ht : Tendsto loss atTop atTop) {C : Trial → ℝ} (hC : ∀ y, 0 ≤ C y)
    (hs : 0 < s) {x : Trial}
    (hx : payoff loss C s u none < payoff loss C s u (some x)) :
    ∃ w > 0, ∀ y : Trial, payoff loss C s u (some x) ≤ payoff loss C s u (some y) →
      (y.join, y.width) ∈ Icc u 1 ×ˢ Icc w (1 - u) := by
  let B := payoff loss C s u (some x)
  have hB : s * u < B := by simpa only [payoff, max_eq_left hs.le, B] using hx
  obtain ⟨M, hlarge⟩ := eventually_atTop.mp ((eventually_gt_atTop (0 : ℝ)).and
    (ht.eventually (eventually_gt_atTop (s - B))))
  have hM : 0 < M := (hlarge M le_rfl).1
  have hδ : 0 < B / s - u := sub_pos.mpr ((lt_div_iff₀' hs).mpr hB)
  refine ⟨(B / s - u) / M, div_pos hδ hM, ?_⟩
  intro y hy
  let v := max ((y.join - u) / y.width) 0
  have hv : 0 ≤ loss v := h.nonneg _ (le_max_right _ _)
  have hb : B ≤ s * (y.join - y.width) - loss v - C y := by
    change B ≤ max s 0 * (y.join - y.width) - loss v - C y at hy
    rwa [max_eq_left hs.le] at hy
  have hj : B / s ≤ y.join - y.width :=
    (div_le_iff₀' hs).mpr (by linarith [hC y])
  have hm : v < M := by
    by_contra! he
    have he' : s - B < loss v := (hlarge v he).2
    have hcap := mul_le_of_le_one_right hs.le
      ((sub_le_self y.join y.pos.le).trans y.cap)
    linarith [hC y]
  have hw : y.join - u ≤ M * y.width :=
    (div_le_iff₀ y.pos).mp ((le_max_left _ _).trans hm.le)
  exact ⟨⟨by linarith [y.pos], y.cap⟩, (div_le_iff₀' hM).mpr (by linarith [y.pos]),
    by linarith [y.cap]⟩

theorem finite_attain (h : IdentifyingLoss loss d) (ht : Tendsto loss atTop atTop)
    {k : ℕ} (z : Fin k → ℝ) {s : ℝ} (hs : 0 < s) (u : ℝ) :
    ∃ i, IsMaxOn (payoff loss (costs loss z) s u) univ i := by
  let L := payoff loss (costs loss z) s u
  by_cases hex : ∃ x : Trial, L none < L (some x)
  · obtain ⟨x, hx⟩ := hex
    obtain ⟨w, hw, hbox⟩ := competitive_rectangle h ht (costs_nonneg h z) hs hx
    let K := Icc u 1 ×ˢ Icc w (1 - u)
    let H := fun (v : ℝ) (p : ℝ × ℝ) ↦ loss (max ((p.1 - v) / p.2) 0)
    let F := fun p : ℝ × ℝ ↦ max s 0 * (p.1 - p.2) - H u p - ∑ i, H (z i) p
    have hH (v : ℝ) : ContinuousOn (H v) K := by
      have hdiv : ContinuousOn (fun p : ℝ × ℝ ↦ (p.1 - v) / p.2) K :=
        (continuous_fst.sub continuous_const).continuousOn.div continuous_snd.continuousOn
          (fun _ hp ↦ (hw.trans_le hp.2.1).ne')
      exact h.continuous.comp (hdiv.sup (continuousOn_const (c := 0))) (fun _ _ ↦ le_max_right _ _)
    have hF : ContinuousOn F K :=
      ((continuous_const.mul (continuous_fst.sub continuous_snd)).continuousOn.sub (hH u)).sub
        (continuousOn_finsetSum _ fun i _ ↦ hH (z i))
    have hk : IsCompact K := isCompact_Icc.prod isCompact_Icc
    obtain ⟨p, hp, hmax⟩ := hk.exists_isMaxOn ⟨_, hbox x le_rfl⟩ hF
    let y : Trial := ⟨p.1, p.2, hp.1.2, hw.trans_le hp.2.1⟩
    have hxy : L (some x) ≤ L (some y) := hmax (hbox x le_rfl)
    refine ⟨some y, isMaxOn_iff.mpr ?_⟩
    rintro (_ | t) _
    · exact hx.le.trans hxy
    · rcases le_total (L (some x)) (L (some t)) with ht | ht
      · exact hmax (hbox t ht)
      · exact ht.trans hxy
  · refine ⟨none, isMaxOn_iff.mpr ?_⟩
    rintro (_ | x) _
    · exact le_rfl
    · exact le_of_not_gt fun hx ↦ hex ⟨x, hx⟩

end Asymptotics.ThinEdge
end
