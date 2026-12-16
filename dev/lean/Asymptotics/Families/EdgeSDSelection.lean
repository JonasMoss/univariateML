module

public import Asymptotics.Families.EdgeMomentFamilies
import all Asymptotics.Families.EdgeMomentMargin

set_option linter.style.header false

/-! # Exact selection when broad scale depends only on narrow width

The hard competitor has scale one for every join. At the first depth
the cost of changing to this scale is at most one eighth of the scaled
width. This leaves half the fixed-scale hard margin intact.

## Deviations

The scale equation need only have a linear displacement bound near
width zero. The conclusion concerns bounded scaled windows, under a
fixed truth satisfying the hard comparison and scale slope bounds.
-/

public section

open Set Real Filter Topology MeasureTheory
namespace Asymptotics.ThinEdge

variable {l φ : ℝ → ℝ} {c K e : ℝ}

private theorem contact_cost {n : ℕ} {x : Fin n → ℝ} {Y A r : ℝ}
    (hn : 0 < n) (hK : 0 < K) (he : 0 < e)
    (hf : ScaleSlope φ (1 / (16 * K)) e x)
    (hY : |Y / (n * c)| ≤ e) (hr : |r / sqrt n| ≤ e)
    (hb : 1 / 2 ≤ exp (r / sqrt n))
    (hl : |exp (r / sqrt n) - 1| ≤ K * (A / n)) :
    heldGain l φ c x Y 0 r ≤ heldGain l φ c x Y 0 0 + A / 8 := by
  have ht := mean_log_shift hb (by norm_num : (1 : ℝ) / 2 ≤ 1)
  rw [log_one, log_exp, sub_zero] at ht
  have hi : n * (1 / (16 * K)) * |r / sqrt n| ≤ A / 8 := by
    refine (mul_le_mul_of_nonneg_left
      (ht.trans (mul_le_mul_of_nonneg_left hl (by norm_num)))
      (by positivity : 0 ≤ n * (1 / (16 * K)))).trans_eq ?_
    have hn' : 0 < (n : ℝ) := by positivity
    field_simp
    ring
  have hc := hf _ _ 0 hY hr (by simpa using he.le)
  rw [sub_zero] at hc
  simp only [heldGain, sampleGain, zero_div]
  linarith only [(le_abs_self _).trans (hc.trans hi)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {s : IIDSample P ν}

theorem width_selection (hc : 0 < c) (hm : StrictMonoOn φ (Ici 0))
    (hs : HardSelection s l φ c) (hf : ScaleFlat s φ)
    {b : ℝ → ℝ} (hz : b 0 = 1)
    (hl : ∃ K > 0, ∃ d > 0, ∀ a : ℝ, 0 ≤ a → a ≤ d → |b a - 1| ≤ K * a) :
    MomentSelection s l φ c (fun n _ A ↦ b (A / n)) := by
  intro B _ ε hε
  obtain ⟨K, hK, d, hd, hlin⟩ := hl
  obtain ⟨δ, hδ, hmargin⟩ := hs (B + B) _ (half_pos hε)
  obtain ⟨e, he, hflat⟩ := hf (1 / (16 * K)) (by positivity)
  have ht : Tendsto (fun n : ℕ ↦ (B / c) / n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  refine ⟨min δ d, lt_min hδ hd, ?_⟩
  filter_upwards [hmargin, hflat.eventually (gt_mem_nhds (ENNReal.ofReal_pos.mpr (half_pos hε))),
    eventually_gt_atTop 0, small_log_window hδ he B, ht.eventually (gt_mem_nhds he)]
    with n hg hf' hn hwin hnear
  have hboth := (measure_union_le _ _).trans (add_le_add hg hf'.le)
  rw [← ENNReal.ofReal_add (half_pos hε).le (half_pos hε).le, add_halves] at hboth
  refine le_trans (measure_mono ?_) hboth
  intro ω hbad
  simp only [Set.mem_union, Set.mem_ofPred_eq]
  by_contra! hgood
  apply hbad
  intro D A r Y hx hy hD hr hY ha
  have had : Admissible (fun i : Fin n ↦ c * n * s.obs i ω) Y 0 :=
    ⟨le_rfl, fun _ i ↦ hy.2 (mem_range_self i)⟩
  rcases hx.1.1.eq_or_lt with ha₀ | ha₀
  · subst A
    exact ⟨rfl, hard_contact hc hm hy hx.1 (hx.2.2 Y 0 r had hx.2.1)⟩
  have hfit := hx.2.2 Y 0 0 had (by simp [hz])
  have hn' : (1 : ℝ) ≤ n := Nat.one_le_cast.mpr hn
  have hy' : |Y / (n * c)| ≤ e := by
    rw [abs_div, abs_of_pos (by positivity : 0 < (n : ℝ) * c), mul_comm (n : ℝ) c, ← div_div]
    exact (div_le_div_of_nonneg_right (div_le_div_of_nonneg_right hY hc.le)
      (Nat.cast_nonneg n)).trans hnear.le
  obtain ⟨hr', hb, hb'⟩ := hwin r hr
  have hcost := contact_cost (l := l) hn hK he hgood.2 hy' hr' hb (A := A) (by
    rw [hx.2.1]
    exact hlin _ (by positivity) ((div_le_self ha₀.le hn').trans (ha.trans (min_le_right ..))))
  have hM : D - Y ≤ B + B := by linarith [(abs_le.mp hD).2, (abs_le.mp hY).1]
  have hA := ha.trans (min_le_left δ d)
  have hgap := hgood.1 Y hy D A r hb hb' (.inr ⟨hM, hA⟩) ha₀
    (hA.trans (le_mul_of_one_le_right hδ.le hn'))
  exfalso
  linarith only [ha₀, hfit, hcost, hgap]

end Asymptotics.ThinEdge
