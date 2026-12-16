module

public import Asymptotics.Families.BroadBasic

set_option linter.style.header false

/-!
# Continuity of the clipped loss quotient

For a positive observation the secant extends continuously through zero
displacement. The mean value theorem expresses it as a derivative at a point
between the two residuals. Away from zero displacement, continuity of the
loss at the clipping point suffices.

## Deviations

Continuity in the observation is asserted only on the positive half-line.
The zero extension gives measurability on the whole line.
-/

public section

open Set Filter Topology

namespace Asymptotics.ThinEdge

variable {φ g : ℝ → ℝ → ℝ}

private theorem secant_witness (h : SmoothLoss φ g) {x d u : ℝ}
    (hx : 0 < x) (hd : 0 < x - d) (hu : 0 < u) :
    ∃ y : ℝ, dist y x ≤ |d| ∧ secant φ g x d u = g u y := by
  have hm {a b : ℝ} (ha : 0 < a) (hab : a < b) :
      ∃ y ∈ Ioo a b, g u y = (φ u b - φ u a) / (b - a) :=
    exists_hasDerivAt_eq_slope (φ u) (g u) hab
      (fun y hy ↦ (h.deriv u hu y (ha.trans_le hy.1)).continuousAt.continuousWithinAt)
      (fun y hy ↦ h.deriv u hu y (ha.trans hy.1))
  rcases lt_trichotomy d 0 with hn | rfl | hp
  · obtain ⟨y, hy, he⟩ := hm hx (show x < x - d by linarith)
    refine ⟨y, ?_, ?_⟩
    · rw [Real.dist_eq, abs_of_pos (sub_pos.mpr hy.1), abs_of_neg hn]
      linarith only [hy.2]
    · rw [secant, ite_eq_right hn.ne, max_eq_left hd.le, he, show x - d - x = -d by ring,
        div_neg, ← neg_div, neg_sub]
  · exact ⟨x, by simp, by simp [secant]⟩
  · obtain ⟨y, hy, he⟩ := hm hd (sub_lt_self x hp)
    refine ⟨y, ?_, ?_⟩
    · rw [Real.dist_eq, abs_of_neg (sub_neg.mpr hy.2), abs_of_pos hp]
      linarith only [hy.1]
    · rw [secant, ite_eq_right hp.ne', max_eq_left hd.le, he, sub_sub_cancel]

private theorem secant_limit (h : SmoothLoss φ g) {ι : Type*} {l : Filter ι}
    {X D U : ι → ℝ} {x d u : ℝ} (hx : 0 < x) (hu : 0 < u)
    (hX : Tendsto X l (𝓝 x)) (hD : Tendsto D l (𝓝 d)) (hU : Tendsto U l (𝓝 u)) :
    Tendsto (fun i ↦ secant φ g (X i) (D i) (U i)) l (𝓝 (secant φ g x d u)) := by
  have hu' := hU.eventually (Ioi_mem_nhds hu)
  have hx' := hX.eventually (Ioi_mem_nhds hx)
  by_cases hd : d = 0
  · subst d
    have hg : ContinuousAt (Function.uncurry g) (u, x) :=
      h.grad.continuousAt ((isOpen_Ioi.prod isOpen_Ioi).mem_nhds ⟨hu, hx⟩)
    have hd' := hX.sub hD
    rw [sub_zero] at hd'
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    obtain ⟨δ, hδ, hb⟩ := Metric.continuousAt_iff.mp hg ε hε
    filter_upwards [hu', hx', hd'.eventually (Ioi_mem_nhds hx),
      Metric.tendsto_nhds.mp hU δ hδ, Metric.tendsto_nhds.mp hX _ (half_pos hδ),
      Metric.tendsto_nhds.mp hD _ (half_pos hδ)] with i hui hxi hdi hui' hxi' hdi'
    obtain ⟨y, hy, he⟩ := secant_witness h hxi hdi hui
    rw [he, secant, ite_eq_left rfl]
    apply hb (x := (U i, y))
    rw [Prod.dist_eq, max_lt_iff]
    rw [Real.dist_eq, sub_zero] at hdi'
    exact ⟨hui', (dist_triangle y (X i) x).trans_lt (by linarith only [hy,hxi',hdi'])⟩
  · have hφ {Y : ι → ℝ} {y : ℝ} (hy : 0 ≤ y) (hY : Tendsto Y l (𝓝 y))
        (hy' : ∀ᶠ i in l, 0 ≤ Y i) :
        Tendsto (fun i ↦ φ (U i) (Y i)) l (𝓝 (φ u y)) := by
      have hp : Tendsto (fun i ↦ (U i, Y i)) l (𝓝[Ioi 0 ×ˢ Ici 0] (u, y)) :=
        tendsto_nhdsWithin_iff.mpr ⟨hU.prodMk_nhds hY, hu'.and hy'⟩
      exact (h.cont (u, y) ⟨hu, hy⟩).tendsto.comp hp
    have ha := hφ hx.le hX (hx'.mono fun _ h' ↦ le_of_lt h')
    have hb := hφ (le_max_right (x - d) 0) ((hX.sub hD).max tendsto_const_nhds)
      (Eventually.of_forall fun _ ↦ le_max_right _ _)
    rw [secant, ite_eq_right hd]
    apply ((ha.sub hb).div hD hd).congr'
    filter_upwards [hD.eventually (eventually_ne_nhds hd)] with i hi
    simp only [secant, ite_eq_right hi, Pi.div_apply]

theorem quotient_cont (h : SmoothLoss φ g) {v : ℝ} (hv : 0 < v) (x : ℝ) :
    ContinuousOn (quotient φ g x) (box v) := by
  by_cases hx : 0 < x
  · intro p hp
    have hb : 0 < p.2.1 := lt_of_lt_of_le (by norm_num : (0 : ℝ) < 1/2) hp.2.1.1
    have hu : 0 < p.2.2 := (half_pos hv).trans_le hp.2.2.1
    have hs : ContinuousAt (fun z : ℝ × ℝ × ℝ ↦ z.2.1) p := continuousAt_snd.fst
    have hd : ContinuousAt (fun z : ℝ × ℝ × ℝ ↦ z.1) p := continuousAt_fst
    have ht : ContinuousAt (fun z : ℝ × ℝ × ℝ ↦ z.2.2) p := continuousAt_snd.snd
    apply ContinuousAt.continuousWithinAt
    unfold quotient
    simp only [ite_eq_left hx]
    exact (secant_limit h (div_pos hx hb) hu (tendsto_const_nhds.div hs.tendsto hb.ne')
      (hd.tendsto.div hs.tendsto hb.ne') ht.tendsto).div hs.tendsto hb.ne'
  · unfold quotient
    simp only [ite_eq_right hx]
    exact continuousOn_const

theorem quotient_meas (h : SmoothLoss φ g) {v : ℝ} (hv : 0 < v)
    (p : ℝ × ℝ × ℝ) (hp : p ∈ box v) : Measurable (fun x ↦ quotient φ g x p) := by
  have hb : 0 < p.2.1 := lt_of_lt_of_le (by norm_num : (0 : ℝ) < 1/2) hp.2.1.1
  have hu : 0 < p.2.2 := (half_pos hv).trans_le hp.2.2.1
  have hc : ContinuousOn (fun x ↦ secant φ g (x / p.2.1) (p.1 / p.2.1) p.2.2 / p.2.1)
      (Ioi (0 : ℝ)) := by
    intro x hx
    apply ContinuousAt.continuousWithinAt
    exact (secant_limit h (div_pos hx hb) hu (tendsto_id.div_const _)
      tendsto_const_nhds tendsto_const_nhds).div_const _
  exact hc.measurable_piecewise continuousOn_const measurableSet_Ioi

end Asymptotics.ThinEdge

end
