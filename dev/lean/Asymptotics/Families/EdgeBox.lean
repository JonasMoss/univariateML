module

public import Asymptotics.Families.EdgeReport

set_option linter.style.header false

/-! # Rectangular trial sets for a capped join and scale

Three interval coordinates parametrize the join, positive width and
regular coordinate. The separate hard branch uses the same regular
coordinate and reports the capped first depth.

## Deviations

Positive widths below the chosen cutoff are excluded. The width
interval may be a singleton, in which case trial indices can coincide
in all reported coordinates.
-/

@[expose] public section

open Set
namespace Asymptotics.ThinEdge

abbrev Cube := unitInterval × unitInterval × unitInterval

noncomputable def segmentCoord (a b : ℝ) (t : unitInterval) :=
  a + (b - a) * t.val

theorem segment_mem {a b : ℝ} (hab : a ≤ b) (t : unitInterval) :
    segmentCoord a b t ∈ Icc a b := by
  have h₀ := mul_nonneg (sub_nonneg.mpr hab) t.property.1
  have h₁ := mul_le_of_le_one_right (sub_nonneg.mpr hab) t.property.2
  unfold segmentCoord
  exact ⟨le_add_of_nonneg_right h₀,by linarith⟩

private theorem segment_covers {a b x : ℝ} (hx : x ∈ Icc a b) :
    ∃ t, segmentCoord a b t = x := by
  rcases (hx.1.trans hx.2).eq_or_lt with h|h
  · exact ⟨0,by simp [segmentCoord]; linarith [hx.1,hx.2]⟩
  have hp := sub_pos.mpr h
  refine ⟨⟨(x - a) / (b - a),div_nonneg (sub_nonneg.mpr hx.1) hp.le,
    (div_le_one hp).mpr (by linarith [hx.2])⟩,?_⟩
  change a + (b - a) * ((x - a) / (b - a)) = x
  rw [mul_div_cancel₀ _ hp.ne',add_sub_cancel]

variable {c B δ : ℝ} (hc : 0 < c) (hB : 0 < B) (hd : 0 < δ) (hdB : δ ≤ B)

noncomputable def boxTrials : Trials Cube c where
  R := B / c
  pos := div_pos hB hc
  D := ⟨fun t ↦ segmentCoord (-B) B t.1, by unfold segmentCoord; fun_prop⟩
  A := ⟨fun t ↦ segmentCoord δ B t.2.1, by unfold segmentCoord; fun_prop⟩
  η := ⟨fun t ↦ segmentCoord (-B) B t.2.2 • (EuclideanSpace.single 0 (1 : ℝ)),
    by unfold segmentCoord; fun_prop⟩
  κ := ⟨fun t ↦ segmentCoord (-B) B t • (EuclideanSpace.single 0 (1 : ℝ)),
    by unfold segmentCoord; fun_prop⟩
  widths t := hd.trans_le (segment_mem hdB t.2.1).1
  cap t := (segment_mem (neg_le_self hB.le) t.1).2.trans_eq (mul_div_cancel₀ _ hc.ne').symm

@[simp] theorem box_cap : c * (boxTrials hc hB hd hdB).R = B :=
  mul_div_cancel₀ B hc.ne'

theorem box_covers {D A r : ℝ} (hD : |D| ≤ B) (hA : A = 0 ∨ δ ≤ A)
    (hA' : A ≤ B) (hr : |r| ≤ B) : (boxTrials hc hB hd hdB).Covers D A r := by
  obtain ⟨t,ht⟩ := segment_covers (abs_le.mp hr)
  rcases hA with ha|ha
  · right
    exact ⟨by rw [box_cap]; exact (abs_le.mp hD).2,ha,t,by simp [boxTrials,ht]⟩
  obtain ⟨u,hu⟩ := segment_covers (abs_le.mp hD)
  obtain ⟨s,hs⟩ := segment_covers (show A ∈ Icc δ B from ⟨ha,hA'⟩)
  exact Or.inl ⟨(u,s,t),hu,hs,by simp [boxTrials,ht]⟩

theorem box_report {y : ℝ} (hy : y ∈ Icc 0 B) (t : Cube ⊕ unitInterval) :
    let p := (boxTrials hc hB hd hdB).report (y,t)
    |p.1| ≤ B ∧ (p.2.1 = 0 ∨ δ ≤ p.2.1) ∧ p.2.1 ≤ B ∧ |p.2.2.1| ≤ B := by
  have hz (s : unitInterval) := abs_le.mpr (segment_mem (neg_le_self hB.le) s)
  rcases t with t|t
  · exact ⟨hz t.1,Or.inr (segment_mem hdB t.2.1).1,(segment_mem hdB t.2.1).2,
      by simpa [boxTrials] using hz t.2.2⟩
  · exact ⟨by simpa [abs_of_nonneg hy.1] using hy.2,Or.inl rfl,hB.le,
      by simpa [boxTrials] using hz t⟩

end Asymptotics.ThinEdge
