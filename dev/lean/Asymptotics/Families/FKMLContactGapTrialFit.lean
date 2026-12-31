module

public import Asymptotics.Families.FKMLContactClearance
public import Asymptotics.Families.FKMLContactGapTrialFree
import Mathlib.Tactic

set_option linter.style.header false

/-! # Starting a clearance trial at a fitted FKML shape, issue #142 -/

public section
noncomputable section
open Set MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t : ℝ} {q : Chart} {f : Free} {n : ℕ} {w : Ω}

theorem trial_fit (ht : t ∈ Ico (-1:ℝ) 1) (hn : 0 < n)
    (_hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hq : q ∈ holds t f)
    (hmax : IsMaxOn (logTotal s t n w) (holds t f) q)
    (ha : 0 < q.2.1 ∧ q.2.1 ≤ 1) (hb : q.2.2 < 1) :
    let m := sampleMin (leftGaps s 1 t) n w
    let l := m-edge q
    0 ≤ l ∧ q.1.2 ≤ q.1.1-m+l ∧ (l ≠ 0 ∨ q.1.1-m+l = q.1.2) ∧ trial q m l = q ∧
      ∀ j < n, m ≤ (leftGaps s 1 t).obs j w ∧
        (q.2.2 ≤ 0 ∨ (leftGaps s 1 t).obs j w-q.1.1 < q.1.2/q.2.2) := by
  intro m l
  let g := leftGaps s 1 t
  have hs := hq.1.1
  have hne := Finset.nonempty_range_iff.mpr hn.ne'
  have hm : m = (Finset.range n).inf' hne (fun i ↦ g.obs i w) := dite_eq_left hne
  have hpos := fit_positive s ⟨ht.1,ht.2.le⟩ hq hmax
  obtain ⟨i,hi,he⟩ := Finset.exists_mem_eq_inf' hne (fun j ↦ g.obs j w)
  have hi' : m = g.obs i w := hm.trans he
  have hleft : side q.1.2 q.2.1 (q.1.1-m) := by
    rw [hi']
    exact ((density_pos_iff hq.1).mp (hpos i (Finset.mem_range.mp hi))).1
  have hd : q.1.1-m+l = q.1.2/q.2.1 := by unfold l edge;ring
  have hcut : 0 ≤ l ∧ (l ≠ 0 ∨ q.1.1-m+l = q.1.2) := by
    rcases hleft with h|h|⟨h,hc⟩
    · exact (ha.1.not_ge h).elim
    · exact ⟨by linarith,Or.inl (by linarith)⟩
    · rw [hc,div_one] at hd h
      exact ⟨by linarith,Or.inr hd⟩
  refine ⟨hcut.1,?_,hcut.2,?_,?_⟩
  · rw [hd,le_div_iff₀ ha.1]
    exact mul_le_of_le_one_right hs.le ha.2
  · unfold trial
    rw [hd,div_div_eq_mul_div,mul_div_cancel_left₀ _ hs.ne']
  intro j hj
  refine ⟨hm.trans_le (Finset.inf'_le _ (Finset.mem_range.mpr hj)),?_⟩
  rcases ((density_pos_iff hq.1).mp (hpos j hj)).2 with h|h|⟨_,h⟩
  · exact Or.inl h
  · exact Or.inr h
  exact (hb.ne h).elim

end Asymptotics.FKMLContact
