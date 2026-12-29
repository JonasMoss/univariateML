module

public import Asymptotics.Families.FKMLContactPin
import all Asymptotics.Families.FKMLMixedHeldScale
import Mathlib.Tactic

set_option linter.style.header false

/-! # The scale-only score at a contact endpoint, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Threshold
open Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

def scaleOnly : Free := ⟨false,true,false,false⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1:ℝ) 1)

include hr in
theorem scale_only_dichotomy {n : ℕ} (hn : 0 < n) {w : Ω} {q : Chart}
    (hp : ∀ j < n, s.obs j w ∈ Ioo (0:ℝ) 1)
    (hq : q ∈ holds r scaleOnly) (hm : IsMaxOn (logTotal s r n w) (holds r scaleOnly) q) :
    q.1.2 = 1 - sampleMin (leftGaps s 1 r) n w ∨
    ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ioo (0:ℝ) 1 ∧
      physical q (v j) = physical (trueParam 1 r) (s.obs j w)) ∧
      ∑ j ∈ Finset.range n, scaleScore 1 r (v j) = 0 := by
  let g := leftGaps s 1 r
  let m := sampleMin g n w
  have hl := hq.2.1 rfl
  have ha := hq.2.2.2.1 rfl
  have hb := hq.2.2.2.2 rfl
  have he : anchored r q.1.2 (1-q.1.2) = q := by
    simp [anchored,Prod.ext_iff,hl,ha,hb]
  have hpos := fit_positive s ⟨hr.1,hr.2.le⟩ hq hm
  have hne := Finset.nonempty_range_iff.mpr hn.ne'
  have hmin : m = (Finset.range n).inf' hne (fun i ↦ g.obs i w) := dite_eq_left hne
  have hu : 1-q.1.2 ≤ m := by
    rw [hmin,Finset.le_inf'_iff]
    intro i hi
    apply anchored_support hr hq.1.1
    rw [he]
    exact hpos i (Finset.mem_range.mp hi)
  rcases hu.eq_or_lt with h|h
  · left
    change q.1.2 = 1 - m
    linarith only [h]
  right
  let v := fun j ↦ FKMLMixed.fittedProb q (g.obs j w)
  have hv (j) (hj : j < n) : v j ∈ Ioo (0:ℝ) 1 ∧ physical q (v j) = g.obs j w := by
    have hlt : 1-q.1.2 < g.obs j w := h.trans_le (by
      rw [hmin]
      exact Finset.inf'_le (fun i ↦ g.obs i w) (Finset.mem_range.mpr hj))
    unfold v FKMLMixed.fittedProb
    split
    · rename_i hx
      exact hx.choose_spec
    rename_i hx
    have hj' : 0 < density (g.obs j w) q := hpos j hj
    rw [density,dite_eq_right hx] at hj'
    simp [contact,hl,ha,hb,hr.2.ne,hlt.ne'] at hj'
  refine ⟨v,fun j hj ↦ ?_,?_⟩
  · have hobs : g.obs j w = physical (trueParam 1 r) (s.obs j w) := by
      change gap 1 r (inside (s.obs j w)) = _
      rw [true_gap one_pos,inside,ite_eq_left (hp j hj)]
    rw [← hobs]
    exact hv j hj
  have hs : holds r scaleOnly = domain ∩ FKMLGlobal.holds (some 1) none (some 1) (some r) := by
    ext z
    simp [holds,scaleOnly,FKMLGlobal.holds,allowed,Prod.ext_iff]
    tauto
  rw [hs] at hq hm
  simpa only [ha,hb] using FKMLMixed.held_scale_stationary g hq hm hv

end Asymptotics.FKMLContact
