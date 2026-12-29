module

public import Asymptotics.Families.FKMLContactShiftFit
public import Asymptotics.Families.FKMLContactTripleLeftStep
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Likelihood comparison at a fitted contact with two regular parameters, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def locScaleOpposite : Free := ⟨true,true,false,true⟩

namespace Triple

def shiftedSum (t : ℝ) (n : ℕ) (u : ℕ → ℝ) (z : V) :=
  ∑ j ∈ Finset.range n, logAt (trueParam 1 t) (u j) (step z)

def fitStep (t : ℝ) (q : Chart) : V := !₂[q.1.2-1,q.2.2-t]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {n : ℕ} {w : Ω} {q : Chart} {u : ℕ → ℝ}
  {t m b a : ℝ} {z : V}

private def translated (m t : ℝ) (z : V) : Chart :=
  ((m+(1+z 0),1+z 0),1,t+z 1)

theorem shifted_domain (hz : 0 < 1+z 0) (hb : t+z 1 ∈ Ico (-1:ℝ) 1) :
    shifted t z ∈ domain :=
  ⟨hz,⟨by norm_num [shifted],le_rfl⟩,hb.1,hb.2.le⟩

private theorem translated_density (hz : 0 < 1+z 0) (hb : t+z 1 ∈ Ico (-1:ℝ) 1)
    (m y : ℝ) : density y (translated m t z) = density (y-m) (shifted t z) := by
  have he (v : ℝ) :
      physical (translated m t z) v = y ↔ physical (shifted t z) v = y-m := by
    simp only [physical,translated,shifted]
    constructor <;> intro h <;> linarith
  by_cases h : ∃ v ∈ Ioo (0:ℝ) 1, physical (translated m t z) v = y
  · obtain ⟨v,hv,hg⟩ := h
    have hq : translated m t z ∈ domain := shifted_domain hz hb
    rw [← (he v).mp hg,← hg,density_on hq hv,density_on (shifted_domain hz hb) hv]
    rfl
  have hn : ¬ ∃ v ∈ Ioo (0:ℝ) 1, physical (shifted t z) v = y-m := by
    rintro ⟨v,hv,hg⟩
    exact h ⟨v,hv,(he v).mpr hg⟩
  rw [density,dite_eq_right h,density,dite_eq_right hn]
  simp [contact,translated,shifted,hb.2.ne,sub_eq_zero]

theorem shifted_compare (ht : t ∈ Ico (-1:ℝ) (1/2))
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hq : q ∈ holds t locScaleOpposite)
    (hmax : IsMaxOn (logTotal s t n w) (holds t locScaleOpposite) q)
    (hb : q.2.2 < 1) (hpin : q.1.1-q.1.2 = m)
    (hu : Regular.ShiftSample (fun j ↦ s.obs j w) u t m n)
    (hz : 0 < 1+z 0) (htrial : t+z 1 ∈ Ico (-1:ℝ) 1)
    (hpos : ∀ j < n, 0 < density (physical (trueParam 1 t) (u j))
      (move (trueParam 1 t) (step z))) :
    (∀ j < n, 0 < density (physical (trueParam 1 t) (u j))
      (move (trueParam 1 t) (step (fitStep t q)))) ∧
      shiftedSum t n u z ≤ shiftedSum t n u (fitStep t q) := by
  let g := leftGaps s 1 t
  have he : translated m t (fitStep t q) = q := by
    simp [translated,fitStep,← hpin]
    exact Prod.ext rfl (Prod.ext (hq.2.2.2.1 rfl).symm rfl)
  have hfit := fit_positive s ⟨ht.1,by linarith [ht.2]⟩ hq hmax
  have hy (j) (hj : j < n) : physical (trueParam 1 t) (u j) = g.obs j w-m := by
    rw [true_gap one_pos,(hu _ hj).2.2.1]
    simp only [g,leftGaps,inside,ite_eq_left (hp j)]
  have hd (d : V) (ha : 0 < 1+d 0) (hb : t+d 1 ∈ Ico (-1:ℝ) 1) (j) (hj : j < n) :
      density (g.obs j w) (translated m t d) =
      density (physical (trueParam 1 t) (u j)) (move (trueParam 1 t) (step d)) := by
    rw [translated_density ha hb,hy _ hj,move_step _ ha]
  have hreal (d : V) (ha : 0 < 1+d 0) (hb : t+d 1 ∈ Ico (-1:ℝ) 1)
      (hh : ∀ j < n, 0 < density (g.obs j w) (translated m t d)) :
      logTotal s t n w (translated m t d) = ↑(shiftedSum t n u d) := by
    rw [logTotal,total_real g n w _ hh]
    congr 1
    apply Finset.sum_congr rfl
    intro j hj
    rw [hd d ha hb _ (Finset.mem_range.mp hj),logAt]
  have ha : 0 < 1+fitStep t q 0 := by simpa [fitStep] using hq.1.1
  have hb' : t+fitStep t q 1 ∈ Ico (-1:ℝ) 1 := by
    simpa [fitStep] using (show q.2.2 ∈ Ico (-1:ℝ) 1 from ⟨hq.1.2.2.1,hb⟩)
  have hh (j) (hj : j < n) : 0 < density (g.obs j w) (translated m t (fitStep t q)) := by
    rw [he]
    exact hfit _ hj
  have ht' (j) (hj : j < n) : 0 < density (g.obs j w) (translated m t z) := by
    rw [hd z hz htrial j hj]
    exact hpos _ hj
  constructor
  · intro j hj
    rw [← hd _ ha hb' j hj]
    exact hh _ hj
  rw [← EReal.coe_le_coe_iff,← hreal _ hz htrial ht',← hreal _ ha hb' hh,he]
  exact hmax ⟨shifted_domain hz htrial,by simp [locScaleOpposite],by simp [locScaleOpposite],
    fun _ ↦ rfl,by simp [locScaleOpposite]⟩

end Triple
end Asymptotics.FKMLContact
