module

public import Asymptotics.Families.FKMLContactLocOppositeRegularScore
public import Asymptotics.Families.FKMLContactLocOpposite
public import Asymptotics.Families.FKMLContactRegularCompare
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Shifting observations to a profiled FKML contact

Issue #142. Compare two shape values with the same left endpoint.
The maximizing likelihood is an ordinary sum after shifting, including
observations equal to the sample minimum.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Threshold
namespace Asymptotics.FKMLContact.Regular

variable {b m x t : ℝ}

theorem translate_density (hb : b ∈ Ico (-1:ℝ) 1) (m x : ℝ) :
    density x (shifted b m) = density (x-m) (trueParam 1 b) := by
  by_cases h : ∃ u ∈ Ioo (0:ℝ) 1, physical (shifted b m) u = x
  · obtain ⟨u,hu,rfl⟩ := h
    rw [density_on (shifted_mem hb m).1 hu,shifted_physical,add_sub_cancel_left,
      ← true_gap one_pos,density_on (truth_mem ⟨hb.1,hb.2.le⟩ locOpposite).1 hu]
    rfl
  have hn : ¬ ∃ u ∈ Ioo (0:ℝ) 1, physical (trueParam 1 b) u = x-m := by
    rintro ⟨u,hu,he⟩
    apply h
    refine ⟨u,hu,?_⟩
    rw [shifted_physical,← true_gap one_pos,he]
    ring
  rw [density,dite_eq_right h,density,dite_eq_right hn]
  simp [contact,shifted,trueParam,hb.2.ne,sub_eq_zero]

theorem shifted_positive (hb : b ∈ Ico (-1:ℝ) 1) (hm : 0 ≤ m) (hx : m ≤ x)
    (hp : 0 < density x (trueParam 1 b)) : 0 < density x (shifted b m) := by
  by_cases h : ∃ u ∈ Ioo (0:ℝ) 1, physical (trueParam 1 b) u = x
  · obtain ⟨u,hu,rfl⟩ := h
    rw [true_gap one_pos] at hx ⊢
    exact shifted_quantile hb hu hm hx
  rw [density,dite_eq_right h] at hp
  have hc : x = 0 := by
    by_contra hh
    simp [contact,trueParam,hb.2.ne,hh] at hp
  have hm0 : m = 0 := by linarith
  rw [translate_density hb,hm0,sub_zero,density,dite_eq_right h]
  exact hp

def ShiftSample (p u : ℕ → ℝ) (t m : ℝ) (n : ℕ) :=
  ∀ j < n, p j ∈ Ioo (0:ℝ) 1 ∧ u j ∈ Ico (0:ℝ) 1 ∧
    gap 1 t (u j) = gap 1 t (p j) - m ∧ u j ≤ p j ∧ p j-u j ≤ m

def shiftedSum (t : ℝ) (n : ℕ) (u : ℕ → ℝ) (d : ℝ) :=
  ∑ j ∈ Finset.range n, logAt (trueParam 1 t) (u j) (d • slowAxis)

theorem slow_move (t x : ℝ) :
    move (trueParam 1 t) (x • slowAxis) = trueParam 1 (t+x) := by
  simp [trueParam,move,slowAxis]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {n : ℕ} {w : Ω} {q : Chart} {u : ℕ → ℝ}

theorem shifted_compare (ht : t ∈ Ico (-1:ℝ) (1/2)) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hq : q ∈ holds t locOpposite)
    (hmax : IsMaxOn (logTotal s t n w) (holds t locOpposite) q) (hb : q.2.2 < 1)
    (htrial : t+x ∈ Ico (-1:ℝ) 1)
    (hpos : ∀ j < n, 0 < density (physical (trueParam 1 t) (s.obs j w))
      (move (trueParam 1 t) (x • slowAxis))) :
    let m := sampleMin (leftGaps s 1 t) n w
    ∃ u : ℕ → ℝ, ShiftSample (fun j ↦ s.obs j w) u t m n ∧
      (∀ j < n, 0 < density (physical (trueParam 1 t) (u j))
        (move (trueParam 1 t) ((q.2.2-t) • slowAxis))) ∧
      shiftedSum t n u x ≤ shiftedSum t n u (q.2.2-t) := by
  let g := leftGaps s 1 t
  let m := sampleMin g n w
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hf := fit_positive s ht' hq hmax
  have he := pin_location s ht' hn rfl hq hmax (hq.2.2.2.1 rfl) hb
  have heq : shifted q.2.2 m = q := by
    rw [hq.2.2.1 rfl] at he
    have hl : 1+m = q.1.1 := by unfold m g; linarith
    exact Prod.ext (Prod.ext hl (hq.2.2.1 rfl).symm) (Prod.ext (hq.2.2.2.1 rfl).symm rfl)
  have hg (j) : g.obs j w = gap 1 t (s.obs j w) := by
    simp only [g,leftGaps,inside,ite_eq_left (hp j)]
  have hm : 0 ≤ m := loc_scale_min_nonneg s ⟨ht.1,by linarith [ht.2]⟩ hn
  have hm' (j) (hj : j < n) : m ≤ g.obs j w := by
    rw [show m = sampleMin g n w from rfl,sampleMin,dite_eq_left
      (Finset.nonempty_range_iff.mpr hn.ne')]
    exact Finset.inf'_le _ (Finset.mem_range.mpr hj)
  have hu (j) (hj : j < n) := shifted_prob_exists t (hp j) hm ((hm' j hj).trans_eq (hg j))
  choose! v hv using hu
  have ha (j) (hj : j < n) : physical (trueParam 1 t) (v j) = g.obs j w-m := by
    rw [true_gap one_pos,(hv j hj).2.1,hg]
  have hreal (d : ℝ) (hd : t+d ∈ Ico (-1:ℝ) 1)
      (hy : ∀ j < n, 0 < density (g.obs j w) (shifted (t+d) m)) :
      logTotal s t n w (shifted (t+d) m) = ↑(shiftedSum t n v d) := by
    rw [logTotal,total_real g n w _ hy]
    congr 1
    apply Finset.sum_congr rfl
    intro j hj
    rw [logAt,slow_move,translate_density hd,ha _ (Finset.mem_range.mp hj)]
  have hy (j) (hj : j < n) : 0 < density (g.obs j w) (shifted (t+x) m) := by
    apply shifted_positive htrial hm (hm' j hj)
    rw [hg,← true_gap one_pos,← slow_move]
    exact hpos j hj
  have hb' : t+(q.2.2-t) ∈ Ico (-1:ℝ) 1 := by
    rw [add_sub_cancel]
    exact ⟨hq.1.2.2.1,hb⟩
  have hz (j) (hj : j < n) : 0 < density (g.obs j w) (shifted (t+(q.2.2-t)) m) := by
    rw [add_sub_cancel,heq]
    exact hf j hj
  refine ⟨v,fun j hj ↦ ⟨hp j,hv j hj⟩,fun j hj ↦ ?_,?_⟩
  · rw [slow_move,ha j hj,← translate_density hb']
    exact hz j hj
  rw [← EReal.coe_le_coe_iff,← hreal x htrial hy,← hreal _ hb' hz,add_sub_cancel,heq]
  exact hmax ⟨(shifted_mem htrial m).1,by simp [locOpposite],fun _ ↦ rfl,fun _ ↦ rfl,
    by simp [locOpposite]⟩

end Asymptotics.FKMLContact.Regular
