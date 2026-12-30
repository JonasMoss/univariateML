module

public import Asymptotics.Families.GandhDriftGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact attainment with fixed asymmetric Tukey shapes

At the critical multiplicity a tie can give a maximizer only when
all observations are opposite to the skew direction or tied. In that
case the critical tail correction forces the likelihood down, uniformly
in the position of a median approaching the tie.

## Deviations

The skew is held at a nonzero value and the tail at h > 0. Both
joint location and scale and scale with held median are covered.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald Asymptotics.GQuantileAttainment
open Asymptotics.GandhSections

namespace Asymptotics.GandhCritical

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {g h t y z : ℝ}


/-- At equality the sign test applies to every noncentral observation. -/
def passes (x : Fin n → ℝ) (g h t : ℝ) :=
  atMedian x t * h < n - atMedian x t ∨
    (atMedian x t * h = n - atMedian x t ∧ ∀ i, g * (x i - t) ≤ 0)

theorem small_of_passes (hn : 0 < n) (hg : g ≠ 0) (hh : 0 < h) {j : Fin n}
    (hp : passes x g h (x j)) : Small x g h (x j) := by
  rcases hp with hl|⟨he,hs⟩
  · exact strict_small g hh (j := j) hl
  let u := 1 + 1/(2*h)
  have hu : 1 < u := lt_add_of_pos_right _ (by positivity)
  have hu' : u*h < 1+h := by unfold u; field_simp; linarith
  obtain ⟨K,hK⟩ := GandhConsistency.tail g hh hu hu'
  exact small_sum hn hh hK he.le (fun i hi ↦ negative_small hg hh (hs i) hi)

theorem necessary (hh : 0 < h) {j : Fin n}
    (hb : BddAbove (values Gandh.shape x fun m _ a b ↦ a = g ∧ b = h ∧ m = x j)) :
    passes x g h (x j) := by
  have he := le_of_not_gt (fun h' ↦ GandhTies.unbounded_at x j g hh h' hb)
  rcases he.lt_or_eq with hl|he
  · exact Or.inl hl
  exact Or.inr ⟨he,fun i ↦ le_of_not_gt (fun h' ↦ unbounded hh he (j := i) h' hb)⟩

theorem joint_iff (hn : 0 < n) (hg : g ≠ 0) (hh : 0 < h) :
    (∃ v, IsGreatest (values Gandh.shape x fun _ _ a b ↦ a = g ∧ b = h) v) ↔
      ∀ j, passes x g h (x j) := by
  constructor
  · rintro ⟨v,hv⟩ j
    have hb : BddAbove (values Gandh.shape x fun _ _ a b ↦ a = g ∧ b = h) := ⟨v,hv.2⟩
    exact necessary hh (hb.mono (values_mono Gandh.shape x (fun _ _ _ _ hp ↦ ⟨hp.1,hp.2.1⟩)))
  intro hp
  have hf := fit_of_small (x := x) isClosed_univ (mem_univ 0) hn hh
    (fun j _ ↦ small_of_passes hn hg hh (hp j))
  simp only [mem_univ,and_true] at hf
  apply hf
  intro m _
  obtain ⟨j,_,hj⟩ := Finset.exists_min_image Finset.univ (fun i ↦ |x i-m|)
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  exact ⟨j,trivial,fun i ↦ hj i (Finset.mem_univ _)⟩

theorem scale_iff (hn : 0 < n) (hg : g ≠ 0) (hh : 0 < h) :
    (∃ v, IsGreatest (values Gandh.shape x fun m _ a b ↦ a = g ∧ b = h ∧ m = t) v) ↔
      passes x g h t := by
  by_cases he : ∃ j, x j = t
  · obtain ⟨j,rfl⟩ := he
    constructor
    · rintro ⟨v,hv⟩
      exact necessary hh ⟨v,hv.2⟩
    intro hp
    refine fit_of_small (x := x) isClosed_singleton (mem_singleton (x j)) hn hh ?_ ?_
    · intro i hi
      rw [mem_singleton_iff] at hi
      rw [hi]
      exact small_of_passes hn hg hh hp
    · intro m hm
      rw [mem_singleton_iff] at hm
      exact ⟨j,rfl,fun i ↦ by rw [hm,sub_self,abs_zero]; exact abs_nonneg _⟩
  push Not at he
  have hl : atMedian x t * h < n - atMedian x t := by simp [atMedian,he,hn]
  exact iff_of_true (scale_only hn x t g hh hl) (Or.inl hl)

end
end Asymptotics.GandhCritical
end
