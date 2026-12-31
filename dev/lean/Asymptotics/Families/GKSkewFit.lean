module

public import Asymptotics.Families.GKSkewLevels
public import UnivariateML.Family.GKScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Finite comparisons for g-and-k with free skew

These criteria allow the remaining free parameters to vary as skew
diverges. An interior trial may tie a limiting likelihood. Constant
samples and the cases of unbounded likelihood are separated explicitly.

## Deviations

All comparisons are over exact real values, with no uniqueness claim
or algorithm for deciding equality with the limiting supremum.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open scoped Matrix ENNReal

namespace Asymptotics.GKSkew

noncomputable section

open GKTail

variable {p q : Param} {g z x a : ℝ} {n : ℕ}


variable {S : Set Param} {X : Fin n → ℝ} {k m σ : ℝ}

def Trial (X : Fin n → ℝ) (S : Set Param) :=
  ∃ p ∈ D ∩ S, ∃ g, Beats X (D ∩ S) (total g X p)

theorem criterion (hr : MedianRule (D ∩ S)) (hl : Levels X (D ∩ S)) :
    (∃ v, IsGreatest (values GK.shape X fun μ s _ t ↦ ((μ,s),t) ∈ S) v) ↔ Trial X S := by
  rw [Trial,← exists_iff inter_subset_left hr hl]
  have h (p : Param) (hp : p ∈ D ∩ S) (g : ℝ) :
      total g X p ∈ values GK.shape X fun μ s _ t ↦ ((μ,s),t) ∈ S :=
    ⟨p.1.1,p.1.2,g,p.2,fun i ↦ inv g (X i) p,hp.2,hp.1.1,hp.1.2,
      fun _ ↦ eval_inv hp.1 _ _,fun _ ↦ (GK.regular g).positive hp.1.1 hp.1.2 _,
      Finset.sum_congr rfl fun _ _ ↦ (L_inv hp.1 _ _).symm⟩
  have he {μ s g t : ℝ} {z : Fin n → ℝ} (hs : 0 < s) (ht : 0 ≤ t)
      (hz : ∀ i, forward (GK.shape g) μ s t (z i) = X i) :
      total g X ((μ,s),t) = ∑ i, score (GK.shape g) s t (z i) := by
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    rw [← hz i]
    exact L_eval (p := ((μ,s),t)) ⟨hs,ht⟩ g _
  constructor
  · rintro ⟨_,⟨μ,s,g,t,z,hS,hs,ht,hz,_,rfl⟩,hm⟩
    refine ⟨((μ,s),t),⟨⟨hs,ht⟩,hS⟩,g,fun q hq a ↦ ?_⟩
    rw [he hs ht hz]
    exact hm (h q hq a)
  · rintro ⟨p,hp,g,hm⟩
    refine ⟨_,h _ hp g,?_⟩
    rintro _ ⟨μ,s,a,t,z,hS,hs,ht,hz,_,rfl⟩
    rw [← he hs ht hz]
    exact hm _ ⟨⟨hs,ht⟩,hS⟩ a

theorem separated (h : ∃ i j, X i ≠ X j) :
    ∃ d : ℝ, 0 < d ∧ ∀ m : ℝ, ∃ i, d ≤ |X i - m| := by
  obtain ⟨i,j,hij⟩ := h
  refine ⟨|X i - X j| / 2,half_pos (abs_pos.mpr (sub_ne_zero.mpr hij)),fun m ↦ ?_⟩
  have h' := abs_sub (X i - m) (X j - m)
  rw [sub_sub_sub_cancel_right] at h'
  by_cases he : |X i - X j| / 2 ≤ |X i - m|
  · exact ⟨i,he⟩
  · exact ⟨j,by linarith⟩

theorem fixed_tail (hn : 0 < n) (X : Fin n → ℝ) (hk : 0 ≤ k) :
    (∃ v, IsGreatest (values GK.shape X fun _ _ _ t ↦ t = k) v) ↔
      (∃ i j, X i ≠ X j) ∧ Trial X {p | p.2 = k} := by
  by_cases h : ∃ i j, X i ≠ X j
  · rw [and_iff_right h]
    obtain ⟨d,hd,he⟩ := separated h
    exact criterion (X := X) (S := {p | p.2 = k})
      (fun p hp _ _ _ y ↦ ⟨offset_mem hp.1 y,hp.2⟩)
      (levels (isClosed_eq continuous_snd continuous_const) hd one_pos
        (fun p _ ↦ he p.1.1) (k := k) (fun _ hq ↦ Or.inl (le_of_eq hq.2)))
  push Not at h
  let j : Fin n := ⟨0,hn⟩
  refine iff_of_false ?_ fun ⟨⟨i,l,hi⟩,_⟩ ↦ hi (h i l)
  rintro ⟨v,hv⟩
  apply GK.at_median X j (fun i ↦ h i j) 0 hk
  refine ⟨v,?_⟩
  rintro _ ⟨μ,s,a,t,z,hf,hs,ht,hz,hj,rfl⟩
  exact hv.2 ⟨μ,s,a,t,z,hf.2.2,hs,ht,hz,hj,rfl⟩

theorem fixed_scale (hn : 0 < n) (X : Fin n → ℝ) (hs : 0 < σ) :
    (∃ v, IsGreatest (values GK.shape X fun _ s _ _ ↦ s = σ) v) ↔
      (∃ i j, X i ≠ X j) ∧ Trial X {p | p.1.2 = σ} := by
  by_cases h : ∃ i j, X i ≠ X j
  · rw [and_iff_right h]
    obtain ⟨d,hd,he⟩ := separated h
    exact criterion (X := X) (S := {p | p.1.2 = σ})
      (fun p hp _ _ _ y ↦ ⟨offset_mem hp.1 y,hp.2⟩)
      (levels (isClosed_eq (continuous_snd.comp continuous_fst) continuous_const) hd hs
        (fun p _ ↦ he p.1.1) (k := 0) (fun _ hq ↦ Or.inr (Or.inl (ge_of_eq hq.2))))
  push Not at h
  let j : Fin n := ⟨0,hn⟩
  exact iff_of_false (GKScale.held_scale hn X _ (fun i ↦ h i j) σ)
    fun ⟨⟨i,l,hi⟩,_⟩ ↦ hi (h i l)

theorem fixed_scale_tail (hn : 0 < n) (X : Fin n → ℝ) (σ k : ℝ) :
    (∃ v, IsGreatest (values GK.shape X fun _ s _ t ↦ s = σ ∧ t = k) v) ↔
      (∃ i j, X i ≠ X j) ∧ Trial X {p | p.1.2 = σ ∧ p.2 = k} := by
  by_cases h : ∃ i j, X i ≠ X j
  · rw [and_iff_right h]
    obtain ⟨d,hd,he⟩ := separated h
    have hc : IsClosed {p : Param | p.1.2 = σ ∧ p.2 = k} :=
      (isClosed_eq (continuous_snd.comp continuous_fst) continuous_const).inter
        (isClosed_eq continuous_snd continuous_const)
    exact criterion (X := X) (S := {p | p.1.2 = σ ∧ p.2 = k})
      (fun p hp _ _ _ y ↦ ⟨offset_mem hp.1 y,hp.2⟩)
      (levels hc hd one_pos (fun p _ ↦ he p.1.1) (k := k) (fun _ hq ↦ Or.inl (le_of_eq hq.2.2)))
  push Not at h
  let j : Fin n := ⟨0,hn⟩
  exact iff_of_false (GKScale.held_scale_tail hn X _ (fun i ↦ h i j) σ k)
    fun ⟨⟨i,l,hi⟩,_⟩ ↦ hi (h i l)

theorem rule_held (h : ∀ p ∈ S, p.1.1 = m) : MedianRule (D ∩ S) :=
  fun p hp q hq he ↦ (he ((h q hq.2).trans (h p hp.2).symm)).elim

theorem fixed_median (hn : 0 < n) (X : Fin n → ℝ) (m : ℝ) :
    (∃ v, IsGreatest (values GK.shape X fun μ _ _ _ ↦ μ = m) v) ↔
      (∀ i, X i ≠ m) ∧ Trial X {p | p.1.1 = m} := by
  by_cases h : ∀ i, X i ≠ m
  · rw [and_iff_right h]
    obtain ⟨j,_,hj⟩ := Finset.exists_min_image Finset.univ (fun i ↦ |X i - m|)
      ⟨⟨0,hn⟩,Finset.mem_univ _⟩
    have hd : 0 < |X j - m| := abs_pos.mpr (sub_ne_zero.mpr (h j))
    let S := {p : Param | p.1.1 = m}
    have hh (p : Param) (hp : p ∈ D ∩ S) (i : Fin n) : |X j - m| ≤ |X i - p.1.1| := by
      rw [show p.1.1 = m from hp.2]
      exact hj i (Finset.mem_univ _)
    exact criterion (X := X) (S := S) (rule_held (m := m) (fun _ h ↦ h))
      (levels (isClosed_eq (continuous_fst.comp continuous_fst) continuous_const) hd one_pos
        (fun p hp ↦ ⟨j,hh p hp j⟩) (k := 0) (fun p hp ↦ Or.inr (Or.inr (hh p hp))))
  refine iff_of_false ?_ (fun hh ↦ h hh.1)
  push Not at h
  obtain ⟨j,rfl⟩ := h
  exact fun ⟨v,hv⟩ ↦ GK.held_median X j ⟨v,hv.2⟩

theorem fixed_median_tail (hn : 0 < n) (X : Fin n → ℝ) (m : ℝ) (hk : 0 ≤ k) :
    (∃ v, IsGreatest (values GK.shape X fun μ _ _ t ↦ μ = m ∧ t = k) v) ↔
      (∃ i, X i ≠ m) ∧ Trial X {p | p.1.1 = m ∧ p.2 = k} := by
  by_cases h : ∃ i, X i ≠ m
  · rw [and_iff_right h]
    obtain ⟨j,hj⟩ := h
    have hd : 0 < |X j - m| := abs_pos.mpr (sub_ne_zero.mpr hj)
    let S := {p : Param | p.1.1 = m ∧ p.2 = k}
    have hc : IsClosed S :=
      (isClosed_eq (continuous_fst.comp continuous_fst) continuous_const).inter
        (isClosed_eq continuous_snd continuous_const)
    exact criterion (X := X) (S := S) (rule_held (m := m) (fun _ h ↦ h.1))
      (levels hc hd one_pos (fun p hp ↦ ⟨j,by rw [hp.2.1]⟩)
        (k := k) (fun _ hp ↦ Or.inl hp.2.2.le))
  refine iff_of_false ?_ fun hh ↦ h hh.1
  push Not at h
  let j : Fin n := ⟨0,hn⟩
  rintro ⟨v,hv⟩
  apply GK.at_median X j (fun i ↦ (h i).trans (h j).symm) 0 hk
  refine ⟨v,?_⟩
  rintro _ ⟨μ,s,a,t,z,hf,hs,ht,hz,hj,rfl⟩
  exact hv.2 ⟨μ,s,a,t,z,⟨hf.1.trans (h j),hf.2.2⟩,hs,ht,hz,hj,rfl⟩

theorem fixed_median_scale (X : Fin n → ℝ) (m : ℝ) (hs : 0 < σ) :
    (∃ v, IsGreatest (values GK.shape X fun μ s _ _ ↦ μ = m ∧ s = σ) v) ↔
      (∀ i, X i = m) ∨ Trial X {p | p.1.1 = m ∧ p.1.2 = σ} := by
  by_cases h : ∀ i, X i = m
  · refine iff_of_true ?_ (Or.inl h)
    refine ⟨∑ _i : Fin n, -log σ,?_,?_⟩
    · refine ⟨m,σ,0,0,fun _ ↦ 0,⟨rfl,rfl⟩,hs,le_rfl,?_,
        fun _ ↦ (GK.regular 0).positive hs le_rfl _,?_⟩
      · intro i
        simp [forward,GK.shape,h]
      · simp [score,(GK.regular 0).at_zero]
    · rintro _ ⟨μ,s,a,t,z,⟨rfl,rfl⟩,hs',ht,hz,hj,rfl⟩
      exact Finset.sum_le_sum fun i _ ↦
        (UnivariateML.GKTail.median_score _ _ hs' ht ((hz i).trans (h i))).le
  rw [or_iff_right h]
  push Not at h
  obtain ⟨j,hj⟩ := h
  have hd : 0 < |X j - m| := abs_pos.mpr (sub_ne_zero.mpr hj)
  let S := {p : Param | p.1.1 = m ∧ p.1.2 = σ}
  have hc : IsClosed S :=
    (isClosed_eq (continuous_fst.comp continuous_fst) continuous_const).inter
      (isClosed_eq (continuous_snd.comp continuous_fst) continuous_const)
  exact criterion (X := X) (S := S) (rule_held (m := m) (fun _ h ↦ h.1))
    (levels hc hd hs (fun p hp ↦ ⟨j,by rw [hp.2.1]⟩)
      (k := 0) (fun _ hp ↦ Or.inr (Or.inl hp.2.2.ge)))

end
end Asymptotics.GKSkew
end
