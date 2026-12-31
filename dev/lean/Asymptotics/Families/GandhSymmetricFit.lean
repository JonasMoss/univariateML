module

public import Asymptotics.Families.GandhCritical
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Attainment at symmetric critical multiplicities above unit tail

For h > 1 the logarithmic correction tends to minus infinity at the
critical polynomial order. A nearest observation controls all ties,
and one may lose an arbitrarily large constant at every other point.

## Deviations

Both shapes are fixed with zero skew. For a held median only ties at
the prescribed value enter the criterion.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald Asymptotics.GQuantileAttainment
open Asymptotics.GandhSections

namespace Asymptotics.GandhSymmetric

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {h t : ℝ}

theorem small_sum (hn : 0 < n) (hh : 1 < h) {C u : ℝ} (ht : Tail (f h) C u)
    (he : atMedian x t * h ≤ n - atMedian x t) (B : ℝ) :
    ∀ᶠ s in 𝓝[>] (0:ℝ), ∀ q : V, q 1 = s → (∀ i, |t - q 0| ≤ |x i - q 0|) →
      finLogLikelihood (L (f h)) x q < B := by
  refine GandhCritical.small_sum (g := 0) hn (zero_lt_one.trans hh) ht he ?_ B
  intro i e A
  have hd : 0 < |x i - t| := abs_pos.mpr (sub_ne_zero.mpr e)
  filter_upwards [small (y := x i) hh (half_pos hd) A] with s hs q hq hm
  have hd' : |x i-t|/2 ≤ |x i-q 0| := by
    have h' := abs_sub (x i - q 0) (t - q 0)
    rw [sub_sub_sub_cancel_right] at h'
    linarith
  exact hs _ hq hd'

theorem fit {C : Set ℝ} (hc : IsClosed C) (ht : t ∈ C) (hn : 0 < n) (hh : 1 < h)
    (hm : ∀ j : Fin n, x j ∈ C → atMedian x (x j) * h ≤ n - atMedian x (x j))
    (hcover : ∀ m ∈ C, ∃ j : Fin n, x j ∈ C ∧ ∀ i, |x j-m| ≤ |x i-m|) :
    ∃ v, IsGreatest (values Gandh.shape x fun m _ a b ↦ a = 0 ∧ b = h ∧ m ∈ C) v := by
  have hp := zero_lt_one.trans hh
  let u := 1 + 1/(2*h)
  have hu : 1 < u := lt_add_of_pos_right _ (by positivity)
  have hu' : u*h < 1 + h := by unfold u; field_simp; linarith
  obtain ⟨K,hK⟩ := GandhConsistency.tail 0 hp hu hu'
  exact GandhCritical.fit_of_small hc ht hn hp (fun j hj ↦
    small_sum hn hh hK (hm j hj)) hcover

/-- The symmetric Tukey joint criterion, including critical ties. -/
theorem joint_iff (hn : 0 < n) (hh : 0 < h) :
    (∃ v, IsGreatest (values Gandh.shape x fun _ _ a b ↦ a = 0 ∧ b = h) v) ↔
      ∀ j, mult x j * h < n - mult x j ∨ (mult x j * h = n - mult x j ∧ 1 < h) := by
  constructor
  · rintro ⟨v,hv⟩ j
    have he := le_of_not_gt (fun hb ↦ GandhTies.unbounded x j 0 hh hb ⟨v,hv.2⟩)
    rcases he.lt_or_eq with hl|he
    · exact Or.inl hl
    refine Or.inr ⟨he,?_⟩
    rcases lt_trichotomy h 1 with hl|rfl|hu
    · exact (unbounded (t := x j) hn hh hl he
        ((show BddAbove (values Gandh.shape x fun _ _ a b ↦ a = 0 ∧ b = h) from ⟨v,hv.2⟩).mono
          (values_mono Gandh.shape x (fun _ _ _ _ hp ↦ ⟨hp.1,hp.2.1⟩)))).elim
    · rw [mul_one] at he
      exact (GandhHalf.joint hn he ⟨v,hv⟩).elim
    exact hu
  intro hm
  by_cases hu : 1 < h
  · have hf := fit (x := x) isClosed_univ (mem_univ 0) hn hu
      (fun j _ ↦ (hm j).elim le_of_lt (fun he ↦ he.1.le))
    simp only [mem_univ,and_true] at hf
    apply hf
    intro m _
    obtain ⟨j,_,hj⟩ := Finset.exists_min_image Finset.univ (fun i ↦ |x i-m|)
      ⟨⟨0,hn⟩,Finset.mem_univ _⟩
    exact ⟨j,trivial,fun i ↦ hj i (Finset.mem_univ _)⟩
  have hs (j : Fin n) := (hm j).resolve_right (fun he ↦ hu he.2)
  exact (GandhTies.attained_iff hn x 0 hh fun j ↦ (hs j).ne).mpr hs

/-- With median held, only its own multiplicity matters. -/
theorem scale_iff (hn : 0 < n) (hh : 0 < h) :
    (∃ v, IsGreatest (values Gandh.shape x fun m _ a b ↦ a = 0 ∧ b = h ∧ m = t) v) ↔
      atMedian x t * h < n - atMedian x t ∨ (atMedian x t * h = n - atMedian x t ∧ 1 < h) := by
  by_cases he : atMedian x t * h = n - atMedian x t
  · have hj : ∃ j, x j = t := by
      by_contra! hx
      have hz : atMedian x t = 0 := by simp [atMedian,hx]
      rw [hz,zero_mul,sub_zero] at he
      exact (show (0:ℝ) < n from by positivity).ne he
    constructor
    · rintro ⟨v,hv⟩
      refine Or.inr ⟨he,?_⟩
      rcases lt_trichotomy h 1 with hl|rfl|hu
      · exact (unbounded hn hh hl he ⟨v,hv.2⟩).elim
      · rw [mul_one] at he
        exact (GandhHalf.scale_only hn he ⟨v,hv⟩).elim
      exact hu
    intro hm
    have hu := (hm.resolve_left he.not_lt).2
    obtain ⟨j,hj⟩ := hj
    refine fit (x := x) isClosed_singleton (mem_singleton t) hn hu ?_ ?_
    · intro i hi
      rw [mem_singleton_iff] at hi
      rw [hi]
      exact he.le
    · intro m hm'
      rw [mem_singleton_iff] at hm'
      exact ⟨j,hj,fun i ↦ by rw [hj,hm',sub_self,abs_zero]; exact abs_nonneg _⟩
  simp only [he, false_and, or_false]
  exact GandhSections.scale_only_iff hn x t 0 hh he

end
end Asymptotics.GandhSymmetric
end
