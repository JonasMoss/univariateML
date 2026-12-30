module

public import Asymptotics.Families.PearsonIVPowerAttainment
public import Asymptotics.Families.PearsonIVPowerScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The remaining Pearson IV free-power attainment cases

For a held location the multiplicity test says exactly that no
observation equals the location. When both location and scale are
free, power is at least one and critical multiplicities can occur
only at power one. The four decisions below spell out the accessible
boundary values. The fifth decision, with scale held, is
`held_scale_iff`.

## Deviations

Every criterion requires a finite witness for the weak comparisons.
The results do not isolate stationary points or certify a numerical
boundary decision.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Power

open Inverse
variable {n : ℕ} {x : Fin n → ℝ} {t ν m B : ℝ} {J : Set ℝ}

theorem unobserved (hn : 0 < n) (hx : ∀ i, x i ≠ t) (hm : 1 / 2 < m) :
    0 < margin x t m := by
  have he : (Finset.univ.filter fun i ↦ x i ≠ t) = Finset.univ :=
    Finset.filter_true_of_mem fun i _ ↦ hx i
  rw [margin,he,Finset.card_univ,Fintype.card_fin]
  have hh : (0:ℝ) < n := by positivity
  nlinarith

theorem held_edges (hn : 0 < n) :
    Edges x (Ioi (1/2)) {t} J (fun _ ↦ 0) B ↔
      (∀ i, x i ≠ t) ∧ (J = univ → ∀ m > 1 / 2, ∀ e, |e| = 1 → ∀ w > 0,
        Vlike x t e m w ≤ exp B) := by
  constructor
  · intro h
    exact ⟨h.avoid,fun hj m hm ↦ h.inverse hj _ hm _ rfl⟩
  rintro ⟨hx,hv⟩
  refine ⟨?_,?_,?_,?_⟩
  · rintro m hm _ rfl
    exact (unobserved hn hx hm).le
  · rintro m hm _ rfl he
    exact ((unobserved hn hx hm).ne' he).elim
  · rintro hj m hm _ rfl
    exact hv hj m hm
  rintro _ m hm _ rfl he
  exact ((unobserved hn hx hm).ne' he).elim

theorem critical (hn : 0 < n) (hm : 1 ≤ m) (hx : 0 ≤ margin x t 1) :
    0 ≤ margin x t m ∧ (margin x t m = 0 → m = 1 ∧ margin x t 1 = 0) := by
  let S := Finset.univ.filter fun j ↦ x j ≠ t
  change 0 ≤ 2*1*(S.card:ℝ)-n at hx
  have h₀ : (0:ℝ) < n := by positivity
  have hs : 0 < (S.card:ℝ) := by linarith
  rcases hm.eq_or_lt with h|h
  · subst m
    exact ⟨hx,fun he ↦ ⟨rfl,he⟩⟩
  have hpos : 0 < margin x t m := by
    change 0 < 2*m*(S.card:ℝ)-n
    nlinarith
  exact ⟨hpos.le,fun he ↦ (hpos.ne' he).elim⟩

theorem free_edges (hn : 0 < n) :
    Edges x (Ici 1) univ J freeOffset B ↔
      (∀ t, 0 ≤ margin x t 1) ∧
      (∀ t, margin x t 1 = 0 → ∀ ν ∈ J, Collapse.face x t (ν / 2) 1 ν ≤ B) ∧
      (J = univ → ∀ m ≥ 1, ∀ t e, |e| = 1 → ∀ w > 0, Vlike x t e m w ≤ exp B) ∧
      (J = univ → ∀ t, margin x t 1 = 0 → ∀ e, |e| = 1 → corner x 1 e t (1 / 2) ≤ exp B) := by
  have hf : freeOffset 1 = 1 / 2 := by simp [freeOffset]
  constructor
  · intro h
    refine ⟨fun t ↦ h.margins 1 le_rfl t (mem_univ _),?_,
      fun hj m hm t ↦ h.inverse hj m hm t (mem_univ _),?_⟩
    · intro t ht ν hν
      simpa only [hf,← mul_div_assoc,mul_one] using h.finite 1 le_rfl t (mem_univ _) ht ν hν
    intro hj t ht e he
    simpa only [hf] using h.joint hj 1 le_rfl t (mem_univ _) ht e he
  rintro ⟨hx,h₁,h₂,h₃⟩
  refine ⟨fun m hm t _ ↦ (critical hn hm (hx t)).1,?_,
    fun hj m hm t _ ↦ h₂ hj m hm t,?_⟩
  · intro m hm t _ he ν hν
    obtain ⟨rfl,ht⟩ := (critical hn hm (hx t)).2 he
    rw [hf,← mul_div_assoc,mul_one]
    exact h₁ t ht ν hν
  intro hj m hm t _ he
  obtain ⟨rfl,ht⟩ := (critical hn hm (hx t)).2 he
  rw [hf]
  exact h₃ hj t ht

private theorem singleton_ne_univ (ν : ℝ) : ({ν} : Set ℝ) ≠ univ := by
  intro h
  have hh : ν + 1 ∈ ({ν} : Set ℝ) := h.symm ▸ mem_univ _
  exact (lt_add_one _).ne' (mem_singleton_iff.mp hh)

/-- Held location and skew. -/
theorem location_skew_held_iff (hn : 0 < n) (x : Fin n → ℝ) (t ν : ℝ) :
    attained x (Ioi (1/2)) {t} {ν} ↔
    ∃ p ∈ domain (Ioi (1/2)) {t} {ν}, (∀ i, x i ≠ t) ∧ ∀ w > 0, normal x t w ≤ value x p := by
  rw [criterion hn (Mask.both t ν)]
  simp only [held_edges hn,singleton_ne_univ,false_implies,and_true,Set.mem_singleton_iff,forall_eq]

/-- Held location, free skew. -/
theorem location_held_iff (hn : 0 < n) (x : Fin n → ℝ) (t : ℝ) :
    attained x (Ioi (1/2)) {t} univ ↔
    ∃ p ∈ domain (Ioi (1/2)) {t} univ, (∀ i, x i ≠ t) ∧
      (∀ m > 1 / 2, ∀ e, |e| = 1 → ∀ w > 0, Vlike x t e m w ≤ exp (value x p)) ∧
      ∀ c, ∀ w > 0, normal x c w ≤ value x p := by
  rw [criterion hn (Mask.location t)]
  simp only [held_edges hn,eq_self,Set.mem_univ,true_implies,and_assoc]

/-- Free location, held skew. -/
theorem skew_held_iff (hn : 0 < n) (x : Fin n → ℝ) (ν : ℝ) :
    attained x (Ici 1) univ {ν} ↔
    ∃ p ∈ domain (Ici 1) univ {ν}, (∀ t, 0 ≤ margin x t 1) ∧
      (∀ t, margin x t 1 = 0 → Collapse.face x t (ν / 2) 1 ν ≤ value x p) ∧
      ∀ c, ∀ w > 0, normal x c w ≤ value x p := by
  rw [criterion hn (Mask.skew ν)]
  simp only [free_edges hn,singleton_ne_univ,false_implies,and_true,Set.mem_singleton_iff,
    forall_eq,Set.mem_univ,true_implies,and_assoc]

/-- All four parameters free with power at least one. -/
theorem all_free_iff (hn : 0 < n) (x : Fin n → ℝ) :
    attained x (Ici 1) univ univ ↔
    ∃ p ∈ domain (Ici 1) univ univ, (∀ t, 0 ≤ margin x t 1) ∧
      (∀ t, margin x t 1 = 0 → ∀ ν, Collapse.face x t (ν / 2) 1 ν ≤ value x p) ∧
      (∀ m ≥ 1, ∀ t e, |e| = 1 → ∀ w > 0, Vlike x t e m w ≤ exp (value x p)) ∧
      (∀ t, margin x t 1 = 0 → ∀ e, |e| = 1 → corner x 1 e t (1/2) ≤ exp (value x p)) ∧
      ∀ c, ∀ w > 0, normal x c w ≤ value x p := by
  rw [criterion hn Mask.free]
  simp only [free_edges hn,eq_self,Set.mem_univ,true_implies,and_assoc]

end Power

end
end Asymptotics.PearsonIV.Mixed
end
