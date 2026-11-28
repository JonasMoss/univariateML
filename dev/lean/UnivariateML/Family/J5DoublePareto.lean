module

public import UnivariateML.Family.DoublePareto

import Mathlib.Tactic.ByContra
import Mathlib.Tactic.Push

set_option linter.style.header false

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.DoublePareto

variable {n : ℕ}

/-- Atlas double Pareto, left_rate+right_rate, uniqueness. The two
quantile inequalities give the entire argmax, with the closed interval
between consecutive levels at exact balance. -/
theorem j5_heldRates_argmax (hn : 0 < n) (z : Fin n → ℝ) {a b : ℝ}
    (ha : 0 < a) (hb : 0 < b) :
    (∀ c, IsMaxOn (fun d ↦ logLik z d a b) univ c ↔
      (a + b) * (countBelow z c : ℝ) ≤ b * n ∧
        b * n ≤ (a + b) * (countAtOrBelow z c : ℝ)) ∧
    (∀ lo hi, lo < hi → lo ∈ range z → hi ∈ range z →
      (∀ i, z i ≤ lo ∨ hi ≤ z i) →
      (a + b) * (countAtOrBelow z lo : ℝ) = b * n →
      {c | IsMaxOn (fun d ↦ logLik z d a b) univ c} = Icc lo hi) :=
  ⟨held_rates_maximizers z hn ha hb, fun _ _ ↦ held_rates_interval hn ha hb⟩

private theorem j5_constant_above (z : Fin n → ℝ) (c : ℝ) (hc : ∀ i, z i = c) (M : ℝ) :
    ∃ p ∈ domain, M < jointLik z p := by
  rw [show z = fun _ ↦ c from funext hc]
  obtain ⟨a, b, ha, hb, h⟩ := constant_unbounded (n := n) c M
  exact ⟨(c, a, b), ⟨mem_univ _, ha, hb⟩, h⟩

/-- Atlas double Pareto, all free, criterion and failure. Attainment needs
an interior knot that reaches the knot envelope. Otherwise a winning
endpoint is an unattained Pareto or power limit, or the data are constant
and the likelihood is unbounded. -/
theorem j5_joint_classification (hn : 0 < n) (z : Fin n → ℝ) :
    let wins := fun j : Fin n ↦ ∀ i, profile z (z i) ≤ profile z (z j)
    let interior := fun j : Fin n ↦ (∃ i, z i < z j) ∧ (∃ i, z j < z i)
    ((∃ p ∈ domain, IsMaxOn (jointLik z) domain p) ↔
      ∃ j, interior j ∧ wins j) ∧
    (∀ c, (∀ i, z i = c) → ∀ M, ∃ p ∈ domain, M < jointLik z p) ∧
    (Nonconstant z → (¬ ∃ j, interior j ∧ wins j) →
      ∃ j, IsLUB (jointLik z '' domain) (profile z (z j)) ∧
        (¬ ∃ p ∈ domain, IsMaxOn (jointLik z) domain p) ∧
        (((∀ i, z j ≤ z i) ∧
          profile z (z j) = log (right z (z j))⁻¹ - 1 ∧
          Tendsto (fun a : ℝ ↦ logLik z (z j) a (right z (z j))⁻¹)
            atTop (𝓝 (profile z (z j)))) ∨
        ((∀ i, z i ≤ z j) ∧
          profile z (z j) = log (left z (z j))⁻¹ - 1 ∧
          Tendsto (fun b : ℝ ↦ logLik z (z j) (left z (z j))⁻¹ b)
            atTop (𝓝 (profile z (z j)))))) := by
  intro wins interior
  refine ⟨?_, j5_constant_above z, ?_⟩
  · by_cases hv : Nonconstant z
    · simpa only [wins, interior, and_assoc] using joint_exists_iff hv
    let i : Fin n := ⟨0, hn⟩
    have hc (j : Fin n) : z j = z i :=
      le_antisymm (le_of_not_gt (fun h ↦ hv ⟨i, j, h⟩))
        (le_of_not_gt (fun h ↦ hv ⟨j, i, h⟩))
    constructor
    · rintro ⟨p, _, hp⟩
      obtain ⟨q, hq, hlt⟩ := j5_constant_above z (z i) hc (jointLik z p)
      exact (hlt.not_ge (hp hq)).elim
    · rintro ⟨j, ⟨⟨i', hi⟩, _⟩, _⟩
      exact (hv ⟨i', j, hi⟩).elim
  · intro hv hno
    let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
    obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ
      (fun i ↦ profile z (z i)) Finset.univ_nonempty
    have hj' : wins j := fun i ↦ hj i (Finset.mem_univ i)
    have hnmax : ¬ ∃ p ∈ domain, IsMaxOn (jointLik z) domain p := by
      intro h
      apply hno
      simpa only [wins, interior, and_assoc] using (joint_exists_iff hv).mp h
    refine ⟨j, scan_supremum hv j hj', hnmax, ?_⟩
    obtain ⟨l, r, hlr⟩ := hv
    by_cases hlo : ∀ i, z j ≤ z i
    · have h : ∃ i, z j < z i := ⟨r, (hlo l).trans_lt hlr⟩
      exact .inl ⟨hlo, (sample_minimum_pareto hlo h).2⟩
    · push Not at hlo
      have hhi : ∀ i, z i ≤ z j := by
        intro i
        by_contra! hi
        exact hno ⟨j, ⟨hlo, ⟨i, hi⟩⟩, hj'⟩
      have h : ∃ i, z i < z j := ⟨l, hlr.trans_le (hhi r)⟩
      exact .inr ⟨hhi, (sample_maximum_power hhi h).2⟩

/-- Atlas double Pareto, scale, criterion and failure. With both rates
free, attainment needs positive deviations on both sides. One zero
deviation gives the strict one-sided limit and two give divergence. -/
theorem j5_heldKink_classification {L R : ℝ} (hL : 0 ≤ L) (hR : 0 ≤ R) :
    ((∃ p ∈ rates, IsMaxOn (rateLik L R) rates p) ↔ 0 < L ∧ 0 < R) ∧
    (L = 0 → R = 0 → ∀ M, ∃ a b : ℝ, 0 < a ∧ 0 < b ∧ M < objective L R a b) ∧
    (L = 0 → 0 < R →
      (∀ a b : ℝ, 0 < a → 0 < b → objective L R a b < height L R) ∧
      height L R = log R⁻¹ - 1 ∧
      Tendsto (fun a : ℝ ↦ objective L R a R⁻¹) atTop (𝓝 (height L R))) ∧
    (R = 0 → 0 < L →
      (∀ a b : ℝ, 0 < a → 0 < b → objective L R a b < height L R) ∧
      height L R = log L⁻¹ - 1 ∧
      Tendsto (fun b : ℝ ↦ objective L R L⁻¹ b) atTop (𝓝 (height L R))) := by
  refine ⟨held_kink_exists_iff hL hR, ?_, ?_, ?_⟩
  · rintro rfl rfl
    exact zero_distances_unbounded
  · rintro rfl h
    exact pareto_face h
  · rintro rfl h
    exact power_face h

end UnivariateML.DoublePareto

end
