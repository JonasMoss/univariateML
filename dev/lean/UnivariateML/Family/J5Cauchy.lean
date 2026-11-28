module

public import UnivariateML.Family.Cauchy

import Mathlib.Tactic.ByContra

set_option linter.style.header false

@[expose] public section

open Set Filter
open scoped Topology

namespace UnivariateML.Cauchy

variable {n : ℕ}

/-- Atlas Cauchy, all free, failure. Strict majorities diverge. A half-mass
atom with two different other observations has an unattained finite supremum. -/
theorem j5_joint_failure (x : Fin n → ℝ) :
    (∀ a, n < 2 * multiplicity x a →
      Tendsto (fun s ↦ logLik x a s) (𝓝[>] 0) atTop ∧
      ¬ ∃ p ∈ domain, IsMaxOn (fun p ↦ logLik x p.1 p.2) domain p) ∧
    (∀ a, 2 * multiplicity x a = n →
      (∃ i j, x i ≠ a ∧ x j ≠ a ∧ x i ≠ x j) →
      Tendsto (fun s ↦ logLik x a s) (𝓝[>] 0) (𝓝 (collapseValue x a)) ∧
      sSup ((fun p ↦ logLik x p.1 p.2) '' domain) = collapseValue x a ∧
      ¬ ∃ p ∈ domain, IsMaxOn (fun p ↦ logLik x p.1 p.2) domain p) := by
  refine ⟨fun _ ha ↦ ⟨majority_collapse x ha, majority_no_jointMLE x ha⟩, ?_⟩
  rintro a ha ⟨i, j, hi, hj, hij⟩
  exact ⟨half_collapse x ha, (half_supremum x ha).1, half_no_jointMLE x ha hi hj hij⟩

/-- Atlas Cauchy, all free, uniqueness. Strict half masses give a singleton.
Balanced two-point data give the entire open upper semicircle. -/
theorem j5_joint_uniqueness (hn : 0 < n) (x : Fin n → ℝ) :
    ((∃! p : ℝ × ℝ, p ∈ domain ∧ IsMaxOn (fun w ↦ logLik x w.1 w.2) domain p) ↔
      ∀ a, 2 * multiplicity x a < n) ∧
    (∀ a b : ℝ, a < b → 2 * multiplicity x a = n → (∀ i, x i = a ∨ x i = b) →
      {p ∈ domain | IsMaxOn (fun w ↦ logLik x w.1 w.2) domain p} =
        {p : ℝ × ℝ | a < p.1 ∧ p.1 < b ∧ 0 < p.2 ∧
          p.2 ^ 2 = (p.1 - a) * (b - p.1)}) :=
  ⟨jointMLE_iff hn x, fun _ _ ↦ balanced_joint_argmax hn x⟩

/-- Atlas Cauchy, location, criterion and failure. Fewer than half the
observations at the held location gives attainment. Equality gives a
finite scale-zero supremum, and a strict majority gives divergence. -/
theorem j5_heldLocation_classification (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ) :
    ((∃ s ∈ Ioi (0 : ℝ), IsMaxOn (logLik x m) (Ioi 0) s) ↔
      2 * multiplicity x m < n) ∧
    (2 * multiplicity x m = n →
      Tendsto (logLik x m) (𝓝[>] 0) (𝓝 (collapseValue x m)) ∧
      sSup ((logLik x m) '' Ioi 0) = collapseValue x m ∧
      ¬ ∃ s ∈ Ioi (0 : ℝ), IsMaxOn (logLik x m) (Ioi 0) s) ∧
    (n < 2 * multiplicity x m → Tendsto (logLik x m) (𝓝[>] 0) atTop) := by
  refine ⟨⟨?_, ?_⟩, ?_, majority_collapse x⟩
  · intro h
    by_contra! hn'
    exact (heldLocation_noMLE hn x m hn').2 h
  · intro h
    obtain ⟨s, hs, _⟩ := (heldLocation_iff hn x m).mpr h
    exact ⟨s, hs⟩
  · intro h
    have ht := half_collapse x h
    have hnmax := (heldLocation_noMLE hn x m h.ge).2
    refine ⟨ht, ?_, hnmax⟩
    have hb : ∀ u ∈ (logLik x m '' Ioi 0), u ≤ collapseValue x m := by
      rintro _ ⟨s, hs, rfl⟩
      exact (half_bound x hs h).1
    have hnempty : (logLik x m '' Ioi 0).Nonempty :=
      ⟨logLik x m 1, mem_image_of_mem _ zero_lt_one⟩
    have hbdd : BddAbove (logLik x m '' Ioi 0) := ⟨_, hb⟩
    apply le_antisymm (csSup_le hnempty hb)
    apply le_of_tendsto ht
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
    exact le_csSup hbdd (mem_image_of_mem _ hs)

end UnivariateML.Cauchy

end
