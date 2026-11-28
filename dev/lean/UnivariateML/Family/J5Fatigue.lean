module

public import UnivariateML.Family.Fatigue

import Mathlib.Tactic.ByContra

set_option linter.style.header false

@[expose] public section

open Set Filter
open scoped Topology

namespace UnivariateML.Fatigue

variable {n : ℕ}

/-- Atlas Fatigue, beta+mu, criterion, failure and uniqueness. The shifted
sample has a unique fitted shape iff some excess differs from held beta;
otherwise the log likelihood diverges as shape tends to zero. -/
theorem j5_heldScale_classification (hn : 0 < n) {t : Fin n → ℝ}
    (ht : ∀ i, 0 < t i) {b : ℝ} (hb : 0 < b) :
    ((∃ a ∈ Ioi (0 : ℝ), IsMaxOn (fun u ↦ logLik t u b) (Ioi 0) a) ↔
      ∃ i, t i ≠ b) ∧
    ((∃ i, t i ≠ b) → ∃! a, a ∈ Ioi (0 : ℝ) ∧
      IsMaxOn (fun u ↦ logLik t u b) (Ioi 0) a) ∧
    ((∀ i, t i = b) → Tendsto (fun a ↦ logLik t a b) (𝓝[>] 0) atTop) := by
  have hc (h : ∀ i, t i = b) := heldScale_unbounded t ((shapeSq_zero_iff hn ht hb).mpr h)
  have hu (h : ∃ i, t i ≠ b) :
      ∃! a, a ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun u ↦ logLik t u b) (Ioi 0) a := by
    obtain ⟨hp, _, hlt⟩ := heldScale_unique t ((shapeSq_pos_iff hn ht hb).mpr h)
    refine ⟨shape t b, ⟨hp, ?_⟩, ?_⟩
    · intro a ha
      by_cases he : a = shape t b
      · subst a
        exact le_rfl
      · exact (hlt a ha he).le
    · intro a ⟨ha, hm⟩
      by_contra he
      exact (hlt a ha he).not_ge (hm hp)
  refine ⟨⟨?_, ?_⟩, hu, hc⟩
  · rintro ⟨a, _, hm⟩
    by_contra! he
    obtain ⟨u, hu', hlt⟩ := ((show ∀ᶠ u : ℝ in 𝓝[>] (0 : ℝ), 0 < u from self_mem_nhdsWithin).and
      ((hc he).eventually (eventually_gt_atTop (logLik t a b)))).exists
    exact hlt.not_ge (hm hu')
  · intro he
    obtain ⟨a, ha, _⟩ := hu he
    exact ⟨a, ha⟩

/-- Atlas Fatigue, mu, criterion, failure and uniqueness. Nonconstant
positive excesses have a unique joint fit and constants collapse. -/
theorem j5_joint_classification (hn : 0 < n) {t : Fin n → ℝ}
    (ht : ∀ i, 0 < t i) :
    ((∃ p ∈ domain, IsMaxOn (fun q ↦ logLik t q.2 q.1) domain p) ↔
      ∃ i j, t i ≠ t j) ∧
    ((∃ i j, t i ≠ t j) → ∃! p, p ∈ domain ∧
      IsMaxOn (fun q ↦ logLik t q.2 q.1) domain p) ∧
    (∀ c, (∀ i, t i = c) → Tendsto (fun a ↦ logLik t a c) (𝓝[>] 0) atTop) := by
  let i : Fin n := ⟨0, hn⟩
  have hc (c : ℝ) (he : ∀ i, t i = c) :
      Tendsto (fun a ↦ logLik t a c) (𝓝[>] 0) atTop := by
    have hp : 0 < c := he i ▸ ht i
    rw [show t = fun _ ↦ c from funext he]
    exact constant_unbounded hn hp
  refine ⟨⟨?_, ?_⟩, ?_, hc⟩
  · rintro ⟨p, _, hm⟩
    by_contra! he
    obtain ⟨a, ha, hlt⟩ := ((show ∀ᶠ u : ℝ in 𝓝[>] (0 : ℝ), 0 < u from self_mem_nhdsWithin).and
      ((hc (t i) (fun j ↦ he j i)).eventually (eventually_gt_atTop
        (logLik t p.2 p.1)))).exists
    have hq : (t i, a) ∈ domain := ⟨ht i, ha⟩
    have hle := hm hq
    change logLik t a (t i) ≤ logLik t p.2 p.1 at hle
    exact hlt.not_ge hle
  · intro he
    obtain ⟨p, hp, hm, _, _⟩ := jointMLE hn ht he
    exact ⟨p, hp, hm⟩
  · intro he
    obtain ⟨p, hp, hm, _, hu⟩ := jointMLE hn ht he
    exact ⟨p, ⟨hp, hm⟩, fun q hq ↦ hu q hq.1 hq.2⟩

end UnivariateML.Fatigue

end
