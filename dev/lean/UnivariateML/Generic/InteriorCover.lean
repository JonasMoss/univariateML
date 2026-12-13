module

public import UnivariateML.Generic.PlanarCover
public import Mathlib.Analysis.Analytic.IsolatedZeros
import Mathlib.Analysis.Analytic.Constructions
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A local cover at an ordinary interior point

Cover the two open sides of the center separately, reversing the first
coordinate on the left. On the center slice, the isolated zeros principle
leaves either an interval or at most one point in a small neighborhood.

## Deviations

The one-sided cover for an analytic function is an explicit hypothesis.
-/

@[expose] public section

namespace UnivariateML.PlanarCover

open Set Filter Topology Metric

private theorem slice {f : ℝ → ℝ} {c : ℝ} (hf : AnalyticAt ℝ f c) :
    ∀ᶠ R : ℝ in 𝓝[>] 0, IsPreconnected {y | y ∈ ball c R ∧ f y = 0} := by
  rcases hf.eventually_eq_zero_or_eventually_ne_zero with hall | hne
  · obtain ⟨δ, hδ, he⟩ := Metric.mem_nhds_iff.mp hall
    filter_upwards [(gt_mem_nhds hδ).filter_mono
      (nhdsWithin_le_nhds : 𝓝[>] (0 : ℝ) ≤ 𝓝 0)] with R hR
    have heq : {y | y ∈ ball c R ∧ f y = 0} = ball c R := by
      ext y
      exact ⟨And.left, fun hy ↦ ⟨hy, he (ball_subset_ball (le_of_lt hR) hy)⟩⟩
    rw [heq]
    exact (convex_ball c R).isPreconnected
  · obtain ⟨δ, hδ, he⟩ := Metric.mem_nhdsWithin_iff.mp hne
    filter_upwards [(gt_mem_nhds hδ).filter_mono
      (nhdsWithin_le_nhds : 𝓝[>] (0 : ℝ) ≤ 𝓝 0)] with R hR
    apply Set.Subsingleton.isPreconnected
    have eq (y) (hy : y ∈ ball c R ∧ f y = 0) : y = c := by
      by_contra h
      exact he ⟨ball_subset_ball (le_of_lt hR) hy.1, h⟩ hy.2
    exact fun y hy w hw ↦ (eq y hy).trans (eq w hw).symm

/-- One-sided covers suffice at every interior point, even when an entire
coordinate slice belongs to the zero set. -/
theorem interior {S : Set (ℝ × ℝ)} {z : ℝ × ℝ} {f : ℝ × ℝ → ℝ}
    (hf : AnalyticAt ℝ f z) (hs : ∀ᶠ p in 𝓝 z, p ∈ S ↔ f p = 0)
    (hc : ∀ g : ℝ × ℝ → ℝ, AnalyticAt ℝ g (0, z.2) →
      ∀ᶠ R : ℝ in 𝓝[>] 0, ∀ᶠ ε : ℝ in 𝓝[>] 0,
        Covered {p : ℝ × ℝ | p.1 ∈ Ioo 0 ε ∧ p.2 ∈ ball z.2 R ∧ g p = 0}) :
    ∃ W ∈ 𝓝 z, ComponentCover.pieces S id W := by
  let L (p : ℝ × ℝ) := (z.1 - p.1, p.2)
  let U (p : ℝ × ℝ) := (z.1 + p.1, p.2)
  have hL : AnalyticAt ℝ L (0, z.2) := (analyticAt_const.sub analyticAt_fst).prod analyticAt_snd
  have hU : AnalyticAt ℝ U (0, z.2) := (analyticAt_const.add analyticAt_fst).prod analyticAt_snd
  have hl := hc _ (hf.comp_of_eq hL (by simp [L]))
  have hu := hc _ (hf.comp_of_eq hU (by simp [U]))
  have hm := slice (f := fun y ↦ f (z.1, y)) (c := z.2)
    (hf.comp (f := fun y ↦ (z.1, y)) (analyticAt_const.prod analyticAt_id))
  obtain ⟨δ, hδ, he⟩ := Metric.mem_nhds_iff.mp hs
  have small : ∀ᶠ t : ℝ in 𝓝[>] 0, 0 < t ∧ t < δ := by
    filter_upwards [self_mem_nhdsWithin,
      (gt_mem_nhds hδ).filter_mono nhdsWithin_le_nhds] with t ht ht'
    exact ⟨ht, ht'⟩
  obtain ⟨R, ⟨hR, hR'⟩, hm', hl', hu'⟩ := (small.and (hm.and (hl.and hu))).exists
  obtain ⟨ε, ⟨hε, hε'⟩, hl'', hu''⟩ := (small.and (hl'.and hu')).exists
  have hmid : Covered ({z.1} ×ˢ {y | y ∈ ball z.2 R ∧ f (z.1, y) = 0}) :=
    Covered.of_preconnected (isPreconnected_singleton.prod hm')
  have hcov := (hl''.image (g := L) (by unfold L; fun_prop)).union
    (hmid.union (hu''.image (g := U) (by unfold U; fun_prop)))
  let W := ball z.1 ε ×ˢ ball z.2 R
  have hw : W ∈ 𝓝 z := prod_mem_nhds (ball_mem_nhds _ hε) (ball_mem_nhds _ hR)
  have hs' (p) (hp : p ∈ W) : p ∈ S ↔ f p = 0 := by
    apply he
    rw [mem_ball, Prod.dist_eq, max_lt_iff]
    exact ⟨(mem_ball.mp hp.1).trans hε', (mem_ball.mp hp.2).trans hR'⟩
  refine ⟨W, hw, hcov.pieces ?_ ?_⟩
  · rintro _ (⟨⟨x, y⟩, ⟨⟨hx, hx'⟩, hy, hz⟩, rfl⟩ |
      ⟨hx, hy, hz⟩ | ⟨⟨x, y⟩, ⟨⟨hx, hx'⟩, hy, hz⟩, rfl⟩)
    · apply (hs' (L (x, y)) ⟨?_, hy⟩).mpr hz
      simpa [L, mem_ball, Real.dist_eq, abs_of_pos hx] using hx'
    · rw [mem_singleton_iff] at hx
      apply (hs' _ ⟨hx.symm ▸ mem_ball_self hε, hy⟩).mpr
      simpa only [← hx, Prod.mk.eta] using hz
    · apply (hs' (U (x, y)) ⟨?_, hy⟩).mpr hz
      simpa [U, mem_ball, Real.dist_eq, abs_of_pos hx] using hx'
  · rintro ⟨x, y⟩ ⟨hp, hw'⟩
    have hz := (hs' _ hw').mp hp
    have hx : |x - z.1| < ε := by simpa [mem_ball, Real.dist_eq] using hw'.1
    rcases lt_trichotomy x z.1 with h | h | h
    · have h' := sub_pos.mpr h
      have heq : L (z.1 - x, y) = (x, y) := by simp [L]
      exact .inl ⟨(z.1 - x, y), ⟨⟨h', by rwa [abs_sub_comm, abs_of_pos h'] at hx⟩,
        hw'.2, by simpa only [Function.comp_apply, heq] using hz⟩, heq⟩
    · subst x
      exact .inr (.inl ⟨rfl, hw'.2, hz⟩)
    · have h' := sub_pos.mpr h
      have heq : U (x - z.1, y) = (x, y) := by simp [U]
      exact .inr (.inr ⟨(x - z.1, y), ⟨⟨h', by rwa [abs_of_pos h'] at hx⟩,
        hw'.2, by simpa only [Function.comp_apply, heq] using hz⟩, heq⟩)

end UnivariateML.PlanarCover
