module

public import UnivariateML.Family.TwoPiece2GED

import Mathlib.Tactic.ByContra

set_option linter.style.header false

@[expose] public section

open Set Filter
open scoped Topology

namespace UnivariateML.Ged

variable {n : ℕ}

/-- Atlas GED, mean+nu, criterion, failure and uniqueness. The scale
maximizer exists and is unique exactly with a nonzero residual. Otherwise
the log likelihood diverges on scale collapse. -/
theorem j5_heldLocation_classification {ν : ℝ} (hν : 0 < ν) (hn : 0 < n)
    (x : Fin n → ℝ) (μ : ℝ) :
    ((∃ σ ∈ Ioi (0 : ℝ), IsMaxOn (fun s ↦ logLik ν x (μ, s)) (Ioi 0) σ) ↔
      ∃ i, x i ≠ μ) ∧
    ((∃ i, x i ≠ μ) → ∃! σ, σ ∈ Ioi (0 : ℝ) ∧
      IsMaxOn (fun s ↦ logLik ν x (μ, s)) (Ioi 0) σ) ∧
    ((∀ i, x i = μ) → Tendsto (fun σ ↦ logLik ν x (μ, σ)) (𝓝[>] 0) atTop) := by
  have hdiv := collapse (x := x) (μ := μ) hν hn
  have hu (h : ∃ i, x i ≠ μ) :
      ∃! σ, σ ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun s ↦ logLik ν x (μ, s)) (Ioi 0) σ := by
    obtain ⟨hs, hmax⟩ := heldLocation hν hn h
    exact ⟨bestScale ν x μ, ⟨hs, (hmax _ hs).2 rfl⟩, fun s hs' ↦ (hmax s hs'.1).1 hs'.2⟩
  refine ⟨⟨?_, ?_⟩, hu, hdiv⟩
  · rintro ⟨s, _, hm⟩
    by_contra! he
    obtain ⟨t, ht, hlt⟩ := ((show ∀ᶠ u : ℝ in 𝓝[>] (0 : ℝ), 0 < u from self_mem_nhdsWithin).and
      ((hdiv he).eventually (eventually_gt_atTop (logLik ν x (μ, s))))).exists
    exact hlt.not_ge (hm ht)
  · intro h
    obtain ⟨s, hs, _⟩ := hu h
    exact ⟨s, hs⟩

/-- Atlas GED, nu, criterion. With any positive held shape, including
subunit shape, the joint location and scale fit exists iff the data vary. -/
theorem j5_heldShape_exists_iff {ν : ℝ} (hν : 0 < ν) (hn : 0 < n)
    (x : Fin n → ℝ) :
    (jointMaximizers ν x).Nonempty ↔ LocationScale.Nonconstant x := by
  by_cases hlarge : 1 ≤ ν
  · exact joint_exists_iff hlarge hn x
  have hsmall := lt_of_not_ge hlarge
  have ⟨hc, hv⟩ := TwoPiece2GED.heldShape_maximizers hν hn x
  constructor
  · intro h
    by_contra he
    rw [hc he] at h
    exact Set.not_nonempty_empty h
  · intro h
    obtain ⟨s, _, hs⟩ := (hv h).2.2 hsmall
    let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
    obtain ⟨i, _, hi⟩ := Finset.exists_min_image Finset.univ
      (fun i ↦ residualSum ν x (x i)) Finset.univ_nonempty
    rw [hs]
    exact ⟨(x i, s), ⟨⟨i, rfl, fun j ↦ hi j (Finset.mem_univ j)⟩, rfl⟩⟩

end UnivariateML.Ged

end
