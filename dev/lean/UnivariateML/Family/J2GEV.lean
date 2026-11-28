module

public import UnivariateML.Family.AllFreeGEV

import Mathlib.Tactic

@[expose] public section

open Set Filter Topology Real

namespace UnivariateML.J2GEV

/-- The atlas path claim for gev, all free (path 2). The shape-one
profiled collapse stays strictly inside support. Its endpoint is the sample
minimum minus the gap, and its scale decreases to zero with the gap. -/
theorem all_free_shape_one_path {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {m : ℝ}
    (hm : ∀ i, m ≤ x i) (hz : ∃ i, x i = m) :
    let path := GEV.collapsePath x m 1
    let g := GEV.lowerGaps x m
    (∀ e > 0, path e ∈ GEV.domain x 1 ∧ (path e).1 - (path e).2 = m - e ∧
      m - e < m ∧ (path e).2 = Frechet.scale g 1 e) ∧
    StrictMonoOn (fun e ↦ (path e).2) (Ioi 0) ∧
    Tendsto path (𝓝[>] (0 : ℝ)) (𝓝 (m,0)) ∧
    (n = 2 * Frechet.minimumCount g →
      Tendsto (fun e ↦ GEV.logLik x 1 (path e)) (𝓝[>] (0 : ℝ))
        (𝓝 ((n : ℝ) * (log 2 - 1) - 2 * ∑ i, log (x i - m)))) ∧
    (n < 2 * Frechet.minimumCount g →
      Tendsto (fun e ↦ GEV.logLik x 1 (path e)) (𝓝[>] (0 : ℝ)) atTop) := by
  intro path g
  obtain ⟨hfeas, hpath, _, hdiv⟩ := GEV.positive_collapse_path hn one_pos hm hz
  have hscale (e : ℝ) : (path e).2 = Frechet.scale g 1 e := by
    simp [path, g, GEV.collapsePath]
  refine ⟨fun e he ↦ ⟨hfeas e he, ?_, sub_lt_self _ he, hscale e⟩, ?_,
    hpath, fun h ↦ (AllFreeGEV.half_minimum_collapse_path hn hm hz h).2.2, ?_⟩
  · simp [path, GEV.collapsePath]
  · intro a ha b hb hab
    have hg (i : Fin n) : 0 ≤ g i := sub_nonneg.mpr (hm i)
    have hpos {t : ℝ} (ht : 0 < t) : 0 < Frechet.powerSum g 1 t :=
      Finset.sum_pos (fun i _ ↦ rpow_pos_of_pos (add_pos_of_nonneg_of_pos (hg i) ht) _)
        ⟨⟨0,hn⟩,Finset.mem_univ _⟩
    have hsum : Frechet.powerSum g 1 b < Frechet.powerSum g 1 a := by
      unfold Frechet.powerSum
      apply Finset.sum_lt_sum_of_nonempty ⟨⟨0,hn⟩,Finset.mem_univ _⟩
      intro i _
      simp only [rpow_neg_one]
      exact (inv_lt_inv₀ (add_pos_of_nonneg_of_pos (hg i) hb)
        (add_pos_of_nonneg_of_pos (hg i) ha)).mpr (add_lt_add_right hab _)
    dsimp only
    rw [hscale, hscale]
    simpa [Frechet.scale] using
      div_lt_div_of_pos_left (Nat.cast_pos.mpr hn : 0 < (n : ℝ)) (hpos hb) hsum
  · intro h
    have h' : (n : ℝ) < 2 * Frechet.minimumCount g := by exact_mod_cast h
    apply hdiv
    change Frechet.collapseExponent g ((1 : ℝ)⁻¹) < 0
    unfold Frechet.collapseExponent
    norm_num
    linarith

end UnivariateML.J2GEV

end
